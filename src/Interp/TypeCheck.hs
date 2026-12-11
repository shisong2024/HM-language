{-# LANGUAGE LambdaCase, FlexibleContexts, TupleSections, OverloadedStrings, ConstraintKinds, ScopedTypeVariables #-}
module Interp.TypeCheck 
    ( typeChecker
    , typeOfExprWE
    , programChecker
    , sccChecker
    , buildDEnv
    , buildProgramDEnv
    , mergeDEnv
    , candidateHeadsOverlap
    ) where

import Interp.Eval
import Interp.Types
import Interp.Parser (dataDeclsOf)

import qualified Data.Map as M
import qualified Data.Set as S

import Control.Monad (foldM, forM, forM_, unless, when)
import Data.List (partition)
import Control.Monad.Error.Class (MonadError (throwError, catchError))
import Control.Monad.State (get, modify)
import Control.Monad.Reader (MonadReader (ask), local)

import Data.Set (Set)
import Data.Graph (stronglyConnComp)
import Data.Text (Text)
import qualified Data.Text as T

import Interp.TypeCheck.Common
import Interp.TypeCheck.Solver
import Interp.TypeCheck.Declarations
import Interp.TypeCheck.Elaboration
import Interp.TypeCheck.Implicit
import Interp.TypeCheck.Infer
import Interp.Pretty (tick, normalizeT, spanStart, spanEnd)
import Text.Megaparsec (SourcePos (sourceLine, sourceColumn), unPos)
import Data.Maybe (isJust)

sccChecker :: Checker m => TEnv -> [Binding] -> m (TSub, TEnv)
sccChecker env bs = do
    tvs <- mapM (const fresh) bs
    let ns   = map fst bs
        genv = M.union (M.fromList (zip ns (map (Forall S.empty []) tvs))) env
        bds  = map snd bs
    res <- mapM (\(n, b) -> withNote ("in definition of `" <> n <> "`" ) (typeChecker genv b)) (zip ns bds)
    let tps = map snd res
        ts0 = foldr (compose .fst) M.empty res
    ts <- foldM
        (\acc (tv, tp) -> do
            d <- unify (apply acc tv, apply acc tp)
            return $ compose d acc
        ) ts0 (zip tvs tps)
    let env' = applyTEnv ts env
        sms  = [(n, generalize env' [] (apply ts tp)) | (n, tp) <- zip ns tps]
    return (ts, M.fromList sms)

programChecker :: Checker m => TEnv -> IFrame -> Program -> m CProgram
programChecker outT outI p = withInferRollback $ do
    old <- ask
    forM_ (dataDeclsOf p) $ \d -> when (M.member (dName d) (denvDatas old)) $ do
        throwError $ Located Nothing $ DuplicateData (dName d)
    case fstDuplicate ([n | StmtEff n <- p] <> [edName d | StmtOperations d <- p]) of
        Just n -> throwError $ Located Nothing $ DuplicateEff n
        Nothing -> return ()
    forM_ [d | StmtOperations d <- p] $ \d ->
        when (isJust $ fstDuplicate (map fst (edOperations d))) $
            throwError $ Located Nothing $ HandleError "duplicate operation"
    case fstDuplicate ([o | StmtOperations d <- p,(o,_) <- edOperations d] <>
        [n | stmt <- p, Def n _ _ _ <- case stmt of StmtDef d->[d]; StmtImp d->[d]; _->[]]) of
        Just n -> throwError $ Located Nothing $ DuplicateDef n
        Nothing -> return ()
    forM_ [d | StmtOperations d <- p] $ \d -> do
        case M.lookup (edName d) (denvOperations old) of
            Just prior | prior /= d -> throwError $ Located Nothing $ HandleError "effect operation interface changed in a live scope"
            _ -> return ()
        let otherOps = [o | oldDecl <- M.elems (denvOperations old),edName oldDecl /= edName d,(o,_) <- edOperations oldDecl]
        forM_ (edOperations d) $ \(o,_) -> when (o `elem` otherOps || o `elem` ["putStr","putStrLn","readFileRaw","writeFileRaw"]) $
            throwError $ Located Nothing $ DuplicateDef o
    let base = mergeDEnv (buildProgramDEnv p) old
        -- 为所有已知字段名合成 getter/setter ability（字段多态的约束类型头）。
        -- 字段名是 denvFields 内层 map 的键（外层键是 data 名）。跳过 `$`-前缀的合成
        -- ability 名，避免跨批无限增殖。
        usedFields = S.toList (S.fromList
            [f | fm <- M.elems (denvFields base), f <- M.keys fm, not ("$" `T.isPrefixOf` f)])
        denv = mergeDEnv (buildFieldAbilities usedFields) base
    local (const denv) $ do
        forM_ [t | StmtType _ _ t <- p] $ \t -> checkEffTypes denv t >> checkTypeCons denv t
        programCheckerCore outT outI p

programCheckerCore :: Checker m => TEnv -> IFrame -> Program -> m CProgram
programCheckerCore outerT outerI program = do
    -- 每批清空 hover 记录，避免跨批/跨会话残留。
    modify (\s -> s { spanTypes = [] })
    let datas = dataDeclsOf program
        ctorEnv = M.unions (map ctorSchemes datas)
        oprEnv = M.unions [operationSchemes d | StmtOperations d <- program]
        outer = M.unions [oprEnv, ctorEnv, outerT]
        implicitDecls = [(True, d) | StmtImp d <- program]
        ordinaryDecls = [(False, d) | StmtDef d <- program]
        impNames = [n | (True, Def n _ _ _) <- implicitDecls]
        ordNames = [n | (False, Def n _ _ _) <- ordinaryDecls]
        allDecls = implicitDecls <> ordinaryDecls
        names = [n | (_, Def n _ _ _) <- allDecls]

    checkDataDecls datas
    case fstDuplicate names of
        Just n  -> throwError (Located Nothing (DuplicateDef n))
        Nothing -> return ()

    provTs <- mapM (const fresh) ordNames
    let provT = M.fromList [(n, Forall S.empty [] t) | (n, t) <- zip ordNames provTs]
    (ordSub, bs, res, fd) <- sccCheckerElab outer [outerI] ordinaryDecls

    (impBingdings, ordBindings, impT, defRes, failed) <-
        if null implicitDecls then return ([], bs, M.empty, res, fd)
        else do
            -- 实例体与普通 def 互相引用：只跑一轮的话，实例体是对着「上一轮」的
            -- 普通 scheme 展开的（例如 containerMap 的 fromList' = _fromList 按
            -- 还带 EmptyCtr 前提的旧 scheme 补了两个字典洞），而普通 def 末轮
            -- 才把前提收掉 —— 运行时多出来的字典实参就把值参数挤掉
            -- （_fromList 的 l 吃进 emptyMap 的字典）。两轮收敛后两边
            -- 用同一份 scheme 展开，才是配套的。
            let schemeMap bs' = M.fromList [(cName b, cScheme b) | b <- bs']
                stable a b' =
                    M.keysSet a == M.keysSet b'
                    && all (\k -> alphaSchemeKey (a M.! k) == alphaSchemeKey (b' M.! k)) (M.keys a)
                go :: forall m. Checker m => Int -> M.Map Text S'
                   -> m ([CBinding], [CBinding], M.Map Text S', M.Map Text StmtTy, Set Text)
                go rounds prevOrd = do
                    (_, bs2, res2, _) <-
                        sccCheckerElab (M.union (M.union prevOrd provT) outer)
                            (impNames: [outerI]) implicitDecls
                    forM_ bs2 $ \b -> validateCandidate (cName b) (cScheme b)
                    let impT' = schemeMap bs2
                    (_, bs3, res3, fd3) <-
                        sccCheckerElab (M.union impT' outer) (impNames: [outerI]) ordinaryDecls
                    let ordT' = schemeMap bs3
                    -- 收敛条件：只有「普通定义对着旧 ordinary scheme 再查一遍不变」才算稳定。
                    -- 实例体用的是本轮 env 里的 prevOrd，稳定后与最终 ordinary scheme 一致；
                    -- 普通体用的是本轮现算的 impT'，天然配套。不再比较上一轮 impT'
                    -- （那份比较永远在首轮失败，白跑一整轮实例+普通定义）。
                    if rounds <= (1 :: Int) || stable ordT' prevOrd
                        then return (bs2, bs3, impT', M.union res2 res3, fd3)
                        else go (rounds - 1) ordT'
            go (6 :: Int) (schemeMap bs)

    let allBindings = impBingdings <> ordBindings
        newT = M.union impT (M.fromList [(cName b, cScheme b) | b <- ordBindings])
        env = M.union newT outer
        scope = impNames: [outerI]
    denv <- ask
    forM_ allBindings $ \b -> withNote ("in definition of " <> tick (cName b)) $
        mapM_ (checkAbilityType denv . predType) (sPreds (cScheme b))
    exprRes <- forM [(i, e) | (i, StmtExpr e) <- zip [0..] program] $ \(i, e) -> do
        let blocked = [n | n <- S.toList (freeVars e), S.member n failed]
        case blocked of
            n: _ -> return (i, Left $ Located Nothing $ CalleeNotChecked n)
            [] -> do
                flexBeforeE <- numFlex <$> get
                r <- tryInfer $ do
                    rr <- inferExpr env scope e
                    -- 顶层表达式的替换不属于 def 那趟的 ordSub；就地应用到已记录的
                    -- span 类型（对无关变量是 no-op，因为类型变量 id 全局唯一）。
                    -- 否则 hover 会留下未解析的类型变量（如 f 1 里 f 的实例化类型）。
                    modify (\st -> st { spanTypes = [(sp, apply (irSub rr) ty) | (sp, ty) <- spanTypes st] })
                    let tyE = apply (irSub rr) (irType rr)
                    let ws0 = map (applyWanted (irSub rr)) (irWanted rr)
                    defaultFlexInWanted True (ftvTEnv env) tyE ws0
                    stW <- get
                    let ws = map (applyWanted (effTypeSub stW)) ws0
                        (constWs, ws1) = partition constLitWant ws
                        constSolved = [(wtdHole w, Var "$litConst") | w <- constWs]
                    -- 隐式解析不该受 wants 排列次序影响：有的字典在解出的同时钉住
                    -- 别的约束的类型变量（先解 Container (FingerTree Int Int) a 把
                    -- a 定成 Int，Show [a] 才不再是裸变量）。一轮里逐个尝试，
                    -- 失败的留到下一轮；整轮无进展时再报第一个错误。
                    let solveAll = goS
                        goS [] = return []
                        goS pending = do
                            (done, failed) <- foldM (attemptS) ([], []) pending
                            case done of
                                [] -> case failed of
                                    (w, err): _ -> throwError (litWantFail w err)
                                    [] -> return []
                                _ -> (done <>) <$> goS (map fst failed)
                        attemptS (done, failed) w = do
                            r <- tryInfer (resolveWanted env w)
                            return $ case r of
                                Right c -> ((wtdHole w, c) : done, failed)
                                Left err -> (done, failed <> [(w, err)])
                    solved <- solveAll ws1
                    e' <- case fillHoles (M.fromList (solved <> constSolved)) (irExpr rr) of
                        Left h -> throwError $ Located Nothing $ EscapedImpHole h
                        Right x -> return x
                    validateEffects
                    stE <- get
                    flexCheckAt (outerSpan e) (numFlex stE `S.difference` flexBeforeE)
                    _ <- closeBinding True env tyE [] e' (applyEff (irSub rr) (irNow rr))

                    get >>= \st -> return
                        ( freezeType st (apply (effTypeSub st) (apply (irSub rr) (irType rr))), e'
                        , resolveEff st (applyEff (irSub rr) (irNow rr)))
                return (i, r)


    -- 取本批收集的 span 类型（定义体 + 顶层表达式），用最终替换归一化
    -- （含数值字面量的边界默认化：ordSub 之外还有全局 effTypeSub）。
    stFinal <- get
    let finalSub = effTypeSub stFinal
    rawSpans <- spanTypes <$> get
    -- 同一 span 可能因重推断被记多次；按 span 去重，保留最新（rawSpans 前插、最前最新，
    -- 故 reverse 后用 fromListWith const 让最后插入者胜出）。
    let spanTypesN = M.elems $ M.fromListWith const
            [ ((sl, sc, el, ec), (sp, normalizeT (apply finalSub (apply ordSub ty))))
            | (sp, ty) <- reverse rawSpans
            , let (sl, sc) = spanStart sp
                  (el, ec) = spanEnd sp
            ]

    let bodyByName = M.fromList
            [(cName b, cBody b) | b <- allBindings]
        rebuild n sg d = case M.lookup n bodyByName of
            Nothing -> d
            Just b -> Def n [] sg b
        elaborateStmt stmt = case stmt of
            StmtDef d@(Def n _ sg _) -> StmtDef (rebuild n sg d)
            StmtImp d@(Def n _ sg _) -> StmtDef (rebuild n sg d)
            other -> other
        exprByIndex = M.fromList [(i, e) | (i, Right (_, e, _)) <- exprRes]
        elaborated0 =
            [ case stmt of
                StmtExpr e -> StmtExpr (M.findWithDefault e i exprByIndex)
                _          -> elaborateStmt stmt
            | (i, stmt) <- zip [0..] program
            ]
        floatTab = M.fromList
            [ ((sl, sc, el, ec), ty)
            | (sp, ty) <- spanTypesN
            , let (sl, sc) = spanStart sp
                  (el, ec) = spanEnd sp
            ]
        baseTypes = M.fromList
            [ (i, M.findWithDefault (TyDefSkipped []) n defRes)
            | (i, stmt) <- zip [0..] program
            , n <- case stmt of
                StmtDef d -> [declName d]
                StmtImp d -> [declName d]
                _         -> []
            ] <> M.fromList
            [(i, TyExpr (fmap (\(j, _, _) -> j) r)) | (i, r) <- exprRes]

    -- 字面量定稿按语句隔离错误：表达式的失败记成 TyExpr，def 的失败记成
    -- TyDefFailed，与推断期的错误粒度一致（不因为一个坏字面量拖垮整批）。
    (elaborated, litErrs) <- elaborateLiterals env floatTab elaborated0
    let litTypes = M.fromList
            [ (i, case stmt of
                    StmtExpr _ -> TyExpr (Left err)
                    _          -> TyDefFailed err)
            | (i, stmt) <- zip [0..] program
            , Just err <- [M.lookup i litErrs]
            ]
        typeMap = M.union litTypes baseTypes
    return CProgram
        { cSub     = M.empty
        , cTEnv    = M.unions [oprEnv, ctorEnv, newT]
        , cTypes   = typeMap
        , cProgram = elaborated
        , cEffects = M.fromList [(i, e) | (i, Right (_, _, e)) <- exprRes]
            <> M.mapMaybe (\case TyDef _ sch -> Just (sInitEff sch); _ -> Nothing) typeMap
        , cIFrame  = impNames
        , cSpanTypes = spanTypesN
        }

-- ---------------------------------------------------------------------------
-- 字面量定稿（重载）
--
-- 整/小数字面量在推断期只是柔性变量；到这里每个字面量的最终类型已知
-- （span 类型表）。Int/Float 直接变常量（快速路径）；其它类型解析
-- Num/Fractional 字典，投影出 fromInt'/fromRational' 现场构造。
-- 放在整批检查完之后做：字典实例可能就在本批里定义（prelude 自举），
-- 推断期间解析会自引用。
-- ---------------------------------------------------------------------------

elaborateLiterals :: Checker m => TEnv -> M.Map (Int, Int, Int, Int) T' -> Program
                  -> m (Program, M.Map Int (Located TypeError))
elaborateLiterals _tenv tab program = do
    results <- forM (zip [0..] program) $ \(i, st) -> do
        r <- (Right <$> stmt st) `catchError` (return . Left)
        return $ case r of
            Right st' -> (st', Nothing)
            Left err  -> (literalConsts st, Just (i, err))
    return (map fst results, M.fromList [(i, e) | (_, Just (i, e)) <- results])
  where
    tyAt (Span s e) =
        let (sl, sc) = (unPos (sourceLine s), unPos (sourceColumn s))
            (el, ec) = (unPos (sourceLine e), unPos (sourceColumn e))
        in M.lookup (sl, sc, el, ec) tab

    -- 字典表达式由 wanted 机制填好（具体实例或泛化后的隐藏参数）；
    -- Int/Float 位置直接变常量，不碰字典。
    fieldFun cls fld sp dict = case stripAt dict of
        ImpHole h -> throwError (Located (Just sp) (EscapedImpHole h))
        _ -> do
            denv <- ask
            (ctor, idx, arity, solo) <- dataFieldInfo (Just sp) denv cls fld
            return (projectionExpr fld ctor idx arity solo dict)

    intLit sp dict n = case tyAt sp of
        Just TInt   -> return (ILit n)
        Just TFloat -> return (FLit (fromIntegral n) n 1)
        Just _      -> App <$> fieldFun "Num" "fromInt'" sp dict <*> pure (ILit n)
        Nothing     -> return (ILit n)

    fracLit sp dict d n den = case tyAt sp of
        Just TFloat -> return (FLit d n den)
        Just TInt   -> throwError (Located (Just sp) (NumericLitMismatch TInt))
        Just _      -> do
            f <- fieldFun "Fractional" "fromRational'" sp dict
            return (App (App f (ILit n)) (ILit den))
        Nothing     -> return (FLit d n den)

    atExpr sp e = case e of
        NLit dict n -> intLit sp dict n
        RLit dict d n den -> fracLit sp dict d n den
        At sp' inner -> At sp' <$> atExpr sp' inner
        _ -> expr e

    stmt = \case
        StmtDef d -> StmtDef <$> decl d
        StmtImp d -> StmtImp <$> decl d
        StmtExpr e -> StmtExpr <$> expr e
        StmtData d -> return (StmtData d)
        StmtAbility d -> return (StmtAbility d)
        StmtType n ps ty -> return (StmtType n ps ty)
        StmtEff n -> return (StmtEff n)
        StmtOperations d -> return (StmtOperations d)
        StmtInfix n fx -> return (StmtInfix n fx)

    decl (Def n ps sg b) = Def n ps sg <$> expr b

    expr = \case
        Impossible m -> return (Impossible m)
        ILit i -> return (ILit i)
        FLit d n den -> return (FLit d n den)
        NLit _ n -> return (ILit n)
        RLit _ d n den -> return (FLit d n den)
        BLit b -> return (BLit b)
        SLit s -> return (SLit s)
        Var n -> return (Var n)
        ListLit es -> ListLit <$> mapM expr es
        TupleLit es -> TupleLit <$> mapM expr es
        Let n u v -> Let n <$> expr u <*> expr v
        StrictLet n u v -> StrictLet n <$> expr u <*> expr v
        Handle b n ts r rb os -> Handle <$> expr b <*> pure n <*> pure ts <*> pure r
            <*> expr rb <*> mapM (\(o, x, k, e) -> (o, x, k, ) <$> expr e) os
        If b u v -> If <$> expr b <*> expr u <*> expr v
        BOpr o u v -> BOpr o <$> expr u <*> expr v
        Lambda n b -> Lambda n <$> expr b
        App u v -> App <$> expr u <*> expr v
        Match s as -> Match <$> expr s <*> mapM (\(p, b) -> (,) p <$> expr b) as
        DictCall h as ds -> DictCall <$> expr h <*> mapM expr as
            <*> mapM (\d -> (\e -> d { daExpr = e }) <$> expr (daExpr d)) ds
        AnnT e ty -> AnnT <$> expr e <*> pure ty
        At sp e -> At sp <$> atExpr sp e
        ImpHole h -> return (ImpHole h)

-- | 定稿失败时的保底：字面量按旧的 Int/Float 语义变成常量（该语句不会被求值）。
literalConsts :: Statement -> Statement
literalConsts = stmt
  where
    stmt = \case
        StmtDef d -> StmtDef (decl d)
        StmtImp d -> StmtImp (decl d)
        StmtExpr e -> StmtExpr (expr e)
        other -> other

    decl (Def n ps sg b) = Def n ps sg (expr b)

    expr = \case
        NLit _ n -> ILit n
        RLit _ d n den -> FLit d n den
        ListLit es -> ListLit (map expr es)
        TupleLit es -> TupleLit (map expr es)
        Let n u v -> Let n (expr u) (expr v)
        StrictLet n u v -> StrictLet n (expr u) (expr v)
        Handle b n ts r rb os -> Handle (expr b) n ts r (expr rb)
            [(o, x, k, expr e) | (o, x, k, e) <- os]
        If b u v -> If (expr b) (expr u) (expr v)
        BOpr o u v -> BOpr o (expr u) (expr v)
        Lambda n b -> Lambda n (expr b)
        App u v -> App (expr u) (expr v)
        Match s as -> Match (expr s) [(p, expr b) | (p, b) <- as]
        DictCall h as ds -> DictCall (expr h) (map expr as)
            [d { daExpr = expr (daExpr d) } | d <- ds]
        AnnT e ty -> AnnT (expr e) ty
        At sp e -> At sp (expr e)
        e -> e

sccCheckerElab :: Checker m => TEnv -> IEnv -> [(Bool, Decl)] -> m (TSub, [CBinding], M.Map Text StmtTy, Set Text)
sccCheckerElab outer ienv declarations = do
    let declMap = M.fromList [(n, flag) | (flag, Def n _ _ _) <- declarations]
        programForDeps = [StmtDef d | (_, d) <- declarations]
        ds0 = deps programForDeps
        depsOf = M.fromList [(n, xs) | (_, n, xs) <- ds0]
        groups = stronglyConnComp ds0
    (ts, bs, res, fd) <- foldM (checkGroup declMap depsOf) (M.empty, [], M.empty, S.empty) groups
    return (ts, bs, res, fd)
  where
    checkGroup declMap depsOf (ts, done, res, failed) scc = do
        let ds = flatten scc
            names = [n | Def n _ _ _ <- ds]
            brk = [d | n <- names, d <- M.findWithDefault [] n depsOf, d `notElem` names, S.member d failed]
            skipWith xs = (ts, done, M.union (M.fromList xs) res, S.union (S.fromList names) failed)
        if not (null brk) then return (skipWith [(n, TyDefSkipped brk) | n <- names])
        else do
            r <- tryInfer (checkOne declMap done ds)
            case r of
                Right (ts1, bs) ->
                    return (compose ts1 ts, done <> bs,
                        foldr (\b m -> M.insert (cName b) (TyDef (cName b) (cScheme b)) m) res bs, failed)
                Left err -> return $ skipWith $ case names of
                    [] -> []
                    (n0: more) -> (n0, TyDefFailed err): [(n, TyDefSkipped (filter (/= n) more)) | n <- more]

    checkOne declMap done ds = do
        let envDone = M.union (M.fromList [(cName b, cScheme b) | b <- done]) outer
        let impSet = S.fromList [n | (n, True) <- M.toList declMap]
        (sub, bindings) <- inferBindingGroup impSet envDone ienv ds
        return (sub, [CBinding n sch b (M.findWithDefault False n declMap) | (n, sch, b) <- bindings])

candidateHeadsOverlap :: S' -> S' -> Bool
candidateHeadsOverlap (Forall av _ at) (Forall bv _ bt) =
    let rename vs start = M.fromList (zip (S.toList vs) (map TVar [start ..]))
        ar = rename av 1
        br = rename bv (S.size av + 1)
        allowed = S.fromList [1 .. S.size av + S.size bv]
        result = solve allowed M.empty (apply ar at) (apply br bt)
    in case result of Just _ -> True; Nothing -> False
    where
        solve allowed su left right =
            let a = apply su left; b = apply su right
                bind v t = if occursIn v t then Nothing else Just (compose (M.singleton v t) su)
                pairs xs ys = if length xs /= length ys then Nothing
                    else foldM (\acc (x,y) -> solve allowed acc x y) su (zip xs ys)
            in if a == b then Just su else case (a,b) of
                (TVar v,t) | S.member v allowed -> bind v t
                (t,TVar v) | S.member v allowed -> bind v t
                (TList x,TList y) -> solve allowed su x y
                (TTuple xs,TTuple ys) -> pairs xs ys
                (TCon n xs,TCon m ys) | n == m -> pairs xs ys
                (TFunc x e y,TFunc u f v) | e == f -> pairs [x,y] [u,v]
                _ -> Nothing