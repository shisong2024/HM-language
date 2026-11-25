{-# LANGUAGE LambdaCase, FlexibleContexts, TupleSections, OverloadedStrings, ConstraintKinds #-}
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
import Control.Monad.Error.Class (MonadError (throwError))
import Control.Monad.State (get, modify)
import Control.Monad.Reader (MonadReader (ask), local)

import Data.Set (Set)
import Data.Graph (stronglyConnComp)
import Data.Functor ((<&>))
import Data.Text (Text)
import qualified Data.Text as T

import Interp.TypeCheck.Common
import Interp.TypeCheck.Solver
import Interp.TypeCheck.Declarations
import Interp.TypeCheck.Elaboration
import Interp.TypeCheck.Implicit
import Interp.TypeCheck.Infer
import Interp.Qualify (floatifyLiterals)
import Interp.Pretty (tick, normalizeT, spanStart, spanEnd)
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
        [n | stmt <- p, Def n _ _ <- case stmt of StmtDef d->[d]; StmtImp d->[d]; _->[]]) of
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
    flexBefore <- numFlex <$> get
    modify (\s -> s { spanTypes = [] })
    let datas = dataDeclsOf program
        ctorEnv = M.unions (map ctorSchemes datas)
        oprEnv = M.unions [operationSchemes d | StmtOperations d <- program]
        outer = M.unions [oprEnv, ctorEnv, outerT]
        implicitDecls = [(True, d) | StmtImp d <- program]
        ordinaryDecls = [(False, d) | StmtDef d <- program]
        impNames = [n | (True, Def n _ _ ) <- implicitDecls]
        ordNames = [n | (False, Def n _ _) <- ordinaryDecls]
        allDecls = implicitDecls <> ordinaryDecls
        names = [n | (_, Def n _ _) <- allDecls]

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
            let ordT = M.union (M.fromList [(cName b, cScheme b) | b <- bs]) provT
            (_, bs2, res2, _) <- sccCheckerElab (M.union ordT outer) (impNames: [outerI]) implicitDecls
            forM_ bs2 $ \b -> validateCandidate (cName b) (cScheme b)
            let impT = M.fromList [(cName b, cScheme b) | b <- bs2]
            (_, bs3, res3, fd3) <- sccCheckerElab (M.union impT outer) (impNames: [outerI]) ordinaryDecls
            return (bs2, bs3, impT, M.union res2 res3, fd3)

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
                    let ws0 = map (applyWanted (irSub rr)) (irWanted rr)
                    defaultFlexInWanted ws0
                    stW <- get
                    let ws = map (applyWanted (effTypeSub stW)) ws0
                    solved <- forM ws $ \w -> resolveWanted env w <&> (wtdHole w,)
                    e' <- case fillHoles (M.fromList solved) (irExpr rr) of
                        Left h -> throwError $ Located Nothing $ EscapedImpHole h
                        Right x -> return x
                    validateEffects
                    stE <- get
                    flexCheckAt (outerSpan e) (numFlex stE `S.difference` flexBeforeE)
                    _ <- closeBinding env (apply (irSub rr) (irType rr)) [] e' (applyEff (irSub rr) (irNow rr))

                    get >>= \st -> return
                        ( freezeType st (apply (irSub rr) (irType rr)), e'
                        , resolveEff st (applyEff (irSub rr) (irNow rr)))
                return (i, r)

    -- 数值字面量的批次边界：本批新增的柔性变量里，未决的默认 Int，
    -- 已经落到非数值类型的直接报错（例如 5 == "x"）。
    stFlex <- get
    let localFlex = numFlex stFlex `S.difference` flexBefore
        flexRes i = apply (effTypeSub stFlex) (TVar i)
        pendingNum = S.fromList
            [ j | i <- S.toList localFlex
                , TVar j <- [flexRes i]
                , S.member j localFlex
            ]
    unless (S.null pendingNum) $
        modify (\c -> c { effTypeSub = M.union
            (M.fromList [(j, TInt) | j <- S.toList pendingNum]) (effTypeSub c) })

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
        rebuild n d = case M.lookup n bodyByName of
            Nothing -> d
            Just b -> Def n [] b
        elaborateStmt stmt = case stmt of
            StmtDef d@(Def n _ _) -> StmtDef (rebuild n d)
            StmtImp d@(Def n _ _) -> StmtDef (rebuild n d)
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
        elaborated = floatifyLiterals floatTab elaborated0
        typeMap = M.fromList
            [ (i, M.findWithDefault (TyDefSkipped []) n defRes)
            | (i, stmt) <- zip [0..] program
            , n <- case stmt of
                StmtDef d -> [declName d]
                StmtImp d -> [declName d]
                _         -> []
            ] <> M.fromList
            [(i, TyExpr (fmap (\(j, _, _) -> j) r)) | (i, r) <- exprRes]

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

sccCheckerElab :: Checker m => TEnv -> IEnv -> [(Bool, Decl)] -> m (TSub, [CBinding], M.Map Text StmtTy, Set Text)
sccCheckerElab outer ienv declarations = do
    let declMap = M.fromList [(n, flag) | (flag, Def n _ _) <- declarations]
        programForDeps = [StmtDef d | (_, d) <- declarations]
        ds0 = deps programForDeps
        depsOf = M.fromList [(n, xs) | (_, n, xs) <- ds0]
        groups = stronglyConnComp ds0
    (ts, bs, res, fd) <- foldM (checkGroup declMap depsOf) (M.empty, [], M.empty, S.empty) groups
    return (ts, bs, res, fd)
  where
    checkGroup declMap depsOf (ts, done, res, failed) scc = do
        let ds = flatten scc
            names = [n | Def n _ _ <- ds]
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
        (sub, bindings) <- inferBindingGroup envDone ienv ds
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