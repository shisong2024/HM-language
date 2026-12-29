{-# LANGUAGE LambdaCase, FlexibleContexts, TupleSections, OverloadedStrings, ConstraintKinds, ScopedTypeVariables #-}
module Interp.TypeCheck 
    ( typeChecker
    , typeOfExprWE
    , kindOf
    , synonymKind
    , resolveQuery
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
import Data.List (partition, sortOn)
import Control.Monad.Error.Class (MonadError (throwError, catchError))
import Control.Monad.State (get, modify)
import Control.Monad.Reader (MonadReader (ask), local)

import Data.Set (Set)
import Data.Graph (stronglyConnComp)
import Data.Text (Text)
import qualified Data.Text as T

import Interp.TypeCheck.Common
import Interp.TypeCheck.Solver
import Interp.TypeCheck.Kinds (kindOf, synonymKind)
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

resolveQuery :: Checker m => TEnv -> IFrame -> T' -> m Evidence
resolveQuery env frame ty = snd <$> resolveDetailed env
    (Wanted 0 ty [frame] Nothing Nothing Nothing Nothing False)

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
    (ordSub, bs, res, fd, cache0) <- sccCheckerElabCached False outer [outerI] ordinaryDecls M.empty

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
                driftOf a b' =
                    [k | k <- S.toList (M.keysSet a `S.union` M.keysSet b')
                       , fmap alphaSchemeKey (M.lookup k a) /= fmap alphaSchemeKey (M.lookup k b')]
                go :: forall m. Checker m => Int -> M.Map Text S'
                   -> Maybe (M.Map Text S', [CBinding], M.Map Text StmtTy, Set Text)
                   -> SccCache
                   -> m ([CBinding], [CBinding], M.Map Text S', M.Map Text StmtTy, Set Text)
                go rounds prevOrd cached cache = do
                    (_, bs2, res2, _) <-
                        sccCheckerElab (M.union (M.union prevOrd provT) outer)
                            (impNames: [outerI]) implicitDecls
                    forM_ bs2 $ \b -> validateCandidate (cName b) (cScheme b)
                    let impT' = schemeMap bs2
                    case cached of
                        -- DN-038 增量短路：ordinary 的结果只依赖 (impT', outer)。
                        -- 若本轮 implicit scheme 与做上一轮 ordinary 检查时用的逐键 α 相等，
                        -- 上一轮的 ordinary 结果就是本轮的不动点 —— 免掉一遍全量重推。
                        Just (prevImp, bs3c, res3c, fd3c) | stable impT' prevImp -> do
                            dbgWants ("outer round (budget " <> show rounds
                                      <> "): implicit stable vs last round, reuse "
                                      <> show (length bs3c) <> " ordinary bindings") $ pure ()
                            return (bs2, bs3c, impT', M.union res2 res3c, fd3c)
                        _ -> do
                            -- DN-039 SCC 级缓存：与上一轮观测环境完全相同的 SCC 直接复用
                            -- （无 want 且引用方案未变的 SCC 跨轮命中）。
                            (_, bs3, res3, fd3, cache') <-
                                sccCheckerElabCached False (M.union impT' outer) (impNames: [outerI]) ordinaryDecls cache
                            let ordT' = schemeMap bs3
                            -- 收敛条件：只有「普通定义对着旧 ordinary scheme 再查一遍不变」才算稳定。
                            -- 实例体用的是本轮 env 里的 prevOrd，稳定后与最终 ordinary scheme 一致；
                            -- 普通体用的是本轮现算的 impT'，天然配套。
                            if stable ordT' prevOrd
                                then do
                                    dbgWants ("outer round (budget " <> show rounds
                                              <> "): stable after checking " <> show (length bs3) <> " ordinary bindings") $ pure ()
                                    return (bs2, bs3, impT', M.union res2 res3, fd3)
                                else if rounds <= (1 :: Int)
                                    -- 用尽轮数仍不稳定：以前静默接受（scheme/body 可能错位），
                                    -- 现在显式失败（DN-038）。
                                    then throwError $ Located Nothing (InstanceFixpointNotConverged (driftOf ordT' prevOrd))
                                    else do
                                        dbgWants ("outer round (budget " <> show rounds
                                                  <> "): still drifting: " <> show (driftOf ordT' prevOrd)) $ pure ()
                                        go (rounds - 1) ordT' (Just (impT', bs3, res3, fd3)) cache'
            go (6 :: Int) (schemeMap bs) Nothing cache0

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
                    -- DN-040：given/wanted 工作列表（终态）替代原来的重试循环：
                    -- 每轮按规范键排序、有进度重试、无进度按规范顺序报第一个失败。
                    sr <- solveWanteds ResolveAll env ws1
                    case srFailed sr of
                        (w, err): _ -> throwError (litWantFail w err)
                        [] -> return ()
                    case srResidual sr of
                        _: _ -> throwError $ Located Nothing DictConstrainDidNotConverge
                        [] -> return ()
                    let solved = srSolved sr
                    e' <- case fillHoles (M.fromList (solved <> constSolved)) (irExpr rr) of
                        Left h -> throwError $ Located Nothing $ EscapedImpHole h
                        Right x -> return x
                    validateEffects
                    stE <- get
                    flexCheckAt (outerSpan e) (numFlex stE `S.difference` flexBeforeE)
                    _ <- closeBinding True S.empty env tyE [] e' (applyEff (irSub rr) (irNow rr))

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

-- | SCC 级增量的缓存条目（DN-039）。戳 = 「SCC 可能观测到的环境」的 α 指纹。
data SccCacheEntry = SccCacheEntry
    { sceStamp    :: SccStamp
    , sceSub      :: TSub
    , sceBindings :: [CBinding]
    , sceRes      :: M.Map Text StmtTy
    , sceFailed   :: Set Text
    }

type SccStamp = ([(Text, Maybe ([Pred], T', Eff, [(Eff, Eff)], Eff))], [Int])
type SccCache = M.Map [Text] SccCacheEntry

-- | 这个表达式会不会产生隐式 want（字面量 / 字段访问 marker / 显式字典调用）。
--   want 是候选搜索（按 impNames 帧按类型匹配）进入推理的唯一入口；只有
--   want 可能产生的 SCC 才需要在缓存戳里带上全部候选名字的方案。
hasWantSource :: E' -> Bool
hasWantSource = \case
    ILit _ -> True
    FLit {} -> True
    NLit {} -> True
    RLit {} -> True
    DictCall {} -> True
    Var n -> "$fld@" `T.isPrefixOf` n || "$upd@" `T.isPrefixOf` n
    App f a -> hasWantSource f || hasWantSource a
    ListLit xs -> any hasWantSource xs
    TupleLit xs -> any hasWantSource xs
    Let _ a b -> hasWantSource a || hasWantSource b
    StrictLet _ a b -> hasWantSource a || hasWantSource b
    Handle b _ _ _ rb os -> hasWantSource b || hasWantSource rb || any (\(_, _, _, e) -> hasWantSource e) os
    If c a b -> hasWantSource c || hasWantSource a || hasWantSource b
    BOpr _ a b -> hasWantSource a || hasWantSource b
    Lambda _ b -> hasWantSource b
    Match s arms -> hasWantSource s || any (hasWantSource . snd) arms
    AnnT e _ -> hasWantSource e
    At _ e -> hasWantSource e
    Impossible _ -> False
    BLit _ -> False
    SLit _ -> False
    ImpHole _ -> False

sccCheckerElab :: Checker m => TEnv -> IEnv -> [(Bool, Decl)] -> m (TSub, [CBinding], M.Map Text StmtTy, Set Text)
sccCheckerElab outer ienv declarations = do
    (a, b, c, d, _) <- sccCheckerElabCached False outer ienv declarations M.empty
    return (a, b, c, d)

sccCheckerElabCached :: Checker m => Bool -> TEnv -> IEnv -> [(Bool, Decl)] -> SccCache
    -> m (TSub, [CBinding], M.Map Text StmtTy, Set Text, SccCache)
sccCheckerElabCached noCache outer ienv declarations cache0 = do
    let declMap = M.fromList [(n, flag) | (flag, Def n _ _ _) <- declarations]
        programForDeps = [StmtDef d | (_, d) <- declarations]
        ds0 = deps programForDeps
        depsOf = M.fromList [(n, xs) | (_, n, xs) <- ds0]
        groups = stronglyConnComp ds0
    (ts, bs, res, fd, _, cache) <- foldM (checkGroup declMap depsOf)
        (M.empty, [], M.empty, S.empty, ftvTEnv outer, cache0) groups
    return (ts, bs, res, fd, cache)
  where
    frameNames = concat ienv

    -- 一个 SCC 在给定环境下的观测指纹：
    --   * 体里自由引用的环境名字 → 它们的方案全字段 α 键；
    --   * 若该 SCC 可能产生 want → 还带上所有候选帧名字（impNames/outerI）的方案；
    --   * 整个环境的自由类型变量集合（泛化要减去 ftvTEnv）。
    stampOf envDone doneFtv ds =
        let bodies = [(ps, b) | Def _ ps _ b <- ds]
            refs = S.unions
                [ freeVars b `S.difference` S.fromList (map paramName ps) | (ps, b) <- bodies ]
            usesCand = any (any isImpParam . fst) bodies
                || any (\(_, b) -> hasWantSource b) bodies
                || any (\n -> maybe False (not . null . sPreds) (M.lookup n envDone)) (S.toList refs)
            stampNames = S.toAscList (refs `S.union` (if usesCand then S.fromList frameNames else S.empty))
        in ([(n, fmap alphaSchemeFull (M.lookup n envDone)) | n <- stampNames], S.toAscList doneFtv)

    isImpParam :: Param -> Bool
    isImpParam (ImplicitParam _ _) = True
    isImpParam _ = False

    checkGroup declMap depsOf (ts, done, res, failed, doneFtv, cache) scc = do
        let ds = flatten scc
            names = [n | Def n _ _ _ <- ds]
            envDone = M.union (M.fromList [(cName b, cScheme b) | b <- done]) outer
            key = S.toAscList (S.fromList names)
            stamp = stampOf envDone doneFtv ds
            hit = if noCache then Nothing else case M.lookup key cache of
                Just e | sceStamp e == stamp -> Just e
                _ -> Nothing
            brk = [d | n <- names, d <- M.findWithDefault [] n depsOf, d `notElem` names, S.member d failed]
            addFtv ftv bs' = S.unions (ftv : [ftvS' (cScheme b) | b <- bs'])
        case hit of
            Just e -> do
                dbgWants ("scc cache hit " <> show names) $ pure ()
                return (compose (sceSub e) ts, done <> sceBindings e,
                        M.union (sceRes e) res, S.union (sceFailed e) failed,
                        addFtv doneFtv (sceBindings e), cache)
            Nothing ->
              if not (null brk) then do
                let res1 = M.fromList [(n, TyDefSkipped brk) | n <- names]
                    failed1 = S.fromList names
                return (ts, done, M.union res1 res, S.union failed1 failed, doneFtv,
                        M.insert key (SccCacheEntry stamp M.empty [] res1 failed1) cache)
              else do
                r <- tryInfer (checkOne declMap done ds)
                case r of
                    Right (ts1, bs) ->
                        let res1 = foldr (\b m -> M.insert (cName b) (TyDef (cName b) (cScheme b)) m) M.empty bs in
                        return (compose ts1 ts, done <> bs, M.union res1 res, failed,
                                addFtv doneFtv bs,
                                M.insert key (SccCacheEntry stamp ts1 bs res1 S.empty) cache)
                    Left err ->
                        let xs = case names of
                                [] -> []
                                (n0: more) -> (n0, TyDefFailed err): [(n, TyDefSkipped (filter (/= n) more)) | n <- more]
                            res1 = M.fromList xs
                            failed1 = S.fromList names
                        in return (ts, done, M.union res1 res, S.union failed1 failed, doneFtv,
                                   M.insert key (SccCacheEntry stamp M.empty [] res1 failed1) cache)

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
                (l,r) | Just (f,x) <- splitApp l, Just (g,y) <- splitApp r -> pairs [f,x] [g,y]
                (TFunc x e y,TFunc u f v) | e == f -> pairs [x,y] [u,v]
                _ -> Nothing