{-# LANGUAGE LambdaCase, FlexibleContexts, OverloadedStrings #-}
module Interp.TypeCheck.Implicit where

import Interp.Types

import Control.Monad.Reader (ask)
import Control.Monad.Except (throwError, catchError)
import Control.Monad (unless, when, forM, foldM)
import Control.Monad.State (get)

import Data.Maybe (catMaybes, isJust, isNothing)
import Data.List (nub, sortOn, partition)
import Data.Text (Text)
import Data.Set (Set)

import qualified Data.Set as S
import qualified Data.Map as M

import Interp.TypeCheck.Common
import Interp.TypeCheck.Declarations (checkAbilityType)
import Interp.TypeCheck.Solver
import Interp.Pretty (tick)
import qualified Data.Text as T
import Data.Char (toLower)

isClosedType :: T' -> Bool
isClosedType = S.null . ftv

deferWanted :: Wanted -> Bool
deferWanted w = case wtdName w of
    Just _ -> True
    Nothing -> not (isClosedType (wtdType w))

wantedPred :: Wanted -> Pred
wantedPred w = case wtdBind w of
    Nothing -> Implicit $ wtdType w
    Just n  -> NameImplicit n (wtdType w)

-- Public names belong to the enclosing definition, not to its callees.
-- Only locally declared implicit binders retain a user-chosen identity.
nameGroups :: [(Pred, [Wanted])] -> [(Pred, [Wanted])]
nameGroups groups = snd $ foldl assign (reserved, []) groups
    where
        reserved = S.fromList [n | (NameImplicit n _, _) <- groups]
        assign (used, done) group@(NameImplicit _ _, _) = (used, done <> [group])
        assign (used, done) (p, ws) =
            let ty = predType p
                base = case ty of
                    TCon n _ -> case T.uncons (last (T.splitOn "." n)) of
                        Just (c, rest) -> T.cons (toLower c) rest
                        Nothing -> "dict"
                    _ -> "dict"
                name = head [base <> T.pack (show i) | i <- [0 :: Int ..],
                    S.notMember (base <> T.pack (show i)) used]
            in (S.insert name used, done <> [(AutoImplicit name ty, ws)])

-- | 候选匹配：把候选 scheme 实例化后与目标做**单向**匹配（只有候选那边的变量可绑定）。
-- 命中就返回候选名、它剩下的前提、以及实例化后的头类型（双向统一阶段要用）。
matchCandidate :: Checker m => TEnv -> Wanted -> Text -> m (Maybe (Text, [Pred], T'))
matchCandidate tenv wtd name = case M.lookup name tenv of
    Nothing -> return Nothing
    -- 先按头构造子粗筛：命中不了就不实例化（每个候选 fresh 一遍很贵，
    -- 模块视图带着几十个 prelude 候选时尤其明显）。
    Just (Forall _ _ (TCon a _)) | TCon b _ <- wtdType wtd, a /= b -> return Nothing
    Just (Forall vs ps ty) -> do
        fs <- mapM (const fresh) (S.toList vs)
        let renaming = M.fromList (zip (S.toList vs) fs)
            allowed  = S.unions (map ftv fs)
        return $ case matchCandidateType allowed (apply renaming ty) (wtdType wtd) of
            Nothing -> Nothing
            Just su -> Just (name, map (applyPred su . applyPred renaming) ps
                , apply su (apply renaming ty))

-- | 「无前提 + 实例头唯一匹配」就当场兑现**非闭合**目标 —— 这就是 Haskell 的实例选择
-- 规则：`Measured v (Node v a)` 含变量，但 `implicit def measuredNode` 不需要任何前提，
-- 所以它不该作为 def 的约束外抛。匹配不到、或有歧义，一律返回 Nothing 交回原来的
-- 延迟路径（不能报 NoImplicit：真正多态的字典本来就该由调用方提供）。
instanceForOpen :: Checker m => TEnv -> Wanted -> m (Maybe Text)
instanceForOpen tenv wtd = do
    hits <- fmap (concatMap catMaybes) $ forM (wtdScope wtd) $ \frame ->
        mapM (matchCandidate tenv wtd) frame
    case nub [n | (n, [], _) <- hits] of
        [name] -> return (Just name)
        _      -> return Nothing

-- | 一组 want 里能被全局实例兑现的那些：返回（洞 → 候选引用，剩下的 want）。
-- 跳过字面量 want（走默认化管线）、闭合目标（那里 `resolveWanted` 的
-- NoImplicit/AmbiguousImp 报错更有用），以及**同边界里用户自己声明过的同类型约束**
-- —— 那种情形用户是要拿到字典，不能拿全局实例顶掉。
-- 匹配不到或有歧义一律不动，原样留给延迟路径（真正多态的字典该由调用方提供，
-- 不能报 NoImplicit）。见 DN-028。
dischargeOpen :: Checker m => TEnv -> [Wanted] -> m ([(HoleId, E')], [Wanted])
dischargeOpen tenv ws = do
    hits <- forM ws $ \w ->
        if eligibleIn ws w then candidateHits tenv w else return []
    return ( [(wtdHole w, Var n) | (w, hs) <- zip ws hits, Just n <- [predlessName hs]]
           , [w | (w, hs) <- zip ws hits, isNothing (predlessName hs)] )

-- ---------------------------------------------------------------------------
-- 约束求解工作列表（DN-040 终态）
--
-- 把原先散在各处的有状态解析统一成 given/wanted 分层的 solve → zonk：
--   * given：具名约束（用户声明的隐式参数，wtdBind = Just n）——只被携带进残差，
--     不参与候选搜索/兑现；同类型的未名 want 也不被全局实例顶掉（declared 集）。
--   * wanted：其余约束进工作列表。每轮按 wantedKey（当前替换下）规范排序逐条尝试：
--       R1 闭合目标 → resolveWanted 递归构造字典；
--       R2 开放目标 + 作用域里唯一「无前提」匹配候选 → 兑现成 Var 候选（DN-028）；
--       R3 开放目标 + 唯一候选头 → 实例改进（DN-033），仅当严格减少自由变量时提交，
--          提交后留在待解，下一轮重新分派（可能变闭合走 R1 / 可兑现走 R2）；
--       字面量 want / 与具名 given 同型的 want → 不进规则，直接留残差。
--     本轮只要有解出或 R3 提交（进度），剩余项就带进下一轮（替换变了可能可解）；
--     整轮无进度则收敛。fuel 防病态循环。
--   * zonk：用最终替换把残差 want 刷新，按原始输入顺序返回。
-- ---------------------------------------------------------------------------

-- | 求解模式（DN-040）。
data SolveMode
    = CloseBoundary   -- ^ def 边界：给定 given 保留、闭合 resolve、开放 兑现/改进/残差
    | ResolveAll      -- ^ 顶层表达式：所有 want 都走 resolveWanted；失败可在有进度后重试
    deriving (Eq, Show)

-- | 求解结果：已解洞（字典表达式）、残差 wants（已 zonk、输入顺序）、失败（规范顺序）。
data SolveResult = SolveResult
    { srSolved   :: [(HoleId, E')]
    , srResidual :: [Wanted]
    , srFailed   :: [(Wanted, Located TypeError)]
    }

-- | 单条 want 在一轮里的处理结果。
data StepRes
    = StepSolved E'                         -- ^ 解出（填洞的字典表达式）
    | StepCommit                            -- ^ 提交了替换（R3）；下轮重新分派
    | StepKeep (Maybe (Located TypeError))  -- ^ 本轮未解：Nothing=留残差；Just=有进度才重试

-- | 工作列表通用驱动（DN-040）：每轮把待解项按 wantedKey（当前替换下、α 归一）
-- 规范排序后逐条尝试；本轮只要有解出或替换提交（进度），剩余项就带进下一轮；
-- 无进度则停。返回（已解、残差带输入索引、失败带输入索引）。
runWantedRounds :: Checker m
    => Int -> [(Int, Wanted)] -> (Wanted -> m StepRes)
    -> m ([(HoleId, E')], [(Int, Wanted)], [(Int, Wanted, Located TypeError)])
runWantedRounds fuel live0 attempt = go fuel live0 [] [] []
  where
    go fuel live solved resid fails
        | null live = return (solved, resid, fails)
        | fuel <= 0 = return (solved, resid <> live, fails)
        | otherwise = do
            st <- get
            let sub = effTypeSub st
                ordered = sortOn (\(_, w) -> wantedKey (applyWanted sub w)) live
            (prog, solved', keep, retry, failNow) <-
                foldM step (False, solved, [], [], []) ordered
            if prog
                then go (fuel - 1)
                        (retry <> [(i, w) | (i, w, _) <- keep])
                        solved' resid (fails <> failNow)
                else return ( solved'
                            , resid <> [(i, w) | (i, w, Nothing) <- keep]
                            , fails <> failNow <> [(i, w, e) | (i, w, Just e) <- keep] )
    step (prog, solved, keep, retry, fails) (i, w) = do
        st <- get
        let w' = applyWanted (effTypeSub st) w
        r <- attempt w'
        return $ case r of
            StepSolved dict -> (True, (wtdHole w', dict) : solved, keep, retry, fails)
            StepCommit -> (True, solved, keep, (i, w') : retry, fails)
            StepKeep Nothing -> (prog, solved, (i, w', Nothing) : keep, retry, fails)
            StepKeep (Just err) -> (prog, solved, (i, w', Just err) : keep, retry, fails)

-- | DN-040：given/wanted 分层的约束求解工作列表（solve 阶段；残差已 zonk 好，
-- 调用方直接进入泛化）。返回已解字典、残差（输入顺序）与失败（规范顺序）。
solveWanteds :: Checker m => SolveMode -> TEnv -> [Wanted] -> m SolveResult
solveWanteds mode tenv ws0 = do
    let declared = S.fromList [wtdType w | w <- ws0, isJust (wtdBind w)]
        indexed = zip [0 :: Int ..] ws0
        (givens, wants0) = partition (isJust . wtdBind . snd) indexed
    (solved, resid, fails) <- runWantedRounds 128 wants0 (attempt declared)
    st <- get
    let sub = effTypeSub st
        residual = sortOn fst (map (\(i, w) -> (i, applyWanted sub w)) (givens <> resid))
        failedSorted = sortOn (\(_, w, _) -> wantedKey (applyWanted sub w)) fails
    return SolveResult
        { srSolved = solved
        , srResidual = map snd residual
        , srFailed = [(w, err) | (_, w, err) <- failedSorted]
        }
  where
    solveConcrete w = do
        r <- tryInfer (resolveDetailed tenv w)
        case r of
            Left err -> return (StepKeep (Just err))
            Right (expr,tree) -> recordSelection (wtdSpan w) tree >> return (StepSolved expr)
    attempt declared w = case mode of
        ResolveAll -> solveConcrete w
        CloseBoundary
            -- 无名且闭合：R1 递归构造字典（对应旧 concreteWs）。
            | not (deferWanted w) -> solveConcrete w
            -- 具名/自动名且闭合：旧 deferWanted 就把它们留作延迟（成为命名谓词），不进 R1。
            | isClosedType (wtdType w) -> return (StepKeep Nothing)
            -- 字面量 want / 具名 given / 与 given 同型：不进规则，留残差。
            | wtdLit w || isJust (wtdBind w) || S.member (wtdType w) declared ->
                return (StepKeep Nothing)
            -- 其余开放目标：R2 无前提兑现 / R3 实例改进。
            | otherwise -> do
                hits <- candidateHits tenv w
                case predlessName hits of
                    Just n -> return (StepSolved (Var n))
                    Nothing -> do
                        w' <- refineFrom w hits
                        return $ if S.size (ftv (wtdType w')) < S.size (ftv (wtdType w))
                            then StepCommit
                            else StepKeep Nothing

-- | 把 want 在作用域里的候选实例化一遍。调用方按 need 决定扫描结果怎么用。
candidateHits :: Checker m => TEnv -> Wanted -> m [(Text, [Pred], T')]
candidateHits tenv w =
    fmap (concatMap catMaybes) $ forM (wtdScope w) $ \frame ->
        mapM (matchCandidate tenv w) frame

-- | 无前提且唯一匹配的候选名（DN-028 的即时兑现条件）。
predlessName :: [(Text, [Pred], T')] -> Maybe Text
predlessName hs = case nub [n | (n, [], _) <- hs] of
    [n] -> Just n
    _   -> Nothing

eligibleIn :: [Wanted] -> Wanted -> Bool
eligibleIn ws w = not (wtdLit w) && isNothing (wtdBind w)
    && not (S.member (wtdType w) declared)
    && not (isClosedType (wtdType w))
  where
    declared = S.fromList [wtdType w' | w' <- ws, isJust (wtdBind w')]

-- | 实例改进（DN-033）：开放目标的字典仍要调用方提供，但**唯一候选头**往往能
-- 确定它的一部分变量（`Container (Seq a0) a1` 对上 `Container (Seq x) x`，
-- 重复变量把 a1 钉成 a0）。提交这类绑定只收紧类型、不接线：
--   * 目标自由变量数必须**严格减少**，且不引入候选自己的新鲜变量；
--   * 裸变量头（`C a`）、多候选、字面量 want 一律不动 —— 不猜。
refineFrom :: Checker m => Wanted -> [(Text, [Pred], T')] -> m Wanted
refineFrom wtd hs = case nub [n | (n, _, _) <- hs] of
    [n] -> do
        st0 <- get
        let target = apply (effTypeSub st0) (wtdType wtd)
            before = ftv target
            headTy = head [ty | (m, _, ty) <- hs, m == n]
        ok <- tryInfer $ do
            _ <- unify (headTy, target)
            st <- get
            let rt = apply (effTypeSub st) target
            return (S.size (ftv rt) < S.size before && ftv rt `S.isSubsetOf` before)
        case ok of
            Right True -> do
                st <- get
                return wtd { wtdType = apply (effTypeSub st) (wtdType wtd) }
            _ -> return wtd
    _ -> return wtd

resolveWanted :: Checker m => TEnv -> Wanted -> m E'
resolveWanted tenv w = fst <$> resolveDetailed tenv w

-- Produce the trace alongside the exact expression used to fill the hole.
-- This never performs a second search or changes candidate precedence.
resolveDetailed :: Checker m => TEnv -> Wanted -> m (E',Evidence)
resolveDetailed tenv = resolve []
    where
        resolve path wtd = do
            denv <- ask
            checkAbilityType denv (wtdType wtd)
            st0 <- get
            let target = apply (effTypeSub st0) (wtdType wtd)
                failAt e = throwError $ Located (wtdSpan wtd) e
            when (target `elem` path) $ failAt (ImpResolutionCycle (reverse (target: path)))
            when (length path >= 64) $ failAt (ImpResolutionDepth (reverse (target: path)))
            let selected = case wtdSearch wtd of
                    Nothing -> search wtd (wtdScope wtd)
                    Just n -> byName wtd n (wtdScope wtd)

            -- 目标含自由变量时（`Container (FingerTree Int Int) a`），实例头的
            -- 重复变量能把它钉住（a := Int）：选中候选后补一次双向统一，钉住就
            -- 继续，钉不住（如 `Show a` 裸变量）仍按原来的歧义错误报。
            predicates0 <- if isClosedType target
                then do (name, ps, _) <- selected; return (name, ps)
                else do
                    hit <- tryInfer selected
                    case hit of
                        Left _ -> failAt (AmbiguousImpType target)
                        Right (name, ps0, headTy) -> do
                            ok <- tryInfer $ do
                                _ <- unify (headTy, target)
                                st <- get
                                let rt = apply (effTypeSub st) target
                                return (S.size (ftv rt) < S.size (ftv target) || isClosedType rt)
                            case ok of
                                Right True -> return ()
                                _          -> failAt (AmbiguousImpType target)
                            return (name, ps0)
            st1 <- get
            let (name, predicates) = (fst predicates0, map (applyPred (effTypeSub st1)) (snd predicates0))
            args <- forM predicates $ \p -> resolve (target: path) wtd
                { wtdType = predType p, wtdName = predName p, wtdBind = Nothing, wtdSearch = predSearchName p }
                `catchError` \(Located sp err) ->
                    throwError (Located sp (ViaInstance target name err))
            let required = apply (effTypeSub st1) target
            return (foldl App (Var name) (map fst args),
                    Evidence (wtdName wtd) required name False (map snd args))

        match = matchCandidate tenv

        search wtd = \case
            [] -> throwError $ Located (wtdSpan wtd) (NoImplicit (wtdType wtd))
            frame: outer -> do
                hits <- mapM (match wtd) frame
                case catMaybes hits of
                    []     -> search wtd outer
                    [name] -> return name
                    many  -> throwError $ Located (wtdSpan wtd)
                        (AmbiguousImp (wtdType wtd) [n | (n, _, _) <- many])

        byName wtd n = \case
            [] -> search wtd (wtdScope wtd)
            frame: outer
                | n `elem` frame -> match wtd n >>= \case
                    Just hit -> return hit
                    _ -> throwError $ Located (wtdSpan wtd) (NoImplicit (wtdType wtd))
                | otherwise -> byName wtd n outer

groupWanted :: [Wanted] -> [(Pred, [Wanted])]
groupWanted = foldl insert []
    where
        insert groups w =
            let p = wantedPred w
            in case break ((== p) . fst) groups of
                (before, []) -> before <> [(p, [w])]
                (before, (q, ws): after) -> before <> ((q, ws <> [w]): after)

validateCandidate :: Checker m => Text -> S' -> m ()
validateCandidate name sch@(Forall _ ps headTy) = do
    denv <- ask
    withNote ("in implicit candidate " <> tick name) (checkAbilityType denv headTy)
    mapM_ (checkAbilityType denv . predType) ps
    let bad reason = throwError $ Located Nothing $ InvalidImpCandidate name reason
        contextVars = S.unions (map (ftv . predType) ps)
    unless (contextVars `S.isSubsetOf` ftv headTy) $
        bad "context contains variables absent from the candidate result type"
    when (any ((== headTy) . predType) ps) $
        bad "context directly requires the candidate's own result type"
    when (sDictCall sch /= emptyEff || sInitEff sch /= emptyEff) $
        bad "automatic dictionary construction must have no immediate effects"
    when (not (null (sEffCs sch)) || not (S.null (typeEffectVars headTy))
        || not (all (S.null . typeEffectVars . predType) ps)) $
        bad "open effect variables in implicit candidates are not supported in R5"

matchCandidateType :: Set TypeVar -> T' -> T' -> Maybe TSub
matchCandidateType allowed= go M.empty
    where
        go su (TVar v) act
            | S.member v allowed = case M.lookup v su of
                Nothing -> Just (M.insert v act su)
                -- 已定形的候选变量对目标变量：把它已经拿到的钉子原样钉到目标
                -- 变量上（重复变量头 Container (FingerTree v a) a 对
                -- Container (FingerTree Int Int) x 里，a 先由 FingerTree 的
                -- 实参定成 Int，再把 x 钉成 Int）。
                Just old -> case act of
                    TVar t
                        | apply su old == TVar t -> Just su
                        | otherwise -> case M.lookup t su of
                            Nothing -> Just (M.insert t (apply su old) su)
                            Just oldT -> if apply su oldT == apply su old then Just su else Nothing
                    _ -> let a = apply su old
                         in if a == apply su act then Just su else Nothing
        -- 候选侧是实例自己写死的形状/字面构造时，目标变量不让钉：
        -- `C a` 不会因为存在 `cInt :: C Int` 就被挑走。
        go su (TList a) (TList b) = go su a b
        go su (TTuple as) (TTuple bs) = manyTypes su as bs
        go su (TCon a as) (TCon b bs)
            | a == b = manyTypes su as bs
        go su pat act | Just (f,x) <- splitApp pat, Just (g,y) <- splitApp act =
            manyTypes su [f,x] [g,y]
        go su (TFunc a e b) (TFunc x f y)
            | e == f = go su a x >>= \su' -> go su' b y
        go su a b = if a == b then Just su else Nothing

        manyTypes su as bs
            | length as /= length bs = Nothing
            | otherwise = foldM (\acc (a, b) -> go acc a b) su (zip as bs)
