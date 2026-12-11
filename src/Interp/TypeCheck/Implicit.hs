{-# LANGUAGE LambdaCase, FlexibleContexts, OverloadedStrings #-}
module Interp.TypeCheck.Implicit where

import Interp.Types

import Control.Monad.Reader (ask)
import Control.Monad.Except (throwError)
import Control.Monad (unless, when, forM, foldM)
import Control.Monad.State (get)

import Data.Maybe (catMaybes, isJust, isNothing)
import Data.List (nub)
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

-- | 边界定稿用的合并版：一次扫描同时做「无前提兑现」和「实例改进」（DN-033），
-- 避免对每个 want 把同一批候选实例化两遍（bench 上 fib 6.6s→12s 的教训）。
dischargeAndRefine :: Checker m => TEnv -> [Wanted] -> m ([(HoleId, E')], [Wanted])
dischargeAndRefine tenv ws = do
    hits <- forM ws $ \w ->
        if eligibleIn ws w then candidateHits tenv w else return []
    let solved = [(wtdHole w, Var n) | (w, hs) <- zip ws hits, Just n <- [predlessName hs]]
    kept <- forM [(w, hs) | (w, hs) <- zip ws hits, isNothing (predlessName hs)] $ \(w, hs) ->
        if eligibleIn ws w then refineFrom w hs else return w
    st <- get
    return (solved, map (applyWanted (effTypeSub st)) kept)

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
resolveWanted tenv = resolve []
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
            return $ foldl App (Var name) args 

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
        go su (TFunc a e b) (TFunc x f y)
            | e == f = go su a x >>= \su' -> go su' b y
        go su a b = if a == b then Just su else Nothing

        manyTypes su as bs
            | length as /= length bs = Nothing
            | otherwise = foldM (\acc (a, b) -> go acc a b) su (zip as bs)
