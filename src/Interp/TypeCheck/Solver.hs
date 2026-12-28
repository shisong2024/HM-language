{-# LANGUAGE LambdaCase, FlexibleContexts, OverloadedStrings #-}
module Interp.TypeCheck.Solver where

import Interp.Types

import Control.Monad (foldM, forM_, when, unless)
import Control.Monad.Error.Class (MonadError (throwError, catchError))
import Control.Monad.State (MonadState, get, put, modify)

import Data.Map ((!?))
import Data.Set (Set)
import Data.Text (Text)

import qualified Data.Map as M
import qualified Data.Set as S

import Interp.TypeCheck.Common
import Data.Bifunctor (Bifunctor(bimap))
import Control.Monad.Reader (ask)
import Data.Maybe (isJust)
import Interp.TypeCheck.Declarations (checkTypeCons)
import Data.List (nub)

recordSelection :: MonadState Counter m => Maybe Span -> Evidence -> m ()
recordSelection Nothing _ = pure ()
recordSelection (Just sp) evidence = modify $ \st -> st
    { inspection = fmap (\info -> info { selections =
        M.insert (sp,evSlot evidence) evidence (selections info) }) (inspection st) }

fresh :: MonadState Counter m => m T'
fresh = TVar <$> freshHole

freshEff :: MonadState Counter m => m Eff
freshEff = Eff S.empty . S.singleton <$> freshHole

apply :: TSub -> T' -> T'
apply ts = \case
    TInt -> TInt
    TBool -> TBool
    TString -> TString
    TFloat -> TFloat
    TVar i -> case ts !? i of
        Nothing -> TVar i
        Just (TVar j) | j == i -> TVar i
        Just tp -> apply ts tp
    TFunc argt eff rest -> TFunc (apply ts argt) (applyEff ts eff) (apply ts rest)
    TList tp -> TList (apply ts tp)
    TTuple tps -> TTuple (fmap (apply ts) tps)
    TApp h t -> typeApp (apply ts h) (apply ts t)
    TCon n arg -> TCon n (fmap (apply ts) arg)

applyPred :: TSub -> Pred -> Pred
applyPred ts = \case
    Implicit t -> Implicit (apply ts t)
    NameImplicit n t -> NameImplicit n (apply ts t)
    AutoImplicit n t -> AutoImplicit n (apply ts t)

applyS' :: TSub -> S' -> S'
applyS' ts sch@(Forall vs ps t) =
    let ts' = foldr M.delete ts vs
    in (
        (Forall vs (map (applyPred ts') ps) (apply ts' t))
            { sInitEff = applyEff ts' (sInitEff sch)
            , sEffCs = [(applyEff ts' a, applyEff ts' b) | (a,b) <- sEffCs sch]
            }
        ) { sDictCall = applyEff ts' (sDictCall sch) }

applyTEnv :: TSub -> TEnv -> TEnv
applyTEnv = M.map . applyS'

applyWanted :: TSub -> Wanted -> Wanted
applyWanted ts w = w { wtdType = apply ts (wtdType w) }

applyInfer :: TSub -> InferRes -> InferRes
applyInfer ts r = r
    { irSub    = compose ts (irSub r)
    , irWanted = map (applyWanted ts) (irWanted r)
    , irType   = apply ts (irType r)
    , irNow    = applyEff ts (irNow r)
    }

applyEff :: TSub -> Eff -> Eff
applyEff ts e = e
    { effVars = S.fromList [num i | i <- S.toList (effVars e)]
    , effParams = M.map (map (map (apply ts))) (effParams e)
    } { effExclusions = M.fromList [(num i, ns) | (i, ns) <- M.toList (effExclusions e)] }
    where
        num i = case M.lookup i ts of 
            Just (TVar j) -> j
            _ -> i

unionsEff :: [Eff] -> Eff
unionsEff = foldr unionEff emptyEff

freshHole :: MonadState Counter m => m HoleId
freshHole = do
    st <- get
    put st {nextId = nextId st + 1}
    return (nextId st)

compose :: TSub -> TSub -> TSub
compose s2 s1 = M.union (M.map (apply s2) s1) s2

unify :: (MonadState Counter m, MonadError (Located TypeError) m) => (T', T') -> m TSub
unify pair = do
    old <- get
    u <- unifyCore $ bimap (apply (effTypeSub old)) (apply (effTypeSub old)) pair
    let update e = if M.null (effParams e) then e else applyEff u e
    unless (M.null u) $ modify (\st -> st 
        { effDefs = foldr (M.adjust update) (effDefs st) (S.toList (effParamRows st))
        , effRels = [(update a, update b) | (a, b) <- effRels st] 
        , effTypeSub = M.union u (effTypeSub st)
        })
    return u

unifyCore :: (MonadState Counter m, MonadError (Located TypeError) m) => (T', T') -> m TSub
unifyCore = \case
    (TInt, TInt) -> return M.empty
    (TBool, TBool) -> return M.empty
    (TString, TString) -> return M.empty
    (TFloat, TFloat) -> return M.empty
    (TList t1, TList t2) -> unify (t1, t2)
    (TCon n1 a1, TCon n2 a2) | n1 == n2 && length a1 == length a2 ->
        let step ts (x, y) = unify (apply ts x, apply ts y) >>= \ts1 -> return $ compose ts1 ts in
        foldM step M.empty (zip a1 a2)
    (l,r) | Just (f,x) <- splitApp l, Just (g,y) <- splitApp r -> do
        u <- unify (f,g)
        v <- unify (apply u x, apply u y)
        return (compose v u)
    (TTuple t1, TTuple t2) -> do
        if length t1 /= length t2 then throwError $ Located Nothing $ TypeMismatch (TTuple t1) (TTuple t2)
        else let step ts (x, y) = unify (apply ts x, apply ts y) >>= \ts1 -> return (compose ts1 ts) in
            foldM step M.empty (zip t1 t2)
    (TVar i, tp)  -> bindVar i tp
    (tp, TVar i)  -> bindVar i tp
    (TFunc a1 e1 r1, TFunc a2 e2 r2) -> do
        u <- unifyEffParams e1 e2
        unifyEff (applyEff u e1) (applyEff u e2)
        ts  <- unify (apply u a1, apply u a2)
        ts' <- unify (apply ts r1, apply ts r2)
        return $ compose ts' (compose ts u)
    (t1, t2) -> throwError (Located Nothing $ TypeMismatch t1 t2)

unifyEff :: (MonadState Counter m, MonadError (Located TypeError) m) => Eff -> Eff -> m ()
unifyEff a0 b0 = do
    p <- unifyEffParams a0 b0
    st <- get
    let aa = resolveEff st $ applyEff p a0
        bb = resolveEff st $ applyEff p b0
        (a, b) = cancelShared aa bb
        variable e = if S.null (effLabs e) && S.size (effVars e) == 1 && M.null (effExclusions e)
            then Just (S.findMin (effVars e)) else Nothing
        bind v e = modify (\c -> c 
            { effDefs = M.insert v 
                (e { effVars = S.delete v (effVars e), effExclusions = M.delete v (effExclusions e) }) (effDefs c)
            , effParamRows = (if M.null (effParams e) then S.delete else S.insert) v (effParamRows c)})
    if a == b then return ()
    else case (variable a, variable b) of
        (Just v, Just w) -> if v < w then bind w a else bind v b
        (Just v, _) | M.notMember v (effExclusions b) -> bind v b
        (_, Just w) | M.notMember w (effExclusions a) -> bind w a
        _ -> if S.null (effVars a) && S.null (effVars b) then
            throwError $ Located Nothing $ EffMismatch a b
            else modify (\c -> c { effRels = (a, b): effRels c } )

unifyEffParams :: (MonadState Counter m, MonadError (Located TypeError) m) => Eff -> Eff -> m TSub
unifyEffParams a b = do
    (u, _) <- normalizeEff (unionEff a b)
    unless (M.null u) $ modify (\st -> st { effTypeSub = M.union u (effTypeSub st) })
    return u

-- | 同名 effect 的参数列表按「能否统一」分组成若干**并存实例**：
--   能统一的并成一条（沿用旧语义），统一不了的各自保留。
--   旧实现是强行两两 unify 再 `take 1`，于是 `{Error (Errs a), Error (Errs (Type a))}`
--   这类行会直接炸成 occurs 错误 —— 保守 A 就是把它换成这里的分组。
normalizeEff :: (MonadState Counter m, MonadError (Located TypeError) m) => Eff -> m (TSub, Eff)
normalizeEff e = do
    st <- get
    let base = effTypeSub st
        -- 先把全局替换压进这一行，后面的分组只带本轮新增的绑定。
        -- （早先让分组从 base 起步，`M.difference su base` 会在每次
        -- normalizeEff —— 也就是每个表达式节点 —— 上遍历整张替换表，编译慢一个量级。）
        row = applyEff base (resolveEff st e)
        frozen = effVars row
        absorb (insts, s) args = case firstMatch insts s args of
            -- 已有实例吸收了新载荷：只更新替换，实例表原样保留（比较时才 apply）。
            Just s' -> (insts, s')
            Nothing -> (insts ++ [args], s)
        firstMatch [] _ _ = Nothing
        firstMatch (i:is) s args = case mergeArgs frozen s i args of
            Just s' -> Just s'
            Nothing -> firstMatch is s args
        step (s, out) (n, argss) =
            let (insts, s') = foldl absorb ([], s) argss
            in (s', M.insert n insts out)
        (su, params) = foldl step (M.empty, M.empty) (M.toList (effParams row))
        update x = if M.null (effParams x) then x else applyEff su x
    unless (M.null su) $ modify (\c -> c
        { effDefs = foldr (M.adjust update) (effDefs c) (S.toList (effParamRows c))
        , effRels = [(update a, update b) | (a, b) <- effRels c]
        , effTypeSub = M.union su (effTypeSub c)
        })
    return (su, (applyEff su row) { effParams = M.map (map (map (apply su))) params })

-- | 两个同名实例的参数列表能否合流：能则给出扩展后的替换（含传入的）。
--   frozen 是行变量集合：行变量代表「还没定的尾部」，不能被钉成某个具体载荷，
--   否则 `handle Error a in …` 这类通用 handler 会把残差行吃掉。
mergeArgs :: Set Int -> TSub -> [T'] -> [T'] -> Maybe TSub
mergeArgs frozen su xs ys
    | length xs /= length ys = Nothing
    | otherwise = foldM one su (zip xs ys)
    where
        one s (x, y) = tryMergeT frozen (apply s x) (apply s y) >>= \u -> return (compose u s)

-- | 纯尝试版统一：不碰全局状态，失败返回 Nothing，让调用方改走「并存」。
tryMergeT :: Set Int -> T' -> T' -> Maybe TSub
tryMergeT frozen x y = case (x, y) of
    (a, b) | a == b -> Just M.empty
    (TVar i, t) -> bindTo i t
    (t, TVar i) -> bindTo i t
    (TList a, TList b) -> tryMergeT frozen a b
    (TTuple as, TTuple bs) | length as == length bs -> foldM step M.empty (zip as bs)
    (TCon n as, TCon m bs) | n == m, length as == length bs -> foldM step M.empty (zip as bs)
    (l,r) | Just (f,a) <- splitApp l, Just (g,b) <- splitApp r ->
        foldM step M.empty [(f,g),(a,b)]
    (TFunc a1 e1 r1, TFunc a2 e2 r2) -> do
        s0 <- tryMergeT frozen a1 a2
        s1 <- tryMergeEff frozen (applyEff s0 e1) (applyEff s0 e2)
        let s1' = compose s1 s0
        s2 <- tryMergeT frozen (apply s1' r1) (apply s1' r2)
        return (compose s2 s1')
    _ -> Nothing
  where
    bindTo i t
        | i `occursIn` t = Nothing
        | S.member i frozen && not (isVar t) = Nothing
        | otherwise = Just (M.singleton i t)
    step s (a, b) = tryMergeT frozen (apply s a) (apply s b) >>= \u -> return (compose u s)
    isVar (TVar _) = True
    isVar _ = False

-- | 效应行的合流：同名的按实例逐对尝试，不同名或数量不齐就不并。
tryMergeEff :: Set Int -> Eff -> Eff -> Maybe TSub
tryMergeEff frozen a b
    | effLabs a /= effLabs b || effVars a /= effVars b = Nothing
    | otherwise = foldM one M.empty (S.toList (effLabs a))
    where
        one s n = case (M.findWithDefault [[]] n (effParams a), M.findWithDefault [[]] n (effParams b)) of
            (xs, ys) | length xs == length ys -> foldM pair s (zip xs ys)
                     | otherwise -> Nothing
        pair s (x, y) = mergeArgs frozen s x y >>= \u -> return (compose u s)

-- | 同名实例逐对消掉：能在对侧找到可统一实例的就互相抵消，返回两侧各自剩下的。
--   0 参 effect 没有实例参数，两边一遇到即整条消掉（沿用旧行为）。
pairOff :: Set Int -> [[T']] -> [[T']] -> ([[T']], [[T']])
pairOff _ [] ys = ([], ys)
pairOff frozen (x:xs) ys = case break (canPair x) ys of
    (_, []) -> let (a, b) = pairOff frozen xs ys in (x : a, b)
    (pre, _:post) -> pairOff frozen xs (pre ++ post)
  where
    canPair p q = p == q || case mergeArgs frozen M.empty p q of
        Just _  -> True
        Nothing -> False

-- | 两个行的同名实例互相抵消，得到两侧各自的残余。
cancelShared :: Eff -> Eff -> (Eff, Eff)
cancelShared aa bb = (rebuild fst aa, rebuild snd bb)
    where
        frozen = effVars aa `S.union` effVars bb
        shared = effLabs aa `S.intersection` effLabs bb
        insts e n = M.findWithDefault [] n (effParams e)
        lefts = M.fromList
            [(n, pairOff frozen (insts aa n) (insts bb n)) | n <- S.toList shared]
        rebuild side row = row
            { effLabs = S.filter keep (effLabs row)
            , effParams = M.union (M.filter (not . null) keepMap)
                (M.difference (effParams row) keepMap)
            }
          where
            keepMap = M.map side lefts
            keep n
                | S.notMember n shared = True
                | otherwise = case M.lookup n keepMap of
                    Just xs -> not (null xs)
                    Nothing -> True

-- | 只摘掉与给定实例能统一的那些；同名其它实例留在行里。
--   名字下还有实例时**不**写排除掩码：掩码按名字生效，此时掩掉会把
--   尚未处理的同名实例吞掉（效应被静默丢失）。
removeEffs :: Text -> [[T']] -> Eff -> Eff
removeEffs n ps e
    | S.member n (effLabs cut) = cut
    | otherwise = removeEff n e
    where
        probe = EffRow (S.singleton n) S.empty (M.singleton n ps) M.empty
        (cut, _) = cancelShared e probe

-- | 行的减法：把 l 的每条实例从 e 里摘掉。
subtractRow :: Eff -> Eff -> Eff
subtractRow e l = fst (cancelShared e l)

-- | e 的每条实例是否都能在 b 里配上一条（同名多实例的行包含判定）。
rowSubsumed :: Eff -> Eff -> Bool
rowSubsumed a b = all ok (S.toList (effLabs a))
    where
        insts e n = M.findWithDefault [] n (effParams e)
        frozen = effVars a `S.union` effVars b
        ok n
            | S.notMember n (effLabs b) = False
            | otherwise = case (insts a n, insts b n) of
                -- 快路径：两侧各一条且逐字相等（绝大多数程序停在这里）。
                ([x], [y]) -> x == y || fst (pairOff frozen [x] [y]) == []
                (xs, ys) -> fst (pairOff frozen xs ys) == []

bindVar :: MonadError (Located TypeError) m => TypeVar -> T' -> m TSub
bindVar i (TVar j)
    | i == j = return M.empty
bindVar i (TVar j) = return (M.singleton i (TVar j))
bindVar i t = if i `occursIn` t then throwError $ Located Nothing OccurCheck else return (M.singleton i t)

resolveEff :: Counter -> Eff -> Eff
resolveEff st initial = canonical (go S.empty initial)
    where
        canonical e =
            let e1 = foldl rewrite e (effRels st)
            in if e1 == e then e else canonical e1
        rewrite e (a, b) =
            let (l, s) = if rank a > rank b then (a, b) else (b, a)
            in  if l /= emptyEff && M.null (effExclusions l) && M.null (effExclusions s) && M.null (effExclusions e) 
                    && effLabs l `S.isSubsetOf` effLabs e && effVars l `S.isSubsetOf` effVars e
                then unionEff s (subtractRow e l)
                    { effVars = effVars e `S.difference` effVars l }
                else e
        rank e = (S.size (effLabs e) + S.size (effVars e), e)
        go seen e = unionEff (e { effVars = S.empty, effExclusions = M.empty })
            (unionsEff [foldr removeEff (one seen v) (S.toList (M.findWithDefault S.empty v (effExclusions e))) | v <- S.toList (effVars e)])
        one seen v
            | S.member v seen = emptyEff
            | otherwise = case M.lookup v (effDefs st) of
                Nothing -> Eff S.empty (S.singleton v)
                Just e -> go (S.insert v seen) e

occursIn :: TypeVar -> T' -> Bool
occursIn i = \case
    TInt -> False
    TBool -> False
    TString -> False
    TFloat -> False
    TVar j -> i == j
    TList tp -> i `occursIn` tp
    TTuple tps -> any (occursIn i) tps
    TFunc at _ rt -> i `occursIn` at || i `occursIn` rt
    TApp h t -> occursIn i h || occursIn i t
    TCon _ args -> any (occursIn i) args

instantiate :: MonadState Counter m => S' -> m ([Pred], T')
instantiate sch = instantiateFull sch >>= \(ps, ty, _) -> return (ps, ty)

instantiateFull :: MonadState Counter m => S' -> m ([Pred], T', Eff)
instantiateFull sch@(Forall vs ps tp) = do
    ftvs <- mapM (const fresh) (S.toList vs)
    let su = M.fromList $ zip (S.toList vs) ftvs
    modify $ \c -> c { effRels = [(applyEff su a, applyEff su b) | (a, b) <- sEffCs sch] <> effRels c }
    return (map (applyPred su) ps, apply su tp, applyEff su (sDictCall sch))

generalize :: TEnv -> [Pred] -> T' -> S'
generalize env ps t =
    let vars = (ftv t `S.union` ftvPreds ps) `S.difference` ftvTEnv env
    in Forall vars (dedupPreds ps) t

dedupPreds :: [Pred] -> [Pred]
dedupPreds = S.toList . S.fromList

ftv :: T' -> Set TypeVar
ftv = \case
    TInt -> S.empty
    TBool -> S.empty
    TString -> S.empty
    TFloat -> S.empty
    TVar i -> S.singleton i
    TList tp -> ftv tp
    TTuple tps -> S.unions (fmap ftv tps)
    TFunc arg e res -> S.unions [ftv arg, ftvEff e, ftv res]
    TApp h t -> ftv h <> ftv t
    TCon _ args -> S.unions (fmap ftv args)

ftvPred :: Pred -> Set TypeVar
ftvPred = ftv . predType

ftvPreds :: [Pred] -> Set TypeVar
ftvPreds = S.unions . map ftvPred

ftvS' :: S' -> Set TypeVar
ftvS' sch@(Forall vs ps t) = S.unions
    [ ftv t, ftvPreds ps
    , ftvEff (sDictCall sch)
    , S.unions [ftvEff a `S.union` ftvEff b | (a,b) <- sEffCs sch]
    ] `S.difference` vs

ftvTEnv :: TEnv -> Set TypeVar
ftvTEnv = S.unions . map ftvS' . M.elems

ftvEff :: Eff -> Set Int
ftvEff e = effVars e `S.union` S.unions (map ftv (concat (concat (M.elems (effParams e)))))

freezeType :: Counter -> T' -> T'
freezeType st = go . apply (effTypeSub st)
    where
        go = \case
            TFunc a e b -> TFunc (go a) (resolveEff st e) (go b)
            TList t -> TList $ go t
            TTuple ts -> TTuple $ map go ts
            TApp h t -> typeApp (go h) (go t)
            TCon n ts -> TCon n $ map go ts
            t -> t

bindAllowed :: (MonadState Counter m, MonadError (Located TypeError) m) => Eff -> Eff -> m ()
bindAllowed actual allowed =
    forM_ (S.toList (effVars actual)) $ \v ->
        unifyEff (Eff S.empty (S.singleton v)) allowed

-- Only delay open-to-closed effect checks within a recursive inference pass.
-- Replay before generalization, including the payload substitutions learned
-- from the result type. A nested binding group must restore its parent's queue.
withEffBounds :: Checker m => m a -> m a
withEffBounds action = do
    saved <- pendingEffBounds <$> get
    let restore = modify (\c -> c { pendingEffBounds = saved })
    modify (\c -> c { pendingEffBounds = Just [] })
    result <- action `catchError` \err -> restore >> throwError err
    pending <- pendingEffBounds <$> get
    restore
    forM_ (reverse (maybe [] id pending)) $ \(a,b) -> do
        st <- get
        let zonk = applyEff (effTypeSub st) . resolveEff st
        checkEff (zonk a) (zonk b)
    return result

checkEff :: (MonadState Counter m, MonadError (Located TypeError) m) => Eff -> Eff -> m ()
checkEff a0 b0 = do
    st <- get
    let a = resolveEff st a0
        b = resolveEff st b0
    if S.null (effVars b) then do
        if rowSubsumed a b then return ()
        else throwError $ Located Nothing $ EffMismatch a b
        -- A recursive call's unresolved effect is not necessarily the effect
        -- of the enclosing callback. Solve the recursive arrows first.
        case pendingEffBounds st of
            Just bounds | not (S.null (effVars a)) && not (S.null (effLabs b)) ->
                modify (\c -> c { pendingEffBounds = Just ((a,b) : bounds) })
            _ -> bindAllowed a b
    else if a == b then do
        let rest = subtractRow a b
            vars = S.toAscList (effVars b)
        case vars of
            v: vs -> do
                unifyEff (Eff S.empty (S.singleton v)) rest
                forM_ vs $ \w -> unifyEff (Eff S.empty (S.singleton w)) emptyEff
            [] -> return ()
    else unifyEff (unionEff a (b { effVars = S.empty, effExclusions = M.empty })) b

compatible :: (MonadState Counter m, MonadError (Located TypeError) m) => T' -> T' -> m TSub
compatible act expe = case (act, expe) of
    (TFunc aa ae ar, TFunc ea ee er) -> do
        u <- compatible ea aa
        p <- unifyEffParams (applyEff u ae) (applyEff u ee)
        let s = compose p u
        checkEff (applyEff s ae) (applyEff s ee)
        v <- compatible (apply s ar) (apply s er)
        return (compose v s)
    _ -> unify (act, expe)

applyFunction :: (MonadState Counter m, MonadError (Located TypeError) m) => T' -> T' -> Eff -> T' -> m TSub
applyFunction f a e out = case f of
    TFunc expected latent res -> do
        u <- compatible a expected
        p <- unifyEffParams (applyEff u latent) (applyEff u e)
        let s = compose p u
        unifyEff (applyEff s latent) (applyEff s e)
        v <- unify (apply s res, apply s out)
        return (compose v s)
    TVar _ -> unify (f, TFunc a e out)
    _ -> unify (f, pureFunc a out)

operationSchemes :: EffDecl -> TEnv
operationSchemes d = M.fromList [(n, Forall (ftv ty) [] ty) | (n, t) <- edOperations d,
    let ty = case t of
            TFunc a e b -> TFunc a (unionEff e (EffRow (S.singleton (edName d)) S.empty 
                (if null (edParams d) then M.empty else M.singleton (edName d) [[TVar i | i <- [0..length (edParams d) - 1]]]) 
                M.empty)) b
            _ -> t
    ]

validateEffDecl :: Checker m => EffDecl -> m ()
validateEffDecl d = do
    denv <- ask
    when (edName d `elem` ["Console", "FileIO"]) $ reject "host operation interfaces cannot be redifined"
    when (null $ edOperations d) $ reject "effects requires operations"
    when (isJust $ fstDuplicate (map fst (edOperations d))) $ reject "duplicate operation"
    forM_ (edOperations d) $ \(_, ty) -> case ty of
        TFunc {} -> checkTypeCons denv ty
        _ -> reject "operation must have a function type"

joinTypes :: (MonadState Counter m, MonadError (Located TypeError) m) => T' -> T' -> m (TSub, T')
joinTypes a b = case (a, b) of
    (TFunc aa ae ar, TFunc ba be br) -> do
        u <- unify (aa, ba)
        (v, r) <- joinTypes (apply u ar) (apply u br)
        return (compose v u, TFunc (apply v (apply u aa)) (unionEff ae be) r)
    _ -> unify (a, b) >>= \u -> return (u, apply u a)


relevantRelations :: Counter -> Set Int -> [(Eff, Eff)]
relevantRelations st vs = nub [(a, b) 
    | (a0, b0) <- effRels st
    , let a = resolveEff st a0, let b = resolveEff st b0, a /= b
    , not (S.null (S.intersection vs (S.union (effVars a) (effVars b))))
    ]

typeEffectVars :: T' -> Set Int
typeEffectVars = \case
    TFunc a e b -> S.unions [typeEffectVars a, effVars e, typeEffectVars b]
    TApp h t -> typeEffectVars h <> typeEffectVars t
    TList t -> typeEffectVars t
    TTuple ts -> S.unions $ map typeEffectVars ts
    TCon _ ts -> S.unions $ map typeEffectVars ts
    _ -> S.empty

inputEffectVars :: T' -> Set Int
inputEffectVars = \case
    TFunc a _ b -> typeEffectVars a `S.union` inputEffectVars b
    TApp h t -> inputEffectVars h <> inputEffectVars t
    TList t -> inputEffectVars t
    TTuple ts -> S.unions $ map inputEffectVars ts
    TCon _ ts -> S.unions $ map inputEffectVars ts
    _ -> S.empty

relationClosure :: Counter -> Set Int -> Set Int
relationClosure st start =
    let next = S.unions
            ( start: [ effVars a `S.union` effVars b
            | (a0, b0) <- effRels st <> [(Eff S.empty (S.singleton v), e) | (v, e) <- M.toList (effDefs st)]
            , let a = a0, let b = b0
            , not (S.null (S.intersection start (effVars a `S.union` effVars b)))
            ])
    in if next == start then start else relationClosure st next

validateEffects :: (MonadState Counter m, MonadError (Located TypeError) m) => m ()
validateEffects = do
    before <- get
    forM_ (nub $ effRels before) $ \(a0, b0) -> do
        _ <- unifyEffParams a0 b0
        st <- get
        let a = resolveEff st a0
            b = resolveEff st b0
        when (a /= b && S.size (effVars a) <= 1 || S.size (effVars b) <= 1) $ unifyEff a b
        when (S.null (effVars a) && S.null (effVars b) && a /= b) $
            throwError $ Located Nothing $ EffMismatch a b

withInferRollback :: (MonadState Counter m, MonadError (Located TypeError) m) => m a -> m a
withInferRollback act = do
    before <- get
    act `catchError` \err -> do
        after <- get
        put before { nextId = nextId after }
        throwError err

tryInfer :: (MonadState Counter m, MonadError (Located TypeError) m) => m a -> m (Either (Located TypeError) a)
tryInfer act = (Right <$> withInferRollback act) `catchError` (return . Left)

-- ---------------------------------------------------------------------------
-- α 规范键（DN-031 / DN-039）
--
-- 收敛判定与约束排序不能拿裸类型变量编号比：每轮 / 每次实例化都发新编号。
-- 一律按「首现顺序」重编号成 TVar 0,1,… 再比较结构。
-- ---------------------------------------------------------------------------

-- alphaSchemeKey: structural key for convergence (DN-031).
-- settle instantiates fresh vars each round; seq comparison re-burns fuel forever.
-- Auto-generated pred names (container0, ...) are ignored: their index can drift.
-- Renumber by first occurrence (preds in order, then type): ascending-id order is
-- not permutation invariant, so a scheme whose var ids rotate each round would
-- never compare equal (TG.groupBy: pred Map k v + arg var permutes every round).
alphaSchemeKey :: S' -> ([Pred], T')
alphaSchemeKey sch = (map (renPred rn) ps, renT rn ty)
  where
    ps = sPreds sch
    ty = sType sch
    ordered = nub (concatMap inorder (map predType ps <> [ty]))
    rest = S.toAscList (S.unions (map ftv (ty : map predType ps)))
    rn = M.fromList (zip (ordered <> [i | i <- rest, i `notElem` ordered]) (map TVar [0 ..]))

-- | 全字段 α 键（比 alphaSchemeKey 多含效应字段），用于 SCC 级缓存的戳
--   （DN-039）：实例化时 sDictCall / sEffCs / sInitEff 也会进推理，必须纳入比较。
alphaSchemeFull :: S' -> ([Pred], T', Eff, [(Eff, Eff)], Eff)
alphaSchemeFull sch =
    (map (renPred rn) ps, renT rn ty, renEff rn dc, [(renEff rn a, renEff rn b) | (a, b) <- cs], renEff rn ie)
  where
    ps = sPreds sch
    ty = sType sch
    dc = sDictCall sch
    cs = sEffCs sch
    ie = sInitEff sch
    ordered = nub (concatMap inorder (map predType ps <> [ty])
                   <> inorderEff dc
                   <> concatMap (\(a, b) -> inorderEff a <> inorderEff b) cs
                   <> inorderEff ie)
    rest = S.toAscList (S.unions
        (map ftv (ty : map predType ps)
         <> [ftvEff dc, ftvEff ie]
         <> [ftvEff a `S.union` ftvEff b | (a, b) <- cs]))
    rn = M.fromList (zip (ordered <> [i | i <- rest, i `notElem` ordered]) (map TVar [0 ..]))
    renEff rn' e = e
        { effVars = S.fromList [ j | i <- S.toList (effVars e), TVar j <- [M.findWithDefault (TVar i) i rn'] ]
        , effParams = M.map (map (map (renT rn'))) (effParams e)
        , effExclusions = M.fromList
            [ (j, ns) | (i, ns) <- M.toList (effExclusions e), TVar j <- [M.findWithDefault (TVar i) i rn'] ] }

inorder :: T' -> [Int]
inorder = \case
    TVar i -> [i]
    TApp h t -> inorder h <> inorder t
    TList t -> inorder t
    TTuple ts -> concatMap inorder ts
    TFunc a e b -> inorder a <> inorderEff e <> inorder b
    TCon _ ts -> concatMap inorder ts
    _ -> []

inorderEff :: Eff -> [Int]
inorderEff e =
    concatMap (concatMap (concatMap inorder)) (M.elems (effParams e)) <> S.toAscList (effVars e)

renPred :: TSub -> Pred -> Pred
renPred rn = \case
    Implicit t       -> Implicit (renT rn t)
    NameImplicit n t -> NameImplicit n (renT rn t)
    AutoImplicit _ t -> AutoImplicit "" (renT rn t)

renT :: TSub -> T' -> T'
renT rn = \case
    TVar i -> M.findWithDefault (TVar i) i rn
    TList t -> TList (renT rn t)
    TTuple ts -> TTuple (map (renT rn) ts)
    TFunc a e b -> TFunc (renT rn a) ((applyEff rn e) { effExclusions = M.empty }) (renT rn b)
    TApp h t -> typeApp (renT rn h) (renT rn t)
    TCon c ts -> TCon c (map (renT rn) ts)
    t -> t

-- | 单类型的 α 规范串：与类型变量编号无关的排序键（DN-039）。
alphaTypeKey :: T' -> String
alphaTypeKey t = show (renT rn t)
  where
    ordered = nub (inorder t)
    rest = S.toAscList (ftv t)
    rn = M.fromList (zip (ordered <> [i | i <- rest, i `notElem` ordered]) (map TVar [0 ..]))

-- | 隐式约束的规范排序键：有状态的求解尝试 / 实例改进 / 错误报告都按它排，
--   与 wants 列表的排列（AST 遍历顺序）无关（DN-039）。
--   字面量 want 排最后：非字面量约束优先尝试、其失败也优先报告（保持既有报错文案）。
wantedKey :: Wanted -> (Bool, String, Maybe Text, Maybe Text)
wantedKey w = (wtdLit w, alphaTypeKey (wtdType w), wtdName w, wtdSearch w)



methodVars :: T' -> [TypeVar]
methodVars = filter (< 0) . S.toList . ftv

instantiateMethod :: MonadState Counter m => T' -> m T'
instantiateMethod ty = do
    sub <- mapM (\i -> do t <- fresh; pure (i,t)) (methodVars ty)
    pure (apply (M.fromList sub) ty)
