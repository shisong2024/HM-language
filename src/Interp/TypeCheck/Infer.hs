{-# LANGUAGE FlexibleContexts, OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
module Interp.TypeCheck.Infer where

import Interp.Types
import Interp.Builtin (consoleEffDecl, fileIOEffDecl)

import qualified Data.Set as S

import Interp.Eval (addSpan, stripAt, freeVars, paramName)

import Control.Monad.State (get, modify, MonadState)
import Control.Monad.Except (throwError, catchError, MonadError)
import Control.Monad (forM_, foldM, forM, unless, when)
import Control.Monad.Reader (ask)

import Data.Text (Text, pack, stripPrefix, splitOn)
import qualified Data.Text as T
import Data.Map ((!?))
import Data.List (nub, partition)

import qualified Data.Map as M

import Interp.TypeCheck.Declarations (checkTypeCons, checkAbilityType, getterAbility, getterFieldOf, setterAbility, setterFieldOf)
import Interp.TypeCheck.Elaboration
import Interp.TypeCheck.Pattern (patType, checkDupPatVar, exhaustive)
import Interp.TypeCheck.Solver
import Interp.TypeCheck.Common
import Interp.TypeCheck.Implicit (groupWanted, nameGroups, deferWanted, resolveWanted, isClosedType, dischargeOpen, solveWanteds, SolveMode (..), srSolved, srResidual, srFailed)
import Interp.Pretty (tick)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set (Set)

outerSpan :: E' -> Maybe Span
outerSpan = \case
    At sp _ -> Just sp
    _       -> Nothing

-- | 已定位的错误保留原 span；未定位的挂到给定表达式的最内层位置。
locAt :: E' -> Located TypeError -> Located TypeError
locAt e (Located sp err) = Located (maybe (topSp e) Just sp) err

-- | 给错误补一句英文语境 note（span 不动，note 追加在错误正文之后）。
noteAt :: Text -> Located TypeError -> Located TypeError
noteAt nt (Located sp err) = Located sp (WithNote ("note: " <> nt) err)

topSp :: E' -> Maybe Span
topSp = \case
    At sp _ -> Just sp
    _       -> Nothing

typeChecker :: Checker m => TEnv -> E' -> m (TSub, T')
typeChecker env e = do
    r <- inferExpr env [] e
    defaultAllFlexIn True (ftvTEnv env) (irType r) (irWanted r)
    st0 <- get
    flexCheckAt (outerSpan e) (numFlex st0 `S.union` fracFlex st0)
    st <- get
    let ws = map (applyWanted (effTypeSub st)) (irWanted r)
    case ws of
        [] -> return (irSub r, freezeType st $ irType r)
        w: _ -> throwError $ Located (wtdSpan w) (AmbiguousImpType (wtdType w))

typeOfExprWE :: Checker m => TEnv -> IEnv -> E' -> m (S', Eff)
typeOfExprWE outT outI e = withInferRollback $ typeOfExprWECore outT outI e

-- A type annotation must still be checked, even when it wraps a single name.
queryHead :: E' -> E'
queryHead (At _ e) = queryHead e
queryHead e = e

typeOfExprWECore :: Checker m => TEnv -> IEnv -> E' -> m (S', Eff)
typeOfExprWECore env ienv e = case queryHead e of
    -- `:t 名字` 问的是这个绑定本身，不是在写一个新表达式。走推断会把方案
    -- 实例化出的新鲜变量按 MR 默认成 Int/Float，多态 def 就被显示成单态
    -- （`h x = x + 1` 明明能 `h 2.5`，:t 却说 Int -> Int）。
    Var n | Just sch <- M.lookup n env, S.null (S.filter (< 0) (sVars sch)) ->
        get >>= \st -> return (sch, resolveEff st (sInitEff sch))
    _ -> do
        r <- inferExpr env ienv e
        -- Inspecting a binding is not defining a wrapper around it: keep its
        -- public slots, including distinct explicitly named slots of one type.
        let wanted = case queryHead e of
                Var _ -> [w { wtdBind = wtdName w } | w <- irWanted r]
                _ -> irWanted r
        (sch, _) <- closeBinding True S.empty env (irType r) wanted (irExpr r) (irNow r)
        denv <- ask
        mapM_ (checkAbilityType denv . predType) (sPreds sch)
        get >>= \st -> return (sch, resolveEff st (applyEff (irSub r) (irNow r)))

inferExpr :: Checker m => TEnv -> IEnv -> E' -> m InferRes
inferExpr env ienv e = do
    denv <- ask
    r <- case e of
        At {} -> inferExprCore env ienv e
        _ | Just (n,ci,args) <- methodConstructor denv e -> inferMethods env ienv n ci args
        _ -> inferExprCore env ienv e
    r1 <- resolveFieldWanted r
    (u, now) <- normalizeEff (irNow r1)
    let r2 = (applyInfer u r1) { irNow = applyEff u now }
    -- 编辑器 hover：记录每个带 span 的节点的推断类型（原始类型变量，最后由
    -- programCheckerCore 用该批的最终替换统一 apply + normalizeT）。
    case e of
        At sp inner -> modify $ \s -> s
            { spanTypes = (sp, irType r2) : spanTypes s
            , inspection = fmap (\info -> case inner of
                Var n | Just sch <- M.lookup n env -> info
                    { references = M.insert sp (n,sch) (references info) }
                _ -> info) (inspection s) }
        _       -> return ()
    return r2

-- R1: forall is confined to an ability field. Never put a polymorphic
-- constructor argument into ordinary HM unification. Open all fields against
-- distinct skolems, sharing only the ability parameters across fields.
methodConstructor :: DEnv -> E' -> Maybe (Text, CtorInfo, [E'])
methodConstructor denv = collect []
  where
    collect args (At _ ex) = collect args ex
    collect args (App f x) = collect (x:args) f
    collect args (Var n) = do
        ci <- M.lookup n (denvCtors denv)
        if any (not . null . methodVars) (ciArgs ci)
            then Just (n,ci,args) else Nothing
    collect _ _ = Nothing

inferMethods :: Checker m => TEnv -> IEnv -> Text -> CtorInfo -> [E'] -> m InferRes
inferMethods env ienv n ci args = withNote ("in polymorphic constructor " <> tick n) $ do
    unless (length args == length (ciArgs ci)) $
        fieldReject Nothing "a polymorphic ability constructor must be fully applied"
    unless (M.member n env) $ throwError (Located Nothing (UnboundVar n))
    params <- mapM (const fresh) (S.toList (ciTvs ci))
    let outer = M.fromList (zip (S.toList (ciTvs ci)) params)
    (sub,ws,es,now) <- foldM (field outer) (M.empty,[],[],emptyEff) (zip (ciArgs ci) args)
    pure (InferRes sub (map (applyWanted sub) ws) (apply sub (apply outer (ciRes ci)))
        (foldl App (Var n) (reverse es)) (applyEff sub now))
  where
    field outer (su,ws,es,now) (ty,arg) = do
        -- A globally fresh identity for unification, a field-local index for
        -- diagnostics and hover. Never expose the session counter to users.
        rigid <- forM (zip [0 :: Int ..] (methodVars ty)) $ \(index,i) -> do
            name <- freshInternal "method"
            pure (i,TCon (name <> ":" <> pack (show index)) [])
        let names = S.fromList [name | (_,TCon name []) <- rigid]
            expected = apply (M.union (M.fromList rigid) outer) ty
        r <- inferExpr (applyTEnv su env) ienv arg
        let s = compose (irSub r) su
        u <- compatible (apply s (irType r)) (apply s expected)
            `catchError` (throwError . locAt arg)
        let result = compose u s
            wants = ws <> irWanted r
        unless (null rigid) $ do
            st <- get
            let zonk = freezeType st . apply result
                outside = M.elems outer <> map TVar (S.toList (ftvTEnv env))
                          <> map wtdType wants
            when (any (rigidEscapes names . zonk) outside) $
                fieldReject (outerSpan arg) "method variable escapes its field"
            unless (resolveEff st (applyEff result (irNow r)) == emptyEff) $
                fieldReject (outerSpan arg) "polymorphic field initialization must be pure"
        pure (result,wants,irExpr r:es,unionEff now (irNow r))

inferExprCore :: Checker m => TEnv -> IEnv -> E' -> m InferRes
inferExprCore env ienv e = case e of
    ILit n -> do
        -- 字面量 = 带 Num 约束的普通多态值：want 可以随函数泛化，
        -- Int/Float 位置在 close 前直接丢弃（走常量快速路径）。
        tv <- freshHole
        modify (\st -> st { numFlex = S.insert tv (numFlex st) })
        h <- freshHole
        let w = Wanted { wtdHole = h, wtdType = TCon "Num" [TVar tv]
                       , wtdScope = ienv, wtdSpan = Nothing
                       , wtdBind = Nothing, wtdName = Nothing
                       , wtdSearch = Nothing, wtdLit = True }
        return $ InferRes M.empty [w] (TVar tv) (NLit (ImpHole h) n) emptyEff

    FLit d num den -> do
        tv <- freshHole
        modify (\st -> st { fracFlex = S.insert tv (fracFlex st) })
        h <- freshHole
        let w = Wanted { wtdHole = h, wtdType = TCon "Fractional" [TVar tv]
                       , wtdScope = ienv, wtdSpan = Nothing
                       , wtdBind = Nothing, wtdName = Nothing
                       , wtdSearch = Nothing, wtdLit = True }
        return $ InferRes M.empty [w] (TVar tv) (RLit (ImpHole h) d num den) emptyEff

    -- 定稿前的中间节点理论上不会被重新推断；按字面量重新给柔性变量兜底。
    NLit _ n -> do
        tv <- freshHole
        modify (\st -> st { numFlex = S.insert tv (numFlex st) })
        h <- freshHole
        let w = Wanted { wtdHole = h, wtdType = TCon "Num" [TVar tv]
                       , wtdScope = ienv, wtdSpan = Nothing
                       , wtdBind = Nothing, wtdName = Nothing
                       , wtdSearch = Nothing, wtdLit = True }
        return $ InferRes M.empty [w] (TVar tv) (NLit (ImpHole h) n) emptyEff

    RLit _ d num den -> do
        tv <- freshHole
        modify (\st -> st { fracFlex = S.insert tv (fracFlex st) })
        h <- freshHole
        let w = Wanted { wtdHole = h, wtdType = TCon "Fractional" [TVar tv]
                       , wtdScope = ienv, wtdSpan = Nothing
                       , wtdBind = Nothing, wtdName = Nothing
                       , wtdSearch = Nothing, wtdLit = True }
        return $ InferRes M.empty [w] (TVar tv) (RLit (ImpHole h) d num den) emptyEff

    BLit _ -> return $ pureInfer e TBool

    SLit _ -> return $ pureInfer e TString

    Var t -> case env !? t of
        Nothing -> throwError (Located Nothing $ UnboundVar t)
        Just sch  -> do
            (preds, ty, callEff) <- instantiateFull sch
            denv <- ask
            forM_ preds $ \p -> case predType p of
                TVar _ -> return ()
                ty' -> checkAbilityType denv ty'
            holes <- mapM (const freshHole) preds
            let ws = [ Wanted
                    { wtdHole = h
                    , wtdType = predType p
                    , wtdScope = ienv
                    , wtdSpan = Nothing
                    , wtdName = predName p
                    , wtdBind = Nothing
                    , wtdSearch = predSearchName p
                    , wtdLit = False
                    } | (h, p) <- zip holes preds]
                e'  = foldl App e (map ImpHole holes)
            return $ InferRes M.empty ws ty e' callEff

    ListLit es -> case es of
        [] -> pureInfer e . TList <$> fresh
        e0: rest -> do
            r0 <- inferExpr env ienv e0
            let step (su, ws, elemTy, es', now) ex = do
                    r <- inferExpr (applyTEnv su env) ienv ex
                    u <- unify (apply (irSub r) (apply su elemTy), apply (irSub r) (irType r))
                    let su' = compose u (compose (irSub r) su)
                    return (su', ws <> irWanted r, elemTy, irExpr r: es', unionEff now (irNow r))
            (sub, wanted, ty, revE, now) <-
                foldM step (irSub r0, irWanted r0, irType r0, [irExpr r0], irNow r0) rest
            return $ InferRes
                { irSub    = sub
                , irWanted = map (applyWanted sub) wanted
                , irType   = TList (apply sub ty)
                , irExpr   = ListLit (reverse revE)
                , irNow    = applyEff sub now
                }

    TupleLit es -> do
        let step (su, ws, tys, done, now) ex = do
                r <- inferExpr (applyTEnv su env) ienv ex
                let su' = compose (irSub r) su
                return (su', ws <> irWanted r, tys <> [irType r], done <> [irExpr r], unionEff now (irNow r))
        (su, ws, tys, es', now) <- foldM step (M.empty, [], [], [], emptyEff) es
        return $ InferRes
            { irSub    = su
            , irWanted = map (applyWanted su) ws
            , irType   = TTuple (map (apply su) tys)
            , irExpr   = TupleLit es'
            , irNow    = applyEff su now
            }

    BOpr op a b -> do
        ra <- inferExpr env ienv a
        rb <- inferExpr env ienv b
        let su0 = compose (irSub rb) (irSub ra)
        case op of
            OCmp _ -> do
                u <- unify (apply su0 (irType ra), apply su0 (irType rb))
                    `catchError` (throwError . noteAt "both operands of this comparison must have the same type." . locAt b)
                let su = compose u su0
                return $ InferRes su (map (applyWanted su) (irWanted ra <> irWanted rb))
                    TBool (BOpr op (irExpr ra) (irExpr rb))
                    (applyEff su (unionEff (irNow ra) (irNow rb)))

    Let n rhs body -> inferLet env ienv n rhs body

    StrictLet n rhs body -> case stripAt rhs of
        -- DN-045：do 绑定里的自引用 lambda 与 `let n = lambda … in` 同款递归打结；
        -- 其余 do 绑定（非 lambda / 带效果 RHS / 裸表达式 $discard）仍走严格顺序语义。
        Lambda {} | S.member n (freeVars rhs) -> inferLet env ienv n rhs body
        _ -> do
            rr <- inferExpr env ienv rhs
            stFlex <- get
            let env1 = applyTEnv (irSub rr) env
                wantedVs = S.unions (map (ftv . wtdType) (irWanted rr))
                ordinarySch = if irNow rr == emptyEff then
                    Forall (ftv (irType rr) `S.difference`
                            (ftvTEnv env1 `S.union` wantedVs `S.union` numFlex stFlex `S.union` fracFlex stFlex `S.union` flexRootsOf stFlex)) [] (irType rr)
                    else Forall S.empty [] (irType rr)
            (sch, rhsIR, rhsWanted) <- case stripAt rhs of
                Lambda {} -> do
                    (outerWs, localWs) <- splitWanted env1 (irWanted rr)
                    (s,b) <- closeBindingWithOpen False S.empty (S.fromList (map wtdHole outerWs))
                        (ownedByOutward outerWs) env1 (irType rr) localWs (irExpr rr) emptyEff
                    return (s,b,outerWs)
                _ -> return (ordinarySch,irExpr rr,irWanted rr)
            rb <- inferExpr (M.insert n sch env1) ienv body
            let su = compose (irSub rb) (irSub rr)
            return $ InferRes su (map (applyWanted su) (rhsWanted <> irWanted rb))
                (apply su (irType rb)) (StrictLet n rhsIR (irExpr rb))
                (applyEff su (unionEff (irNow rr) (irNow rb)))

    Handle body n ts ret retBody ops -> inferHandler env ienv body n ts ret retBody ops

    DictCall h as ds -> inferDictCall env ienv h as ds

    If c yes no -> do
        rc <- inferExpr env ienv c
        u0 <- unify (irType rc, TBool)
            `catchError` (throwError . noteAt "the condition of `if` must be Bool." . locAt c)
        let su0 = compose u0 (irSub rc)
        ry <- inferExpr (applyTEnv su0 env) ienv yes
        let su1 = compose (irSub ry) su0
        rn <- inferExpr (applyTEnv su1 env) ienv no
        let su2 = compose (irSub rn) su1
        (u3, joined) <- joinTypes (apply su2 (irType ry)) (apply su2 (irType rn))
        let su = compose u3 su2
        return $ InferRes su (map (applyWanted su) (irWanted rc <> irWanted ry <> irWanted rn))
            (apply su joined) (If (irExpr rc) (irExpr ry) (irExpr rn))
            (applyEff su (unionsEff [irNow rc, irNow ry, irNow rn]))

    Lambda n body -> do
        tv <- fresh
        let env' = M.insert n (Forall S.empty [] tv) env
        r <- inferExpr env' ienv body
        return $ r { irType = TFunc (apply (irSub r) tv) (irNow r) (irType r), irExpr = Lambda n (irExpr r), irNow = emptyEff }

    App f arg -> case headMarker f of
        Just (sp, n)
            | Just fld <- stripPrefix "$fld@" n -> inferFieldAccess env ienv sp fld arg
            | Just fs  <- stripPrefix "$upd@" n -> inferFieldUpdate env ienv sp fs arg
        _ -> do
            rf <- inferExpr env ienv f
            ra <- inferExpr (applyTEnv (irSub rf) env) ienv arg
            out <- fresh
            eff <- freshEff
            let su0 = compose (irSub ra) (irSub rf)
            u <- applyFunction (apply su0 (irType rf)) (apply su0 (irType ra)) eff out
                `catchError` \loc -> calleeNote (applyTEnv su0 env) f (locAt arg loc)
            let su = compose u su0
            return $ InferRes su (map (applyWanted su) (irWanted rf <> irWanted ra))
                (apply su out) (App (irExpr rf) (irExpr ra))
                (applyEff su (unionsEff [irNow rf, irNow ra, eff]))


    Match scrut arms -> do
        rs <- inferExpr env ienv scrut
        (su, ws, out, arms', armNow) <- foldM (inferArm env ienv (irType rs))
            (irSub rs, irWanted rs, Nothing, [], emptyEff) arms
        denv <- ask
        checkNonExhaustive denv (apply su (irType rs)) arms
            `catchError` (throwError . locAt scrut)
        outTy <- maybe fresh (return . apply su) out
        return $ InferRes su (map (applyWanted su) ws) outTy (Match (irExpr rs) arms')
            (applyEff su (unionEff (irNow rs) armNow))

    AnnT ex ann -> do
        denv <- ask
        checkTypeCons denv ann
        r <- inferExpr env ienv ex
        let vs = filter (< 0) $ S.toList (ftv ann)
        fs <- mapM (const fresh) vs
        let ann' = apply (M.fromList (zip vs fs)) ann
        u <- compatible (apply (irSub r) (irType r)) (apply (irSub r) ann')
        return (applyInfer u r) { irExpr = AnnT (irExpr r) ann, irType = apply u ann' }

    At sp ex -> do
        r <- inferExpr env ienv ex `catchError` (throwError . addSpan sp)
        return r { irWanted = map (underSpan sp) (irWanted r), irExpr = At sp (irExpr r) }

    Impossible _ -> do
        -- 到不了的分支：类型给一个新鲜变量（能填任何位置），不发约束、不带 effect。
        -- 于是穷尽检查要求的兜底臂不再把 Error 之类泄进调用者的效果行。
        ty <- fresh
        return (pureInfer e ty)

    ImpHole h -> throwError (Located Nothing (EscapedImpHole h))

-- | 剥掉外层 @At@ 拿到 head 变量名与位置，用来识别 parse 期留下的字段 marker。
headMarker :: E' -> Maybe (Maybe Span, Text)
headMarker = go Nothing
  where
    go sp (At s e) = go (Just (fromMaybe s sp)) e
    go sp (Var n)  = Just (sp, n)
    go _  _        = Nothing

recVal, recOther, fieldErr :: Text
recVal   = "$recVal"
recOther = "$recOther"
fieldErr = "$fieldErr"

-- | 字段相关错误：带上 marker 的源码位置，用专用的 @FieldError@ 而非 @HandleError@。
fieldReject :: MonadError (Located TypeError) m => Maybe Span -> Text -> m a
fieldReject sp msg = throwError (Located sp (FieldError msg))

-- | 按 data 名和字段名查出 (构造子, 参数下标, 元数, 是否单构造子)。
dataFieldInfo :: Checker m => Maybe Span -> DEnv -> Text -> Text -> m (Text, Int, Int, Bool)
dataFieldInfo sp denv d fld = case M.lookup d (denvFields denv) >>= M.lookup fld of
    Nothing -> fieldReject sp ("`" <> fld <> "` is not a field of `" <> d <> "`.")
    Just (ctor, idx) -> case M.lookup ctor (denvCtors denv) of
        Nothing -> fieldReject sp ("internal: unknown constructor `" <> ctor
                            <> "` while resolving field `" <> fld <> "`.")
        Just ci -> return
            ( ctor, idx, length (ciArgs ci)
            , maybe True ((== 1) . length) (M.lookup d (denvDatas denv)) )

-- | 纯构造：从记录 scrut 投影出字段 fld（构造子 ctor 的第 idx 位）。非单构造子时带
-- @\$fieldErr@ 兜底臂。Stage 1 的具体访问和 Stage 2 的 getter 字典共用它。
projectionExpr :: Text -> Text -> Int -> Int -> Bool -> E' -> E'
projectionExpr fld ctor idx arity solo scrut =
    Match scrut ((PCtor ctor ps, Var recVal) : [bad | not solo])
  where
    ps  = [if j == idx then PVar recVal else PWild | j <- [0 .. arity - 1]]
    bad = (PVar recOther, App (App (Var fieldErr) (SLit fld)) (Var recOther))

-- | 纯构造：单字段 setter 闭包 @lambda v -> lambda r -> r{fld=v}@（把第 idx 位换成 v，
-- 其余位用旧值重建）。vvar/rvar 必须是新鲜名，避免链式 setter 之间相互遮蔽。
setterExpr :: Text -> Text -> Int -> Int -> Bool -> Text -> Text -> E'
setterExpr fld ctor idx arity solo vvar rvar =
    Lambda vvar (Lambda rvar (Match (Var rvar) ((pat, body) : [bad | not solo])))
  where
    oldAt j = "$recOld" <> pack (show j)
    pat  = PCtor ctor [if j == idx then PWild else PVar (oldAt j) | j <- [0 .. arity - 1]]
    body = foldl App (Var ctor) [if j == idx then Var vvar else Var (oldAt j) | j <- [0 .. arity - 1]]
    bad  = (PVar recOther, App (App (Var fieldErr) (SLit fld)) (Var recOther))

-- | 类型驱动的字段访问 @r.f@：
--   * scrutinee 是具体 @TCon d _@ → 据 d 选出构造子与下标，现场构造投影 @Match@ 再重新
--     推断（重推断让 patType 自动算出实例化后的字段类型，也让兜底臂正常过类型检查）。
--   * scrutinee 是抽象 @TVar rho@ → 生成 getter 约束 `@$get_fld rho alpha@ 和字典洞，
--     body 用 @App (ImpHole h) scrut@；等 rho 在调用点被统一成具体 data 后，由
--     'resolveFieldWanted' 解出 alpha（字段类型）并把洞替换成投影函数（多态投影）。
inferFieldAccess :: Checker m => TEnv -> IEnv -> Maybe Span -> Text -> E' -> m InferRes
inferFieldAccess env ienv sp fld scrut = do
    r <- inferExpr env ienv scrut
    denv <- ask
    case apply (irSub r) (irType r) of
        TCon d _ -> do
            (ctor, idx, arity, solo) <- dataFieldInfo sp denv d fld
            inferExpr env ienv (maybe id At sp (projectionExpr fld ctor idx arity solo scrut))
        TVar rho -> do
            alpha <- fresh
            h <- freshHole
            let w = Wanted
                    { wtdHole  = h
                    , wtdType  = TCon (getterAbility fld) [TVar rho, alpha]
                    , wtdScope = ienv
                    , wtdSpan  = sp
                    , wtdName  = Nothing
                    , wtdBind  = Nothing
                    , wtdSearch = Nothing
                    , wtdLit   = False
                    }
            return $ r { irWanted = irWanted r <> [w]
                       , irType   = alpha
                       , irExpr   = App (ImpHole h) (irExpr r) }
        _ -> fieldReject sp ("field `" <> fld <> "` is not a field of a non-record type.")

-- | 类型驱动的字段更新 @r { f = v, ... }@：同样要求具体 @TCon d _@，所有被更新字段须属于
-- 同一构造子；构造出「保留未更新位、替换更新位」的 @Match@ 再重新推断。
inferFieldUpdate :: Checker m => TEnv -> IEnv -> Maybe Span -> Text -> E' -> m InferRes
inferFieldUpdate env ienv sp flds arg = case arg of
    TupleLit (scrut : vals) -> do
        r <- inferExpr env ienv scrut
        denv <- ask
        let names = splitOn "," flds
        case apply (irSub r) (irType r) of
            TCon d _
                | length names /= length vals -> fieldReject sp "malformed record update."
                | (dup : _) <- dupNames names ->
                    fieldReject sp ("field `" <> dup <> "` is given twice in a record update.")
                | otherwise -> do
                    fis <- mapM (\f -> (,) f <$> dataFieldInfo sp denv d f) names
                    let (ctor0, _, arity, solo) = snd (head fis)
                    unless (all (\(_, (c, _, _, _)) -> c == ctor0) fis) $
                        fieldReject sp "a record update cannot mix fields of different constructors."
                    let idxs   = [i | (_, (_, i, _, _)) <- fis]
                        oldAt j = "$recOld" <> pack (show j)
                        valAt j = case [v | ((_, (_, i, _, _)), v) <- zip fis vals, i == j] of
                            (v : _) -> v
                            []      -> Var (oldAt j)
                        pat  = PCtor ctor0
                            [if j `elem` idxs then PWild else PVar (oldAt j) | j <- [0 .. arity - 1]]
                        body = foldl App (Var ctor0) [valAt j | j <- [0 .. arity - 1]]
                        bad  = (PVar recOther, App (App (Var fieldErr) (SLit (head names))) (Var recOther))
                        upd  = Match scrut ((pat, body) : [bad | not solo])
                    inferExpr env ienv (maybe id At sp upd)
            TVar rho
                | length names /= length vals -> fieldReject sp "malformed record update."
                | (dup : _) <- dupNames names ->
                    fieldReject sp ("field `" <> dup <> "` is given twice in a record update.")
                | otherwise -> do
                    -- 多态更新：scrutinee 抽象。为每个字段生成 setter 约束 `$set_f rho beta`
                    -- 和字典洞，链式拼成 `setx vx (sety vy r)`。rho 具体化后由 resolveFieldWanted
                    -- 解出各 beta 并替换成 setter 闭包。
                    (vsub, revs) <- foldVals (irSub r) vals
                    hs <- mapM (const freshHole) names
                    let ves  = map irExpr revs
                        vtys = map (apply vsub . irType) revs
                        rho' = apply vsub (TVar rho)
                        ws = [ Wanted
                                 { wtdHole = h, wtdType = TCon (setterAbility f) [rho', vty]
                                 , wtdScope = ienv, wtdSpan = sp, wtdName = Nothing
                                 , wtdBind = Nothing, wtdSearch = Nothing, wtdLit = False }
                             | (h, f, vty) <- zip3 hs names vtys ]
                        inner = foldr (\(h, ve) acc -> App (App (ImpHole h) ve) acc)
                                      (irExpr r) (zip hs ves)
                        wanted = map (applyWanted vsub) (irWanted r <> concatMap irWanted revs) <> ws
                        nowEff = applyEff vsub (unionsEff (irNow r : map irNow revs))
                    return $ InferRes vsub wanted rho' inner nowEff
            _ -> fieldReject sp ("cannot update a field of a non-record type.")
    _ -> fieldReject sp "malformed record update."
  where
    foldVals su0 es = foldM step (su0, []) es
      where
        step (su, acc) e0 = do
            rv <- inferExpr (applyTEnv su env) ienv e0
            return (compose (irSub rv) su, acc <> [rv])

dupNames :: [Text] -> [Text]
dupNames xs = [x | (i, x) <- zip [0 :: Int ..] xs, x `elem` drop (i + 1) xs]

-- | 字段约束的「即时解析」：字段多态的约束 `$get_x rho alpha` 带一个**输出**类型
-- alpha（字段类型），而现有隐式搜索只解闭合的输入约束、不解输出变量。所以在推断流里，
-- 一旦记录类型 rho 被统一成具体 data（@TCon d args@），就立刻：查出字段类型 FT、把
-- alpha 统一成 FT、按 d 现场构造投影函数并替换掉字典洞、丢弃该约束。仍未具体（rho 抽象）
-- 的字段约束则原样保留，交给 closeBinding 泛化成隐藏字典参数（多态）。
resolveFieldWanted :: Checker m => InferRes -> m InferRes
resolveFieldWanted r = do
    denv <- ask
    (su, sols, solved) <- foldM (go denv) (irSub r, [], S.empty) (irWanted r)
    if null sols
        then return r
        else do
            let kept = [applyWanted su w | w <- irWanted r, not (S.member (wtdHole w) solved)]
                r' = applyInfer su r
            return r' { irWanted = kept
                      , irExpr = replaceSolvedHoles (M.fromList sols) (irExpr r') }
  where
    go denv (su, sols, solved) w = case apply su (wtdType w) of
        TCon n [recTy, outTy]
            | Just fld <- getterFieldOf n
            , TCon d args <- recTy -> do
                (ctor, idx, arity, solo) <- dataFieldInfo (wtdSpan w) denv d fld
                case M.lookup ctor (denvCtors denv) of
                    Nothing -> return (su, sols, solved)
                    Just ci -> do
                        fieldTy <- instantiateMethod (ciArgs ci !! idx)
                        let ft = apply (M.fromList (zip [0 :: Int ..] args)) fieldTy
                        u <- unify (apply su outTy, ft)
                        gv <- freshInternal "g"
                        let su'  = compose u su
                            dict = Lambda gv (projectionExpr fld ctor idx arity solo (Var gv))
                        return (su', (wtdHole w, dict) : sols, S.insert (wtdHole w) solved)
            | Just fld <- setterFieldOf n
            , TCon d args <- recTy -> do
                (ctor, idx, arity, solo) <- dataFieldInfo (wtdSpan w) denv d fld
                case M.lookup ctor (denvCtors denv) of
                    Nothing -> return (su, sols, solved)
                    Just ci -> do
                        unless (null (methodVars (ciArgs ci !! idx))) $
                            fieldReject (wtdSpan w) "a polymorphic field cannot be updated via a generic setter"
                        let ft = apply (M.fromList (zip [0 :: Int ..] args)) (ciArgs ci !! idx)
                        u <- unify (apply su outTy, ft)
                        vv <- freshInternal "v"
                        rv <- freshInternal "r"
                        let su'  = compose u su
                            dict = setterExpr fld ctor idx arity solo vv rv
                        return (su', (wtdHole w, dict) : sols, S.insert (wtdHole w) solved)
        _ -> return (su, sols, solved)

-- | 本边界不拥有的变量：交给外层那些 want 的变量。let 的方案不能量化它们
--   （否则 `let b = x.primal ** x.primal` 的 b 会被泛化成独立类型变量）。
ownedByOutward :: [Wanted] -> Set Int
ownedByOutward = S.unions . map (ftv . wtdType)

-- | want 分组：凡与本边界环境里的变量「同处一个约束」的（按 want 类型取传递闭包），
--   都归外层。只看 ftv ∩ ftvTEnv 不够 —— 字段投影生成的行约束 `{f : v | r}`
--   里 r 在环境里而 v 不在，v 于是被当成本边界的新变量默认掉，
--   连带把使用 v 的 `Floating v` 钉成 Floating Float（实例体里的 let 会塌成单态）。
splitWanted :: Checker m => TEnv -> [Wanted] -> m ([Wanted], [Wanted])
splitWanted env ws = do
    st <- get
    let sub = effTypeSub st
        -- 看 zonk 后的类型（同 DN-043）：变量可能被换成含别的变量的复合类型。
        rooted t = ftv (apply sub t)
        envRoots = S.unions [ftv (apply sub (TVar i)) | i <- S.toList (ftvTEnv env)]
        varSets = map (rooted . wtdType) ws
        grow s =
            let s' = S.unions (s : [v | v <- varSets, not (S.null (v `S.intersection` s))])
            in if s' == s then s else grow s'
        linked = grow envRoots
    return $ partition (\w -> not (S.null (rooted (wtdType w) `S.intersection` linked))) ws

-- | 绑定体是不是 lambda（剥 At/AnnT）。DN-042：lambda 体绑定（`let f = lambda …` /
--   `def f = lambda …` / do 绑定）视同有参 def——不走 MR 默认化、随类型泛化。
isLambdaBody :: E' -> Bool
isLambdaBody e = case stripAt e of
    Lambda {} -> True
    _ -> False

inferLet :: Checker m => TEnv -> IEnv -> Text -> E' -> E' -> m InferRes
inferLet env ienv n rhs body = do
    (su, sch, rhsIR, initNow, outward) <- case stripAt rhs of
        Lambda {} | S.member n (freeVars rhs) -> do
            (sub, bds, outward) <- inferBindingGroupWithNotes False True S.empty env ienv [Def n [] Nothing rhs]
            case bds of
                [(_, ty, e)] -> return (sub, ty, e, emptyEff, outward)
                _ -> throwError $ Located Nothing DictConstrainDidNotConverge
        _ -> do
            rr <- inferExpr env ienv rhs
            let env1 = applyTEnv (irSub rr) env
            (otd, localWs) <- splitWanted env1 (irWanted rr)
            (ty, e) <- closeBindingWithOpen (not (isLambdaBody rhs)) S.empty (S.fromList (map wtdHole otd))
                (ownedByOutward otd) env1 (irType rr) localWs (irExpr rr) (irNow rr)
            return (irSub rr, ty, e, if null (sPreds ty) then irNow rr else emptyEff, otd)
    rb <- inferExpr (M.insert n sch (applyTEnv su env)) ienv body
    return $ rb
        { irSub    = compose (irSub rb) su
        , irWanted = map (applyWanted (irSub rb)) outward <> irWanted rb
        , irExpr   = Let n rhsIR (irExpr rb)
        , irNow    = unionEff initNow (irNow rb)
        }

-- | 模式里每个绑定变量的 (span, 名字)；span 取最近的 PAt 包裹，hover 用。
collectPatVars :: P' -> [(Span, Text)]
collectPatVars = go Nothing
  where
    go sp = \case
        PAt s p  -> go (Just s) p
        PVar n   -> maybe [] (\s -> [(s, n)]) sp
        PCons a b -> go sp a <> go sp b
        PTuple ps -> concatMap (go sp) ps
        PCtor _ ps -> concatMap (go sp) ps
        _ -> []

inferArm :: Checker m => TEnv -> IEnv -> T' -> (TSub, [Wanted], Maybe T', [(P', E')], Eff) -> (P', E') -> m (TSub, [Wanted], Maybe T', [(P', E')], Eff)
inferArm env ienv scrutTy (su, ws, oldout, done, now) (pat, body) = do
    checkDupPatVar pat
    (ps, patT, patE) <- patType pat
    -- 模式绑定变量也记 span→类型：hover 在 `(C n a)` 的 n/a 上能显示类型。
    forM_ (collectPatVars pat) $ \(sp, v) -> case M.lookup v patE of
        Just sch -> modify (\s -> s { spanTypes = (sp, sType sch) : spanTypes s })
        Nothing  -> return ()
    let su0  = compose ps su
        note = case oldout of
            Just _  -> withNote swallowedArmsNote
            Nothing -> id
    u0 <- note $ unify (apply su0 patT, apply su0 scrutTy)
    let su1 = compose u0 su0
        bdE = M.union (applyTEnv su1 patE) (applyTEnv su1 env)
    rb <- inferExpr bdE ienv body
    let su2 = compose (irSub rb) su1
    (su3, out) <- case oldout of
        Nothing -> return (su2, irType rb)
        Just t  -> do
            (u, joined) <- joinTypes (apply su2 t) (apply su2 (irType rb))
                `catchError` (throwError . noteAt "all arms of a `match` must have the same type." . locAt body)
            return (compose u su2, apply u joined)
    return (su3, ws <> irWanted rb, Just out, done <> [(pat, irExpr rb)], unionEff now (irNow rb))

inferDictCall :: Checker m => TEnv -> [IFrame] -> E' -> [E'] -> [DictArg] -> m InferRes
inferDictCall env ienv head0 ordinary dicts = do
    let (headE, prefix) = callSpine head0
    name <- maybe (throwError $ Located Nothing DictInterfaceUnavailable) return (dictHeadName headE)
    let hints = M.lookup ("$dictHint@" <> name) env
        hEnv  = case (M.lookup name env, hints) of
            (Just (Forall vs ps t), Just (Forall _ hs _)) ->
                let extra = [p | p <- hs, predName p `notElem` map predName ps]
                in M.insert name (Forall vs (ps <> extra) t) env
            _ -> env
    case (M.lookup name hEnv, hints) of
        (Just (Forall _ [] (TVar _)), Nothing) -> throwError $ Located Nothing DictInterfaceUnavailable
        _ -> return ()
    case fstDuplicate (map daName dicts) of
        Just n  -> throwError $ Located (dictSpan n) (DuplicateDictArg n)
        Nothing -> return ()
    rf <- inferExpr hEnv ienv headE
    let slots = [DictSlot (wtdName w) (wtdType w) (wtdHole w) | w <- irWanted rf]
        avail = [n | DictSlot (Just n) _ _ <- slots]
    chosen <- forM dicts $ \d -> case [s | s <- slots, dsName s == Just (daName d)] of
        [] -> throwError $ Located (Just (daSpan d)) $ UnknownDictArg (daName d) avail
        [s] -> return (d, s)
        _ -> throwError $ Located (Just (daSpan d)) $ AmbiguousDictArg (daName d)
    headT <- freshInternal "call"
    let headIR = foldl App (Var headT) [ImpHole (dsHole s) | s <- slots]
    appRes <- foldM inferArg (rf { irExpr = headIR }) (prefix <> ordinary)
    (su, rhsWs, sols, bds, dictNow) <- foldM inferDict (irSub appRes, [], M.empty, [], emptyEff) chosen
    let exHoles = S.fromList (map (dsHole . snd) chosen)
        remaining = filter (not . (`S.member` exHoles) . wtdHole) (irWanted appRes)
        body = replaceSolvedHoles sols (irExpr appRes)
        lowered = Let headT headE (foldr (\(n, e) b -> Let n e b) body bds)
    return $ InferRes
        { irSub    = su
        , irWanted = map (applyWanted su) (remaining <> rhsWs)
        , irType   = apply su (irType appRes)
        , irExpr   = lowered
        , irNow    = applyEff su (unionEff (irNow appRes) dictNow)
        }
    where
        dictSpan n = case [daSpan d | d <- dicts, daName d == n] of
            sp: _ -> Just sp
            _ -> Nothing

        inferArg acc arg = do
            ra <- inferExpr (applyTEnv (irSub acc) env) ienv arg
            out <- fresh
            eff <- freshEff
            let su0 = compose (irSub ra) (irSub acc)
            u <- applyFunction (apply su0 (irType acc)) (apply su0 (irType ra)) eff out
                `catchError` \loc -> calleeNote (applyTEnv su0 env) head0 (locAt arg loc)
            let su = compose u su0
            return $ InferRes
                { irSub    = su
                , irWanted = map (applyWanted su) (irWanted acc <> irWanted ra)
                , irType   = apply su out
                , irExpr   = App (irExpr acc) (irExpr ra)
                , irNow    = applyEff su (unionsEff [irNow acc, irNow ra, eff])
                }

        inferDict (su, ws, solved, bs, now) (d, slot) = do
            rd <- inferExpr (applyTEnv su env) ienv (daExpr d)
            let su0 = compose (irSub rd) su
                actual = apply su0 (irType rd)
                expected = apply su0 (dsType slot)
            defaultAllFlexIn True (ftvTEnv env) expected []
            stD <- get
            let expected' = apply (effTypeSub stD) expected
            u <- unify (actual, expected') `catchError` \(Located _ reason) ->
                throwError $ Located (Just (daSpan d)) (DictArgMismatch (daName d) actual expected' reason)
            let label = case stripAt (daExpr d) of
                    Var v -> v
                    DictCall h _ _ -> fromMaybe "<expression>" (dictHeadName h)
                    _ -> "<expression>"
            recordSelection (Just (daSpan d))
                (Evidence (Just (daName d)) (apply u expected') label True [])
            tmp <- freshInternal "dict"
            return (compose u su0, ws <> irWanted rd,
                M.insert (dsHole slot) (Var tmp) solved, bs <> [(tmp, irExpr rd)], unionEff  now (irNow rd))

inferHandler :: Checker m => TEnv -> IEnv -> E' -> Text -> [T'] -> Text -> E' -> [(Text,Text,Text,E')] -> m InferRes
inferHandler env ienv body n0 ts ret retBody rawArms = do
    denv <- ask
    -- 跨模块写 handler 时源码里是裸名（`handle Error e in`、arm 里 `raise err res ->`），
    -- 而导入进来的 effect 声明/操作名是限定名（`Effects.Error`、`Effects.raise`）：
    -- 先按尾名解析，两边都对不上时才报「找不到 effect」。
    let bareTail = last . splitOn "."
        lookupEff m = case M.lookup n0 m of
            Just d -> Just d
            Nothing -> case [d | (k, d) <- M.toList m, bareTail k == bareTail n0] of
                [d] -> Just d
                _   -> Nothing
    d <- maybe (case n0 of
        "Console" -> return consoleEffDecl
        "FileIO" -> return fileIOEffDecl
        _ -> reject ("no operations for effect " <> n0)
        ) return (lookupEff (denvOperations denv))
    let n = edName d
        opNames = map fst (edOperations d)
        resolveOp o = case [q | q <- opNames, q == o || bareTail q == bareTail o] of
            [q] -> q
            _   -> o
        arms = [(resolveOp o, x, k, e) | (o, x, k, e) <- rawArms]
    unless (length ts == length (edParams d)) $ reject "handle effect arity mismatch"
    mapM_ (checkTypeCons denv) ts
    unless (S.fromList [o | (o, _, _, _) <- arms] == S.fromList opNames && length arms == length opNames) $
        reject "handler must cover each operation exactly once"
    let vs = S.toList (S.filter (< 0) (S.unions (map ftv ts)))
    fs <- mapM (const fresh) vs
    initial <- get
    let actualTs = map (freezeType initial . apply (M.fromList (zip vs fs))) ts
    rb <- inferExpr env ienv body
    (u0, normalized) <- normalizeEff (irNow rb)
    let declared = EffRow (S.singleton n) S.empty (if null ts then M.empty else M.singleton n [actualTs]) M.empty
    when (not (S.member n (effLabs normalized)) && not (S.null (effVars normalized))) $ do
        tailEff <- freshEff
        let v = S.findMin (effVars normalized)
        unifyEff (Eff S.empty (S.singleton v)) (unionEff declared tailEff)
    stBody <- get
    let bodyNow = resolveEff stBody normalized
    up <- unifyEffParams bodyNow declared
    let su0 = compose up (compose u0 (irSub rb))
        residual = removeEffs n [actualTs] (applyEff su0 bodyNow)
    rr <- inferExpr (M.insert ret (Forall S.empty [] (apply su0 (irType rb))) (applyTEnv su0 env)) ienv retBody
    out <- widenAnswer (irType rr)
    resumeEff <- freshEff
    let su1 = compose (irSub rr) su0
        step (su,ws,es,now,rigidNames) (op,x,k,e) = do
            when (x == k) $ reject "operation argument and resume names must differ"
            let source = fromMaybe (error "validated operation") (lookup op (edOperations d))
                paramSub = M.fromList (zip [0..] actualTs)
                ty = apply su (apply paramSub source)
            (arg,res) <- case ty of
                TFunc a _ b -> return (a,b)
                _ -> reject "operation must be a function"
            let generics = ftv ty `S.difference` S.unions (map (ftv . apply su) actualTs)
            rigid <- forM (S.toList generics) $ \i -> do
                h <- freshHole
                return (i,TCon ("$handlerRigid" <> pack (show h)) [])
            let rigidSub = M.fromList rigid
                a = apply rigidSub arg
                b = apply rigidSub res
                clauseEnv = M.insert x (Forall S.empty [] a) $ M.insert k
                    (Forall S.empty [] (TFunc b resumeEff (apply su out))) (applyTEnv su env)
            r <- inferExpr clauseEnv ienv e
            u <- compatible (irType r) (apply (irSub r) (apply su out))
            let sub = compose u (compose (irSub r) su)
            let names = S.fromList [name | (_,TCon name []) <- rigid]
            return (sub,ws <> irWanted r,es <> [(op,x,k,irExpr r)],unionEff now (irNow r),S.union rigidNames names)
    (su, ws, arms', clauseNow, rigidNames) <- foldM step (su1, irWanted rb <> irWanted rr, [], irNow rr, S.empty) arms
    let now = applyEff su (unionEff residual clauseNow)
    unifyEff resumeEff now
    st <- get
    let outside = out: [TVar v | sch <- M.elems env, v <- S.toList (ftvS' sch)]
    when (any (rigidEscapes rigidNames . freezeType st . apply su) outside) $
        reject "operation type variable escape its clause"
    return $ InferRes su (map (applyWanted su) ws) (apply su out)
       (Handle (irExpr rb) n (map (apply su) actualTs) ret (irExpr rr) arms') (resolveEff st now)

checkNonExhaustive :: MonadError (Located TypeError) m => DEnv -> T' -> [(P', E')] -> m ()
checkNonExhaustive denv t arms
    | exhaustive denv t (map fst arms) = return ()
    | otherwise = throwError $ Located Nothing $ NonExhaustivePat t

inferBindingGroup :: Checker m => Set Text -> TEnv -> [IFrame] -> [Decl] -> m (TSub, [(Text, S', E')])
inferBindingGroup impSet outer ienv ds = do
    (sub, bds, _) <- inferBindingGroupWithNotes True False impSet outer ienv ds
    return (sub, bds)

inferBindingGroupWithNotes :: Checker m => Bool -> Bool -> Set Text -> TEnv -> [IFrame] -> [Decl] -> m (TSub, [(Text, S', E')], [Wanted])
inferBindingGroupWithNotes annoate splitLocal impSet outer ienv ds = do
    prepared <- mapM prepareDecl ds
    declared <- mapM declaredMono prepared
    let names = map declName ds
        -- 带签名的 def：类型槽用声明的单类型（不是新鲜变量），临时 scheme 量化签名里
        -- 写下的变量，于是递归点每次拿到的是签名的一个实例（多态递归，见 DN-027）。
        -- 没标注的参数变量不参与：它们不是用户声明的，仍按普通推断走。
        sigMap = M.fromList [(n, dt) | (Def n _ _ _, Just dt) <- zip prepared declared]
        declVars n = maybe S.empty snd (M.lookup n sigMap)
    types <- forM names $ \n -> case M.lookup n sigMap of
        Just (raw, _) -> openRows raw
        Nothing       -> fresh
    let seeds = M.fromList
            [ (n, Forall (declVars n)
                    [NameImplicit p t | ImplicitParam p t <- ps, S.member p (freeVars b)] ty)
            | (Def n ps _ b, ty) <- zip prepared types]
    hints <- forM (zip names types) $ \(n, t) -> do
        let labels = nub [l | Def _ ps _ b <- prepared, (tar, l) <- dictCallHints (S.fromList (map paramName ps)) b, tar == n]
        ts <- mapM (const fresh) labels
        return ("$dictHint@" <> n, Forall S.empty (zipWith NameImplicit labels ts) t)
    settle 64 M.empty seeds prepared types (M.fromList hints) sigMap
    where
        note n action = if annoate then withNote ("in definition of " <> tick n) action else action

        -- ── DN-039：worklist 化 settle ─────────────────────────────────────
        -- 旧实现每轮把整组 def 全部重推一遍，直到整组方案 α 不变；但「变化」
        -- 只需要传播给组内真正引用了变化名字的 def（dirty 集）。无自引用的
        -- 单 def 组第 1 轮就出结果、不再空跑确认轮。带 implicit 的组保守处理：
        -- 组员方案同时是隐式候选（按类型匹配），任何变化都全组重推。
        settle fuel sub schs ppd types hs sigMap = wave fuel sub schs groupNameSet ppd types hs sigMap
          where
            groupNameSet = S.fromList (map declName ppd)
            impGroup = not (S.null (groupNameSet `S.intersection` impSet))

            depsIn n = case [(b, ps) | Def n0 ps _ b <- ppd, n0 == n] of
                ((b, ps) : _) -> (freeVars b `S.difference` S.fromList (map paramName ps))
                    `S.intersection` groupNameSet
                [] -> S.empty

            inferGroup env start entries =
                let run = foldM (inferOne env) start entries
                in if any (not . S.null . depsIn) groupNameSet then withEffBounds run else run

            dirtyAfter changed
                | S.null changed = S.empty
                | impGroup = groupNameSet
                | otherwise = S.fromList
                    [d | d <- S.toList groupNameSet, not (S.null (depsIn d `S.intersection` changed))]

            wave fuel sub schs dirty ppd types hs sigMap
                | fuel <= (0 :: Int) = throwError $ Located Nothing DictConstrainDidNotConverge
                | otherwise = do
                    let renv = M.unions [applyTEnv sub schs, applyTEnv sub outer, applyTEnv sub hs]
                        tyOf = M.fromList (zip (map declName ppd) types)
                        dyn = [(d, tyOf M.! declName d) | d@(Def n _ _ _) <- ppd, S.member n dirty]
                    (su, rev) <- inferGroup renv (sub, []) dyn
                    let inferred = reverse rev
                    -- owned 只取环境，不含本批 scheme：批内绑定的类型变量正是
                    -- 要被默认/泛化的对象，算进去会把默认化整个关掉。
                    -- 签名声明变量（sigMap 的 declVars）加进 owned：默认化豁免（DN-041）。
                    mapM_ (\(n, r) -> defaultAllFlexIn (monoOf ppd n)
                            (ftvTEnv (applyTEnv sub outer)
                                `S.union` maybe S.empty snd (M.lookup n sigMap))
                            (irType r) (irWanted r)) inferred
                    stD <- get
                    -- 签名变量的编号会被统一改写（`v` 归到对侧变量上）。每轮把根改回声明时
                    -- 的编号：量化集和内容保持一致，递归点才是签名的一个实例；否则 scheme
                    -- 逐轮换绑定名，定点检测永远不会收敛。无签名的 def 全走原路径。
                    --
                    -- 顺带在**每组约束定形之后**收掉「无前提全局实例能兑现」的那些（DN-028）：
                    -- 不收，这类约束会在多态递归点逐层加深
                    -- （`Measured v (Node v a)` → `Measured v (Node v (Node v a))`…），
                    -- 把 64 轮燃料烧光。规则见 dischargeOpen；closeBindingWithOpen 里
                    -- 还有一道同样规则的扫描，负责统一完成后才显出形状的那些。
                    let declVars n = maybe S.empty snd (M.lookup n sigMap)
                        full = compose (effTypeSub stD) su
                        renOf vs = M.fromList
                            [(u, TVar v) | v <- S.toList vs, TVar u <- [apply full (TVar v)], u /= v]
                        canon rn g t
                            | M.null rn = (g, t)
                            | otherwise = (map (applyPred rn) g, apply rn t)
                        wantOf r = map (applyWanted (effTypeSub stD))
                            (filter deferWanted (irWanted (applyInfer su r)))
                    discharged <- forM [(n, tyOf M.! n, r) | (n, r) <- inferred] $
                        \(n, ty, r) -> do
                            (_, kept) <- dischargeOpen renv (wantOf r)
                            return (n, ty, kept)
                    let nextRaw = M.fromList
                            [ (n, uncurry (Forall vs) (canon rn g (apply su ty)))
                            | (n, ty, ws) <- discharged
                            , let vs = declVars n
                            , let rn = renOf vs
                            , let g = map fst (nameGroups (groupWanted ws)) ]
                        freshSchemes = applyTEnv (effTypeSub stD) nextRaw
                        applied = applyTEnv su schs
                        next = foldr M.delete applied (S.toList dirty)
                            `M.union` freshSchemes
                        changedKeys = [k | k <- S.toList (M.keysSet next `S.union` M.keysSet applied)
                                     , fmap alphaSchemeKey (M.lookup k next) /= fmap alphaSchemeKey (M.lookup k applied)]
                        -- 没被重推的 def 也可能被本轮替换「顺手」特化（共享变量）：
                        -- 那也是方案内容变化，依赖它的 def 要进 dirty。
                        touchedClean = [k | k <- S.toList (M.keysSet applied `S.difference` dirty)
                                      , fmap alphaSchemeKey (M.lookup k applied) /= fmap alphaSchemeKey (M.lookup k schs)]
                        nextDirty = dirtyAfter (S.fromList (changedKeys <> touchedClean))
                        groupNames = T.unpack (T.intercalate "," (map declName ppd))
                        roundNo = 65 - fuel :: Int
                    dbgWants ("settle [" <> groupNames <> "] wave " <> show roundNo
                              <> " dirty=" <> show (S.size dirty)
                              <> (if S.null nextDirty then ": stable" else ": changed " <> show (S.toList (S.fromList (changedKeys <> touchedClean))))) $
                      if S.null nextDirty
                        then finish su next (2 :: Int)
                        else wave (fuel - 1) su next nextDirty ppd types hs sigMap
            -- 最后一轮：用当前 scheme 环境展开全部函数体并 closeBinding。
            -- closeBinding 可能再移动方案（隐藏字典增删）；若发生漂移，
            -- 就用最终方案再展开一遍，保证「函数体参数」与「scheme」一致。
            finish s0 envSchs rounds = do
                let env0 = M.union (applyTEnv s0 envSchs) (applyTEnv s0 outer)
                (fSu, fRev) <- inferGroup env0 (s0, []) (zip ppd types)
                checked <- forM (reverse fRev) $ \(n, r0) -> do
                    let r = applyInfer fSu r0
                        -- 签名声明变量（DN-041）：默认化豁免，但仍进泛化。
                        rigid = maybe S.empty snd (M.lookup n sigMap)
                        envNow = applyTEnv fSu outer
                    (sch, body, outward) <- if splitLocal
                        -- DN-044：本地递归 let-lambda 的内层边界同 inferLet 非递归分支：
                        -- 与外层环境变量相连的 want 拆出去交给外层边界解决（否则
                        -- closeBinding 会把它们当歧义隐式参数报 AmbiguousImpType）。
                        then do
                            (otd, localWs) <- splitWanted envNow (irWanted r)
                            (sch, body) <- note n $
                                closeBindingWithOpen (monoOf ppd n) rigid
                                    (S.fromList (map wtdHole otd)) (ownedByOutward otd)
                                    envNow (irType r) localWs (irExpr r) (irNow r)
                            return (sch, body, otd)
                        else do
                            defaultAllFlexIn (monoOf ppd n)
                                (ftvTEnv envNow `S.union` rigid) (irType r) (irWanted r)
                            stN <- get
                            when (monoOf ppd n) $ flexCheckChecked rigid (numFlex stN `S.union` fracFlex stN)
                            (sch, body) <- note n $ closeBinding (monoOf ppd n) rigid envNow (irType r) (irWanted r) (irExpr r) (irNow r)
                            return (sch, body, [])
                    case M.lookup n sigMap of
                        Just (dt, vs) -> note n (verifySignature vs dt sch)
                        Nothing -> return ()
                    return (n, sch, body, outward)
                let closedSchs = M.fromList [(n, sch) | (n, sch, _, _) <- checked]
                    -- 漂移必须按 α 归一比较：每轮重推都给显式参数发新的类型变量编号，
                    -- 拿裸编号 `schemeKey` 比会永远「漂移」（旧实现因此每组合都空跑满
                    -- 3 轮 finish，DN-038）。谓词/类型 α 相等就算稳定。
                    driftedNames = [n | (n, sch, _, _) <- checked
                                  , maybe True (\old -> alphaSchemeKey sch /= alphaSchemeKey old)
                                        (M.lookup n envSchs)]
                dbgWants ("finish [" <> T.unpack (T.intercalate "," (map declName ppd)) <> "] left "
                          <> show rounds <> (if null driftedNames then " clean" else " drifted=" <> show driftedNames)) $
                  if not (null driftedNames) && rounds > 0
                    then finish fSu closedSchs (rounds - 1)
                    else if not (null driftedNames)
                        then throwError $ Located Nothing (InstanceFixpointNotConverged driftedNames)
                        else return ( fSu
                                    , [(n, sch, body) | (n, sch, body, _) <- checked]
                                    , concat [ws | (_, _, _, ws) <- checked] )

        -- 有参 def 泛化字面量变量（Haskell 式）；无参 def 仍是 MR 作用域。
        -- implicit def 是实例：总是泛化（Num a => Num (Dual a)）；
        -- lambda 体绑定（DN-042）视同有参 def，不走 MR 默认化。
        monoOf pd n
            | S.member n impSet = False
            | otherwise = case [null ps0 && not (isLambdaBody b) | Def n0 ps0 _ b <- pd, n0 == n] of
                  (b: _) -> b
                  []     -> True

        inferOne renv (sub, done) (Def n ps _ b, ty) = do
            let ps' = map (\case ImplicitParam x t -> ImplicitParam x (apply sub t); p -> p) ps
            r <- note n $ inferDeclBodyPrepared (applyTEnv sub renv) ienv ps' (mapAnnotations (apply sub) True b)
            let su0 = compose (irSub r) sub
            u <- unify (apply su0 ty, apply su0 (irType r))
            return (compose u su0, (n, r): done)

-- | 由 `def` 的签名算出「声明的单类型」：显式参数逐个进箭头，没标注的参数用新鲜变量
-- 占位（不算用户声明过的，后面不参与泛化校验）。返回该类型 + 签名与各参数标注里
-- 写下的变量集合（同一小写名在各处解析成同一个编号，所以共享是天然的）。
declaredMono :: Checker m => Decl -> m (Maybe (T', Set TypeVar))
declaredMono (Def _ _ Nothing _) = return Nothing
declaredMono (Def n ps (Just res) _) = do
    denv <- ask
    withNote ("in the signature of " <> tick n) $ do
        checkTypeCons denv res
        mapM_ (checkTypeCons denv) [t | ExplicitParam _ (Just t) <- ps]
    doms <- mapM (maybe fresh return) [mt | ExplicitParam _ mt <- ps]
    let wrote = S.unions (ftv res : [ftv t | ExplicitParam _ (Just t) <- ps])
    return (Just (foldr (\a acc -> TFunc a emptyEff acc) res doms, wrote))

-- | 签名里的箭头默认「effect 未知」而非「纯」：空行开成新的行变量，effect 仍由推断
-- 给出（DN-027）。写出 `{Console}` 之类的照旧当上界；显式要求「纯」目前没有语法。
openRows :: Checker m => T' -> m T'
openRows = \case
    TFunc a e b -> do
        x <- openRows a
        ex <- if S.null (effLabs e) && S.null (effVars e) then freshEff else return e
        TFunc x ex <$> openRows b
    TList t -> TList <$> openRows t
    TTuple ts -> TTuple <$> mapM openRows ts
    TApp h t -> typeApp <$> openRows h <*> openRows t
    TCon c ts -> TCon c <$> mapM openRows ts
    t -> return t

-- | 签名有没有被兑现：签名里写下的每个变量，推断结束后仍是一个变量、互不相同，
-- 且落在最终 scheme 的量化集里。否则函数体把某个签名变量钉死或合并了，而递归点已经
-- 按更一般的签名用它过——直接接受会不健全。
verifySignature :: Checker m => Set TypeVar -> T' -> S' -> m ()
verifySignature vs declTy sch = do
    st <- get
    let sub = effTypeSub st
        root v = case apply sub (TVar v) of TVar u -> Just u; _ -> Nothing
        roots = [(v, root v) | v <- S.toList vs]
        imgs = [u | (_, Just u) <- roots]
        ok = all isJust (map snd roots)
            && length (nub imgs) == length imgs
            && all (`S.member` sVars sch) imgs
        why
          | any (isNothing . snd) roots
              = "the body fixes one of its type variables to a concrete type"
          | length (nub imgs) < length imgs
              = "the body forces two type variables of the signature to be equal"
          | any (not . (`S.member` sVars sch)) imgs
              = "a type variable of the signature escapes into the surrounding scope"
          | otherwise = "the body is not as polymorphic as the signature"
    unless ok $ throwError $ Located Nothing (SignatureNotMet declTy sch why)

widenAnswer :: MonadState Counter m => T' -> m T'
widenAnswer = \case
    TFunc a e b -> freshEff >>= \ex -> TFunc a (unionEff e ex) <$> widenAnswer b
    t -> return t

-- 数值字面量落在 Int/Float 上时不需要字典：丢弃 want，把洞填成占位，
-- 定稿阶段按 span 类型改写成常量（也避免 prelude 自举时解析自身实例）。
constLitWant :: Wanted -> Bool
constLitWant w = wtdLit w && case wtdType w of
    TCon "Num" [TInt] -> True
    TCon "Num" [TFloat] -> True
    TCon "Fractional" [TFloat] -> True
    _ -> False

-- 字面量的具体类型没有实例时，仍报 NumericLitMismatch（保持文案）。
litWantFail :: Wanted -> Located TypeError -> Located TypeError
litWantFail w e@(Located sp err) = case (wtdLit w, err) of
    (True, ViaInstance t n inner) -> case litWantFail w (Located sp inner) of
        Located _ cause -> Located sp (ViaInstance t n cause)
    (True, NoImplicit _)       -> Located sp (NumericLitMismatch (litArg (wtdType w)))
    (True, AmbiguousImpType _) -> Located sp (NumericLitMismatch (litArg (wtdType w)))
    _ -> e
  where
    litArg (TCon _ [t]) = t
    litArg t = t

closeBinding :: Checker m => Bool -> Set Int -> TEnv -> T' -> [Wanted] -> E' -> Eff -> m (S', E')
closeBinding mono rigid outer ty wanted body now = do
    -- mono=True：MR 边界，所有未决字面量变量默认成 Int/Float；
    -- mono=False：有参 def，字面量变量随类型泛化，只默认歧义根。
    -- rigid：签名声明过的变量（DN-027）——默认化豁免、仍在本边界量化（DN-041）。
    defaultAllFlexIn mono (ftvTEnv outer `S.union` rigid) ty wanted
    closeBindingWithOpen mono rigid S.empty S.empty outer ty wanted body now

-- 柔性字的「根」：字面量变量经过统一可能指向另一个变量；
-- 根集合用于默认化与泛化排除（避免把字面量共享到的参数变量泛化掉）。
-- 整数与小数共用这个集合；默认成 Int 还是 Float 由 fracRootsOf 再区分。
flexRootsOf :: Counter -> S.Set Int
flexRootsOf st = S.fromList
    [ j | i <- S.toList (numFlex st `S.union` fracFlex st)
        , TVar j <- [apply (effTypeSub st) (TVar i)]
    ]

-- 小数字面量的根：默认化目标是 Float；与整数共享根时以 Float 优先
--（Int 可以无损进 Float，反过来不行）。
fracRootsOf :: Counter -> S.Set Int
fracRootsOf st = S.fromList
    [ j | i <- S.toList (fracFlex st)
        , TVar j <- [apply (effTypeSub st) (TVar i)]
    ]

-- 把 seeds 里仍未决的柔性根定下来。mono=True（MR：无参 def / 顶层表达式 /
-- do-let 绑定）默认全部未决根；mono=False（有参 def）只默认「不在 ty 里」的歧义根，
-- 其余留给泛化。目标类型：小数或 Fractional/Floating 约束 → Float，其余 → Int。
--
-- owned 是「归外层绑定所有」的变量：环境里出现过的，加上和它们共处同一个约束的。
-- 后者是必须的：字段投影生成行约束 `{f : v | r}`，r 在环境里而 v 不在，
-- 只看 ftvTEnv 会把 v 当成本边界的新变量默认掉 —— 于是实例体里一个 let
-- 就能把 `Floating (Dual a)` 钉成 `Floating (Dual Float)`。
defaultFlexSeeds :: Checker m => Bool -> [Wanted] -> S.Set Int -> S.Set Int -> S.Set Int -> m ()
defaultFlexSeeds mono ws tyVars owned seeds = do
    st <- get
    let sub = effTypeSub st
        resolve i = case apply sub (TVar i) of
            TVar j -> Just j
            _      -> Nothing
        -- 根的集合必须看「zonk 后的类型」：apply sub 可能把变量换成含别的变量的复合类型
        --（a ↦ [b]），只跟直接 var→var 链（resolve）会漏掉 b，把它误当歧义变量默认掉。
        rootOf t = ftv (apply sub t)
        tyRoots = S.unions (map rootOf [TVar i | i <- S.toList tyVars])
        wantVars = map rootOf (map wtdType ws)
        grow s =
            let s' = S.unions (s : [v | v <- wantVars, not (S.null (v `S.intersection` s))])
            in if s' == s then s else grow s'
        linked = grow (S.unions (map rootOf [TVar i | i <- S.toList owned]))
        -- 默认化由「数值类约束」驱动，而不是只认字面量柔性变量：
        -- 泛化后的字面量约束在调用点实例化成新鲜变量，也必须能默认。
        numCtx = S.fromList
            [ j | w <- ws
                , TCon cls [t] <- [apply sub (wtdType w)]
                , cls == "Num" || cls == "Fractional" || cls == "Floating"
                , TVar j <- [apply sub t]
            ]
        fracCtx = S.fromList
            [ j | w <- ws
                , TCon cls [t] <- [apply sub (wtdType w)]
                , cls == "Fractional" || cls == "Floating"
                , TVar j <- [apply sub t]
            ]
        pending = S.fromList
            [ j | i <- S.toList seeds
                , Just j <- [resolve i]
                , S.member j numCtx
                , S.notMember j linked
                , mono || not (S.member j tyRoots)
            ]
        target j = if S.member j fracCtx then TFloat else TInt
    unless (S.null pending) $
        modify (\c -> c { effTypeSub = M.union
            (M.fromList [(j, target j) | j <- S.toList pending]) (effTypeSub c) })

-- 柔性字面量检查 = 默认化（实例是否存在的问题留给定稿阶段报 NumericLitMismatch）。
-- exempt：签名声明变量（DN-041）——显式钉住的变量，即使与柔性变量共享根也不默认。
flexCheck :: Checker m => S.Set Int -> m ()
flexCheck = flexCheckChecked S.empty

flexCheckChecked :: Checker m => S.Set Int -> S.Set Int -> m ()
flexCheckChecked exempt = flexCheckAtWith Nothing exempt

flexCheckAt :: Checker m => Maybe Span -> S.Set Int -> m ()
flexCheckAt msp = flexCheckAtWith msp S.empty

flexCheckAtWith :: Checker m => Maybe Span -> S.Set Int -> S.Set Int -> m ()
flexCheckAtWith _msp exempt ids = do
    st <- get
    let flex = flexRootsOf st
        frac = fracRootsOf st
        exemptRoots = S.fromList
            [ j | i <- S.toList exempt, TVar j <- [apply (effTypeSub st) (TVar i)] ]
        pending = S.fromList
            [ j | i <- S.toList ids
                , TVar j <- [apply (effTypeSub st) (TVar i)]
                , S.member j ids
                , S.member j flex
                , S.notMember j exemptRoots
            ]
        target j = if S.member j frac then TFloat else TInt
    unless (S.null pending) $
        modify (\c -> c { effTypeSub = M.union
            (M.fromList [(j, target j) | j <- S.toList pending]) (effTypeSub c) })

-- 边界默认化。mono=True 是 MR 作用域（全默认），False 是可泛化的有参 def（只默认歧义根）。
-- owned 是「归外层绑定所有」的变量集，内层边界不得替外层把约束定死。
defaultAllFlexIn :: Checker m => Bool -> Set Int -> T' -> [Wanted] -> m ()
defaultAllFlexIn mono owned ty ws =
    defaultFlexSeeds mono ws (ftv ty) owned
        (S.unions (ftv ty : map (ftv . wtdType) ws))

-- 解隐式约束前：把约束里仍未定的字面量变量默认掉（否则 `show 5` 会歧义）。
defaultFlexInWanted :: Checker m => Bool -> Set Int -> T' -> [Wanted] -> m ()
defaultFlexInWanted mono owned ty ws =
    defaultFlexSeeds mono ws (ftv ty) owned
        (S.unions (map (ftv . wtdType) ws))

closeBindingWithOpen :: Checker m => Bool -> Set Int -> Set HoleId -> Set Int -> TEnv -> T' -> [Wanted] -> E' -> Eff -> m (S', E')
closeBindingWithOpen mono rigid open inherited outer ty0 wantedRaw body now = do
    initial <- get
    let provisional = freezeType initial ty0
        anchored = relationClosure initial $
            inputEffectVars provisional `S.union` ftvTEnv outer
        lvs = relationClosure initial $
            typeEffectVars provisional `S.union` effVars (resolveEff initial now)
    forM_ (S.toList (lvs `S.difference` anchored)) $ \v ->
        when (M.notMember v (effDefs initial)
            && S.null (effVars (resolveEff initial (Eff S.empty (S.singleton v))) `S.intersection` anchored)) $
            modify (\c -> c { effDefs = M.insert v emptyEff (effDefs c) })
    validateEffects
    let ownedVars = ftvTEnv outer `S.union` inherited
    -- rigid（签名声明变量）冻结默认化，但不算 ownedC（仍要泛化进 sVars）。
    defaultFlexInWanted mono (ownedVars `S.union` rigid) ty0 wantedRaw
    st <- get
    let ownedC = relationClosure st ownedVars
        wanted0 = map (applyWanted (effTypeSub st)) wantedRaw
        (constLitWs, wanted1raw) = partition constLitWant wanted0
        constSolved = [(wtdHole w, Var "$litConst") | w <- constLitWs]
    -- DN-040：约束求解工作列表（solve → zonk）。给定（具名隐式参数）保留进残差；
    -- 闭合目标 resolve，开放目标 无前提兑现（DN-028）/ 实例改进（DN-033），
    -- 迭代到不动点；残差换新后进入下面的泛化/隐藏参数分组。
    sr <- solveWanteds CloseBoundary outer wanted1raw
    stI <- get
    let instSolved = srSolved sr
        wanted1 = srResidual sr
        ty = freezeType stI ty0
        callNow = resolveEff stI now
        seedVars = S.unions [ftv ty, ftvEff callNow, S.unions (map (ftv . wtdType) wanted1)]
            `S.difference` ownedC
        genVars = relationClosure stI seedVars `S.difference` ownedC
        -- 声明变量（rigid）即便和字面量柔性变量共享根，也要留在泛化集里（DN-041）。
        rigidRoots = S.fromList
            [ j | i <- S.toList rigid, TVar j <- [apply (effTypeSub stI) (TVar i)] ]
        flexExcl = (if mono
            then numFlex stI `S.union` fracFlex stI `S.union` flexRootsOf stI
            else S.empty) `S.difference` rigidRoots

        concrete = not . deferWanted
        propagates w = ftv (wtdType w) `S.isSubsetOf` genVars

        concreteWs = filter concrete wanted1
        outwardWs = filter (not . concrete) wanted1
        badWs = filter (not . propagates) outwardWs

    case badWs of
        w: _ -> throwError $ Located (wtdSpan w)
            (AmbiguousImpType (wtdType w))
        [] -> return ()

    -- 工作列表里解不出的闭合目标 / 字面量错误：泛化检查之后按规范顺序报第一个。
    case srFailed sr of
        (w, err): _ -> throwError (litWantFail w err)
        [] -> return ()

    concreteSolutions <- forM concreteWs $ \w -> do
        candidate <- resolveWanted outer w `catchError` (throwError . litWantFail w)
        return (wtdBind w, wtdHole w, candidate)

    let grouped = nameGroups (groupWanted outwardWs)
        hidden = zipWith mkHidden [0 :: Int ..] grouped
        mkHidden i (pred', ws) =
            let bound = [n | w <- ws, Just n <- [wtdBind w]]
                primary = case bound of
                    n: _ -> n
                    [] -> "$implicit" <> pack (show i)
            in (pred', primary, filter (/= primary) bound, ws)
        hiddenSolutions =
            [(wtdHole w, Var pri) | (_, pri, _, ws) <- hidden, w <- ws]
        solved = M.fromList ([(h, c) | (_, h, c) <- concreteSolutions]
            <> hiddenSolutions <> constSolved <> instSolved)
        captured = [(n, c) | (Just n, _, c) <- concreteSolutions]

    -- 闭合字典能从本模块环境解析的，照旧当实现细节隐藏；解析不出来的
    --（例如 Int 上的 Fractional）说明必须由调用方自备，别把 def 类型
    -- 显示成无约束的纯函数——`:t` 会露出来，回显也必须一致。
    predicates <- forM hidden $ \(pred', _, _, ws) -> do
        let t = predType pred'
        if isClosedType t && not (null ws)
            then do
                ok <- (resolveWanted outer (head ws) >> pure True)
                          `catchError` \_ -> pure False
                return $ if ok then pred' else case pred' of
                    -- 保留生成的名字（与 :t 的显示一致），但改成命名槽 → 类型里可见。
                    AutoImplicit n t' -> NameImplicit n t'
                    p                 -> p
            else return pred'

    body' <- case fillHoles (M.union solved (M.fromList [(h, ImpHole h) | h <- S.toList open])) body of
        Left h  -> throwError $ case [w | w <- concreteWs, wtdHole w == h] of
            w: _ -> Located (wtdSpan w) (EscapedImpHole h)
            [] -> Located Nothing (EscapedImpHole h)
        Right e -> return e

    let bodyB = foldr (\(n, c) b -> App (Lambda n b) c) body' captured
        aliasOne (_, pri, aliases, _) b = foldr (\x acc -> Let x (Var pri) acc) b aliases
        body'' = foldr (Lambda . (\(_, n, _, _) -> n)) (foldr aliasOne bodyB hidden) hidden
        relations = relevantRelations stI genVars
        needed = S.unions [ftv ty, ftvPreds predicates, ftvEff callNow,
            S.unions [ftvEff a `S.union` ftvEff b | (a, b) <- relations]]
            `S.difference` (ownedC `S.union` flexExcl)
        scheme = (Forall needed predicates ty)
            { sDictCall = if null hidden then emptyEff else callNow
            , sEffCs    = relations
            , sInitEff  = if null hidden then callNow else emptyEff
            }
    return (scheme, body'')

inferDeclBodyPrepared :: Checker m => TEnv -> IEnv -> [Param] -> E' -> m InferRes
inferDeclBodyPrepared env ienv params body = go env params
    where
        go current = \case
            [] -> inferExpr current ienv body

            (ExplicitParam n mty : rest) -> do
                a <- fresh
                -- 有标注 `(n :: T)`：先把参数类型变量钉到 T，再推断 body，
                -- 于是 body 里的字段访问看到的是具体类型（走单态解析），
                -- 整个 def 也就不会泛化成「任何带该字段的类型」。
                u0 <- case mty of
                    Nothing -> return M.empty
                    Just ty -> do
                        denv <- ask
                        checkTypeCons denv ty
                        unify (a, ty)
                r <- go (applyTEnv u0 (M.insert n (Forall S.empty [] a) current)) rest
                let r' = applyInfer u0 r
                return r'
                    { irType = TFunc (apply (irSub r') a) (irNow r') (irType r')
                    , irExpr = Lambda n (irExpr r')
                    , irNow  = emptyEff
                    }
            (ImplicitParam n annotation : rest) -> do
                denv <- ask
                checkAbilityType denv annotation
                r <- go (M.insert n (Forall S.empty [] annotation) current) rest
                if not (S.member n (freeVars (irExpr r))) then return r
                else do
                    h <- freshHole
                    return r { irWanted = Wanted
                        { wtdHole = h
                        , wtdType = annotation
                        , wtdScope = ienv
                        , wtdSpan = bodySpan body
                        , wtdBind = Just n
                        , wtdName = Just n
                        , wtdSearch = Just n
                        , wtdLit = False
                        } : irWanted r
                    }

rigidEscapes :: Set Text -> T' -> Bool
rigidEscapes names = go
    where
        go = \case
            TApp h t -> go h || go t
            TCon n ts -> S.member n names || any go ts
            TFunc a e b -> go a || go b || any (any (any go)) (M.elems (effParams e))
            TList t -> go t
            TTuple ts -> any go ts
            _ -> False
