{-# LANGUAGE LambdaCase, OverloadedStrings #-}
module Interp.Pretty where

import Interp.Types

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Map as M
import qualified Data.Set as S

import Data.Text (Text, pack)
import Data.List (sortOn, find)
import Text.Megaparsec (SourcePos (sourceName), unPos, sourceLine, sourceColumn)

import Interp.TypeCheck.Declarations (ctorSchemes)

prettyBOpr :: Opr -> Text
prettyBOpr opr = maybe "?" fst (find ((== opr) . snd) opTable)

debugE' :: E' -> Text
debugE' = \case
    Impossible Nothing -> "impossible"
    Impossible (Just m) -> "impossible " <> pack (show m)
    ILit n -> pack (show n)
    FLit d _ _ -> pack (show d)
    NLit _ n -> pack (show n)
    RLit _ d _ _ -> pack (show d)
    BLit b -> pack (show b)
    SLit s -> quoted s
    Var t -> t
    ListLit es -> "[" <> T.intercalate ", " (fmap debugE' es) <> "]"
    TupleLit es -> "(" <> T.intercalate ", " (fmap debugE' es) <> ")"
    BOpr op e1 e2 -> "(" <> T.unwords [debugE' e1, prettyBOpr op, debugE' e2] <> ")"
    Let t e1 e2 -> T.unwords ["(Let", t, "=", debugE' e1, "in", debugE' e2] <> ")"
    StrictLet t a b -> "(do " <> t <> " = " <> debugE' a <> "; " <> debugE' b <> ")"
    Handle b n _ _ _ _ -> "(handle " <> n <> " in " <> debugE' b <> " with ...)"
    DictCall h as ds -> "(DictCall " <> debugE' h <> " " <> T.unwords (map debugE' as) <>
        "@{" <> T.intercalate ", " [daName d <> "=" <> debugE' (daExpr d) | d <- ds] <> "})"
    If eb e1 e2 -> T.unwords ["(If", debugE' eb, "then", debugE' e1, "else", debugE' e2] <> ")"
    Lambda t e -> T.concat ["(\\", t, " -> ", debugE' e, ")"]
    App e1 e2 -> "(App " <> T.unwords [debugE' e1, debugE' e2] <> ")"
    Match e arms -> T.unwords ["(Match", debugE' e, "with"] <> " " 
        <> T.intercalate " | " [prettyP p <> " -> " <> debugE' b | (p, b) <- arms] <> ")"
    AnnT e _ -> "(" <> debugE' e <> " :: ..."
    At _ e -> debugE' e
    ImpHole h -> "<implicit-hole:" <> pack (show h) <> ">"

prettyV' :: V' -> Text
prettyV' = \case
    VInt n -> pack $ show n
    VFloat d -> pack $ show d
    VBool b -> if b then "true" else "false"
    VStr s -> quoted s
    VList vs -> "[" <> T.intercalate ", " (fmap prettyV' vs) <> "]"
    VTuple vs -> "(" <> T.intercalate ", " (fmap prettyV' vs) <> ")"
    VClosure t _ _ -> T.unwords ["<closure", t, "::", "...>"]
    VPrim n _ args -> primLike n args
    VCtor n _ args -> primLike n args
    VOperation n o -> "<operation " <> n <> "." <> o <> ">"
    VResume _ _ -> "<resume>"
    where
        primLike :: Text -> [V'] -> Text
        primLike n = \case
            [] -> n
            args -> "(" <> T.unwords (n: map prettyV' args) <> ")"

prettyEvalError :: EvalError -> Text
prettyEvalError = \case
    Unreachable Nothing -> "Reached a branch marked impossible."
    Unreachable (Just m) -> "Reached a branch marked impossible: " <> m <> "."
    UnboundVariable t -> t <> " is an unbound variable."
    OprArgIsNotNum op v -> T.unwords [prettyBOpr op, "expects a number but gets", prettyV' v] <> "."
    IsNotFunction v -> prettyV' v <> " is not a function."
    DividedByZero _ -> "Divided by zero."
    DividedByZeroF _ -> "Divided by zero."
    NotAFiniteFloat d -> "Float value is not finite: " <> pack (show d) <> "."
    NegativeExponent i -> "Negative exponent at " <> pack (show i) <> "."
    IfNeedsBool v -> "Expected Bool in if expression but get " <> prettyV' v <> "."
    RecursionLimited n -> "Recursion Limited " <> pack (show n) <> "."
    RecursiveVarDef t -> t <> " is defined recursively as a value."
    NonExhaustiveMatch v -> "Pattern match is not exhaustive: no arm matches " <> prettyV' v <> "."
    ConsNeedsList v -> "cons expects a list as its second argument but gets " <> prettyV' v <> "."
    OprArgIsNotComparable v1 v2 -> T.unwords [prettyV' v1, "and", prettyV' v2, "are not comparable"] <> "."
    NotACodepoint i -> "Not a Unicode code point: " <> pack (show i) <> "."
    PrimArgMismatch p args ->
        "`" <> p <> "` does not accept " <> T.intercalate ", " (fmap prettyV' args) <> "."
    NoSuchField f v -> "`" <> f <> "` is not a field of " <> prettyV' v <> "."
    UnelaboratedDictCall -> "Internal Error: dictionary call reached the evaluator."
    UnhandledEff n o -> "Unhandled effect operation: " <> n <> "." <> o
    ResumeAlreadyUsed _ -> "A continuation may be resumed at most once."

printT' :: T' -> Text
printT' = renderType (("a" <>) . pack . show) (("e" <>) . pack . show)

renderType :: (Int -> Text) -> (Int -> Text) -> T' -> Text
renderType tv ev = go False
    where
        go :: Bool -> T' -> Text
        go needParen = \case
            TInt -> "Int"
            TBool -> "Bool"
            TString -> "String"
            TFloat -> "Float"
            TList tp -> "[" <> go False tp <> "]"
            TTuple tps -> "(" <> T.intercalate ", " (fmap (go False) tps) <> ")"
            TVar i -> tv i
            t@TFunc {} -> parenIf needParen (arrowSpine t)
            TApp h t -> parenIf needParen (go False h <> " " <> go True t)
            TCon n x
                | Just f <- T.stripPrefix "$get_" n, [rho, alpha] <- x ->
                    parenIf needParen ("{" <> f <> " : " <> go False alpha <> " | " <> go False rho <> "}")
                | Just f <- T.stripPrefix "$set_" n, [rho, alpha] <- x ->
                    parenIf needParen ("{" <> f <> " := " <> go False alpha <> " | " <> go False rho <> "}")
                | otherwise -> case x of
                    [] -> shortName n
                    args -> parenIf needParen (T.unwords (shortName n: fmap (go True) args))

        -- 右嵌套箭头链扁平化成 `a -> b -> c`（本文件外的调用全都经过这里）。
        arrowSpine :: T' -> Text
        arrowSpine = \case
            TFunc a e b ->
                (case a of
                    t@TFunc {} -> go True t
                    _          -> go False a)
                <> " ->"
                <> (if e == emptyEff then " " else " " <> renderEffect (go False) ev e <> " ")
                <> arrowSpine b
            t -> go False t

        parenIf :: Bool -> Text -> Text
        parenIf b t = if b then "(" <> t <> ")" else t

-- | 显示层短名：`Data.Set.Set` → `Set`。内部合成名（`$` 前缀）原样保留。
shortName :: Text -> Text
shortName n
    | Just i <- T.stripPrefix "$method@" n = "rigid" <> snd (T.breakOnEnd ":" i)
    | "$" `T.isPrefixOf` n = n
    | otherwise = case T.splitOn "." n of
        []     -> n
        [_]    -> n
        segs   -> last segs
                

prettyT' :: T' -> Text
prettyT' = printT' . normalizeT

-- Stable checker categories. Context notes never change the primary code.
diagnosticCode :: TypeError -> Text
diagnosticCode = \case
    ViaInstance _ _ e -> diagnosticCode e
    WithNote _ e -> diagnosticCode e
    CalleeNote _ _ e -> diagnosticCode e
    TypeMismatch {} -> "E0102"
    NumericLitMismatch {} -> "E0103"
    UnboundVar {} -> "E0104"
    KindError {} -> "E0201"
    TypeCtorArityMisMatch {} -> "E0202"
    UnknownTypeCtor {} -> "E0203"
    NoImplicit {} -> "E0301"
    AmbiguousImp {} -> "E0302"
    AmbiguousImpType {} -> "E0303"
    UnknownDictArg {} -> "E0304"
    DuplicateDictArg {} -> "E0305"
    AmbiguousDictArg {} -> "E0306"
    DictArgMismatch {} -> "E0307"
    ImpResolutionCycle {} -> "E0308"
    ImpResolutionDepth {} -> "E0309"
    NotAnAbility {} -> "E0310"
    InvalidImpCandidate {} -> "E0311"
    DictInterfaceUnavailable -> "E0312"
    ImpCandidateHasContext {} -> "E0313"
    DictConstrainDidNotConverge -> "E0314"
    EffMismatch {} -> "E0401"
    EffUndetermined {} -> "E0402"
    UnknownEff {} -> "E0403"
    HandleError {} -> "E0404"
    DuplicateEff {} -> "E0405"
    NonExhaustivePat {} -> "E0601"
    DuplicatePatVar {} -> "E0602"
    _ -> "E0100"

prettyTypeError :: TypeError -> Text
prettyTypeError = \case
    UnboundVar t -> T.unwords [t, "is an unbound variable."]
    TypeMismatch t1 t2 -> case normalizeTs [t1, t2] of
        [a, b] -> T.unwords ["Type mismatch: expected", printT' b, "but got", printT' a] <> "."
            <> stringListNote a b
        _ -> "Type mismatch."
    NumericLitMismatch t -> "Type mismatch: a numeric literal cannot have type " <> prettyT' t
        <> ".\n  note: this literal's type was fixed by another use; all uses must agree on one numeric type."
    DuplicateDef tx -> "Duplicated definition: " <> tx <> "."
    OccurCheck -> "Occurs check failed."
    DuplicatePatVar x -> "The variable " <> x <> " is bound more than once in the same pattern."
    NonExhaustivePat t -> "Patterns are not exhaustive for type " <> prettyT' t <> "."
    UnknownCtor t -> "Unknown constructor: " <> t <> "."
    CtorArityMisMatch c n m -> 
        T.unwords ["Constructor", c, "expects", pack (show n), "argument(s) but the pattern has", pack (show m)] <> "."
    DuplicateCtor c -> "Duplicate constructor: " <> c <> "."
    DuplicateData d -> "Duplicate data declaration: " <> d <> "."
    UnknownTypeCtor t
        | Just f <- T.stripPrefix "$get_" t ->
            "No record type in scope has a field `" <> f <> "`, so it cannot be read polymorphically."
        | Just f <- T.stripPrefix "$set_" t ->
            "No record type in scope has a field `" <> f <> "`, so it cannot be updated polymorphically."
        | otherwise -> "Unknown type: " <> t <> "."
    TypeCtorArityMisMatch t n m -> 
        T.unwords ["Type", t, "expects", pack (show n), "argument(s) but got", pack (show m)] <> "."
    SignatureNotMet decl sch why -> case normalizeTs [decl, sType sch] of
        [d, i] -> "The signature is more general than the body allows: "
            <> printT' d <> ", but the body has " <> printT' i <> ".\n"
            <> "  note: " <> why <> " - a signature is checked against the body, not assumed by it."
        _ -> "The signature is more general than the body allows."
    CalleeNote n sch e ->
        prettyTypeError e <> "\n  note: " <> tick n <> " is bound here with type " <> prettyS' sch <> "."
    WithNote nt e -> prettyTypeError e <> "\n" <> T.unlines (map ("  " <>) (T.lines nt))
    CalleeNotChecked n ->
        tick n <> " has no type because its definition did not check, so this "
            <> "expression was not checked either."
    ViaInstance t n e -> prettyTypeError e <> "\n  required by " <> prettyT' t <> " via " <> tick n
    NoImplicit t ->
        "No implicit value of type " <> prettyT' t <> " is available."
    AmbiguousImp t names ->
        "More than one implicit value matches " <> prettyT' t <> ": "
        <> T.intercalate ", " (map tick names) <> "."
    AmbiguousImpType t ->
        "Cannot determine the type required by implicit parameter "
        <> prettyT' t <> ".\n"
        <> "  note: implicit search does not choose ordinary type variables."
    ImpCandidateHasContext n sch ->
        tick n <> " cannot be an implicit candidate because it still requires "
        <> prettyS' sch <> "."
    EscapedImpHole h ->
        "Internal error: unresolved implicit hole " <> pack (show h) <> "."
    UnknownDictArg n avail -> "Unknown dictionary argument " <> tick n <> ". Available arguments: "
        <> T.intercalate ", " (map tick avail) <> "."
    DuplicateDictArg n -> "Duplicate dictionary argument " <> tick n <> "."
    AmbiguousDictArg n -> "Dictionary argument " <> tick n <> " has multiple interface slots."
    DictArgMismatch n act e res -> 
        "Dictionary argument " <> tick n <> " has type " <> prettyT' act 
        <> ", but expected " <> prettyT' e <> ".\n" <> prettyTypeError res
    DictInterfaceUnavailable -> "This call head has no named dictionary interface; bind a function with a known scheme first."
    DictConstrainDidNotConverge -> "Recursive dictionary constraints did not converge within 64 rounds."
    EffMismatch actual allowed -> "Effect mismatch: requires " <> prettyEff actual <> ", allowed " <> prettyEff allowed
    EffUndetermined actual allowed -> "Cannot determine effect constraint: " <> prettyEff actual <> " <= " <> prettyEff allowed
    InvalidImpCandidate n reason ->
        tick n <> " cannot be an implicit candidate: " <> reason <> "."
    ImpResolutionCycle path ->
        "Implicit resolution cycle: " <> T.intercalate " -> " (map prettyT' path) <> "."
    ImpResolutionDepth path ->
        "Implicit resolution exceeded 64 steps: " <> T.intercalate " -> " (map prettyT' path) <> "."
    NotAnAbility t -> "Implicit parameters and candidates require an ability type, but got " <> prettyT' t <> "."
    UnknownEff n -> "Unknown effect " <> tick n <> ". " <>
        if T.any (== '.') n then "Check the imported module and effect name."
        else "Declare it with `effect " <> n <> ";`."
    DuplicateEff n -> "Duplicate effect declaration " <> tick n <> "."
    DeclRoleChanged n -> "Cannot change " <> tick n <> " between data and ability in a live scope."
    HandleError msg -> "Handler/effect error: " <> msg
    FieldError msg -> "Field error: " <> msg
    KindError msg -> "Kind error: " <> msg
    InstanceFixpointNotConverged names ->
        "Implicit instances and definitions did not reach a stable interface within the round budget"
        <> (if null names then "" else
            " (still changing: " <> T.intercalate ", " (map tick names) <> ")") <> "."


-- | String 在本语言里是不透明类型（不是 [Char]）。这类错配写代码时很常见，
-- 单独补一句解释，免得看着像类型系统算错了。
stringListNote :: T' -> T' -> Text
stringListNote a b
    | isStringVsList a b || isStringVsList b a =
        "\n  note: String is an opaque type here, not [Char]; list functions do not apply to it."
    | otherwise = ""
  where
    isStringVsList TString TList {} = True
    isStringVsList _ _ = False

prettyS' :: S' -> Text
prettyS' sch@(Forall vars preds ty) =
    let ordered = dedup (concatMap (varOrder . predType) preds <> varOrder ty)
        eVars = effVarOrder ty 
            <> S.toAscList (effVars (sDictCall sch)) 
            <> concat [S.toAscList (effVars a) <> S.toAscList (effVars b) | (a, b) <- sEffCs sch]
        normalVars = vars `S.difference` S.fromList eVars
        bOrd = filter (`S.member` normalVars) ordered
            <> filter (`notElem` ordered) (S.toList normalVars)
        ren = M.fromList (zip bOrd [0..] <> zip (dedup eVars) [0..])
        boundEffs = filter (`S.member` vars) (dedup eVars)
        quantified = ["a" <> pack (show i) | i <- [0..length bOrd - 1]] 
            <> ["e" <> pack (show (M.findWithDefault i i ren)) | i <- boundEffs]
        varsText = if null quantified then "" else "Forall " <> T.unwords quantified <> ". "
        -- 自动命名的闭合字典（如 {num0 :: Num Int}）只是实现细节：调用点会自动补，
        -- 显示层隐藏它们，避免每个用算术的 def 都泄漏参数。显式命名槽仍然显示。
        predsShown = filter keepPred preds
        keepPred (AutoImplicit _ t) = not (null (varOrder t))
        keepPred _                  = True
        predsText = case predsShown of
            [] -> ""
            _  -> "{" <> T.intercalate ", "
                    [
                    case p of 
                        Implicit t -> printT' (renumberT ren t)
                        NameImplicit n t -> predText n (renumberT ren t)
                        -- 自动生成的字典名（container0/num0/…）是实现细节：调用点自动补，
                        -- 用户也无从引用，显示层不再露名字，只留约束本身。
                        AutoImplicit _ t -> printT' (renumberT ren t)
                    | p <- predsShown
                    ]
                <> "} => "
    in varsText <> predsText <> printT' (renumberT ren ty) <> constraintsText
    where
        -- 合成的字段约束（getter/setter ability）用记录行记法显示，隐去自动生成的字典名。
        predText n t = case t of
            TCon nm [_, _] | "$get_" `T.isPrefixOf` nm || "$set_" `T.isPrefixOf` nm -> printT' t
            _ -> n <> " :: " <> printT' t
        renEff e = 
            let varsInOrder = dedup 
                    (  effVarOrder ty 
                    <> S.toAscList (effVars (sDictCall sch))
                    <> concat [S.toAscList (effVars a) <> S.toAscList (effVars b) | (a, b) <- sEffCs sch]
                    )
                mapping = M.fromList (zip varsInOrder [0..])
            in e { effVars = S.map (\v -> M.findWithDefault v v mapping) (effVars e) }
        constraintsText = if null (sEffCs sch) then "" 
            else " where effects " <> T.intercalate ", " 
                [prettyEff (renEff a) <> " = " <> prettyEff (renEff b) | (a, b) <- sEffCs sch]

fieldNames :: DataDecl -> Text -> Text
fieldNames d c = case sortOn (snd . snd)
        [(f, ci) | (f, ci@(c', _)) <- M.toList (dFields d), c' == c] of
    [] -> ""
    fs -> " {" <> T.intercalate ", " (map fst fs) <> "}"

prettyP :: P' -> Text
prettyP = \case
    PAt _ p -> prettyP p
    PVar x -> x
    PWild -> "_"
    PInt n -> pack $ show n
    PBool b ->  if b then "true" else "false"
    PStr s -> quoted s
    PNil -> "[]"
    PCons h t -> prettyP h <> " : " <> prettyP t
    PTuple ps -> "(" <> T.intercalate ", " (map prettyP ps) <> ")"
    PCtor c l -> if null l then c else "(" <> T.unwords (c: map prettyP l) <> ")"

prettyEvalErrorWith :: BatchName -> Text -> Located EvalError -> Text
prettyEvalErrorWith = renderLocated prettyEvalError

prettyTypeErrorWith :: BatchName -> Text -> Located TypeError -> Text
prettyTypeErrorWith = renderLocated prettyTypeError

---

lineAt :: Text -> Int -> Text
lineAt src n = case drop (n - 1) (T.lines src) of
    []     -> ""
    (l: _) -> T.stripEnd l

renderLocated :: (a -> Text) -> BatchName -> Text -> Located a -> Text
renderLocated f batchName tx (Located msp err) = case msp of
    Nothing -> f err
    Just sp@(Span n _)
        | sourceName n /= T.unpack batchName -> f err
        | T.null line || col > T.length line + 1 -> f err 
        | otherwise -> T.intercalate "\n" 
            [ numTxt <> " | " <> line
            , gutter <> " | " <> T.replicate (col - 1) " " <> "^"
            , f err
            ]
        where
            ln, col :: Int
            (ln, col) = spanStart sp
            
            line, numTxt, gutter :: Text
            line = lineAt tx ln
            numTxt = T.pack (show ln)
            gutter = T.replicate (T.length numTxt) " "

printBatch :: Text -> BatchName -> [(Int, Statement)] -> M.Map Int StmtTy -> M.Map Int (Either (Located EvalError) V') -> [(Int, Text)] -> IO ()
printBatch src bn lprs tps vals perr = 
    mapM_ (TIO.putStr . snd) . sortOn fst $
        [(ln, renderStmt ln i st) | (i, (ln, st)) <- zip [0..] lprs] <>
        [(i, T.pack (show i) <> ": Parse Error:\n" <> msg <> "\n") | (i, msg) <- perr]

    where
        renderStmt :: Show a => a -> Int -> Statement -> Text
        renderStmt ln i st = T.pack (show ln) <> ": " <> case st of
            StmtImp (Def n _ _ _) -> implicitDef n i
            StmtDef (Def n _ _ _) -> case M.lookup i tps of
                Just (TyDef _ sch) -> "def " <> n <> " : " <> prettyS' sch <> "\n"
                Just (TyDefFailed terr) -> "Type Error:\n" <> prettyTypeErrorWith src bn terr <> "\n"
                Just (TyDefSkipped []) -> "Not checked.\n"
                Just (TyDefSkipped ds) -> "Not checked: " <> T.intercalate ", " (map tick ds)
                    <> " did not type check.\n"
                Just (TyExpr _) -> ""
                Nothing -> ""
            StmtExpr _ -> case (M.lookup i tps, M.lookup i vals) of
                (Just (TyExpr (Left terr)), _) -> "Type Error:\n" <> prettyTypeErrorWith src bn terr <> "\n"
                (Just (TyExpr (Right tp)), Just (Left eerr)) -> "Type : " <> prettyT' tp <> "\n" <>
                    "Eval Error:\n" <> prettyEvalErrorWith src bn eerr <> "\n"
                (Just (TyExpr (Right tp)), Just (Right v)) -> "Type : " <> prettyT' tp <> "\n" <> "Value: " <> prettyV' v <> "\n"
                (Just (TyExpr (Right _)), Nothing) -> "Not evaluared: this batch has a definition that did not check.\n"
                _ -> ""
            StmtData d -> "data " <> T.unwords (dName d : dParams d) <> "\n"
                <> T.concat [ "  " <> c <> fieldNames d c <> " : "
                              <> (\(Forall _ _ t) -> prettyT' t) sch <> "\n"
                            | (c, sch) <- M.toAscList (ctorSchemes d) ]
            StmtAbility d -> "ability " <> T.unwords (dName d: dParams d) <> "\n"
                <> T.concat [ "  " <> c <> fieldNames d c <> " : "
                              <> abilityConstructor d c sch <> "\n"
                            | (c, sch) <- M.toAscList (ctorSchemes d) ]
            StmtEff n -> "effect " <> n <>"\n"
            StmtOperations d -> "effect " <> edName d <> " " <> T.unwords (edParams d) <> "\n"
            StmtType n ps t -> "type " <> T.unwords (n : ps) <> " = " <> prettyT' t <> "\n"
            StmtInfix n fx -> fixityTxt n fx <> "\n"

        abilityConstructor d c (Forall _ _ ty) = case lookup c (dCtors d) of
            Just args | any (any (< 0) . varOrder) args ->
                let arity = length (dParams d)
                    render t =
                        let vs = dedup (filter (< 0) (varOrder t))
                            ren = M.fromList (zip vs [arity..])
                            names = T.unwords [printT' (TVar (ren M.! v)) | v <- vs]
                            body = printT' (renumberT ren t)
                        in if null vs then "(" <> body <> ")"
                           else "(forall " <> names <> ". " <> body <> ")"
                in T.intercalate " -> " (map render args ++
                    [printT' (TCon (dName d) (map TVar [0..arity-1]))])
            _ -> prettyT' ty

        implicitDef :: Text -> Int -> Text
        implicitDef n i = "implicit def " <> n <> case M.lookup i tps of
            Just (TyDef _ sch) -> " : " <> prettyS' sch <> "\n"
            Just (TyDefFailed terr) -> " : Type Error:\n" <> prettyTypeErrorWith src bn terr <> "\n"
            Just (TyDefSkipped []) -> " : Not checked.\n"
            Just (TyDefSkipped ds) -> " Not checked: " <> T.intercalate ", " (map tick ds) <> "did not type check.\n"
            _ -> "\n"

renumberT :: M.Map TypeVar TypeVar -> T' -> T'
renumberT m = go
    where
        go :: T' -> T'
        go = \case
            TInt -> TInt
            TBool -> TBool
            TFloat -> TFloat
            TList t -> TList (go t)
            TTuple ts -> TTuple (fmap go ts)
            TFunc g e r -> TFunc (go g) (e {effVars = S.map (\i -> M.findWithDefault i i m) (effVars e)
                , effParams = M.map (map (map go)) (effParams e)
                , effExclusions = M.fromList [(M.findWithDefault i i m, ns) | (i, ns) <- M.toList (effExclusions e)]
                }) (go r)
            TVar i -> TVar (M.findWithDefault i i m)
            TString -> TString
            TApp h t -> typeApp (go h) (go t)
            TCon n args -> TCon n (fmap go args)

varOrder :: T' -> [TypeVar]
varOrder = \case
    TInt -> []
    TBool -> [] 
    TString -> []
    TFloat -> []
    TVar i -> [i]
    TList t -> varOrder t
    TTuple ts -> concatMap varOrder ts
    TFunc g e r -> varOrder g <> concatMap varOrder (concat (concat (M.elems (effParams e)))) <> varOrder r
    TApp h t -> varOrder h <> varOrder t
    TCon _ args -> concatMap varOrder args

normalizeT :: T' -> T'
normalizeT t = renumberT (M.fromList (zip (dedup (varOrder t)) [0..] <> zip (dedup (effVarOrder t)) [0..])) t

normalizeTs :: [T'] -> [T']
normalizeTs ts = fmap (renumberT $ M.fromList (zip (dedup (concatMap varOrder ts)) [0..])) ts

dedup :: Eq a => [a] -> [a]
dedup [] = []
dedup (x: xs) = x: dedup (filter (/= x) xs)

fixityTxt :: Text -> Fixity -> Text
fixityTxt n (Fixity lev a) = kw a <> " " <> T.pack (show lev) <> " " <> n <> ";"
    where
        kw :: Assoc -> Text
        kw = \case
            AssocL -> "infixl"
            AssocR -> "infixr"
            AssocN -> "infix"

quoted :: Text -> Text
quoted s = "\"" <> escape s <> "\""

escape :: Text -> Text
escape = T.concatMap esc
    where
        esc :: Char -> Text
        esc c = case c of
            '"'  -> "\\\""
            '\\' -> "\\\\"
            '\n' -> "\\n"
            '\t' -> "\\t"
            '\r' -> "\\r"
            _ | c < ' ' || c > '~' -> "\\u" <> hex4 (fromEnum c)
              | otherwise -> T.singleton c

hex4 :: Int -> Text
hex4 n = T.justifyRight 4 '0' (T.pack (digits n))
    where
        digits :: Int -> String
        digits 0 = "0"
        digits k = reverse (go k)

        go :: Int -> String
        go 0 = []
        go k = "0123456789ABCDEF" !! (k `mod` 16) : go (k `div` 16)

prettyEff :: Eff -> Text
prettyEff = renderEffect printT' (("e" <>) . pack . show)

renderEffect :: (T' -> Text) -> (Int -> Text) -> Eff -> Text
renderEffect render ev e = "{" <> T.intercalate ", " (concatMap label (S.toAscList (effLabs e)) <>
    [ev i <> excluded i | i <- S.toAscList (effVars e)]) <> "}"
    where
        -- 同名 effect 可以有多个实例（保守 A）：逐条打出来，别只打第一条。
        label n = case M.lookup n (effParams e) of
            Just (xs@(_: _)) -> [shortName n <> " " <> T.unwords (map render ts) | ts <- xs]
            _ -> [shortName n]
        excluded i = case M.lookup i (effExclusions e) of
            Just ns | not (S.null ns) -> " \\ " <> T.intercalate "," (S.toAscList ns)
            _ -> ""

effVarOrder :: T' -> [Int]
effVarOrder = \case
    TFunc a e b -> effVarOrder a <> S.toAscList (effVars e) <> effVarOrder b
    TList t -> effVarOrder t
    TTuple ts -> concatMap effVarOrder ts
    TApp h t -> effVarOrder h <> effVarOrder t
    TCon _ ts -> concatMap effVarOrder ts
    _ -> []

errLine :: Located TypeError -> Int
errLine = \case
    Located (Just sp) _ -> fst (spanStart sp)
    _ -> 1

spanStart :: Span -> (Int, Int)
spanStart (Span s _) = (unPos (sourceLine s), unPos (sourceColumn s))

spanEnd :: Span -> (Int, Int)
spanEnd (Span _ e) = (unPos (sourceLine e), unPos (sourceColumn e))

tick :: Text -> Text
tick n = "`" <> n <> "`"
prettyKind :: Kind -> Text
prettyKind Star = "Type"
prettyKind (KVar _) = "_"
prettyKind (KArr a b) = domain <> " -> " <> prettyKind b
  where domain = case a of
            KArr {} -> "(" <> prettyKind a <> ")"
            _ -> prettyKind a

-- Rendering is a projection of a single scheme. Slot names and the kind of
-- each binder must survive formatting; never parse a rendered type in the IDE.
data SchemeView = SchemeView
    { compact :: Text
    , detailed :: Text
    , slots :: [(Text, Text, Bool)]
    }

schemeView :: S' -> SchemeView
schemeView sch = SchemeView (signature False) (signature True) parameters
  where
    ty = sType sch
    ps = sPreds sch
    rows = sDictCall sch : sInitEff sch : concat [[a,b] | (a,b) <- sEffCs sch]
    ts = ty : map predType ps ++ concatMap (concat . concat . M.elems . effParams) rows
    vs = dedup (concatMap varOrder ts)
    es = dedup (concatMap effVarOrder ts ++ concatMap (S.toAscList . effVars) rows)
    heads = S.fromList (concatMap constructors ts)
    constructors (TApp (TVar v) x) = v : constructors x
    constructors (TApp h x) = constructors h ++ constructors x
    constructors (TList x) = constructors x
    constructors (TCon _ xs) = concatMap constructors xs
    constructors (TTuple xs) = concatMap constructors xs
    constructors (TFunc a _ b) = constructors a ++ constructors b
    constructors _ = []
    family alphabet = [T.singleton c <> (if i == 0 then "" else pack (show i))
                      | i <- [0 :: Int ..], c <- alphabet]
    names = M.fromList (zip (filter (`S.member` heads) vs) (family "fgh") ++
                        zip (filter (`S.notMember` heads) vs) (family "abcdijklmnpqrstuvwxyz"))
    effects = M.fromList (zip es (family "e"))
    tv v = M.findWithDefault ("a" <> pack (show v)) v names
    ev v = M.findWithDefault ("e" <> pack (show v)) v effects
    render = renderType tv ev
    effect = renderEffect render ev
    forallOf [] = ""
    forallOf xs = "forall " <> T.unwords xs <> ". "
    quant = forallOf (map tv (sortOn (`S.notMember` heads) (filter (>= 0) vs)) ++ map ev es)
    -- Only ability constructors carry field-local (negative) variables.
    body t | any (< 0) (varOrder t), TFunc a _ b <- t =
        let local = filter (< 0) (dedup (varOrder a))
        in "(" <> forallOf (map tv local) <> render a <> ") -> " <> body b
    body t = render t
    parameters = [(n,render (predType p),auto p) | p <- ps, Just n <- [predName p],
                  not ("$" `T.isPrefixOf` n)]
    auto AutoImplicit {} = True
    auto _ = False
    constraint full p = case predName p of
        Just n | (full || not (auto p)), not ("$" `T.isPrefixOf` n) ->
            n <> " :: " <> render (predType p)
        _ -> render (predType p)
    context full = case [constraint full p | p <- ps, full || not (auto p) ||
                                                      not (null (varOrder (predType p)))] of
        [] -> ""
        xs -> "{" <> T.intercalate ", " xs <> "} => "
    suffix = case sEffCs sch of
        [] -> ""
        cs -> " where effects " <> T.intercalate ", " [effect a <> " = " <> effect b | (a,b) <- cs]
    signature full =
        let prefix = (if full then quant else "") <> context full
            result = body ty <> suffix
        in if T.length prefix + T.length result > 78 && not (T.null prefix)
           then T.stripEnd prefix <> "\n    " <> result else prefix <> result
