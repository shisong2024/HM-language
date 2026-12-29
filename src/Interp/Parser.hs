{-# LANGUAGE OverloadedStrings, LambdaCase, TupleSections #-}
module Interp.Parser where

import Interp.Types

import qualified Data.Text as T
import qualified Data.Map as M

import Text.Megaparsec
import qualified Control.Monad.State.Strict as ST
import Text.Megaparsec.Char (string, char, digitChar, eol, space, hspace1, hexDigitChar)
import Text.Megaparsec.Char.Lexer (decimal)
import Text.Megaparsec.State (initialState)

import qualified Data.Void
import Data.Char (isLower, isAlphaNum, isUpper, isAsciiLower, isSpace, chr, digitToInt)
import Data.Text (cons, Text, pack, unpack)
import Data.Functor(($>), void)
import Data.Maybe (isJust)

import Control.Monad (guard, when, foldM)
import Data.List (sortOn, nub)
import Data.Either (lefts, rights)
import Data.Maybe (fromMaybe)

import qualified Data.Set as S

opInfo :: Opr -> Fixity
opInfo = \case
    OCmp _ -> Fixity 4 AssocL

reservedOps :: [Text]
reservedOps = ["|", "=", "->", "::"]

isReservedOp :: Text -> Bool
isReservedOp c = c `elem` reservedOps

isOpChar :: Char -> Bool
isOpChar c = c `elem` ("+-*/^=<>!%&~?|$" :: String)

isOpName :: Text -> Bool
isOpName n = not (T.null n) && T.all isOpChar n

builtinFix :: FixTab
builtinFix = M.fromList
    $  [("++", Fixity 5 AssocR)]
    <> [(n, Fixity 4 AssocN) | n <- ["<", ">", "<=", ">="]]

builtinOp :: Text -> Bool
builtinOp n = n `elem` map fst opTable || M.member n builtinFix

defaultFix :: Fixity
defaultFix = Fixity 9 AssocL

reserved :: [Text]
reserved =
    [ "let", "in", "lambda", "def"
    , "if", "then", "else", "true", "false"
    , "match", "with", "data", "type"
    , "infixl", "infixr", "infix"
    , "implicit", "ability", "effect"
    , "handle", "return", "do", "guard"
    , "impossible"
    ]

reservedType :: [Text]
reservedType = ["List", "Int", "Bool", "String", "Float"]

isVarFirst :: Char -> Bool
isVarFirst c = isLower c || c == '_'

isVarLeft :: Char -> Bool
isVarLeft c  = isAlphaNum c || c `elem` ['_', '\'']

lexeme :: Parser a -> Parser a
lexeme p = p <* space

nextNotVar :: Parser ()
nextNotVar = notFollowedBy (satisfy isVarLeft)

symbol :: Text -> Parser Text
symbol t = lexeme (try (string t <* nextNotVar))

toBool :: Parser Text -> Parser Bool
toBool p = lexeme $ p >>= \case
        "true"  -> return True
        "false" -> return False
        _       -> fail "expected bool"

comma :: Parser Char
comma = lexeme (char ',')

semicolon :: Parser Char
semicolon = lexeme (char ';')

varIndex :: Text -> Maybe TypeVar
varIndex t = case unpack t of
    [c] | isAsciiLower c -> Just (negate $ fromEnum c)
    _ -> Nothing

parseImportLine :: Parser ImportDecl
parseImportLine = do
    _ <- symbol "import"
    (mn, mp) <- try quotedPath
            <|> try (do n <- dottedName; return (Just n, ""))
            <|> barePathImport
    ma <- optional (symbol "as" *> upperName)
    cl <- optional importClause
    _ <- optional semicolon
    let alias = fromMaybe (defaultAlias mn) ma
        (sel, hid, unq) = fromMaybe (Nothing, Nothing, False) cl
    return (ImportDecl mn mp alias sel hid unq)
  where
    quotedPath = do p <- lexeme strLiteral; return (Nothing, T.unpack p)
    barePathImport = do p <- lexeme barePath; return (Nothing, T.unpack p)
    -- 兼容历史写法：路径可以不加引号（不能含空白与 `;`）。
    barePath = takeWhile1P (Just "import path")
        (\c -> c /= ' ' && c /= '\t' && c /= '\r' && c /= '\n' && c /= ';')
    -- 名字导入省略 `as` 时，限定名默认取模块名最后一段：import Data.Map → Map.foo
    defaultAlias (Just n) = last (T.splitOn "." n)
    defaultAlias Nothing  = ""
    -- 可见性子句：`hiding (…)` 或 `(…)` 可选 `unqualified`。
    importClause :: Parser (Maybe [Text], Maybe [Text], Bool)
    importClause =
            (do _ <- symbol "hiding"; xs <- parenItems; return (Nothing, Just xs, False))
        <|> (do xs <- parenItems
                u <- optional (symbol "unqualified")
                return (Just xs, Nothing, isJust u))
    parenItems = do
        _ <- lexeme (char '(')
        xs <- sepBy exportItem comma
        _ <- lexeme (char ')')
        return xs

-- | 点分模块名（`Data.Map`）：各段大写开头，用 `.` 连接，尾部吃掉空白。
dottedName :: Parser Text
dottedName = lexeme $ do
    segs <- sepBy1 (nameRaw isUpper) (char '.')
    return (T.intercalate "." segs)

-- | 提取 `module <Dotted> [(exports)];` 头。返回 (模块名, 可选导出列表)。
moduleHeaderOf :: FilePath -> Text -> Either Text (Maybe (Text, Maybe [ExportItem]))
moduleHeaderOf file content = fmap (fmap (\(_, _, h) -> h)) (moduleHeaderSpan file content)

-- | 模块头的位置与内容：起止行号（1 起、闭区间）+ 解析结果。
--   导出列表可以跨行：
--   @
--   module Map (
--       empty,
--       height
--   );
--   @
moduleHeaderSpan :: FilePath -> Text -> Either Text (Maybe (Int, Int, (Text, Maybe [ExportItem])))
moduleHeaderSpan file content =
    case starts of
        [] -> Right Nothing
        ((i, _):others) -> do
            let rest = T.unlines (drop (i - 1) ls)
            let (st, res) = runParser' (ST.evalStateT (space *> parseModuleHeader) Nothing) (initialState file rest)
            case res of
                Left err -> Left (pack (errorBundlePretty err))
                Right h ->
                    let used    = T.dropWhileEnd isSpace (T.take (stateOffset st) rest)
                        endLine = i - 1 + T.count "\n" used + 1
                        after   = T.takeWhile (/= '\n') (T.drop (T.length used) rest)
                    in if T.any (\c -> c /= ' ' && c /= '\t' && c /= '\r') after
                        then Left (pack file <> ":" <> pack (show endLine)
                            <> ": unexpected content after the `module` header")
                        else case [j | (j,_) <- others, j > endLine] of
                            _:_ -> Left (pack file <> ":" <> pack (show i) <> ": multiple `module` headers")
                            [] -> Right (Just (i, endLine, h))
  where
    ls = T.lines (maskComments content)
    starts = [(i, l) | (i, l) <- zip [1 :: Int ..] ls, isModuleLine l]

isModuleLine :: Text -> Bool
isModuleLine l = case T.stripPrefix "module" (T.stripStart l) of
    Just r  -> case T.uncons r of Just (c, _) -> c == ' ' || c == '\t'; Nothing -> False
    Nothing -> False

parseModuleHeader :: Parser (Text, Maybe [ExportItem])
parseModuleHeader = do
    _ <- symbol "module"
    n <- dottedName
    ex <- optional $ do
        _ <- lexeme (char '(')
        xs <- sepBy moduleExportItem comma
        _ <- lexeme (char ')')
        return xs
    _ <- optional semicolon
    return (n, ex)

-- Only headers allow re-exports. An import list is still a list of short names.
moduleExportItem :: Parser ExportItem
moduleExportItem =
        try (ExportModule <$> (string "module" *> notFollowedBy (satisfy isVarLeft) *> space *> upperName))
    <|> try (ExportFrom <$> (nameRaw isUpper <* char '.') <*> exportItem)
    <|> ExportLocal <$> exportItem

-- | 导出/导入项：名字（值/类型/ability/effect）或算子 `(op)`。
exportItem :: Parser Text
exportItem = lexeme $
        try (char '(' *> opName <* char ')')
    <|> nameRaw isUpper
    <|> nameRaw isVarFirst

-- | 把模块头清空（保留行号），供 parseProg 之前调用。跨行的导出列表整段清掉。
stripModuleHeader :: Text -> Text
stripModuleHeader content =
    T.unlines $ case moduleHeaderSpan "" content of
        Right (Just (s, e, _)) -> blankLines s e
        Right Nothing -> ls
        -- 头部写坏时不在这里报错（加载期由 moduleHeaderOf 报）；只清首行，避免把正文当头部。
        Left _ -> case [i | (i, l) <- zip [1 :: Int ..] ls, isModuleLine l] of
            (i : _) -> blankLines i i
            [] -> ls
  where
    ls = T.lines content
    blankLines s e = [if s <= i && i <= e then "" else l | (i, l) <- zip [1 :: Int ..] ls]

-- | 解析一条 import 行，并做别名/路径校验。错误文本带文件名。
parseImportLineText :: FilePath -> Text -> Either Text ImportDecl
parseImportLineText file l0 =
    case runPlain (space *> parseImportLine <* eof) file (maskComments l0) of
        Left err -> Left (pack file <> ": " <> pack (errorBundlePretty err))
        Right d
            | Just _ <- importName d -> checkAlias d
            | null (importPath d) ->
                Left (pack file <> ": the import path must not be empty")
            | T.null (importAlias d) ->
                Left (pack file <> ": a path import requires `as <Alias>`")
            | otherwise -> checkAlias d
  where
    checkAlias d
        | not (upperAlias (importAlias d)) =
            Left (pack file <> ": module alias `" <> importAlias d
                <> "` must start with an uppercase letter")
        | importAlias d == "Prelude" =
            Left (pack file <> ": `Prelude` is reserved for the prelude")
        | importAlias d `elem` reservedType =
            Left (pack file <> ": `" <> importAlias d <> "` is a built-in type name and cannot be a module alias")
        | otherwise = Right d

    upperAlias a = case T.uncons a of
        Just (c, r) -> isUpper c && T.all (\x -> isAlphaNum x || x `elem` ['_', '\'']) r
        Nothing -> False

parseFLit :: Parser E'
parseFLit = withSpan $ lexeme (try floatLiteral <?> "float literal")
  where
    floatLiteral = do
        a <- some digitChar
        _ <- char '.'
        b <- some digitChar
        nextNotVar
        -- 同时保留精确的分子/分母，供重载到非 Float 类型时构造（如 Complex）。
        let num = read (a <> b) :: Integer
            den = 10 ^ length b
        return (FLit (read (a <> "." <> b) :: Double) num den)

parseILit :: Parser E'
parseILit = withSpan $ ILit <$> lexeme (decimal <* nextNotVar <?> "integer literal")

parseBLit :: Parser E'
parseBLit = withSpan $ BLit <$> toBool (symbol "true" <|> symbol "false" <?> "bool")

parseListLit :: Tabs -> Parser E'
parseListLit tab = withSpan $ ListLit <$> (lexeme (char '[') *> sepBy (parseExpr tab) comma <* lexeme (char ']'))

nameRaw :: (Char -> Bool) -> Parser Text
nameRaw f = cons <$> satisfy f <*> takeWhileP Nothing isVarLeft

qname :: Parser Text
qname = lexeme $ do
    a <- nameRaw isUpper
    m <- optional (try (char '.' *> (nameRaw isUpper <|> nameRaw isVarFirst)))
    return $ maybe a (\b -> a <> "." <> b) m

varName :: Parser Text
varName = lexeme $ nameRaw isVarFirst

upperName :: Parser Text
upperName = lexeme $ nameRaw isUpper

parseParam :: Parser Param
parseParam = try parseImpParam <|> try parseAnnParam <|> (ExplicitParam <$> parseVar' <*> pure Nothing)

-- | 带类型标注的显式参数 `(x :: T)`：把参数类型钉住（例如 `def f (r :: Person) = r.name`
-- 得到单态的 `Person -> String`，而不是对任何带 name 字段的类型都成立的多态投影）。
parseAnnParam :: Parser Param
parseAnnParam = ExplicitParam
    <$> (lexeme (char '(') *> parseVar')
    <*> (Just <$> (lexeme (string "::" <?> "::") *> parseType))
    <* lexeme (char ')')

parseImpParam :: Parser Param
parseImpParam = ImplicitParam
    <$> (lexeme (char '{') *> parseVar')
    <*> (lexeme (string "::" <?> "::") *> parseType <* lexeme (char '}'))

-- | 一个 def 参数：隐式参数、带类型标注的显式参数、**模式参数**，或普通变量名。
-- 模式参数以 @Right P'@ 返回，由 'patternDef' 脱糖；其余以 @Left Param@ 返回。
parseDefArg :: Tabs -> Parser (Either Param P')
parseDefArg tab
    =  (Left  <$> try parseImpParam)
   <|> (Left  <$> try parseAnnParam)
   <|> (Right <$> try (parsePatternArg tab))
   <|> (Left . flip ExplicitParam Nothing <$> parseVar')

-- | 解析一个「真模式」参数（构造子/cons/list/tuple/字面量）。裸变量与通配 `_` 在此
-- 失败并回溯，交由普通参数分支处理，从而逐字保留既有 `def f x = ...` 的行为。
parsePatternArg :: Tabs -> Parser P'
parsePatternArg tab = do
    p <- parsePat tab
    case stripPAt p of
        PVar _ -> fail "variable parameter"
        PWild  -> fail "wildcard parameter"
        _      -> return p

parseVar' :: Parser Text
parseVar' = lexeme $ do
    name <- lookAhead varName
    if name `elem` reserved then fail $ "reserved symbol: " ++ show name
    else varName

parseVar :: Parser E'
parseVar = withSpan (try (Var <$> parseVar') <?> "variable")

parseStrLit :: Parser E'
parseStrLit = withSpan (SLit <$> lexeme strLiteral)

strLiteral :: Parser Text
strLiteral = do
    _ <- char '"'
    cs <- manyTill strChar (char '"' <?> "closing quote")
    return $ T.concat cs

strChar :: Parser Text
strChar = T.singleton <$> (strEscape <|> satisfy plain)
    where
        plain c = c /= '"' && c /= '\\' && c /= '\n' && c /= '\r'

strEscape :: Parser Char
strEscape = do
    _ <- char '\\'
    anySingle >>= \case
        'n'  -> return '\n'
        't'  -> return '\t'
        'r'  -> return '\r'
        '\\' -> return '\\'
        '"'  -> return '"'
        'u'  -> do
            ds <- count 4 hexDigitChar
            return $ chr (foldl (\a d -> a * 16 + digitToInt d) 0 ds)
        c    -> fail $ "unknown escape `\\" <> [c] <> "`"

operatorExpr :: Text -> E' -> E' -> E'
operatorExpr n a b = case lookup n opTable of
    Just op -> BOpr op a b
    Nothing -> App (App (Var n) a) b

operatorValue :: Text -> E'
operatorValue n = case lookup n opTable of
    Just _  -> Lambda "$operator@left" (Lambda "$operator@right"
        (operatorExpr n (Var "$operator@left") (Var "$operator@right")))
    Nothing -> Var n

parseParen :: Tabs -> Parser E'
parseParen tab = withSpan $ do
    start <- getSourcePos
    _ <- lexeme (char '(')
    let binder = "$section@" <> pack (show (unPos (sourceLine start)))
            <> ":" <> pack (show (unPos (sourceColumn start)))
        reference = operatorValue <$> (opName <* lexeme (char ')'))
        rightSection = do
            n <- opName
            guard (n /= "-")
            rhs <- parseExpr tab <* lexeme (char ')')
            return $ Lambda binder (operatorExpr n (Var binder) rhs)
        ordin = do
            lhs <- parseExpr tab
            (do
                n <- opName <* lexeme (char ')')
                return (Lambda binder (operatorExpr n lhs (Var binder))))
                <|> (do
                    rest <- many (comma *> parseExpr tab)
                    _ <- lexeme (char ')')
                    return $ if null rest then lhs else TupleLit (lhs : rest))
    try reference <|> try rightSection <|> ordin

-- 字面量的负号直接折叠（穿透 At 包装；否则 -1 会变成 0 - 1，在 Num 实例定义里自引用）。
negateLit :: E' -> Maybe E'
negateLit = \case
    ILit n  -> Just (ILit (-n))
    FLit d n den -> Just (FLit (-d) (-n) den)
    At sp x -> At sp <$> negateLit x
    _       -> Nothing

parseUnary :: Tabs -> Parser E'
parseUnary tab = withSpan $ do
    start <- getSourcePos
    m <- optional $ try $ lexeme $ char '-'
    case m of
        Nothing -> parseApp tab
        Just _  -> do
            e <- parseOpr (Tabs (tbFix tab) (tbFld tab) (tbAlias tab) (tbBare tab)) 8
            case negateLit e of
                Just e' -> return e'
                Nothing -> return $ App (App (Var "-") (At (Span start start) (ILit 0))) e

parseAtom :: Tabs -> Parser E'
parseAtom tab = withSpan (parseAtomHead tab >>= atomTail tab)

parseAtomHead :: Tabs -> Parser E'
parseAtomHead tab = parseFLit <|> parseILit <|> parseBLit <|> parseStrLit <|> parseImpossible
    <|> parseVar <|> parseCtorExpr tab <|> parseListLit tab <|> parseParen tab

-- | `impossible`，可选带一条消息：给穷尽检查required但按构造到不了的分支用。
-- 它不是函数、没有值——类型是新鲜变量、effect 为空，跑到才报错（位置由外层 span 带）。
parseImpossible :: Parser E'
parseImpossible = do
    _ <- symbol "impossible"
    msg <- optional (try (lexeme strLiteral))
    return (Impossible msg)

atomTail :: Tabs -> E' -> Parser E'
atomTail tab e = do
    m <- optional (fieldSel <|> recUpdE tab)
    case m of
        Nothing -> return e
        Just f  -> atomTail tab (f e)

fieldSel :: Parser (E' -> E')
fieldSel = do
    sp <- getSourcePos
    _ <- lexeme (char '.')
    f <- parseVar'
    return $ \e -> App (At (Span sp sp) (Var ("$fld@" <> f))) e

fldBraces :: Parser a -> Parser b -> Parser [(Text, b)]
fldBraces sep p = do
    _ <- lexeme (char '{')
    fs <- sepBy1 fld comma
    _ <- lexeme (char '}')
    return fs
    where
        fld = (,) <$> parseVar' <* lexeme sep <*> p

recUpdE :: Tabs -> Parser (E' -> E')
recUpdE tab = do
    fs <- fldBraces (char '=' <?> "=") (parseExpr tab)
    return $ \e -> App (Var ("$upd@" <> T.intercalate "," (map fst fs)))
                       (TupleLit (e : map snd fs))

parseLet :: Tabs -> Parser E'
parseLet tab = withSpan $ do
    _ <- symbol "let"
    sp0 <- getSourcePos
    off0 <- getOffset
    p <- parsePat tab
    if irrefutableP p then return () else setOffset off0 >> fail refutableLetMsg
    _ <- lexeme (char '=' <?> "=")
    e1 <- parseExpr tab
    _ <- symbol "in"
    e2 <- parseExpr tab
    case stripPAt p of
        PVar n -> return $ Let n e1 e2
        _ -> let tmp = letTmpName sp0 in return $ Let tmp e1 (Match (Var tmp) [(p, e2)])
    where
        letTmpName :: SourcePos -> Text
        letTmpName sp =
            "$let@" <> pack (show (unPos (sourceLine sp)))
            <> ":" <> pack (show (unPos (sourceColumn sp)))

        refutableLetMsg :: String
        refutableLetMsg =
            "this pattern may fail to match, so it cannot be used as a `let` binding. "
            <> "Bind a variable (or a tuple of variables), or use `match` instead."

parseIf :: Tabs -> Parser E'
parseIf tab = withSpan $ If
    <$> (symbol "if" *> parseExpr tab)
    <*> (symbol "then" *> parseExpr tab)
    <*> (symbol "else" *> parseExpr tab)

parseOpr :: Tabs -> Lev -> Parser E'
parseOpr tab l = withSpan $ parseUnary tab >>= \t -> lexeme (loop t Nothing)
    where
        loop :: E' -> Maybe (Text, Assoc) -> Parser E'
        loop lhs prev = do
            mop <- optional $ try $ do
                (fx, nm, mk) <- choice $
                    [ lexeme (try (string s <* notFollowedBy (satisfy isOpChar))) $> (opInfo op, s, BOpr op)
                    | (s, op) <- opTable ]
                    <> [ do
                            sp <- spanOfOp s
                            -- 给运算符本身一个 span（At 包裹 Var），这样悬停到 `$` 等
                            -- 用户运算符时能显示它在该位置的实例化类型，而不是外层表达式。
                            return (fx, s, App . App (At sp (Var s)))
                       | (s, fx) <- M.toList (tbFix tab) ]
                guard (fixLev fx >= l)
                notFollowedBy (char ')')
                return (fx, nm, mk)
            case mop of
                Nothing -> return lhs
                Just (fx, nm, mk) -> do
                    when (fixAssoc fx == AssocN && maybe False ((== AssocN) . snd) prev) $
                        fail $ "operator `" <> unpack nm <> "` is non-associative; add parentheses."
                    let nl = if fixAssoc fx == AssocR then fixLev fx else fixLev fx + 1
                    rhs <- parseOpr tab nl
                    loop (mk lhs rhs) (Just (nm, fixAssoc fx))

        -- 运算符 token 的 span（末端可能含尾随空白，输出时会裁掉）。
        spanOfOp :: Text -> Parser Span
        spanOfOp s = do
            start <- getSourcePos
            _ <- lexeme (try (string s <* notFollowedBy (satisfy isOpChar)))
            Span start <$> getSourcePos

parseLambda :: Tabs -> Parser E'
parseLambda tab = withSpan $ do
    _ <- lexeme (symbol "lambda")
    vars <- some parseVar'
    _ <- lexeme (string "->" <?> "->")
    b <- parseExpr tab
    return $ foldr Lambda b vars

parseApp :: Tabs -> Parser E'
parseApp tab = withSpan $ do
    h <- parseAtom tab
    args <- many (Right <$> parseDictArgs tab <|> Left <$> parseAtom tab)
    let ordin = lefts args
        dicts = concat (rights args)
        names = map daName dicts
    when (length names /= length (nub names)) $
        fail "duplicate named dictionary argument"
    return $  if null dicts then foldl App h ordin else DictCall h ordin dicts

parseDictArgs :: Tabs -> Parser [DictArg]
parseDictArgs tab = do
    _ <- lexeme (char '@') *> lexeme (char '{')
    fields <- sepBy1 field (lexeme (char ','))
    _ <- lexeme (char '}')
    return fields
    where
        field = do
            start <- getSourcePos
            n <- parseVar' <* lexeme (char '=' <?> "=")
            e <- parseExpr tab
            DictArg n e . Span start <$> getSourcePos

parseTypeAtom :: [(Text, TypeVar)] -> Parser T'
parseTypeAtom vars = parseTypeParen vars <|> parseTypeList vars <|> parseTypeName vars

-- Keep the spelling before alias expansion or List desugaring. Capture
-- only type positions, never value constructors or effect labels.
typeNameAt :: Parser Text -> Parser Text
typeNameAt parser = do
    refs <- ST.get
    case refs of
        Nothing -> parser
        Just xs -> do
            start <- getSourcePos
            n <- parser
            end <- getSourcePos
            ST.put (Just ((n, Span start end):xs))
            return n

parseTypeName :: [(Text, TypeVar)] -> Parser T'
parseTypeName vars = do
    n <- typeNameAt qname <|> varName
    case n of
        "Int" -> return TInt
        "Bool" -> return TBool
        "String" -> return TString
        "Float" -> return TFloat
        _ -> case (lookup n vars, varIndex n) of
            (Just i, _) -> return $ TVar i
            (Nothing, Just i) -> return $ TVar i
            _ -> return (TCon n [])

parseTypeParen :: [(Text, TypeVar)] -> Parser T'
parseTypeParen vars = do
    _ <- lexeme (char '(')
    ts <- sepBy1 (parseTypeWith vars) comma
    _ <- lexeme (char ')')
    return $ case ts of
        [t] -> t
        _ -> TTuple ts

parseTypeList :: [(Text, TypeVar)] -> Parser T'
parseTypeList vars = do
    _ <- lexeme (char '[')
    t <- parseTypeWith vars
    _ <- lexeme (char ']')
    return $ TList t

parseTypeWith :: [(Text, TypeVar)] -> Parser T'
parseTypeWith vars = do
    a <- parseTypeApp vars
    m <- optional $ do
        _ <- lexeme (string "->")
        eff <- option emptyEff (parseEffRowWith vars)
        b <- parseTypeWith vars
        return (TFunc a eff b)
    return $ fromMaybe a m

parseEffRow :: Parser Eff
parseEffRow = parseEffRowWith []

parseEffRowWith :: [(Text, TypeVar)] -> Parser Eff
parseEffRowWith vars = do
    _ <- lexeme (char '{')
    labels <- sepBy ((,) <$> qname <*> many (parseTypeAtom vars)) comma
    _ <- lexeme (char '}')
    return $ EffRow (S.fromList (map fst labels)) S.empty
        (M.fromListWith (++) [(n, [ts]) | (n, ts) <- labels, not (null ts)]) M.empty

runPlain :: Parser a -> FilePath -> Text -> Either (ParseErrorBundle Text Data.Void.Void) a
runPlain p = runParser (ST.evalStateT p Nothing)

parseTypeQuery :: Text -> Either Text T'
parseTypeQuery text = case runPlain (space *> parseType <* eof) "" text of
    Left e -> Left (pack (errorBundlePretty e))
    Right t -> Right t

parseType :: Parser T'
parseType = parseTypeWith []

parseTypeApp :: [(Text, TypeVar)] -> Parser T'
parseTypeApp vars = do
    h <- parseTypeAtom vars
    rest <- many (parseTypeAtom vars)
    case (h, rest) of
        (TCon {}, _) -> return (foldl typeApp h rest)
        (TVar _, _) -> return (foldl typeApp h rest)
        (TApp {}, _) -> return (foldl typeApp h rest)
        (_, []) -> return h
        _ -> fail "type application on a non-type-constructor"

parseAnn :: Tabs -> Parser E'
parseAnn tab = do
    e <- parseCons tab
    m <- optional (try (lexeme (string "::") *> parseType))
    return $ case m of
        Nothing -> e
        Just t -> AnnT e t

parseData :: Parser DataDecl
parseData = symbol "data" *> parseDataCore False

parseAbility :: Parser DataDecl
parseAbility = do
    _ <- symbol "ability"
    d <- parseDataCore True
    case dCtors d of
        [(_, args)] | length args == M.size (dFields d) -> return d
        _ -> fail "an ability must have one constructor (or a nullary maker constructor)"

parseEff :: Parser Statement
parseEff = do
    _ <- symbol "effect"
    n <- upperName
    ps <- many parseVar'
    when (length ps /= length (nub ps)) $ fail "duplicate effect parameter"
    ops <- optional $ do
        _ <- lexeme (char '{')
        os <- sepEndBy1 ((,) <$> parseVar' <* lexeme (string "::") <*> parseTypeWith (zip ps [0..])) comma
        _ <- lexeme (char '}')
        return os
    _ <- semicolon
    case (ps, ops) of
        ([], Nothing) -> return $ StmtEff n
        (_, Just os) -> return $ StmtOperations $ EffDecl n ps os
        _ -> fail "parameterized effects require operation declarations"

parseDo :: Tabs -> Parser E'
parseDo tab = withSpan $ symbol "do" *> lexeme (char '{') *> block
    where
        block = do
            binding <- optional $ try (parseVar' <* lexeme (char '=' <* notFollowedBy (char '=')))
            e <- parseExpr tab
            end <- optional (lexeme (char '}'))
            case end of
                Just _ -> case binding of
                    Nothing -> return e
                    Just _ -> fail "do must end with an expression"
                Nothing -> do
                    _ <- semicolon
                    trailing <- optional (lexeme (char '}'))
                    case trailing of
                        Just _ -> case binding of
                            Nothing -> return e
                            Just _ -> fail "do must end with an expression"
                        Nothing -> StrictLet (fromMaybe "$discard" binding) e <$> block

-- | `guard { c1 -> e1; c2 -> e2; else -> e3 }`：按源码顺序取第一个成立的分支，
-- 末尾必须有 `else -> ...` 兜底。脱糖成嵌套 `If`（`If c1 e1 (If c2 e2 e3)`），
-- 于是完全复用现有 `If` 的推断（条件必须是 Bool）与求值，类型检查/求值器无需改动。
parseGuard :: Tabs -> Parser E'
parseGuard tab = withSpan $ do
    _ <- symbol "guard"
    _ <- lexeme (char '{')
    branches <- sepEndBy1 (guardBranch tab) semicolon
    _ <- lexeme (char '}')
    case reverse branches of
        ((Nothing, e) : rest)
            | Just cs <- mapM unJust rest ->
                return (foldr (\(c, t) acc -> If c t acc) e (reverse cs))
            | otherwise -> fail "guard: `else` must be the last branch"
        _ -> fail "guard must end with an `else -> ...` branch"
  where
    unJust (Just c, t) = Just (c, t)
    unJust _           = Nothing

-- | 单个 guard 分支：`else -> e` 返回 @(Nothing, e)@，普通 `c -> e` 返回 @(Just c, e)@。
guardBranch :: Tabs -> Parser (Maybe E', E')
guardBranch tab = do
    isElse <- optional (try (symbol "else"))
    case isElse of
        Just _  -> (Nothing,) <$> (lexeme (string "->" <?> "->") *> parseExpr tab)
        Nothing -> do
            c <- parseExpr tab
            _ <- lexeme (string "->" <?> "->")
            e <- parseExpr tab
            return (Just c, e)

parseHandle :: Tabs -> Parser E'
parseHandle tab = withSpan $ do
    _ <- symbol "handle"
    n <- qname
    ts <- many (notFollowedBy (symbol "in") *> parseTypeAtom [])
    _ <- symbol "in"
    body <- parseExpr tab
    _ <- symbol "with" *> lexeme (char '{') *> symbol "return"
    ret <- parseVar' <* lexeme (string "->")
    retBody <- parseExpr tab <* semicolon
    ops <- sepEndBy1 arm semicolon
    _ <- lexeme (char '}')
    return $ Handle body n ts ret retBody ops
    where
        arm = (,,,) <$> (qname <|> parseVar') <*> parseVar' <*> parseVar'
            <* lexeme (string "->") <*> parseExpr tab

parseDataCore :: Bool -> Parser DataDecl
parseDataCore sh = do
    n <- typeNameAt upperName
    when (n `elem` reservedType) $
        fail $ unpack $ n <> " is a built in type name and cannot be redeclared."
    ps <- many varName
    case [v | (i, v) <- zip [0..] ps, v `elem` drop (i + 1) ps] of
        (v: _) -> fail $ unpack $ "duplicate type parameter " <> v <> " in data " <> n <> "."
        _ -> return ()
    let vars = zip ps [0..]
    cs <- if sh then (do
        fs <- fldBraces (string "::" <?> "::") (methodType vars)
        return [(n, map snd fs, map fst fs)]) <|> constructors vars
        else constructors vars
    case [(c, i) | (c, args, _) <- cs, i <- concatMap strayTvs args, not sh] of
        [] -> return ()
        ((c, i): _) -> fail $ unpack (T.unwords
            ["constructor", c, "uses type variable", pack [chr (negate i)], "which is not a parameter of", n]
            <> ".")
    case dups [f | (_, _, fs) <- cs, f <- fs] of
        (f: _) -> fail $ unpack $ "duplicate field " <> f <> " in data " <> n <> "."
        [] -> return ()
    der <- if sh then isJust <$> optional (symbol "derived") else return False
    _ <- semicolon
    return $ DataDecl n ps [(c, as) | (c, as, _) <- cs]
        (M.fromList [(f, (c, i)) | (c, _, fs) <- cs, (i, f) <- zip [0 :: Int ..] fs]) der
    where
        constructors vars = lexeme (char '=' <?> "=")
            *> sepBy1 (parseCtorDecl sh vars) (lexeme (char '|' <?> "|"))

dups :: Eq a => [a] -> [a]
dups xs = [x | (i, x) <- zip [0 :: Int ..] xs, x `elem` drop (i + 1) xs]

-- Only ability fields introduce local quantifiers. Declaration variables use
-- nonnegative indices, method binders use negative indices local to one field.
methodType :: [(Text, TypeVar)] -> Parser T'
methodType vars = do
    explicit <- optional (try (symbol "forall"))
    case explicit of
        Nothing -> parseTypeWith vars
        Just _ -> do
            names <- some varName
            _ <- lexeme (char '.')
            when (length (nub names) /= length names || any (`elem` map fst vars) names)
                (fail "duplicate or shadowed method binder")
            let locals = zip names [-1000,-1001..]
            ty <- parseTypeWith (locals ++ vars)
            when (any (> -1000) (strayTvs ty)) (fail "unbound method variable")
            return ty

parseCtorDecl :: Bool -> [(Text, TypeVar)] -> Parser (Text, [T'], [Text])
parseCtorDecl ability vars = do
    n <- upperName
    m <- optional (fldBraces (string "::" <?> "::") (if ability then methodType vars else parseTypeWith vars))
    case m of
        Just fs -> return (n, map snd fs, map fst fs)
        Nothing -> do
            as <- many (parseTypeAtom vars)
            return (n, as, [])

parseExpr :: Tabs -> Parser E'
parseExpr tab
     =  parseDo tab <|> parseHandle tab <|> parseIf tab <|> parseGuard tab
    <|> parseLet tab <|> parseLambda tab <|> parseMatch tab
    <|> parseAnn tab <|> parseCons tab

parseCtorExpr :: Tabs -> Parser E'
parseCtorExpr tab = withSpan ((try qname >>= ctorExpr tab) <?> "constructor")

ctorExpr :: Tabs -> Text -> Parser E'
ctorExpr tab n = do
    m <- optional (fldBraces (char '=' <?> "=") (parseExpr tab))
    return $ case m of
        Nothing -> Var n
        Just fs -> App (Var ("$rec@" <> n <> "@" <> T.intercalate "," (map fst fs)))
                       (TupleLit (map snd fs))

parseDef :: Tabs -> Parser Decl
parseDef tab = do
    f <- symbol "def" *> defName
    args <- many (parseDefArg tab)
    sg <- optional (try (lexeme (string "::" <?> "::") *> parseType))
    _ <- lexeme (char '=' <?> "=")
    b <- parseExpr tab
    _ <- semicolon
    return $ patternDef f args sg b

-- | 装配一个 def：参数不含模式时原样返回（与旧行为逐字一致，零回归）；含模式参数时，
-- 把每个显式参数改名为新鲜的 `$arg<j>`（用户写不出，因 'isVarFirst' 只允许小写/下划线开头），
-- body 包成对「显式参数（元组）」的单个 Match，每个显式参数占一列模式（普通参数 -> `PVar 名`）。
-- 隐式参数按原位保留、不进元组。这样单方程等价于用户手写的
-- `def f $arg0 = match $arg0 with <pat> -> ...`（复用 match 的推断/穷尽性/求值），
-- 且多条同名方程可在 'mergePatternDefs' 里把各自的单臂直接拼成一个 Match。
patternDef :: Text -> [Either Param P'] -> Maybe T' -> E' -> Decl
patternDef f args sg body
    | not (any isPat args) = Def f (lefts args) sg body
    | otherwise            = Def f ps sg (Match scrut [(pat, body)])
  where
    isPat (Right _) = True
    isPat _         = False
    (ps, cols) = go (0 :: Int) args
    go _ [] = ([], [])
    go k (Left p@(ImplicitParam _ _) : rest) =
        let (ps', cs) = go k rest in (p : ps', cs)
    go k (Left (ExplicitParam x mty) : rest) =
        let (ps', cs) = go (k + 1) rest in (ExplicitParam (patternArgName k) mty : ps', PVar x : cs)
    go k (Right p : rest) =
        let (ps', cs) = go (k + 1) rest in (ExplicitParam (patternArgName k) Nothing : ps', p : cs)
    n     = length cols
    scrut = if n == 1 then Var (patternArgName 0) else TupleLit [Var (patternArgName j) | j <- [0 .. n - 1]]
    pat   = if n == 1 then head cols else PTuple cols

-- | 模式方程脱糖用的新鲜显式参数名。用户写不出（'isVarFirst' 只允许小写/下划线开头），
-- 因此凡是显式参数名以此开头的 Def，必是 'patternDef' 产出的规范形。
patternArgName :: Int -> Text
patternArgName j = "$arg" <> pack (show j)

isPatternArgName :: Text -> Bool
isPatternArgName t = "$arg" `T.isPrefixOf` t

-- | 把同一 parse 单元里同名的多条 `def` 合并成一个多方程函数（Stage 2）。
-- 仅当某个名字出现 ≥2 次、且其中至少一条是模式方程（'patternDef' 规范形）时才合并；
-- 全普通参数的重名组原样保留，从而维持既有的 `DuplicateDef` 报错行为不变。
-- 合并结果：新鲜 `$arg0..` 作显式参数，body 是对参数（元组）的单个 Match，每条方程
-- 贡献一个 `(列模式 -> body)` 臂；臂顺序＝源码顺序（首个匹配胜出），穷尽性交给 match。
mergePatternDefs :: [(Int, Statement)] -> Either Text [(Int, Statement)]
mergePatternDefs pairs = do
    let occur   = [(n, d) | (_, StmtDef d@(Def n _ _ _)) <- pairs]
        names   = nub (map fst occur)
        eqsOf n = [d | (n', d) <- occur, n' == n]
        mergeable = [n | n <- names, length (eqsOf n) >= 2, any isCanonicalDef (eqsOf n)]
    mergedList <- mapM (\n -> (n,) <$> mergeGroup n (eqsOf n)) mergeable
    let mmap = M.fromList mergedList
        go _ out [] = Right (reverse out)
        go emitted out ((i, s) : rest) = case s of
            StmtDef (Def n _ _ _) | n `M.member` mmap ->
                if n `S.member` emitted
                    then go emitted out rest
                    else go (S.insert n emitted) ((i, StmtDef (mmap M.! n)) : out) rest
            _ -> go emitted ((i, s) : out) rest
    go S.empty [] pairs

-- | 规范形：显式参数全部是 `$arg<j>`，且 body 是单臂 Match。
isCanonicalDef :: Decl -> Bool
isCanonicalDef (Def _ ps _ (Match _ [_])) =
    let exps = [n | ExplicitParam n _ <- ps]
    in not (null exps) && all isPatternArgName exps
isCanonicalDef _ = False

-- | 把一条方程拆成 (隐式参数, 列模式, body)：规范形取单臂并还原列；普通形把每个
-- 显式参数视作一列 `PVar`、body 原样。
equationParts :: Decl -> ([Param], [P'], E')
equationParts (Def _ ps _ body) = (imps, cols, innerBody)
  where
    imps = [p | p@(ImplicitParam _ _) <- ps]
    exps = [n | ExplicitParam n _ <- ps]
    (cols, innerBody) = case body of
        Match _ [(pat, b)] | not (null exps) && all isPatternArgName exps ->
            (decompose (length exps) pat, b)
        _ -> (map PVar exps, body)
    decompose 1 p = [p]
    decompose _ p = case stripPAt p of
        PTuple cs -> cs
        _         -> []

mergeGroup :: Text -> [Decl] -> Either Text Decl
mergeGroup name eqDecls = do
    let parts = map equationParts eqDecls
        arities = nub (map (length . (\(_, c, _) -> c)) parts)
    case arities of
        [_] -> return ()
        _   -> Left ("equations for `" <> name <> "` have different numbers of arguments")
    -- 多条方程共用一个签名：省略签名的方程按同一条签名检查，写出不同签名则拒绝。
    -- 同名类型变量在各方程里解析成同一个负编号，所以结构相等就是「写的是同一行字」。
    let sigs = nub [s | Def _ _ s _ <- eqDecls, s /= Nothing]
    case sigs of
        []  -> return ()
        [_] -> return ()
        _   -> Left ("equations for `" <> name <> "` have different type signatures")
    let imps0 = (\(i, _, _) -> i) (head parts)
    when (any (\(i, _, _) -> i /= imps0) parts) $
        Left ("equations for `" <> name <> "` have inconsistent implicit parameters")
    let cols   = map (\(_, c, _) -> c) parts
        bodies = map (\(_, _, b) -> b) parts
        sg     = case sigs of
            (s: _) -> s
            []     -> Nothing
        k      = length (head cols)
        scrut  = if k == 1 then Var (patternArgName 0)
                           else TupleLit [Var (patternArgName j) | j <- [0 .. k - 1]]
        armPat cs = if k == 1 then head cs else PTuple cs
        arms   = [(armPat c, b) | (c, b) <- zip cols bodies]
        freshs = [ExplicitParam (patternArgName j) Nothing | j <- [0 .. k - 1]]
    return (Def name (imps0 <> freshs) sg (Match scrut arms))

parseImpDef :: Tabs -> Parser Statement
parseImpDef tab = StmtImp <$> (symbol "implicit" *> parseDef tab)

defName :: Parser Text
defName = parseVar' <|> (lexeme (char '(') *> opName <* lexeme (char ')')) <|> opName

opName :: Parser Text
opName = lexeme $ do
    op <- some (satisfy isOpChar)
    let op' = T.pack op
    when (isReservedOp op') $
        fail ("`" <> op <> "` is reserved syntax and cannot be used as an operator.")
    return op'

parseTypeDecl :: Parser Statement
parseTypeDecl = do
    _ <- symbol "type"
    name <- typeNameAt upperName
    when (name `elem` reservedType) $
        fail (unpack (name <> " is a built-in type name and cannot redeclared"))
    ps <- many varName
    case [v | (i, v) <- zip [0..] ps, v `elem` drop (i + 1) ps] of
        (v: _) ->
            fail $ unpack $ "duplicate type parameter " <> v <> " in type " <> name <> "."
        _ -> return ()
    _ <- lexeme (char '=' <?> "=")
    t <- parseTypeWith (zip ps [0..])
    _ <- semicolon
    return $ StmtType name ps t

parseInfixDecl :: Parser Statement
parseInfixDecl = do
    kw <- lexeme (try ((string "infixl" <|> string "infixr" <|> string "infix") <* nextNotVar))
    lev <- lexeme (oneOf ['0'..'9'] <* nextNotVar <?> "single digit precedence 0-9")
    nm <- opName
    _ <- semicolon
    return $ StmtInfix nm (Fixity (digitToInt lev) (assocOf kw))

assocOf :: Text -> Assoc
assocOf = \case
    "infixl" -> AssocL
    "infixr" -> AssocR
    _        -> AssocN

parseProg :: Tabs -> Parser [(Int, Statement)]
parseProg = parseProgWith (unPos . sourceLine <$> getSourcePos)

-- The editor also records the declaration name before desugaring generates
-- accessors or merges equations. Other parser clients only need line numbers.
parseProgWith :: Parser a -> Tabs -> Parser [(a, Statement)]
parseProgWith mark tab = sc *> many
    (   ((,) <$> mark)
    <*> (   parseImpDef tab
        <|> StmtDef <$> parseDef tab
        <|> StmtData <$> parseData
        <|> StmtAbility <$> parseAbility
        <|> parseEff
        <|> parseTypeDecl
        <|> parseInfixDecl
        <|> StmtExpr <$> (parseExpr tab <* semicolon)
        )
    <*  sc)
    where
        sc :: Parser ()
        sc = skipMany (hspace1 <|> void eol)

emptyTabs :: Tabs
emptyTabs = Tabs M.empty M.empty M.empty M.empty

run :: Text -> Either Text E'
run = runWith emptyTabs

runWith :: Tabs -> Text -> Either Text E'
runWith tab t = case runPlain (space *> parseExpr (tab { tbFix = effFix (tbFix tab) }) <* eof) "" (maskComments t) of
    Left  err -> Left $ pack (errorBundlePretty err)
    Right res -> desugarE (tbFld tab, ctorSpellings (tbFld tab) (tbAlias tab) (tbBare tab)) res

effFix :: FixTab -> FixTab
effFix tab = M.union tab builtinFix

maskComments :: Text -> Text
maskComments = T.pack . go False . T.unpack
    where
        go :: Bool -> String -> String
        go _ [] = []
        go True ('\\': c: rest) = '\\': c: go True rest
        go True ('"': rest) = '"' : go False rest
        go False ('"': rest) = '"' : go True rest
        go False ('-': '-': rest) = ' ': ' ': comment rest
        go quoted (c: rest) = c : go quoted rest

        comment :: String -> String
        comment = \case
            [] -> []
            c: rest -> if c == '\n' || c == '\r' then c: go False rest else ' ': comment rest

codeOf :: Text -> Text
codeOf = T.stripEnd . maskComments

stripComment :: Text -> Either Text Text
stripComment = Right . maskComments

sourceStatements :: Text -> [(Int, Text)]
sourceStatements = go False False 1 Nothing [] . T.unpack . maskComments
    where
        go _ _ _ first acc [] = emit first acc []
        go quoted escaped line first acc (c: rest)
            | not quoted && c == ';' = emit first (';': acc)
                (go False False line Nothing [] rest)
            | otherwise =
                let nextLine = if c == '\n' then line + 1 else line
                    nextFirst = case first of
                        Nothing | c `notElem` [' ', '\t', '\r', '\n'] -> Just line
                        _ -> first
                    nextQuoted
                        | escaped = quoted
                        | c == '"' = not quoted
                        | otherwise = quoted
                    nextEscaped = quoted && not escaped && c == '\\'
                in go nextQuoted nextEscaped nextLine nextFirst (c: acc) rest

        emit Nothing _ rest = rest
        emit (Just f) acc rest = (f, T.pack (reverse acc)): rest


irrefutableP :: P' -> Bool
irrefutableP = \case
    PAt _ p  -> irrefutableP p
    PVar _   -> True
    PWild    -> True
    PTuple s -> all irrefutableP s
    _        -> False

runProg :: Text -> Either Text [(Int, Statement)]
runProg = fmap snd . runProgWith emptyTabs

runProgWith :: Tabs -> Text -> Either Text (Tabs, [(Int, Statement)])
runProgWith = runProgWithAt ""

-- | 与 'runProgWith' 相同，但把文件名写进源码位置，供错误渲染显示 @path:line@。
runProgWithAt :: FilePath -> Tabs -> Text -> Either Text (Tabs, [(Int, Statement)])
runProgWithAt path tab0 tx = fst <$> runProgMarked Nothing (pure Nothing) path tab0 tx

data NameSpans = NameSpans
    { defNames :: M.Map (Int, Text) Span
    , typeNames :: [(Text, Span)]
    }

runProgForEditor :: FilePath -> Tabs -> Text -> Either Text ((Tabs, [(Int, Statement)]), NameSpans)
runProgForEditor = runProgMarked (Just []) (optional (try (lookAhead nameSpan)))
  where
    nameSpan = do
        _ <- optional (symbol "implicit") *> symbol "def"
        start <- getSourcePos
        name <- defName
        end <- getSourcePos
        return (name, Span start end)

runProgMarked :: Maybe [(Text,Span)] -> Parser (Maybe (Text, Span)) -> FilePath -> Tabs -> Text
              -> Either Text ((Tabs, [(Int, Statement)]), NameSpans)
runProgMarked initialRefs mark path tab0 tx = case stripComment tx of
    Left msg -> Left msg
    Right t -> case scanFixities (tbFix tab0) t of
        Left msg -> Left msg
        Right fix ->
          let loc = (,) <$> (unPos . sourceLine <$> getSourcePos) <*> mark
              parser = parseProgWith loc (tab0 { tbFix = effFix fix }) <* eof
          in case runParser (ST.runStateT parser initialRefs) path t of
            Left err -> Left $ pack $ errorBundlePretty err
            Right (r, refs) -> do
                (fld, ss) <- recProgram tab0 (map snd r)
                merged <- mergePatternDefs (deriveAbilityAccessors (zip (map (fst . fst) r) ss))
                let names = M.fromListWith (flip const)
                        [((ln,n),sp) | ((ln,Just (n,sp)),_) <- r]
                return ((Tabs fix fld (tbAlias tab0) (tbBare tab0), merged), NameSpans names (reverse (fromMaybe [] refs)))

scanFixities :: FixTab -> Text -> Either Text FixTab
scanFixities tab0 source = do
    let statements = sourceStatements source
    tab <- foldM symDef tab0 statements
    foldM decl tab statements
    where
        symDef tab (_, text) = case runPlain (space *> symbol "def" *> defName) "" text of
            Right n | isOpName n && not (builtinOp n) && not (isReservedOp n) ->
                Right (M.insertWith (\_ old -> old) n defaultFix tab)
            _ -> Right tab

        decl tab (line, text)
            | Just kw <- startsFixity text = case runPlain (space *> parseInfixDecl <* eof) "" text of
                Left _ -> Left $ badAt line $ case T.words (T.strip text) of
                    _: level: _ | T.length level /= 1 || T.any (\c -> c < '0' || c > '9') level ->
                        "the precedence must be a single digit 0-9."
                    [_, _, opToken] | let n = T.dropWhileEnd (== ';') opToken, not (isOpName n) ->
                        "`" <> T.dropWhileEnd (== ';') opToken <> "` is not an operator name."
                    _ -> "expected `" <> kw <> " <0-9> <operator>;`."
                Right (StmtInfix n fx)
                    | fixLev fx > 9 -> Left $ badAt line "the precedecde must be a single digit 0-9."
                    | builtinOp n -> Left $ badAt line ("`" <> n <> "` is a builtin operator.")
                    | otherwise -> Right (M.insert n fx tab)
                Right _ -> Right tab
            | otherwise = Right tab

        startsFixity text = case T.words (T.stripStart text) of
            kw: _ | kw `elem` ["infixl", "infixr", "infix"] -> Just kw
            _ -> Nothing

        badAt line mes = "line " <> pack (show line) <> ": " <> mes

withSpan :: Parser E' -> Parser E'
withSpan p = do
    start <- getSourcePos
    expr  <- p
    end   <- getSourcePos
    return $ At (Span start end) expr

withPatSpan :: Parser P' -> Parser P'
withPatSpan p = do
    start <- getSourcePos
    r <- p
    end <- getSourcePos
    return $ PAt (Span start end) r

strayTvs :: T' -> [TypeVar]
strayTvs = \case
    TInt -> []
    TBool -> []
    TString -> []
    TFloat -> []
    TVar i -> [i | i < 0]
    TList t -> strayTvs t
    TTuple ts -> concatMap strayTvs ts
    TFunc a e b -> strayTvs a <> strayTvs b <> concatMap strayTvs (concat (concat (M.elems (effParams e))))
    TApp h t -> strayTvs h <> strayTvs t
    TCon _ as -> concatMap strayTvs as

---

colonTok :: Parser Char
colonTok = lexeme (char ':' <* notFollowedBy (char ':'))

parsePat :: Tabs -> Parser P'
parsePat tab = do
    h <- parsePatAtom tab
    m <- optional (try (colonTok *> parsePat tab))
    return $ case m of Nothing -> h; Just t -> PCons h t

parsePatAtom :: Tabs -> Parser P'
parsePatAtom tab = withPatSpan $
    parsePatParen tab <|> parsePatList tab <|> parsePatCtor tab <|> parsePatVar <|> parsePatBool <|> parsePatStr <|> parsePatInt

parsePatArg :: Tabs -> Parser P'
parsePatArg tab = withPatSpan $
    parsePatParen tab <|> parsePatList tab <|> parsePatVar <|> parsePatBool <|> parsePatStr <|> parsePatInt <|> (PCtor <$> qname <*> pure [])

parsePatStr :: Parser P'
parsePatStr = PStr <$> lexeme strLiteral

parsePatParen :: Tabs -> Parser P'
parsePatParen tab = do
    _ <- lexeme (char '(')
    ls <- sepBy1 (parsePat tab) comma
    _ <- lexeme (char ')')
    return $ case ls of
        [x] -> x
        es  -> PTuple es

parsePatList :: Tabs -> Parser P'
parsePatList tab = foldr PCons PNil <$> (lexeme (char '[') *> sepBy (parsePat tab) comma <* lexeme (char ']'))

parsePatVar :: Parser P'
parsePatVar = parseVar' >>= \n -> return $ if n == "_" then PWild else PVar n

parsePatInt :: Parser P'
parsePatInt = try $ do
    sign <- optional (lexeme (char '-'))
    n <- lexeme (decimal <* nextNotVar)
    return $ PInt (if sign == Just '-' then negate n else n)

parsePatBool :: Parser P'
parsePatBool = PBool <$> toBool (symbol "true" <|> symbol "false")

parseMatch :: Tabs -> Parser E'
parseMatch tab = withSpan $ Match
    <$> (symbol "match" *> parseExpr tab <* symbol "with")
    <*> sepBy1 (parseArm tab) (lexeme (char '|'))

parseArm :: Tabs -> Parser (P', E')
parseArm tab = (,) <$> (parsePat tab <* lexeme (string "->" <?> "->")) <*> parseExpr tab

parseCons :: Tabs -> Parser E'
parseCons tab = withSpan $ do
    h <- parseOpr tab 0
    m <- optional (try (colonTok *> parseCons tab))
    return $ case m of
        Nothing -> h
        Just t  -> App (App (Var "#cons") h) t

parsePatCtor :: Tabs -> Parser P'
parsePatCtor tab = do
    n <- qname
    m <- optional (fldBraces (char '=' <?> "=") (parsePat tab))
    case m of
        Just fs -> return $ PCtor ("$pat@" <> n <> "@" <> T.intercalate "," (map fst fs))
                                  (map snd fs)
        Nothing -> PCtor n <$> many (parsePatArg tab)

-- | `ability A p… = A { f' :: t, … } derived;`：为每个**尾撇**字段 f' 生成
-- 访问器 `def f { s :: A p… } = s.f';`（字典槽名用 s，与手写惯例一致）。
-- 非尾撇字段视为不公开，跳过；生成物与手写 def 同构，冲突交给 DuplicateDef。
deriveAbilityAccessors :: [(Int, Statement)] -> [(Int, Statement)]
deriveAbilityAccessors = concatMap step
  where
    step (ln, StmtAbility d)
        | dDerived d = (ln, StmtAbility d)
            : [(ln, StmtDef (accessor d f)) | f <- fieldNames d]
    step x = [x]

    fieldNames d = case dCtors d of
        [(_, args)] -> [f | (f, (_, i)) <- M.toList (dFields d)
                          , isJust (T.stripSuffix "'" f), i < length args]
        _ -> []

    accessor d f = Def base [ImplicitParam "s" abilityTy] Nothing
        (App (Var ("$fld@" <> f)) (Var "s"))
      where
        base = fromMaybe f (T.stripSuffix "'" f)
        abilityTy = TCon (dName d) (map TVar [0 .. length (dParams d) - 1])

recProgram :: Tabs -> [Statement] -> Either Text (FieldTab, [Statement])
recProgram tabs ss = do
    tab <- foldM addDecl (tbFld tabs) $ dataDeclsOf ss
    -- 字段表按**规范构造子名**登记；源码里的拼写（裸名 / 别名限定名）映射过去。
    -- 只在脱糖期间使用，返回的 FieldTab 保持干净（别名不跨模块串味）。
    let rtab = (tab, ctorSpellings tab (tbAlias tabs) (tbBare tabs))
    ss' <- mapM (recStmt rtab) ss
    return (tab, ss')
    where
        addDecl :: FieldTab -> DataDecl -> Either Text FieldTab
        addDecl tab d = return (foldl (addField d) (dropData (dName d) tab) (M.toList (dFields d)))

        dropData :: Text -> FieldTab -> FieldTab
        dropData n = M.filter (not . null) . M.map (filter (\fi -> fiData fi /= n))

        -- 跨 data 的同名字段现在被允许：字段名 → 多个 FieldInfo（各属一个构造子）。
        -- 同一 data 内的重名已由 parseDataCore 的 `duplicate field` 检查拦下。
        addField :: DataDecl -> FieldTab -> (Text, (Text, Int)) -> FieldTab
        addField d tab (f, (c, i)) = M.insert f (new : M.findWithDefault [] f tab) tab
            where
                new = FieldInfo
                    { fiCtor  = c
                    , fiData  = dName d
                    , fiIdx   = i
                    , fiArity = maybe 0 length (lookup c (dCtors d))
                    , fiSolo  = length (dCtors d) == 1
                    }

dataDeclsOf :: Program -> [DataDecl]
dataDeclsOf prs =
    [ d | stmt <- prs, d <- case stmt of
        StmtData x -> [x]
        StmtAbility x -> [x]
        _ -> []
    ]

recStmt :: RecTab -> Statement -> Either Text Statement
recStmt tab = \case
    StmtDef d -> StmtDef <$> recDecl tab d
    StmtImp d -> StmtImp <$> recDecl tab d
    StmtExpr e           -> StmtExpr <$> desugarE tab e
    s                    -> Right s
    where
        recDecl :: RecTab -> Decl -> Either Text Decl
        recDecl t (Def n ps sg body) = Def n ps sg <$> desugarE t body

desugarE :: RecTab -> E' -> Either Text E'
desugarE tab = go Nothing
  where
    -- pend：最近一层 At 的 span。记录字面量 `C { … }` 的 marker 是裸 Var（span 在
    -- 外层 At 上），「缺字段」这类错误要靠它定位到字面量本身而不是文件开头。
    go pend = \case
        Impossible m    -> Right (Impossible m)
        ImpHole i       -> Right (ImpHole i)
        ILit i          -> Right (ILit i)
        FLit d n den    -> Right (FLit d n den)
        NLit sc i       -> Right (NLit sc i)
        RLit sc d n den -> Right (RLit sc d n den)
        BLit b          -> Right (BLit b)
        SLit s          -> Right (SLit s)
        Var n           -> Right (Var n)
        ListLit es      -> ListLit <$> mapM (go pend) es
        TupleLit es     -> TupleLit <$> mapM (go pend) es
        Let n u v       -> Let n <$> go pend u <*> go pend v
        StrictLet n u v -> StrictLet n <$> go pend u <*> go pend v
        DictCall h a ds -> DictCall <$> go pend h <*> mapM (go pend) a
            <*> mapM (\d -> go pend (daExpr d) >>= \e -> return d { daExpr = e }) ds
        If b u v        -> If <$> go pend b <*> go pend u <*> go pend v
        BOpr o u v      -> BOpr o <$> go pend u <*> go pend v
        Lambda n b      -> Lambda n <$> go pend b
        AnnT e t        -> AnnT <$> go pend e <*> pure t
        At sp e         -> At sp <$> go (Just sp) e
        Match e as      -> Match <$> go pend e
            <*> mapM (\(p, b) -> (,) <$> desugarP tab p <*> go pend b) as
        App f a         -> do
            f' <- go pend f
            a' <- go pend a
            case spanOf f' of
                -- 只有记录构造 `C { f = v }` 在解析期脱糖（构造子名已写明，无歧义）。
                -- 字段访问 `$fld@`、更新 `$upd@` 保留为 marker，交给类型检查期按 scrutinee
                -- 的具体类型解析（Infer.inferFieldAccess / inferFieldUpdate）。
                (sp, Var n) | Just r <- T.stripPrefix "$rec@" n -> recBuild (pick sp pend) tab r a'
                _                        -> Right (App f' a')
        Handle b n ts r rb os -> Handle <$> go pend b <*> pure n <*> pure ts <*> pure r
            <*> go pend rb <*> mapM (\(o,x,k,e) -> (o,x,k,) <$> go pend e) os

    pick (Just s) _ = Just s
    pick Nothing q  = q

spanOf :: E' -> (Maybe Span, E')
spanOf = \case
    At sp e -> case spanOf e of
        (Nothing, e') -> (Just sp, e')
        (s, e')       -> (s, e')
    e -> (Nothing, e)

-- | 脱糖期间的查找表：字段表 + 「构造子拼写 → 规范名」。
-- 裸名来自 unqualified 导入，别名来自 `import M as A`（DN-030）。
type RecTab = (FieldTab, M.Map Text Text)

ctorFields :: Maybe Span -> RecTab -> Text -> Either Text (Text, [Text])
ctorFields sp (tab, spell) c = case hits of
    [] -> Left $ badSpan sp ("`" <> c <> "` is not a record constructor.")
    -- 尾段唯一匹配兜底：`A.C` / 裸名 `C` 都落到规范名上；尾段撞名就报歧义。
    _ | length (nub [fiCtor fi | (_, fi) <- hits]) > 1 -> Left $ badSpan sp
            ("`" <> c <> "` is ambiguous: " <> T.intercalate ", "
                (nub [fiCtor fi | (_, fi) <- hits]) <> "; rename one or import it qualified")
    -- 导入模块时字段表会 merge 出重复条目（同一 data/ctor/field）；去重，
    -- 否则记录构造会按重复的 order 生成多份参数。
    -- Leave visible source spellings for the normal alias pass. Rewriting to
    -- a canonical name here would resolve it a second time in the caller.
    _ -> Right (if M.member c spell then c else fiCtor (snd (head hits)), nub (map fst hits))
  where
    allFis = [(f, fi) | (f, fis) <- M.toList tab, fi <- fis]
    canon = M.findWithDefault c c spell
    tailOf n = case T.breakOnEnd "." n of
        (pre, rest) | not (T.null pre) -> rest
        _                              -> n
    exact = [(f, fi) | (f, fi) <- allFis, fiCtor fi == canon]
    hits = sortOn (fiIdx . snd) $ case exact of
        [] | T.any (== '.') c -> []
           | otherwise -> [(f, fi) | (f, fi) <- allFis, tailOf (fiCtor fi) == tailOf canon]
        _  -> exact

-- | 由字段表 + 两张导入表算出「拼写 → 规范构造子名」：
-- 裸名（`C`）与别名限定名（`A.C`）都映射到 `M.C`。
ctorSpellings :: FieldTab -> M.Map Text Text -> M.Map Text Text -> M.Map Text Text
ctorSpellings tab aliases bareMap =
    M.filter (`S.member` ctors) (M.union bareMap aliases)
  where
    ctors = S.fromList [fiCtor fi | fis <- M.elems tab, fi <- fis]

recBuild :: Maybe Span -> RecTab -> Text -> E' -> Either Text E'
recBuild sp tab rest a = case T.splitOn "@" rest of
    [c, flds] -> do
        (canon, order) <- ctorFields sp tab c
        given <- zipFields sp c (T.splitOn "," flds) a
        case [f | (f, _) <- given, f `notElem` order] of
            (f: _) -> Left $ badSpan sp ("`" <> f <> "` is not a field of `" <> c <> "`.")
            [] -> case [f | f <- order, f `notElem` map fst given] of
                (f: _) -> Left $ badSpan sp ("`" <> c <> "` still needs field `" <> f <> "`.")
                [] -> Right $ foldl App (Var canon) [v | f <- order, Just v <- [lookup f given]]
    _ -> Left $ badSpan sp "malformed record."

zipFields :: Maybe Span -> Text -> [Text] -> E' -> Either Text [(Text, E')]
zipFields sp c flds a = case a of
    TupleLit vs
        | length flds /= length vs -> Left $ badSpan sp (malformed c)
        | (d: _) <- dups flds -> Left $ badSpan sp ("field `" <> d <> "` is given twice.")
        | otherwise -> Right (zip flds vs)
    _ -> Left $ badSpan sp (malformed c)
    where
        malformed :: Text -> Text
        malformed n = "malformed record for `" <> n <> "`."

-- | 脱糖期错误的定位前缀：`sl:sc:el:ec:` 一行（Main 的 parseErrPos 认得四元组），
-- 便于 VS Code 把波浪线画在出问题的字面量上而不是文件开头。
badSpan :: Maybe Span -> Text -> Text
badSpan msp msg = case msp of
    Just (Span st en) ->
        let col sp = (unPos (sourceLine sp), unPos (sourceColumn sp))
            (sl, sc) = col st
            (el, ec) = col en
        in T.unlines
            [ T.intercalate ":" (map (pack . show) [sl, sc, el, ec]) <> ":", msg]
    Nothing -> msg

desugarP :: RecTab -> P' -> Either Text P'
desugarP tab = go Nothing
  where
    go pend = \case
        PAt sp p -> PAt sp <$> go (Just sp) p
        PCtor n ps | Just rest <- T.stripPrefix "$pat@" n -> patBuild pend tab rest ps
        PCtor n ps -> PCtor n <$> mapM (go pend) ps
        PCons u v  -> PCons <$> go pend u <*> go pend v
        PTuple ps  -> PTuple <$> mapM (go pend) ps
        p          -> Right p

patBuild :: Maybe Span -> RecTab -> Text -> [P'] -> Either Text P'
patBuild sp tab rest ps = case T.splitOn "@" rest of
    [c, flds] -> do
        let given = if T.null flds then [] else T.splitOn "," flds
        case dups given of
            (d: _) -> Left $ badSpan sp ("field `" <> d <> "` is given twice in the same pattern.")
            [] -> do
                (canon, order) <- ctorFields sp tab c
                ps' <- mapM (desugarP tab) ps
                case [f | f <- given, f `notElem` order] of
                    (f: _) -> Left $ badSpan sp ("`" <> f <> "` is not a field of `" <> c <> "`.")
                    [] -> Right $ PCtor canon
                        [case [k | (k, g) <- zip [0 :: Int ..] given, g == o] of
                             (k: _) -> ps' !! k
                             []     -> PWild
                        | o <- order]
    _ -> Left $ badSpan sp "malformed record pattern."
