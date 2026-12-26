{-# LANGUAGE OverloadedStrings, LambdaCase #-}
{-# LANGUAGE FlexibleContexts, ScopedTypeVariables #-}
module Main where

import Interp.Eval
import Interp.Parser
import Interp.Pretty
import Interp.Types
import Interp.TypeCheck
import Interp.Builtin
import Interp.Qualify
import Interp.Synonym

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Set as S
import qualified Data.Map as M
import qualified Data.Sequence as Seq
import Data.Char (isSpace)
import Data.Maybe (isJust)
import Text.Read (readMaybe)

import Control.Monad (forM_, unless, when, foldM)
import Control.Monad.Reader (runReaderT)
import Control.Monad.Except (runExceptT)
import Control.Monad.State (runState, StateT (runStateT))
import Control.Exception (try, IOException, SomeException, catch)

import System.IO (stderr, stdout, hFlush, isEOF, hSetBuffering, BufferMode (LineBuffering))
import Data.IORef (IORef, newIORef, readIORef, writeIORef, modifyIORef')
import System.IO.Unsafe (unsafePerformIO)
import Data.Time.Clock (UTCTime)
import System.Environment (getArgs)
import System.Exit (exitWith, ExitCode (ExitFailure))
import System.Directory (canonicalizePath, doesFileExist, getModificationTime, getFileSize)
import System.FilePath (takeDirectory, normalise, isAbsolute, (</>))
import System.Info (os)
import GHC.IO.Encoding (setLocaleEncoding, utf8)

import Data.Text (Text)
import Data.Char (toLower)
import Data.Either (isLeft, fromRight)
import Control.Monad.IO.Class (liftIO)

main :: IO ()
main = do
    setLocaleEncoding utf8
    args <- getArgs
    let mode = case args of
            ["--check-types", _] -> CheckOnly
            ["--check-json", _]  -> CheckOnly
            ["--check-server"]   -> CheckOnly
            _                    -> Execute
    base <- withPrelude mode initSession
    case args of
        ["--check-types", path] -> do
            writeIORef moduleMemoOn True
            checkTypesFile base path
        ["--check-server"] -> checkServer base
        ["--check-json",  path] -> checkTypesFile base path
        [path] -> runFile base path
        []     -> do
            TIO.putStrLn "HM interpreter. Type :q to quit."
            loop base base
        _      -> TIO.putStrLn "Usage: interp [file] | interp --check-types <file>"

loop :: Session -> Session -> IO ()
loop base s = do
    putStr "> "
    hFlush stdout
    done <- isEOF
    if done then TIO.putStrLn "Bye."
    else TIO.getLine >>= \line -> case T.strip line of
        ""      -> loop base s
        ":q"    -> TIO.putStrLn "Bye."
        ":help" -> help >> loop base s
        ":implicits" -> showImplicits s >> loop base s
        ":trace" -> showTrace s >> loop base s
        ":modules" -> showModules s >> loop base s
        ":reload" -> loop base =<< reloadAll base s
        src
            | Just e <- T.stripPrefix ":info " src -> queryInfo s (T.strip e) >> loop base s
            | Just e <- T.stripPrefix ":instances " src -> queryInstances s (T.strip e) >> loop base s
            | Just e <- T.stripPrefix ":resolve " src -> queryResolve s (T.strip e) >> loop base s
            | Just e <- T.stripPrefix ":explain " src -> queryExplain s (T.strip e) >> loop base s
            | Just e <- T.stripPrefix ":kind " src -> queryKind s e >> loop base s
            | Just e <- T.stripPrefix ":type-full " src -> queryFull s e >> loop base s
            | Just e <- T.stripPrefix ":t " src -> loop base =<< doTypeOf s e
            | Just p <- T.stripPrefix ":load " src -> loop base =<< loadFile base s (T.unpack (T.strip p))
            | Just a <- T.stripPrefix ":unimport " src ->
                loop base (unloadModule (T.strip (T.dropWhileEnd (== ';') (T.strip a))) s)
            | Just _ <- T.stripPrefix "import " src -> loop base =<< doImport base s src
            | T.isPrefixOf ":" src -> TIO.putStrLn ("Unknown command: " <> src <> ".") >> loop base s
            | otherwise -> case runProgWith (Tabs (sFixities s) (sFields s) (sessionAliasMap s) (sBare s)) src of
                Left perr -> TIO.putStrLn ("Parse Error:\n" <> perr) >> loop base s
                Right (tb, lprs) -> loop base . fst =<< execBatch True
                    (s { sFixities = tbFix tb, sFields = tbFld tb }) src lprs []

runFile :: Session -> FilePath -> IO ()
runFile base path = do
    -- DN-039：单次脚本运行是短命进程，模块缓存只在本次进程内生效（进程退出即弃），
    -- 同一条 import 链上重复出现的模块只编译一次（Entry 仍带 mtime+size 校验）。
    writeIORef moduleMemoOn True
    (_, ok) <- loadScript Execute True base base path
    unless ok $ exitWith (ExitFailure 1)

-- ============================================================
-- 编辑器支持：interp --check-types <file>
-- 只做解析 + 导入 + 类型检查（不求值、无副作用），把每个带 span 的表达式类型
-- 输出成一行 JSON，供 VS Code 扩展做“悬停显示类型”。见 docs/DesignNotes.md DN-009。
-- ============================================================
-- 检查模式进程内的模块缓存：同一个模块被多个 import 经过时不重复解析/类型检查
-- （Map 在 UDGraph 的依赖链里会被查两遍）。--check-server 常驻进程里跨请求复用，
-- 用文件 mtime+大小（含直接依赖的递归校验）做失效。REPL/运行模式禁用，
-- 避免编辑模块文件后拿到过期视图。
data MemoEntry = MemoEntry
    { meStamp :: UTCTime
    , meSize  :: Integer
    , meDeps  :: [FilePath]          -- 直接依赖的规范路径（递归校验）
    , meRef   :: ModuleRef
    , meMode  :: LoadMode
    , meView  :: Session
    }

{-# NOINLINE moduleMemo #-}
moduleMemo :: IORef (M.Map FilePath MemoEntry)
moduleMemo = unsafePerformIO (newIORef M.empty)

-- | 文件当前 (mtime, size)；读不到就 Nothing。
fileStamp :: FilePath -> IO (Maybe (UTCTime, Integer))
fileStamp p = do
    mt <- try (getModificationTime p) :: IO (Either IOException UTCTime)
    case mt of
        Left _   -> return Nothing
        Right t  -> do
            sz <- try (getFileSize p) :: IO (Either IOException Integer)
            return (either (const Nothing) (\s -> Just (t, s)) sz)

-- | 缓存条目是否仍有效：自身 stamp 一致，且直接依赖递归有效。
memoValid :: M.Map FilePath MemoEntry -> S.Set FilePath -> FilePath -> IO Bool
memoValid memo seen k
    | S.member k seen = return False
    | otherwise = case M.lookup k memo of
        Nothing -> return False
        Just e -> do
            st <- fileStamp k
            case st of
                Just (t, sz) | t == meStamp e && sz == meSize e ->
                    and <$> mapM (memoValid memo (S.insert k seen)) (meDeps e)
                _ -> return False

-- | 常驻检查进程：stdin 每行一个文件路径，每个请求输出一行 JSON。
-- 复用进程内的 prelude 与模块缓存（模块按 mtime 失效），保存后的温启动只查目标文件。
checkServer :: Session -> IO ()
checkServer base = do
    writeIORef moduleMemoOn True
    hSetBuffering stdout LineBuffering
    go
  where
    go = do
        done <- isEOF
        if done then return ()
        else do
            line <- TIO.getLine
            let path = T.unpack (T.strip line)
            if null path then go else do
                checkTypesFile base path
                    `catch` \(e :: SomeException) ->
                        emitCheckJson "" [] [] Nothing
                            [(Nothing, "E0901", "check-server: " <> T.pack (show e))]
                hFlush stdout
                go

{-# NOINLINE moduleMemoOn #-}
moduleMemoOn :: IORef Bool
moduleMemoOn = unsafePerformIO (newIORef False)

checkTypesFile :: Session -> FilePath -> IO ()
checkTypesFile base path = do
    -- 若检查的就是 prelude 文件本身，不能再叠一层“已加载的 prelude”，
    -- 否则它自己声明的 data Unit 等会撞成 Duplicate data declaration。
    preludeSelf <- sameFile path preludePath
    let base0 = if preludeSelf then initSession else base
    src <- readFileSafe path
    case src of
        Left msg ->
            emitCheckJson "" [] [] Nothing
                [(Just (1, 1, 1, 1), "E0501", "Cannot read " <> T.pack path <> " : " <> msg)]
        Right content -> do
            let parsedImps = [(i, l, parseImportLineText path l) | (i, l) <- importLinesWithNo content]
            (s1, impDiags) <- loadImportsBestEffort base0 (dirOf path) parsedImps
            case runProgWithAt path (Tabs (sFixities s1) (sFields s1) (sessionAliasMap s1) (sBare s1)) (stripModuleHeader (blanckImportLines content)) of
                Left perr ->
                    let dspan = parseErrSpan perr
                    in emitCheckJson content [] (symbolsOf s1 Nothing) Nothing
                         ((dspan, "E0001", "Parse Error:\n" <> stripOwnPos perr) : impDiags)
                Right (_tb, lprs)
                    | Just (d0, msg) <- checkBareClash [d | (_, _, Right d) <- parsedImps] (map snd lprs) ->
                        emitCheckJson content [] (symbolsOf s1 Nothing) Nothing
                            ((importSpanOfDecl parsedImps d0, "E0502", msg) : impDiags)
                Right (_tb, lprs) ->
                    case expandProgram (sSyns s1)
                            (map (renameTypeRefStmt (sBare s1) . resolveAliasStmt (sessionAliasMap s1) . snd) lprs) of
                        Left msg -> emitCheckJson content [] (symbolsOf s1 Nothing) Nothing
                                        ((Nothing, "E0100", msg) : impDiags)
                        Right (_syns, prs) -> do
                            let (tcRes, checkedState) = runState
                                    (runExceptT (runReaderT
                                        (programChecker (sTEnv s1) (sImp s1) prs)
                                        (sDEnv s1)))
                                    ((sNext s1) { inspection = Just emptyInspection })
                            case tcRes of
                                Left terr ->
                                    let (msp, code, dmsg) = diagOfLocated content terr
                                        msp' = case msp of
                                            Just _  -> msp
                                            Nothing -> secondDefSpan content lprs terr
                                    in emitCheckJson content [] (symbolsOf s1 Nothing) Nothing
                                        ((msp', code, dmsg) : impDiags)
                                Right checked -> do
                                    let defsList =
                                            [ (line, n, prettyS' sch)
                                            | (i, ((line, stmt), _)) <- zip [0..] (zip lprs prs)
                                            , n <- case stmt of
                                                StmtDef (Def nm _ _ _) -> [nm]
                                                StmtImp (Def nm _ _ _) -> [nm]
                                                _ -> []
                                            , Just (TyDef _ sch) <- [M.lookup i (cTypes checked)]
                                            ]
                                    TIO.putStrLn $ renderCheckJson
                                        (maybe emptyInspection id (inspection checkedState))
                                        content defsList (symbolsOf s1 (Just checked)) impDiags (Just checked)

-- | 逐条扫 import 语句：返回 (起始行号, 语句文本, 结束行号)。
-- 支持跨行：括号没配平就继续吃下一行（`import M (a,` / `  b) unqualified`，
-- 以及跨行的 `hiding (…)`）；遇到下一条 import 或文件末尾就停（写歪了照常报错）。
importSpans :: Text -> [(Int, Text, Int)]
importSpans t = go 1 (T.lines (maskComments t))
  where
    go _ [] = []
    go n (l : ls)
        | isImportLine l =
            let (acc, rest0, endNo) = gather n [l] (netParens l) ls
            in (n, T.intercalate "\n" (reverse acc), endNo) : go (endNo + 1) rest0
        | otherwise = go (n + 1) ls
    gather n acc b ls
        | b > 0, l : ls' <- ls, not (isImportLine l) = gather (n + 1) (l : acc) (b + netParens l) ls'
        | otherwise = (acc, ls, n)

isImportLine :: Text -> Bool
isImportLine l = case T.stripPrefix "import " (T.stripStart l) of
    Just _  -> True
    Nothing -> False

-- | 一行（或一段）里圆括号的净数；字符串字面量里的括号不计数。
netParens :: Text -> Int
netParens = go False 0 . T.unpack
  where
    go _ k [] = k
    go st k (c : cs)
        | c == '"'  = go (not st) k cs
        | st        = go st k cs
        | c == '('  = go st (k + 1) cs
        | c == ')'  = go st (k - 1) cs
        | otherwise = go st k cs

-- | 带行号的 import 语句（与 importLines 同判定，保留起始行号供诊断定位）。
importLinesWithNo :: Text -> [(Int, Text)]
importLinesWithNo t = [(s, T.strip txt) | (s, txt, _) <- importSpans t]

-- | 尽力加载 import：失败的收集成诊断（定位到 import 行），成功的照常应用；
-- 坏一个 import 不再让整文件失去类型信息（B）。
loadImportsBestEffort :: Session -> FilePath -> [(Int, Text, Either Text ImportDecl)]
                      -> IO (Session, [Diagnostic])
loadImportsBestEffort base dir = go base []
  where
    -- 诊断范围覆盖整条 import 语句（含跨行），红色波浪线不再缩成一个点。
    atLine i txt =
        let ls = T.splitOn "\n" txt
        in Just (i, 1, i + length ls - 1, T.length (last ls) + 1)
    go s acc [] = return (s, reverse acc)
    go s acc ((i, txt, Left e) : rest) =
        go s ((atLine i txt, "E0502", "Import Error: " <> e) : acc) rest
    go s acc ((i, txt, Right d) : rest) = do
        rr <- resolveImportDecl dir d
        case rr of
            Left err -> go s ((atLine i txt, "E0502", "Import Error: " <> err) : acc) rest
            Right (disp, resolved) -> case checkImportTarget s d resolved of
                Left err -> go s ((atLine i txt, "E0502", "Import Error: " <> err) : acc) rest
                Right () -> do
                    r <- loadModule CheckOnly False base [] (importAlias d) disp resolved
                    case r of
                        Left err -> go s ((atLine i txt, "E0502", "Import Error: " <> err) : acc) rest
                        Right (ref, view) -> case applyLoaded True d s ref view of
                            Left err -> go s ((atLine i txt, "E0502", "Import Error: " <> err) : acc) rest
                            Right s' -> go s' acc rest

-- | 按具体的 import 声明找那段语句的 4 元组范围。不能按别名找：DN-035 之后
-- 两个模块可以共享同一个默认别名，按别名匹配会落到错的那条 import 上。
importSpanOfDecl :: [(Int, Text, Either Text ImportDecl)] -> ImportDecl -> Maybe (Int, Int, Int, Int)
importSpanOfDecl imps d0 = case [spanOf i txt | (i, txt, Right d) <- imps, d == d0] of
    s: _ -> Just s
    []   -> Nothing
  where
    spanOf i txt =
        let ls = T.splitOn "\n" txt
        in (i, 1, i + length ls - 1, T.length (last ls) + 1)

-- | 错误没带 span 时的兜底：DuplicateDef 指到同名 def 的第二次定义整行。
secondDefSpan :: Text -> [(Int, Statement)] -> Located TypeError -> Maybe (Int, Int, Int, Int)
secondDefSpan content lprs (Located Nothing (DuplicateDef n)) =
    case [ln | (ln, stmt) <- lprs, stmtDefName stmt == Just n] of
        (_ : ln : _) -> Just (ln, 1, ln, lineLen ln + 1)
        _            -> Nothing
  where
    lineLen ln = maybe 1 T.length (indexMaybe (ln - 1) (T.lines content))
    indexMaybe k xs = case drop k xs of
        x: _ -> Just x
        []   -> Nothing
secondDefSpan _ _ _ = Nothing

stmtDefName :: Statement -> Maybe Text
stmtDefName = \case
    StmtDef (Def n _ _ _) -> Just n
    StmtImp (Def n _ _ _) -> Just n
    _                     -> Nothing

-- | 解析错误的第一行定位：Megaparsec 的 @path:line:col:@ 取 (line, col, line, col+1)；
-- 脱糖期错误（badSpan）自带四元组 @sl:sc:el:ec:@，直接整段返回。
parseErrSpan :: Text -> Maybe (Int, Int, Int, Int)
parseErrSpan msg = case T.lines msg of
    (l0 : _) -> case ownPos l0 of
        Just s4 -> Just s4
        Nothing -> case reverse (T.splitOn ":" l0) of
            ("" : col : ln : _) ->
                (\n c -> (n, c, n, c + 1)) <$> rd ln <*> rd col
            (_ : col : ln : _) ->
                (\n c -> (n, c, n, c + 1)) <$> rd ln <*> rd col
            _ -> Nothing
    _ -> Nothing
  where
    rd :: Text -> Maybe Int
    rd = readMaybe . T.unpack

-- | 脱糖期错误（Parser.badSpan）自带 @sl:sc:el:ec:@ 前缀行；JSON 诊断已把
-- 位置放进 sl/sc/el/ec，消息正文里去掉这行；CLI 文本模式保留。
ownPos :: Text -> Maybe (Int, Int, Int, Int)
ownPos l0 = case reverse (T.splitOn ":" l0) of
    ("" : ec : el : sc : sl : _)
        | Just e <- rd ec, Just d <- rd el, Just c <- rd sc, Just b <- rd sl
        -> Just (b, c, d, e)
    _ -> Nothing
  where
    rd :: Text -> Maybe Int
    rd = readMaybe . T.unpack

stripOwnPos :: Text -> Text
stripOwnPos msg = case T.lines msg of
    (l0 : rest) | Just _ <- ownPos l0 -> T.unlines rest
    _ -> msg

emitCheckJson :: Text -> [(Int, Text, Text)] -> [(Text, S')] -> Maybe CProgram
              -> [Diagnostic] -> IO ()
emitCheckJson content defsList symbolsList mc extraDiags =
    TIO.putStrLn (renderCheckJson emptyInspection content defsList symbolsList extraDiags mc)

-- | 本文件可见的所有名字及其泛化 scheme：本文件定义（含构造子/操作）覆盖
-- prelude / import 的同名条目，供 hover 显示“定义处泛化类型”。
symbolsOf :: Session -> Maybe CProgram -> [(Text, S')]
symbolsOf s mc =
    [ (n, sch) | (n, sch) <- M.toList env, not (internalSym n) ]
    <> [ (mrAlias r <> T.drop (T.length (mrName r)) n, sch)
       | (_, r) <- M.toList (sImports s)
       , mrAlias r /= mrName r
       , not (T.null (mrName r))
       , (n, sch) <- M.toList env
       , (mrName r <> ".") `T.isPrefixOf` n
       ]
  where
    env = case mc of
        Just c  -> M.union (cTEnv c) (sTEnv s)
        Nothing -> sTEnv s
    -- 内部实现名不进 hover 的符号表（$fieldErr、#cons、$dictHint@… 等）；`$` 是用户算子，保留。
    internalSym n = n /= "$" && (T.isPrefixOf "$" n || T.isPrefixOf "#" n)

type Diagnostic = (Maybe (Int, Int, Int, Int), Text, Text)

-- | 把 Located TypeError 的 span 转成「裁过尾空白的 4 元组」诊断。
diagOfLocated :: Text -> Located TypeError -> Diagnostic
diagOfLocated content (Located msp err) =
    ( case msp of
        Just sp ->
            let (a, b) = spanStart sp
                (d0, e0) = spanEnd sp
                (d, e) = trimSpanEnd content a b d0 e0
            in Just (a, b, d, e)
        Nothing -> Nothing
    , diagnosticCode err, prettyTypeError err )

renderCheckJson :: Inspection -> Text -> [(Int, Text, Text)] -> [(Text, S')]
                -> [Diagnostic] -> Maybe CProgram -> Text
renderCheckJson info content defsList symbolsList extraDiags mc =
       "{\"version\":2,\"types\":[" <> T.intercalate "," (map typeObj (maybe [] cSpanTypes mc)) <> "]"
    <> ",\"defs\":[" <> T.intercalate "," (map defObj defsList) <> "]"
    <> ",\"resolutions\":[" <> T.intercalate "," (map selectionObj (M.toList (selections info))) <> "]"
    <> ",\"symbols\":[" <> T.intercalate "," (map symObj symbolsList) <> "]"
    <> ",\"diagnostics\":[" <> T.intercalate "," (map diagObj (extraDiags <> cDiags)) <> "]}"
  where
    cDiags = case mc of
        Nothing -> []
        Just cp ->
            [ diagOfLocated content loc
            | (_, TyDefFailed loc) <- M.toList (cTypes cp) ]
            <> [ diagOfLocated content loc
               | (_, TyExpr (Left loc)) <- M.toList (cTypes cp) ]

    global = M.fromList symbolsList
    referenceName sp = case M.lookup sp (references info) of
        Just (n,sch) | M.lookup n global == Just sch -> quote n
        _ -> "null"
    evidenceFields ev =
        "\"slot\":" <> maybe "null" quote (evSlot ev)
        <> ",\"required\":" <> quote (displayType (evRequired ev))
        <> ",\"selected\":" <> quote (evSelected ev)
        <> ",\"source\":" <> quote (if evExplicit ev then "explicit" else "automatic")
        <> ",\"children\":[" <> T.intercalate ","
            ["{" <> evidenceFields child <> "}" | child <- evChildren ev] <> "]"
    selectionObj ((sp,_),ev) = position sp <> "," <> evidenceFields ev <> "}"
    position sp =
        let (sl, sc) = spanStart sp
            (el0, ec0) = spanEnd sp
            (el, ec) = trimSpanEnd content sl sc el0 ec0
        in "{\"sl\":" <> int sl <> ",\"sc\":" <> int sc
           <> ",\"el\":" <> int el <> ",\"ec\":" <> int ec
    typeObj (sp,t) = position sp <> ",\"symbol\":" <> referenceName sp
           <> ",\"t\":" <> quote (prettyT' t)
           <> ",\"display\":" <> quote (compact (schemeView (Forall S.empty [] t))) <> "}"

    defObj (ln, nm, ty) =
        "{\"line\":" <> int ln <> ",\"name\":\"" <> jsonEscape nm
        <> "\",\"t\":\"" <> jsonEscape ty <> "\"}"

    symObj (nm, sch) =
        let view = schemeView sch
            legacy = if any (< 0) (varOrder (sType sch)) then detailed view else prettyS' sch
            slot (n,t,auto) = "{\"name\":" <> quote n <> ",\"type\":" <> quote t
                       <> ",\"automatic\":" <> (if auto then "true" else "false") <> "}"
        in "{\"name\":" <> quote nm <> ",\"t\":" <> quote legacy
           <> ",\"display\":" <> quote (compact view) <> ",\"full\":" <> quote (detailed view)
           <> ",\"slots\":[" <> T.intercalate "," (map slot (slots view)) <> "]}"

    quote t = "\"" <> jsonEscape t <> "\""

    diagObj (mspan, code, msg) =
        let (sl, sc, el, ec) = case mspan of
                Just s4 -> s4
                Nothing -> (1, 1, 1, 1)
        in "{\"sl\":" <> int sl <> ",\"sc\":" <> int sc
           <> ",\"el\":" <> int el <> ",\"ec\":" <> int ec
           <> ",\"code\":\"" <> code <> "\",\"severity\":\"error\""
           <> ",\"msg\":\"" <> jsonEscape msg <> "\"}"

    int :: Int -> Text
    int = T.pack . show

-- | 解析器 span 的末端会吃掉尾随空白（包括换行）；按源码字符偏移回退到最后一个非空白
-- 字符之后，且不早于 span 起点。这样 do 块里跨行的末表达式不会把换行/`}` 也框进范围。
trimSpanEnd :: Text -> Int -> Int -> Int -> Int -> (Int, Int)
trimSpanEnd content sl sc el ec =
    let startOff = posToOffset sl sc
        endOff   = posToOffset el ec
        k = max startOff (T.length (T.dropWhileEnd isSpace (T.take endOff content)))
    in offsetToPos k
  where
    ls = T.splitOn "\n" content
    posToOffset ln col = sum [ T.length l + 1 | l <- take (ln - 1) ls ] + (col - 1)
    offsetToPos k = go 1 0 ls
      where
        go ln _ [] = (ln, 1)
        go ln start (l : rest)
            | k <= start + T.length l = (ln, k - start + 1)
            | otherwise               = go (ln + 1) (start + T.length l + 1) rest

jsonEscape :: Text -> Text
jsonEscape = T.concatMap esc
  where
    esc '"'  = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc c    = T.singleton c

-- 批处理：类型检查 + 求值 + 提交。事务性由调用方保证（失败返回输入 session）。
-- 检查模式连 Prelude 和传递依赖也只安装静态信息。loud 仅控制运行时回显。
data LoadMode = CheckOnly | Execute deriving Eq

report :: LoadMode -> Text -> IO ()
report CheckOnly = TIO.hPutStrLn stderr
report Execute = TIO.putStrLn

loadBatch :: LoadMode -> Bool -> Session -> Text -> [(Int, Statement)] -> [(Int, Text)] -> IO (Session, Bool)
loadBatch Execute = execBatch
loadBatch CheckOnly = \_ ss src lprs _ -> case checkBatch ss src lprs of
    Left msg -> report CheckOnly msg >> pure (ss, False)
    Right s -> pure (s, True)

checkBatch :: Session -> Text -> [(Int, Statement)] -> Either Text Session
checkBatch ss src lprs = do
    (syns, prs) <- expandProgram (sSyns ss)
        (map (renameTypeRefStmt (sBare ss) . resolveAliasStmt (sessionAliasMap ss) . snd) lprs)
    let denv = mergeDEnv (buildProgramDEnv prs) (sDEnv ss)
        (result, n) = inferBatch ss prs
        failAt = Left . prettyTypeErrorWith (sBatch ss) src
        validate (TyDefFailed e) = failAt e
        validate (TyExpr (Left e)) = failAt e
        validate (TyDefSkipped _) = Left "skipped definition"
        validate _ = Right ()
    case result of
        Left e -> failAt e
        Right checked -> do
            mapM_ validate (cTypes checked)
            pure (installTypes syns prs denv checked n ss)

inferBatch :: Session -> Program -> (Either (Located TypeError) CProgram, Counter)
inferBatch ss prs = runState
    (runExceptT (runReaderT (programChecker (sTEnv ss) (sImp ss) prs) (sDEnv ss))) (sNext ss)

installTypes :: SynTable -> Program -> DEnv -> CProgram -> Counter -> Session -> Session
installTypes pendingSyns prs denv checked n ss = ss
    { sTEnv   = foldr M.delete (M.union nTEnv (sTEnv ss)) stale
    , sEnv    = foldr M.delete (sEnv ss) stale
    , sNext   = n
    , sDEnv   = denv
    , sFields = M.filter (not . null)
          . M.map (filter (\fi -> fiCtor fi `notElem` stale))
          $ sFields ss
    , sImp    = newImp <> filter (`notElem` newImp) (sImp ss)
    , sSyns   = pendingSyns
    }
  where
    tps = cTypes checked
    nTEnv = cTEnv checked
    newCs = concatMap (map fst . dCtors) (dataDeclsOf prs)
    stale = [c | d <- dataDeclsOf prs, Just cs <- [M.lookup (dName d) (denvDatas (sDEnv ss))]
        , c <- cs, c `notElem` newCs]
    newImp = [nm | (i, st) <- zip [0..] prs, StmtImp (Def nm _ _ _) <- [st], Just (TyDef _ _) <- [M.lookup i tps]]

execBatch :: Bool -> Session -> Text -> [(Int, Statement)] -> [(Int, Text)] -> IO (Session, Bool)
execBatch loud ss src lprs perr =
    case expandProgram (sSyns ss)
            (map (renameTypeRefStmt (sBare ss) . resolveAliasStmt (sessionAliasMap ss) . snd) lprs) of
    Left msg -> TIO.putStrLn ("Type Error:\n" <> msg) >> return (ss, False)
    Right (syns, prs) ->
        execBatch' syns loud ss src (zip (map fst lprs) prs) perr

execBatch' :: SynTable -> Bool -> Session -> Text -> [(Int, Statement)] -> [(Int, Text)] -> IO (Session, Bool)
execBatch' pendingSyns loud ss src lprs perr = do
    let prs = map snd lprs
        denv = mergeDEnv (buildProgramDEnv prs) (sDEnv ss)
        (tsRes, n) = inferBatch ss prs
        defBad = \case
            TyDefFailed _ -> True
            TyDefSkipped _ -> True
            _ -> False
    case tsRes of
        Left terr -> do
            TIO.putStrLn (T.pack (show (errLine terr)) <> ":")
            TIO.putStrLn ("Type Error:\n" <> prettyTypeErrorWith (sBatch ss) src terr)
            return (ss { sNext = n }, False)
        Right checked -> do
            let tps = cTypes checked
            if any defBad (M.elems tps) then do
                if loud then printBatch (sBatch ss) src lprs tps M.empty perr
                else mapM_ (\e -> do
                    TIO.putStrLn (T.pack (show (errLine e)) <> ":")
                    TIO.putStrLn ("Type Error:\n" <> prettyTypeErrorWith (sBatch ss) src e)
                    ) [e | TyDefFailed e <- M.elems tps]
                return (ss { sNext = n}, False)
            else do
                let (resNext, resUsed) = sResume ss
                    initialRuntime = emptyRuntime { rtResumeNext = resNext, rtResumeUsed = resUsed }
                    host "FileIO" "readFileRaw" (VStr path) = do
                        result <- liftIO (try (TIO.readFile (T.unpack path)) :: IO (Either IOException Text))
                        return $ either (left . T.pack . show) (right . VStr) result
                    host "FileIO" "writeFileRaw" (VTuple [VStr path, VStr content]) = do
                        result <- liftIO (try (TIO.writeFile (T.unpack path) content) :: IO (Either IOException ()))
                        return $ either (left . T.pack . show) (const (right (VCtor "Unit" 0 []))) result
                    host eff operation value = defaultHost eff operation value
                    left msg = VCtor "Left" 1 [VStr msg]
                    right v = VCtor "Right" 1 [v]
                (evRes, runtime) <- runStateT (runReaderT (runExceptT (evalCheckedProgramWith host checked)) (sEnv ss)) initialRuntime
                let logged = ss { sTrace = rtLog runtime, sNext = n, sResume = (rtResumeNext runtime, rtResumeUsed runtime)}
                replayOutput (rtLog runtime)
                case evRes of
                    Left eerr -> do
                        TIO.putStrLn ("Eval Error:\n" <> prettyEvalErrorWith (sBatch ss) src eerr)
                        return (logged, False)
                    Right (env', vals) -> do
                        when loud $ printBatch (sBatch ss) src lprs tps vals perr
                        let ok   = not (any isLeft (M.elems vals))
                                && not (any (\case TyExpr (Left _) -> True; _ -> False) (M.elems tps))
                        return (installTypes pendingSyns prs denv checked n (logged { sEnv = env' }), ok)

queryType :: Session -> Text -> Either Text T'
queryType s text = do
    ty <- parseTypeQuery (T.dropWhileEnd (== ';') (T.strip text))
    let stmt = StmtExpr (AnnT (Var "$query") ty)
    (_,prs) <- expandProgram (sSyns s)
        [renameTypeRefStmt (sBare s) (resolveAliasStmt (sessionAliasMap s) stmt)]
    case prs of
        [StmtExpr (AnnT _ t)] -> Right t
        _ -> Left "Expected a type."

queryKind :: Session -> Text -> IO ()
queryKind s text = TIO.putStrLn $ case queryType s text of
    Left e -> e
    Right t -> case kindOf (sDEnv s) t of
        Left e -> prettyTypeError e
        Right k -> T.strip text <> " : " <> prettyKind k

displayType :: T' -> Text
displayType t = compact (schemeView (Forall S.empty [] t))

showEvidence :: Text -> Evidence -> Text
showEvidence indent ev =
    indent <> maybe "" (<> " = ") (evSlot ev) <> evSelected ev <> " : " <> displayType (evRequired ev)
    <> (if evExplicit ev then " (explicit)" else " (automatic)")
    <> T.concat ["\n" <> showEvidence (indent <> "  ") child | child <- evChildren ev]

queryInfo :: Session -> Text -> IO ()
queryInfo s n = case lookup n (symbolsOf s Nothing) of
    Nothing -> queryKind s n
    Just sch -> do
        let view = schemeView sch
        TIO.putStrLn (n <> " :: " <> detailed view)
        forM_ (slots view) $ \(k,t,auto) ->
            TIO.putStrLn ("  @{" <> k <> " = ...} : " <> t <> if auto then " (generated name)" else "")

queryInstances :: Session -> Text -> IO ()
queryInstances s text = case queryType s text of
    Right (TCon name []) -> do
        let hits = [n <> " :: " <> detailed (schemeView sch) | n <- sImp s
                   , Just sch <- [M.lookup n (sTEnv s)], TCon h _ <- [sType sch], h == name]
        TIO.putStrLn (if null hits then "(no visible instances)" else T.intercalate "\n" hits)
    Left err -> TIO.putStrLn err
    _ -> TIO.putStrLn "Expected a constructor such as Show."

queryResolve :: Session -> Text -> IO ()
queryResolve s text = TIO.putStrLn $ either id id $ do
    ty <- queryType s text
    unless (null (varOrder ty)) (Left "Expected a closed type such as Show Int.")
    case kindOf (sDEnv s) ty of
        Left err -> Left (prettyTypeError err)
        Right k -> unless (k == Star) (Left "Expected a fully applied type.")
    case fst (runState (runExceptT (runReaderT
            (resolveQuery (sTEnv s) (sImp s) ty) (sDEnv s))) (sNext s)) of
        Left (Located _ err) -> Left (prettyTypeError err)
        Right ev -> Right (showEvidence "" ev)

queryExplain :: Session -> Text -> IO ()
queryExplain s text = TIO.putStrLn $ either id id $ do
    let tabs = Tabs (sFixities s) (sFields s) (sessionAliasMap s) (sBare s)
    expr <- runWith tabs (T.dropWhileEnd (== ';') text)
    (_,prs) <- expandProgram (sSyns s)
        [renameTypeRefStmt (sBare s) (resolveAliasStmt (sessionAliasMap s) (StmtExpr expr))]
    let (result,st) = runState (runExceptT (runReaderT
            (programChecker (sTEnv s) (sImp s) prs) (sDEnv s)))
            ((sNext s) { inspection = Just emptyInspection })
        failure = Left . prettyTypeErrorWith (sBatch s) text
    case result of
        Left err -> failure err
        Right cp -> case M.elems (cTypes cp) of
            [TyExpr (Left err)] -> failure err
            [TyExpr (Right ty)] -> Right $ T.intercalate "\n" $
                displayType ty : map (showEvidence "  ") (maybe [] (M.elems . selections) (inspection st))
            _ -> Left "Expected an expression."

queryFull :: Session -> Text -> IO ()
queryFull s text = TIO.putStrLn $ either id id $ do
    let tabs = Tabs (sFixities s) (sFields s) (sessionAliasMap s) (sBare s)
    expr <- runWith tabs (T.dropWhileEnd (== ';') (T.strip text))
    (_,prs) <- expandProgram (sSyns s)
        [renameTypeRefStmt (sBare s) (resolveAliasStmt (sessionAliasMap s) (StmtExpr expr))]
    case prs of
        [StmtExpr expr'] | Just n <- bareName expr', Just sch <- M.lookup n (sTEnv s), any (< 0) (sVars sch) -> Right (detailed (schemeView sch))
        [StmtExpr e] -> case fst (runState (runExceptT (runReaderT
                (typeOfExprWE (sTEnv s) [sImp s] e) (sDEnv s))) (sNext s)) of
            Left err -> Left (prettyTypeErrorWith (sBatch s) text err)
            Right (sch,now) -> Right (detailed (schemeView sch) <>
                if now == emptyEff then "" else "\nEffects: " <> prettyEff now)
        _ -> Left "Expected an expression."

  where
    bareName (At _ e) = bareName e
    bareName (Var n) = Just n
    bareName _ = Nothing

doTypeOf :: Session -> Text -> IO Session
doTypeOf s e = case runWith (Tabs (sFixities s) (sFields s) (sessionAliasMap s) (sBare s)) (T.dropWhileEnd (== ';') (T.strip e)) of
    Left perr -> TIO.putStrLn ("Parse Error:\n" <> perr) >> return s
    Right ex -> case expandProgram (sSyns s)
            [renameTypeRefStmt (sBare s) (resolveAliasStmt (sessionAliasMap s) (StmtExpr ex))] of
      Left msg -> TIO.putStrLn ("Type Error:\n" <> msg) >> return s
      Right (_, prs) -> case prs of
        [StmtExpr e'] ->do
            let (tcRes, n) = runState (runExceptT (runReaderT (typeOfExprWE (sTEnv s) [sImp s] e') (sDEnv s))) (sNext s)
            case tcRes of
                Left terr -> TIO.putStrLn $ "Type Error:\n" <> prettyTypeErrorWith (sBatch s) e terr
                Right (sch, now) -> do
                    TIO.putStrLn $ "Type: " <> prettyS' sch
                    when (now /= emptyEff) $ TIO.putStrLn ("Effects: " <> prettyEff now)
            return s { sNext = n }
        _ -> do
            let (tcRes, n) = runState (runExceptT (runReaderT (programChecker (sTEnv s) (sImp s) prs) (sDEnv s))) (sNext s)
            case tcRes of
                Left terr -> TIO.putStrLn $ "Type Error:\n" <> prettyTypeErrorWith (sBatch s) e terr
                Right checked ->
                    forM_ (M.toAscList (cTypes checked)) $ \(_, info) -> case info of
                        TyExpr (Left terr) -> TIO.putStrLn $ "Type Error:\n" <> prettyTypeErrorWith (sBatch s) e terr
                        TyExpr (Right tp)  -> TIO.putStrLn $ "Type : " <> prettyT' tp
                        TyDef na sch       -> TIO.putStrLn $ "def " <> na <> " : " <> prettyS' sch
                        TyDefFailed terr   -> TIO.putStrLn $ "Type Error:\n" <> prettyTypeErrorWith (sBatch s) e terr
                        TyDefSkipped _     -> TIO.putStrLn "Not checked."
            return s { sNext = n }

-- ============================================================
-- 脚本模式：`:load` 与 `interp file`。文件内容按顺序并入 session，
-- 文件内的 import 按模块加载（隔离编译）后合并导出。
-- ============================================================

loadFile :: Session -> Session -> FilePath -> IO Session
loadFile base s path = fst <$> loadScript Execute False base s path

loadScript :: LoadMode -> Bool -> Session -> Session -> FilePath -> IO (Session, Bool)
loadScript mode loud base s0 path = do
    src <- readFileSafe path
    case src of
        Left msg -> do
            report mode ("Cannot read " <> T.pack path <> " : " <> msg <> ".")
            return (s0, False)
        Right content -> do
            let dir = dirOf path
            case traverse (parseImportLineText path) (importLines content) of
                Left err -> report mode err >> return (s0, False)
                Right imps -> do
                    (s1, ok1) <- foldM (loadOne dir) (s0, True) imps
                    if not ok1 then return (s1, False) else do
                        let body = stripModuleHeader (blanckImportLines content)
                        case runProgWithAt path (Tabs (sFixities s1) (sFields s1) (sessionAliasMap s1) (sBare s1)) body of
                            Left perr -> report mode ("Parse Error:\n" <> perr) >> return (s1, False)
                            Right (_tb, lprs)
                                | Just (_, msg) <- checkBareClash imps (map snd lprs) ->
                                    report mode ("Import Error: " <> msg) >> return (s1, False)
                            Right (tb, lprs) -> do
                                (s2, ok2) <- loadBatch mode loud
                                    (s1 { sFixities = tbFix tb, sFields = tbFld tb, sBatch = T.pack path })
                                    body lprs []
                                return (s2, ok2)
  where
    loadOne _ acc@(_, False) _ = return acc
    loadOne dir (s, _) d = do
        rr <- resolveImportDecl dir d
        case rr of
            Left err -> report mode ("Import Error: " <> err) >> return (s, False)
            Right (disp, resolved) -> case checkImportTarget s d resolved of
                Left err -> report mode ("Import Error: " <> err) >> return (s, False)
                Right () -> do
                    r <- loadModule mode loud base [] (importAlias d) disp resolved
                    case r of
                        Left err -> report mode ("Import Error: " <> err) >> return (s, False)
                        Right (ref, view) -> case applyLoaded True d s ref view of
                            Left err -> report mode ("Import Error: " <> err) >> return (s, False)
                            Right s' -> return (s', True)

-- ============================================================
-- 模块模式：import 的加载、导出集合、裁剪与合并。
-- ============================================================

-- | 加载一个模块。base 是 Prelude/builtins 视图（不含调用者定义）。
-- 返回 (模块引用, 只含导出的会话视图)。
loadModule :: LoadMode -> Bool -> Session -> [FilePath] -> Text -> FilePath -> FilePath -> IO (Either Text (ModuleRef, Session))
loadModule mode loud base stack alias display resolved = do
    on <- readIORef moduleMemoOn
    hit <- if on then do
                memo <- readIORef moduleMemo
                case M.lookup key memo of
                    Nothing -> return Nothing
                    Just e  -> do
                        ok <- memoValid memo S.empty key
                        return (if ok && meMode e == mode then Just e else Nothing)
           else return Nothing
    case hit of
        Just e -> return (Right (meRef e, meView e))
        Nothing ->
         if key `elem` stack
          then return $ Left $ "cyclic import: " <> T.intercalate " -> " (map T.pack (reverse (key : stack)))
          else do
            src <- readFileSafe resolved
            case src of
                Left msg -> return $ Left ("cannot read " <> T.pack display <> ": " <> msg)
                Right content -> case moduleHeaderOf resolved content of
                    Left herr -> return (Left herr)
                    Right mh  -> loadBody mh content
  where
    key = canonKey resolved
    loadBody mh content = case traverse (parseImportLineText resolved) (importLines content) of
        Left err -> return (Left err)
        Right imps -> case dupAliasError imps of
            Just msg -> return $ Left ("module " <> T.pack display <> ": " <> msg)
            Nothing -> do
                let dir = takeDirectory resolved
                    mname = maybe alias fst mh   -- 规范名：模块头声明的名字；无头（仅路径导入）回退到别名
                depResults <- mapM (\d -> do
                                rr <- resolveImportDecl dir d
                                case rr of
                                    Left err -> return (Left err)
                                    Right (d2, rp) ->
                                        loadModule mode loud base (key : stack) (importAlias d) d2 rp) imps
                case sequence depResults of
                    Left err -> return (Left err)
                    Right views
                        | any (\(ref, _) -> mrAlias ref == alias) views ->
                            return $ Left ("module " <> T.pack display <> ": import alias `"
                                <> alias <> "` collides with the module's own alias")
                        | (n : _) <- canonClashes views ->
                            return $ Left ("module " <> T.pack display
                                <> ": canonical module name `" <> n <> "` is provided by multiple files")
                        | otherwise ->
                            case foldM (\acc (d, (r0, v0)) -> applyLoaded False d acc r0 v0) base (zip imps views) of
                                Left err -> return (Left err)
                                Right compileEnv -> compileModule mh mname alias display resolved compileEnv content imps views
    compileModule mh mname a disp rp env content imps views =
        let body = stripModuleHeader (blanckImportLines content)
            -- 同默认别名的模块只允许后者 unqualified：限定引用始终归第一个导入。
            aliasMap = M.fromListWith (\_new old -> old)
                [(importAlias d, mrName r) | (d, (r, _)) <- zip imps views]
            -- 记录构造的拼写表必须按**本模块自己**的导入算：这里 register=False，
            -- env 的 sImports 不会含本模块的别名（DN-030）。
            bareMap = sBare (foldl step initSession (zip imps views))
            step s (d, (r, _)) = either (const s) id (addBareIfNeeded d r s)
        in case runProgWithAt disp (Tabs (sFixities env) (sFields env) aliasMap bareMap) body of
            Left perr -> return $ Left perr
            Right (_tb, lprs)
                | Just (_, msg) <- checkBareClash imps (map snd lprs) -> return $ Left msg
            Right (tb, lprs) -> do
                let unq = resolveAliases aliasMap (map snd lprs)
                    prs = qualifyProgram mname unq
                    env1 = aliasFields (Just mname) lprs
                        (env { sFixities = tbFix tb
                             , sFields   = tbFld tb
                             , sBatch    = T.pack disp })
                let located = zip (map fst lprs) prs
                result <- case mode of
                    CheckOnly -> pure (checkBatch env1 body located)
                    Execute -> do
                        (modS, ok) <- execBatch loud env1 body located []
                        pure $ if ok then Right modS else Left "did not type check"
                case result of
                    Left msg -> return $ Left ("module " <> T.pack disp <> ": " <> msg)
                    Right modS -> do
                        let ex0 = moduleExports modS prs
                        exR <- case mh of
                            Just (_, Just keep) -> return $ case validateExports mname ex0 keep of
                                Left msg -> Left msg
                                Right () -> Right (restrictExportsByList mname (sDEnv modS) keep ex0)
                            _ -> return (Right ex0)
                        case exR of
                            Left msg -> return (Left msg)
                            Right ex -> do
                                let ref = ModuleRef a mname key disp ex Nothing
                                    vw = restrictSession ex modS
                                on2 <- readIORef moduleMemoOn
                                when on2 $ do
                                    st <- fileStamp key
                                    case st of
                                        Nothing -> return ()
                                        Just (t, sz) -> modifyIORef' moduleMemo
                                            (M.insert key (MemoEntry t sz
                                                [mrCanonical r0 | (r0, _) <- views] ref mode vw))
                                return $ Right (ref, vw)
    -- 同一个规范名被两个不同文件声明：合并视图会静默串味，直接报错。
    canonClashes views =
        [n | n <- S.toList names
           , S.size (S.fromList [mrCanonical r | (r, _) <- views, mrName r == n]) > 1
        ]
      where names = S.fromList (map (mrName . fst) views)

-- | 导出列表不许写「不存在」的名字（DN-030）：改名后忘了同步导出表，
-- 名字会被静默裁掉，直到消费方报 unbound 才发现，很难查。
-- 判定：名字（按本模块规范名限定）必须出现在模块的导出宇宙里 —— 即本模块定义的
-- 值/类型/构造子/effect/ability/同义词/算子，或导出签名可达、随导出透传的依赖名字。
validateExports :: Text -> ModuleExports -> [Text] -> Either Text ()
validateExports mname ex keep = case [n | n <- keep, not (known n)] of
    [] -> Right ()
    (n: _) -> Left $ "module export list names `" <> n
        <> "`, but it is neither defined in this module nor reachable through its exports"
  where
    q n = if isOpName n then n else mname <> "." <> n
    pool = S.unions [meVals ex, meTypes ex, meCtors ex, meEffs ex, meAbils ex, meSyns ex, meOps ex]
    known n = q n `S.member` pool

moduleExports :: Session -> Program -> ModuleExports
moduleExports modS prs =
    ModuleExports
        { meVals   = vals
        , meTypes  = tys
        , meCtors  = ctorsAll
        , meEffs   = effs
        , meOps    = opsAll
        , meAbils  = abils
        , meSyns   = ownSyns
        , meFields = fields
        , meFix    = ownOps
        , meImps   = imps
        }
  where
    tops = topsOf prs
    denv = sDEnv modS
    ownDefs = [n | StmtDef (Def n _ _ _) <- prs] <> [n | StmtImp (Def n _ _ _) <- prs]
    ownOps = S.fromList [n | n <- ownDefs, isOpName n]
    ops0 = S.fromList [o | StmtOperations d <- prs, (o, _) <- edOperations d]
    ctors = tCtors tops
    types0 = tTypes tops
    ownEffs = S.fromList ([n | StmtEff n <- prs] <> [edName d | StmtOperations d <- prs])
    ownSyns = S.fromList [n | StmtType n _ _ <- prs]
    imps = S.fromList [n | StmtImp (Def n _ _ _) <- prs]
    vals0 = S.unions [tVals tops, ctors, ops0, ownOps]

    schOf n = M.lookup n (sTEnv modS)
    schemeTypes = S.unions [ts | Just sch <- map schOf (S.toList vals0), let (ts, _) = schemeRefs sch]
    schemeLabels = S.unions [ls | Just sch <- map schOf (S.toList vals0), let (_, ls) = schemeRefs sch]
    synTypes = S.unions [typeRefs (snd t) | n <- S.toList ownSyns, Just t <- [M.lookup n (sSyns modS)]]

    labels = closeLabels (S.union ownEffs schemeLabels)
    closeLabels l =
        let more = S.unions [typeLabels t | n <- S.toList l
                            , Just d <- [M.lookup n (denvOperations denv)]
                            , (_, t) <- edOperations d]
        in if more `S.isSubsetOf` l then l else closeLabels (S.union l more)
    opTypes = S.unions [typeRefs t | n <- S.toList labels
                        , Just d <- [M.lookup n (denvOperations denv)]
                        , (_, t) <- edOperations d]
    opsFromEffs = S.fromList [o | n <- S.toList labels
                            , Just d <- [M.lookup n (denvOperations denv)]
                            , (o, _) <- edOperations d]

    tys = closeTypes denv (sSyns modS) (S.unions [types0, schemeTypes, synTypes, opTypes])
    effs = labels
    opsAll = S.union ops0 opsFromEffs
    ctorsAll = S.union ctors (ctorClosure tys denv)
    vals = S.unions [tVals tops, ctorsAll, opsAll, ownOps]
    abils = S.intersection tys (denvAbilities denv)
    fields = S.fromList [f | (f, fis) <- M.toList (sFields modS), fi <- fis
                        , fiCtor fi `S.member` ctorsAll || fiData fi `S.member` tys]

restrictSession :: ModuleExports -> Session -> Session
restrictSession ex s = s
    -- 隐式实例也是值：scheme 只能按 meVals 留的话，导入方看得到候选名却查不到
    -- scheme，`empty` 之类会报「No implicit value ... is available」（DN-030）。
    { sTEnv     = rk (sTEnv s) (meVals ex `S.union` meImps ex)
    , sEnv      = rk (sEnv s) (meVals ex `S.union` meImps ex)
    , sDEnv     = (sDEnv s)
        { denvKinds      = (\ks -> rk ks (meTypes ex)) <$> denvKinds (sDEnv s)
        , denvCtors      = rk (denvCtors (sDEnv s)) (meCtors ex)
        , denvDatas      = rk (denvDatas (sDEnv s)) (meTypes ex)
        , denvAbilities  = S.intersection (denvAbilities (sDEnv s)) (meAbils ex)
        , denvEffs       = S.intersection (denvEffs (sDEnv s)) (meEffs ex)
        -- denvOperations 的键是 effect 名（不是操作名），按 meEffs 过滤；
        -- 早先用 meOps 会把整张表清空，导入方就再也写不出 `handle`。
        , denvOperations = rk (denvOperations (sDEnv s)) (meEffs ex)
        , denvFields     = rk (denvFields (sDEnv s)) (meTypes ex)
        }
    , sSyns     = rk (sSyns s) (meSyns ex)
    , sFields   = (M.filter (not . null) . M.map (filter keepField)) (sFields s)
    , sFixities = rk (sFixities s) (meFix ex)
    , sImp      = filter (`S.member` meImps ex) (sImp s)
    , sImports  = M.empty
    , sModAlias = M.empty
    , sBare     = M.empty
    }
  where
    rk :: Ord k => M.Map k a -> S.Set k -> M.Map k a
    rk = M.restrictKeys
    keepField fi = fiCtor fi `S.member` meCtors ex || fiData fi `S.member` meTypes ex

applyView :: Bool -> Bool -> Session -> ModuleRef -> Session -> Either Text Session
applyView register allowDupAlias target ref view = do
    when register (checkAlias target ref)
    when register (checkCanonName target ref)
    checkConflicts target ref view
    let merged = target
            { sTEnv     = M.union (sTEnv view) (sTEnv target)
            , sEnv      = M.union (sEnv view) (sEnv target)
            , sDEnv     = DEnv
                { denvKinds = M.union <$> denvKinds vd <*> denvKinds td
                , denvCtors      = M.union (denvCtors vd) (denvCtors td)
                , denvDatas      = M.union (denvDatas vd) (denvDatas td)
                , denvAbilities  = S.union (denvAbilities vd) (denvAbilities td)
                , denvEffs       = S.union (denvEffs vd) (denvEffs td)
                , denvOperations = M.union (denvOperations vd) (denvOperations td)
                , denvFields     = M.union (denvFields vd) (denvFields td)
                }
            , sSyns     = M.union (sSyns view) (sSyns target)
            , sFixities = M.union (sFixities view) (sFixities target)
            , sFields   = M.unionWith (++) (sFields view) (sFields target)
            , sImp      = sImp view <> sImp target
            , sNext     = mergeCounter (sNext target) (sNext view)
            , sResume   = mergeResume (sResume target) (sResume view)
            , sBare     = M.union (sBare view) (sBare target)
            }
    let dupAlias = register && case M.lookup (mrAlias ref) (sImports target) of
            Just old -> mrCanonical old /= mrCanonical ref
            Nothing  -> False
    return $ if register && not dupAlias
        then merged { sImports  = M.insert (mrAlias ref) ref (sImports target)
                    , sModAlias = M.insert (mrCanonical ref) (mrAlias ref) (sModAlias target) }
        else merged
  where
    vd = sDEnv view
    td = sDEnv target

    checkAlias t r = do
        case M.lookup (mrAlias r) (sImports t) of
            Just old | mrCanonical old /= mrCanonical r && not allowDupAlias ->
                Left ("module alias `" <> mrAlias r <> "` is already used for "
                    <> T.pack (mrPath old) <> "; add `as <Alias>` to rename one of the imports")
            _ -> return ()
        case M.lookup (mrCanonical r) (sModAlias t) of
            Just other | other /= mrAlias r ->
                Left ("module " <> T.pack (mrPath r) <> " is already imported as `" <> other
                    <> "`; use `:unimport " <> other <> "` first")
            _ -> return ()

    -- 规范名是类型/构造子身份的一部分：两个不同文件声明同一个规范名会串味。
    checkCanonName t r = case [old | old <- M.elems (sImports t)
                                    , mrName old == mrName r
                                    , mrCanonical old /= mrCanonical r] of
        (old : _) -> Left ("module name `" <> mrName r <> "` is already used by "
            <> T.pack (mrPath old) <> "; use `:unimport " <> mrAlias old <> "` first")
        [] -> return ()

    checkConflicts t r v = case badFix <> badOps of
        (m:_) -> Left m
        []    -> return ()
      where
        where_ = "module `" <> mrAlias r <> "`"
        -- 跨模块的同名字段不再是冲突：字段访问/更新在类型检查期按 scrutinee 的
        -- 具体 data 类型解析，而各模块的构造子名带别名前缀互不相同，故无歧义。
        badFix = ["operator `" <> k <> "` from " <> where_
                    <> " conflicts with an existing operator"
                 | (k, fx) <- M.toList (sFixities v)
                 , Just old <- [M.lookup k (sFixities t)]
                 , old /= fx]
        -- 算子不随模块限定，因此同名算子即使 fixity 相同也必须报冲突
        badOps = ["operator `" <> n <> "` from " <> where_
                    <> " is already defined in this session"
                 | n <- S.toList (meFix (mrExports r))
                 , M.member n (sTEnv t)]

-- | 在加载（编译）模块之前检查别名与身份冲突，避免失败时仍打印模块定义。
-- | 模块体内 import 别名的重复检查：后来的同别名导入只有 unqualified 才允许
-- （它不占用别名做限定引用）；再限定导入请写 `as`。
dupAliasError :: [ImportDecl] -> Maybe Text
dupAliasError = go S.empty
  where
    go _ [] = Nothing
    go seen (d : rest)
        | S.member (importAlias d) seen && not (importUnqualified d) =
            Just ("import alias `" <> importAlias d
                <> "` appears twice; add `as <Alias>` to rename one of the imports")
        | otherwise = go (S.insert (importAlias d) seen) rest

checkImportTarget :: Session -> ImportDecl -> FilePath -> Either Text ()
checkImportTarget t d resolved = do
    let alias = importAlias d
    case M.lookup alias (sImports t) of
        Just old | mrCanonical old /= canonKey resolved ->
            -- `unqualified` 导入不占用别名做限定引用（只要它的裸名选择不和已有名字
            -- 冲突），于是 `Data.Abilities` 与 `Data.Graph.Abilities` 这种默认别名
            -- 同尾的模块可以一起 unqualified 导入；限定引用仍归第一个导入。
            if importUnqualified d
                then return ()
                else Left ("module alias `" <> alias <> "` is already used for "
                    <> T.pack (mrPath old)
                    <> "; add `as <Alias>` to rename one of the imports")
        _ -> return ()
    case M.lookup (canonKey resolved) (sModAlias t) of
        Just other | other /= alias ->
            Left ("module " <> T.pack resolved <> " is already imported as `" <> other
                <> "`; use `:unimport " <> other <> "` first")
        _ -> return ()

mergeCounter :: Counter -> Counter -> Counter
mergeCounter a b = a
    { nextId =
        max (nextId a) (nextId b)
    , effDefs = M.union (effDefs a) (effDefs b)
    , effRels = effRels a <> effRels b
    , effTypeSub = M.union (effTypeSub a) (effTypeSub b)
    , effParamRows = S.union (effParamRows a) (effParamRows b)
    , spanTypes = []   -- 跨批/模块合并后不保留上一批的 hover 记录
    }

mergeResume :: (Int, S.Set Int) -> (Int, S.Set Int) -> (Int, S.Set Int)
mergeResume (n1, u1) (n2, u2) = (max n1 n2, S.union u1 u2)

-- | 精确卸载一个模块：按导出集合删除，而不是按名字前缀。
-- 裸名导入额外留在 sTEnv/sEnv 与 sBare 里的条目也一并撤回。
unloadModule :: Text -> Session -> Session
unloadModule a s = case M.lookup a (sImports s) of
    Nothing -> s
    Just ref ->
        let gone = M.filter (\qn -> T.isPrefixOf (mrName ref <> ".") qn) (sBare s)
        in (deleteExports (mrExports ref) s)
            { sImports  = M.delete a (sImports s)
            , sModAlias = M.delete (mrCanonical ref) (sModAlias s)
            , sBare     = sBare s `M.difference` gone
            , sTEnv     = M.withoutKeys (sTEnv s) (M.keysSet gone)
            , sEnv      = M.withoutKeys (sEnv s) (M.keysSet gone)
            }

deleteExports :: ModuleExports -> Session -> Session
deleteExports ex s = s
    { sTEnv     = M.withoutKeys (sTEnv s) (meVals ex)
    , sEnv      = M.withoutKeys (sEnv s) (meVals ex)
    , sDEnv     = (sDEnv s)
        { denvKinds      = (\ks -> M.withoutKeys ks (meTypes ex)) <$> denvKinds (sDEnv s)
        , denvCtors      = M.withoutKeys (denvCtors (sDEnv s)) (meCtors ex)
        , denvDatas      = M.withoutKeys (denvDatas (sDEnv s)) (meTypes ex)
        , denvAbilities  = denvAbilities (sDEnv s) `S.difference` meAbils ex
        , denvEffs       = denvEffs (sDEnv s) `S.difference` meEffs ex
        , denvOperations = M.withoutKeys (denvOperations (sDEnv s)) (meEffs ex)
        , denvFields     = M.withoutKeys (denvFields (sDEnv s)) (meTypes ex)
        }
    , sSyns     = M.withoutKeys (sSyns s) (meSyns ex)
    , sFields   = (M.filter (not . null) . M.map (filter keep)) (sFields s)
    , sFixities = M.withoutKeys (sFixities s) (meFix ex)
    , sImp      = filter (`S.notMember` meImps ex) (sImp s)
    }
  where
    keep fi = not (fiCtor fi `S.member` meCtors ex || fiData fi `S.member` meTypes ex)

doImport :: Session -> Session -> Text -> IO Session
doImport base s t = case parseImportLineText "<repl>" t of
    Left err -> TIO.putStrLn err >> return s
    Right d -> do
        rr <- resolveImportDecl "." d
        case rr of
            Left err -> TIO.putStrLn err >> return s
            Right (disp, resolved) -> case M.lookup (importAlias d) (sImports s) of
                Just old | mrCanonical old == canonKey resolved -> do
                    let s1 = unloadModule (importAlias d) s
                    importInto base s1 d disp resolved
                Just old -> do
                    TIO.putStrLn ("cannot import `" <> T.pack disp <> "` as `" <> importAlias d
                        <> "`: alias is already used for " <> T.pack (mrPath old))
                    return s
                Nothing -> importInto base s d disp resolved
  where
    importInto b target d disp rp = do
        let al = importAlias d
        case checkImportTarget target d rp of
            Left err -> TIO.putStrLn ("Import Error: " <> err) >> return target
            Right () -> do
                r <- loadModule Execute False b [] al disp rp
                case r of
                    Left err -> TIO.putStrLn ("Import Error: " <> err) >> return target
                    Right (ref, view) -> case applyLoaded True d target ref view of
                        Left err -> TIO.putStrLn ("Import Error: " <> err) >> return target
                        Right s' -> return s'

reloadAll :: Session -> Session -> IO Session
reloadAll base s = do
    let refs = M.toAscList (sImports s)
        cleared = foldr (unloadModule . fst) s refs
    foldM step cleared refs
  where
    step acc (a, ref) = do
        r <- loadModule Execute False base [] a (mrPath ref) (mrCanonical ref)
        case r of
            Left err -> TIO.putStrLn ("Reload Error: " <> err) >> return acc
            Right (ref', view) -> case applyView True False acc ref' view of
                Left err -> TIO.putStrLn ("Reload Error: " <> err) >> return acc
                Right s' -> return s'

showModules :: Session -> IO ()
showModules s = do
    TIO.putStrLn "Imported modules (alias -> path):"
    if M.null (sImports s) then TIO.putStrLn "  (empty)"
    else forM_ (M.toAscList (sImports s)) $ \(a, ref) ->
        TIO.putStrLn ("  " <> a <> " -> " <> T.pack (mrPath ref)
            <> "  [" <> T.pack (mrCanonical ref) <> "]")

-- ============================================================
-- 导出集合的辅助函数
-- ============================================================

typeRefs :: T' -> S.Set Text
typeRefs = \case
    TApp h t -> typeRefs h <> typeRefs t
    TCon n ts -> S.insert n (S.unions (map typeRefs ts))
    TList t -> typeRefs t
    TTuple ts -> S.unions (map typeRefs ts)
    TFunc a e b -> S.unions [typeRefs a, typeRefs b, effTypeRefs e]
    _ -> S.empty

typeLabels :: T' -> S.Set Text
typeLabels = \case
    TFunc a e b -> S.unions [typeLabels a, effLabs e, typeLabels b]
    TList t -> typeLabels t
    TTuple ts -> S.unions (map typeLabels ts)
    TApp h t -> typeLabels h <> typeLabels t
    TCon _ ts -> S.unions (map typeLabels ts)
    _ -> S.empty

effTypeRefs :: Eff -> S.Set Text
effTypeRefs e = S.unions (map typeRefs (concat (concat (M.elems (effParams e)))))

schemeRefs :: S' -> (S.Set Text, S.Set Text)
schemeRefs sch = (types, labels)
  where
    parts = sType sch : map predType (sPreds sch)
    types = S.unions
        ([S.unions (map typeRefs parts), effTypeRefs (sInitEff sch), effTypeRefs (sDictCall sch)]
         <> [effTypeRefs a <> effTypeRefs b | (a, b) <- sEffCs sch])
    labels = S.unions
        ([S.unions (map typeLabels parts), effLabs (sInitEff sch), effLabs (sDictCall sch)]
         <> [effLabs a <> effLabs b | (a, b) <- sEffCs sch])

closeTypes :: DEnv -> SynTable -> S.Set Text -> S.Set Text
closeTypes denv syns = go
    where
        go s =
            let more = S.unions (map refs (S.toList s))
                s' = S.union s more
            in if s' == s then s else go s'
        refs n = case M.lookup n (denvDatas denv) of
            Just cs -> S.unions
                [ S.unions (map typeRefs (ciArgs ci)) <> typeRefs (ciRes ci)
                | c <- cs, Just ci <- [M.lookup c (denvCtors denv)] ]
            Nothing -> case M.lookup n syns of
                Just (_, t) -> typeRefs t
                Nothing -> S.empty

ctorClosure :: S.Set Text -> DEnv -> S.Set Text
ctorClosure tys denv = S.fromList
    [c | n <- S.toList tys, c <- M.findWithDefault [] n (denvDatas denv)]

firstDup :: Eq a => [a] -> Maybe a
firstDup [] = Nothing
firstDup (x:xs)
    | x `elem` xs = Just x
    | otherwise   = firstDup xs

slash :: FilePath -> FilePath
slash = map (\c -> if c == '\\' then '/' else c)

canonKey :: FilePath -> FilePath
canonKey p = if os == "mingw32" then map toLower (slash p) else slash p

canonicalPath :: FilePath -> IO FilePath
canonicalPath p = do
    r <- try (canonicalizePath p) :: IO (Either IOException FilePath)
    return $ slash $ fromRight (normalise p) r

-- | 两个路径是否指向同一文件（识别“正在检查的就是 prelude 本身”）。
sameFile :: FilePath -> FilePath -> IO Bool
sameFile a b = do
    ca <- canonicalPath a
    cb <- canonicalPath b
    return (canonKey ca == canonKey cb)

resolveImportPath :: FilePath -> FilePath -> IO FilePath
resolveImportPath dir p = canonicalPath (if isAbsolute p then p else dir </> p)

-- 名字导入的搜索路径（相对进程工作目录；dotted 名按子目录展开）。
moduleSearchPath :: [FilePath]
moduleSearchPath = [".", "utils"]

-- 解析一个 import：路径导入按相对目录；名字导入按搜索路径找 <Name 展开>.itr。
-- 返回 (display, resolved)。
resolveImportDecl :: FilePath -> ImportDecl -> IO (Either Text (FilePath, FilePath))
resolveImportDecl dir d = case importPath d of
    p | not (null p) -> do
            rp <- resolveImportPath dir p
            return (Right (p, rp))
    _ -> case importName d of
        Nothing -> return (Left "invalid import: neither a path nor a module name")
        Just nm -> do
            r <- resolveModule nm
            return (fmap (\rp -> (T.unpack (T.replace "." "/" nm) <> ".itr", rp)) r)

-- 按名字找模块：<搜索目录>/<segments>.itr，并要求文件里的 `module` 头与名字一致。
resolveModule :: Text -> IO (Either Text FilePath)
resolveModule name = do
    let rel = T.unpack (T.replace "." "/" name) <> ".itr"
        cands = [d </> rel | d <- moduleSearchPath]
    found <- firstExisting cands
    case found of
        Nothing -> return $ Left $ "module not found: `" <> name <> "` (looked for "
            <> T.intercalate ", " (map T.pack cands) <> ")"
        Just p -> do
            rp <- canonicalPath p
            src <- readFileSafe rp
            case src of
                Left e -> return $ Left e
                Right content -> case moduleHeaderOf rp content of
                    Left e -> return $ Left e
                    Right Nothing -> return $ Left $ "module `" <> name <> "`: " <> T.pack p <> " has no `module` header"
                    Right (Just (n, _))
                        | n == name -> return (Right rp)
                        | otherwise -> return $ Left $ "module `" <> name <> "`: " <> T.pack p <> " declares `module " <> n <> "`"

firstExisting :: [FilePath] -> IO (Maybe FilePath)
firstExisting [] = return Nothing
firstExisting (p : ps) = do
    ok <- doesFileExist p
    if ok then return (Just p) else firstExisting ps

-- 模块导出列表：只导出列出的值/算子；列出的类型带上其构造子、列出的 effect 带上其操作。
-- 导出集合里的名字都是**规范模块名**（`Data.Table.pub`），keep 也按规范名限定（算子不限定）。
-- 只裁剪**本模块自己的**类型/构造子/effect/ability/同义词（规范名前缀）；
-- 依赖模块的可达类型继续按可达性透传，否则导出签名里的 `Data.Table.Table` 等无法被调用者命名。
restrictExportsByList :: Text -> DEnv -> [Text] -> ModuleExports -> ModuleExports
restrictExportsByList a denv keep ex =
    ex { meVals   = S.intersection (meVals ex) keep'
       , meTypes  = keepOwn (meTypes ex) keepSet
       , meCtors  = keepOwn (meCtors ex) keep'
       , meEffs   = keepOwn (meEffs ex) keepSet
       , meAbils  = keepOwn (meAbils ex) keepSet
       , meSyns   = keepOwn (meSyns ex) keepSet
       , meFix    = S.intersection (meFix ex) keepSet
       , meOps    = S.intersection (meOps ex) keepOps
       -- 隐式候选也是本模块声明的名字：没列进导出列表就不导出（§9.3）。
       , meImps   = S.intersection (meImps ex) keep'
       }
  where
    q n = if isOpName n then n else a <> "." <> n
    keepSet = S.fromList (map q keep)
    keptTypes = S.intersection (meTypes ex) keepSet
    ctorsOf = S.fromList [c | t <- S.toList keptTypes, Just cs <- [M.lookup t (denvDatas denv)], c <- cs]
    keptEffs = S.intersection (meEffs ex) keepSet
    opsOf = S.fromList [o | e <- S.toList keptEffs, Just d <- [M.lookup e (denvOperations denv)], (o, _) <- edOperations d]
    keep' = S.unions [keepSet, ctorsOf, opsOf]
    keepOps = S.union keepSet opsOf
    own n = T.isPrefixOf (a <> ".") n
    keepOwn s ks = S.filter (\n -> not (own n) || n `S.member` ks) s

-- 选择性 / hiding：把模块视图进一步限制到选中或排除的（限定）值；implicit 只受 hiding 影响。
-- 正选择必须保留 implicit def 的定义本体：搜索空间（sImp）里仍有它们，
-- 若把 sTEnv/sEnv 里的绑定删了，`1 + i` 之类会报「No implicit value」。
applyImportSel :: ImportDecl -> ModuleRef -> Session -> Session
applyImportSel d ref view = case importSel d of
    Just sel -> restrictTo (S.fromList [a <> "." <> n | n <- sel]) view
    Nothing -> case importHiding d of
        Just hid -> restrictOut (S.fromList [a <> "." <> n | n <- hid]) view
        Nothing -> view
  where
    a = mrName ref
    -- meImps 里已是限定名（模块批的隐式候选按规范名存储）。
    imps = meImps (mrExports ref)
    restrictTo ks v = v
        { sTEnv = M.filterWithKey (\k _ -> k `S.member` ks || k `S.member` imps) (sTEnv v)
        , sEnv  = M.filterWithKey (\k _ -> k `S.member` ks || k `S.member` imps) (sEnv v)
        }
    restrictOut ksQs v = v
        { sTEnv = M.filterWithKey (\k _ -> not (k `S.member` ksQs)) (sTEnv v)
        , sEnv  = M.filterWithKey (\k _ -> not (k `S.member` ksQs)) (sEnv v)
        , sImp  = filter (`notElem` ksQs) (sImp v)
        }

-- 裸名导入 vs 本文件自身定义 → duplicate。import 先于 body 应用，
-- addBareIfNeeded 看不到本文件后面的 def/data/type，所以在这里按程序文本再查一遍。
checkBareClash :: [ImportDecl] -> [Statement] -> Maybe (ImportDecl, Text)
checkBareClash imps stmts =
    case [(d, n) | (d, n) <- bare, n `elem` own] of
        ((d, n) : _) -> Just (d, "duplicate definition: `" <> n
            <> "` (bare import from `" <> dispOf d <> "` conflicts with a definition in this file)")
        [] -> Nothing
  where
    bare = [(d, n)
           | d <- imps, importUnqualified d, n <- maybe [] id (importSel d)
           , not (isOpName n)]
    dispOf d = maybe (T.pack (importPath d)) id (importName d)
    own = concat
        [ case st of
            StmtDef (Def n _ _ _) -> [n]
            StmtImp (Def n _ _ _) -> [n]
            StmtData d -> dName d : [c | (c, _) <- dCtors d]
            StmtAbility d -> dName d : [c | (c, _) <- dCtors d]
            StmtType n _ _ -> [n]
            _ -> []
        | st <- stmts ]

-- 裸名导入：把正选择的名字额外以裸名注入。
-- 值直接进 sTEnv/sEnv；构造子/类型/同义词另外记进 sBare，
-- 由 renameTypeRefStmt 在类型检查前把引用改写成限定名（类型身份不能分裂）。
-- effect 与算子暂不支持裸名：它们的操作名在模块内已被限定，裸名无解析路径。
addBareIfNeeded :: ImportDecl -> ModuleRef -> Session -> Either Text Session
addBareIfNeeded d ref s
    | not (importUnqualified d) = Right s
    | otherwise = foldM addOne s (maybe [] id (importSel d))
  where
    a = mrName ref
    disp = mrAlias ref
    addOne s0 n
        | dup = Left ("duplicate definition: `" <> n <> "` (bare import from `" <> disp <> "`)")
        | not found = Left ("cannot import `" <> n <> "` unqualified from `" <> disp
            <> "`: only values, constructors, types and synonyms are supported")
        | otherwise = Right s0
            { sTEnv = maybe id (M.insert n) mVal (sTEnv s0)
            , sEnv  = maybe id (M.insert n) mValE (sEnv s0)
            , sBare = M.insert n qn (sBare s0)
            }
      where
        qn = a <> "." <> n
        de = sDEnv s0
        mVal  = M.lookup qn (sTEnv s0)
        mValE = M.lookup qn (sEnv s0)
        mCtor = M.lookup qn (denvCtors de)
        mData = M.lookup qn (denvDatas de)
        mSyn  = M.lookup qn (sSyns s0)
        found = isJust mVal || isJust mValE || isJust mCtor || isJust mData || isJust mSyn
        dup = or [ M.member n (sTEnv s0), M.member n (sEnv s0)
                 , M.member n (denvCtors de), M.member n (denvDatas de)
                 , M.member n (sSyns s0) ]

-- 选择/hiding 里的名字必须真由该模块导出：静默忽略最容易掩盖拼写错误。
checkSelNames :: ImportDecl -> ModuleRef -> Either Text ()
checkSelNames d ref =
    case [n | n <- names, not (exported n)] of
        (n : _) -> Left ("module `" <> disp <> "` does not export `" <> n <> "`")
        [] -> Right ()
  where
    a = mrName ref
    disp = mrAlias ref
    names = maybe [] id (importSel d) <> maybe [] id (importHiding d)
    ex = mrExports ref
    allNames = S.unions
        [ meVals ex, meTypes ex, meCtors ex, meEffs ex, meOps ex
        , meAbils ex, meSyns ex, meFields ex, meFix ex, meImps ex ]
    exported n = S.member n allNames || S.member (a <> "." <> n) allNames

-- 加载后应用：按 import 可见性限制视图 → applyView → 裸名注入。
applyLoaded :: Bool -> ImportDecl -> Session -> ModuleRef -> Session -> Either Text Session
applyLoaded register d target ref view = do
    checkSelNames d ref
    s' <- applyView register (importUnqualified d) target ref (applyImportSel d ref view)
    addBareIfNeeded d ref s'

-- | 顶层导入的别名 → 规范模块名。批处理前用它把源码里的 `T.foo` 解析成 `Data.Table.foo`，
-- 使类型身份、构造子名与 effect 标签都不再随调用者别名漂移。
sessionAliasMap :: Session -> M.Map Text Text
sessionAliasMap s = M.fromList [(mrAlias r, mrName r) | r <- M.elems (sImports s)]

readFileSafe :: FilePath -> IO (Either Text Text)
readFileSafe p = do
    r <- try (TIO.readFile p) :: IO (Either IOException Text)
    return $ either (Left . T.pack . show) Right r

replayOutput :: Seq.Seq OutputEvent -> IO ()
replayOutput events = do
    forM_ events $ \case
        WriteText text -> TIO.putStr text
        WriteLine text -> TIO.putStrLn text
    hFlush stdout

showTrace :: Session -> IO ()
showTrace s = do
    TIO.putStrLn "Output trace (last evaluated batch):"
    if Seq.null (sTrace s) then TIO.putStrLn "  (empty)"
    else forM_ (sTrace s) $ \event -> TIO.putStrLn $ "  " <> case event of
        WriteText text -> "putStr " <> prettyV' (VStr text)
        WriteLine text -> "putStrLn " <> prettyV' (VStr text)

showImplicits :: Session -> IO ()
showImplicits s = do
    TIO.putStrLn "Implicit candidates (session frame):"
    if null (sImp s) then TIO.putStrLn "  (empty)"
    else forM_ (sImp s) $ \n -> case M.lookup n (sTEnv s) of
        Just sch -> TIO.putStrLn $ "  " <> n <> " : " <> prettyS' sch
        Nothing  -> TIO.putStrLn ("  " <> n <> " : <missing type>")
    let candidates = [(n, sch) | n <- sImp s, Just sch <- [M.lookup n (sTEnv s)]]
        overlaps =
            [ (a, b) | (i, (a, sa)) <- zip [0 :: Int ..] candidates
            , (b, sb) <- drop (i + 1) candidates
            , candidateHeadsOverlap sa sb]
    unless (null overlaps) $ do
        TIO.putStrLn "Potential head overlaps (same frame; no specificity priority):"
        forM_ overlaps $ \(a, b) -> TIO.putStrLn (" " <> a <> " / " <> b)

help :: IO ()
help = mapM_ TIO.putStrLn
    [ "Commands:"
    , "  :help          show this help"
    , "  :info <name>   show scheme and implicit slots"
    , "  :instances <constructor>   list visible candidates"
    , "  :resolve <closed type>   explain dictionary search"
    , "  :explain <expr>   check without evaluating and show selections"
    , "  :kind <type>   inspect a constructor or application"
    , "  :type-full <expr>   show quantifiers and implicit slots"
    , "  :t <expr>      only do type check"
    , "  :load <file>   load file into this session"
    , "  import \"p\" as M  import a module (isolated compilation)"
    , "  :modules       list imported modules"
    , "  :reload        reload all imported modules"
    , "  :unimport M    remove module M from the session"
    , "  :implicits     show implicit candidates"
    , "  :trace         show the last evaluated batch output requests"
    , "  :q             exit"
    ]

preludePath :: FilePath
preludePath = "utils/prelude.itr"

withPrelude :: LoadMode -> Session -> IO Session
withPrelude mode s = do
    r <- readFileSafe preludePath
    case r of
        Left msg -> do
            report mode ("warning: cannot read " <> T.pack preludePath <> " ("
                <> msg <> "); continuing without Prelude")
            return s
        Right tx -> do
            (s', _) <- loadScript mode False s s preludePath
            case runProgWith (Tabs (sFixities s') (sFields s') (sessionAliasMap s') (sBare s')) (blanckImportLines tx) of
                Left _ -> return s'
                Right (tb, lprs) ->
                    return $ addPreludePrefix [n | d <- defsOf (map snd lprs), Def n _ _ _ <- [d]]
                             (s' { sFixities = tbFix tb, sFields = tbFld tb })

aliasFields :: Maybe Text -> [(Int, Statement)] -> Session -> Session
aliasFields ma lprs s = case ma of
    Nothing -> s
    Just a  -> s { sFields = M.map (map pre) (sFields s) }
        where
            ctors, datas :: S.Set Text
            ctors = S.fromList [c | d <- dataDeclsOf (map snd lprs), (c, _) <- dCtors d]
            datas = S.fromList [dName d | d <- dataDeclsOf (map snd lprs)]

            pre :: FieldInfo -> FieldInfo
            pre fi = fi { fiCtor = qua ctors (fiCtor fi), fiData = qua datas (fiData fi) }

            qua :: S.Set Text -> Text -> Text
            qua set n = if n `S.member` set then a <> "." <> n else n

addPreludePrefix :: [Text] -> Session -> Session
addPreludePrefix ns s = s { sTEnv = add (sTEnv s), sEnv = add (sEnv s) }
    where
        add m = M.union (M.mapKeys ("Prelude." <>) (M.restrictKeys m (S.fromList ns))) m

importLines :: Text -> [Text]
importLines = map (\(_, txt, _) -> T.strip txt) . importSpans

-- | 把 import 语句整段清空（跨行的连带续行一起清），保留行数与其余正文。
blanckImportLines :: Text -> Text
blanckImportLines t = T.unlines
    [ if S.member i blanks then "" else l
    | (i, l) <- zip [1 ..] (T.lines t) ]
  where
    blanks = S.fromList [i | (s, _, e) <- importSpans t, i <- [s .. e]]

dirOf :: FilePath -> FilePath
dirOf p = let (d, _) = T.breakOnEnd "/" (T.pack (slash p)) in if T.null d then "." else T.unpack (T.dropEnd 1 d)
