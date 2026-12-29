{-# LANGUAGE OverloadedStrings #-}
-- | interp 的 hspec 测试套件。
--
-- 运行方式（不需要 cabal）：
--     ./test/run-spec.sh
-- 或者（需要 interp.cabal 的 test-suite 依赖 already 齐备）：
--     cabal test
--
-- 分组约定：
--   * 「正确行为」各分组 —— 今天应当全绿。红了就是回归。
--   * 「程序模式」       —— def / SCC / 会话状态（TODO 02 第 7 项），全绿。
--   * 「已知缺陷」       —— 断言的是*当前错误*的行为，今天绿。
--                          哪天它红了，说明缺陷被修好了，请把该条搬到上面去。
module Main where

import Interp.Types
import Interp.Parser (run, runProg, runProgWith, runWith, maskComments, moduleHeaderOf, stripModuleHeader)
import Interp.Synonym (expandProgram)
import Interp.TypeCheck (typeChecker, programChecker, buildProgramDEnv, mergeDEnv)
import Interp.Eval (evalwDepth, evalCheckedProgram)
import Interp.Builtin (initSession)
import Interp.Pretty

import Data.Text (Text)
import Data.Either (isLeft, isRight)
import Data.Foldable (toList)
import qualified Data.Sequence as Seq
import qualified Data.Map as M
import qualified Data.Text as T
import qualified System.IO as SIO
import System.IO.Unsafe (unsafePerformIO)
import Control.Monad.Reader (runReaderT)
import Control.Monad.Except (runExceptT)
import Control.Monad.State (runState, evalState)
import Test.Hspec
import Test.QuickCheck

---------------------------------------------------------------------------
-- 把整条流水线（parse → typecheck → eval）压成一个可断言的值
--
-- 注意这里走的是「单表达式」入口 run/runProg 之外的老路径：run 只认表达式，
-- 所以这一层测不到 def —— def 的用例都在下面「程序模式」那组。
---------------------------------------------------------------------------

data Outcome
    = ParseErr Text
    | TypeErr  Text
    | EvalErr  Text
    | Ok Text Text          -- ^ 类型, 值
    deriving (Show, Eq)

runSrc :: Text -> Outcome
runSrc = runSrcP

-- 会话起点一律取 initSession：内置函数（cons）在它里面。
-- 少了这一层，`cons 1 []` 会以 "cons is an unbound variable" 失败 ——
-- 那是测试环境比真实环境（app/Main.hs 也是从 initSession 起）少东西，
-- 不是被测代码的问题。
-- 单表达式走不到 data 声明，所以 DEnv 一律取空的那个 —— 和 initSession 的 sDEnv 一致。
runSrcP :: Text -> Outcome
runSrcP src = case preludeState of
    Left e -> TypeErr ("prelude: " <> e)
    Right s ->
        -- 先用 prelude 的 fixity 表做「单表达式入口」预检：def 仍应报 Parse error。
        case runWith (Tabs (prFix s) (prFld s) M.empty M.empty) (T.stripEnd (maskComments src)) of
            Left e -> ParseErr e
            Right _ -> case progRun s (src <> "\n;") of
                Left e -> TypeErr e
                Right s' -> case (M.lookup 0 (prTys s'), M.lookup 0 (prVals s')) of
                    (Just (TyExpr (Right ty)), Just (Right value)) -> Ok (prettyT' ty) (prettyV' value)
                    (Just (TyExpr (Left e)), _) -> TypeErr (tcMsg e)
                    (_, Just (Left e)) -> EvalErr (evMsg e)
                    _ -> TypeErr "missing expression result"

preludeState :: Either Text ProgRes
preludeState = progRun emptyProg preludeText
{-# NOINLINE preludeState #-}

okStepsP :: [Text] -> IO [ProgRes]
okStepsP sources = case preludeState >>= (\s -> go s sources) of
    Right states -> return states
    Left e -> expectationFailure (T.unpack e) >> return []
  where
    go _ [] = Right []
    go s (x:xs) = do
        next <- progRun s x
        rest <- go next xs
        return (next:rest)

tcRun :: E' -> Either (Located TypeError) T'
tcRun ast = fmap snd (fst (runState (runExceptT (runReaderT (typeChecker (sTEnv initSession) ast) (sDEnv initSession))) (sNext initSession)))

-- 走 evalwDepth 而不是裸 eval：加深度守卫时 eval 的签名会多出一个
-- MonadState Depth，裸 eval 那行就编不过了 —— 而 evalwDepth 两种签名下都在。
evRun :: E' -> Either (Located EvalError) V'
evRun ast = evalState (runExceptT (runReaderT (evalwDepth ast) (sEnv initSession))) emptyRuntime

-- | 丢掉位置，只留消息本身 —— 断言文案时用这个。
tcMsg :: Located TypeError -> Text
tcMsg (Located _ e) = prettyTypeError e

evMsg :: Located EvalError -> Text
evMsg (Located _ e) = prettyEvalError e

---------------------------------------------------------------------------
-- 程序模式：整段源码走 parseProg → programChecker → evalProgram
--
-- 这是 TODO 02 第 7 项（REPL 会话状态 + 文件级定义）的库层接口，
-- 也是 app/Main.hs 的 execBatch 去掉 IO 之后的形状。
---------------------------------------------------------------------------

data ProgRes = ProgRes
    { prTEnv :: TEnv
    , prEnv  :: Env
    , prNext :: Counter
    , prDEnv :: DEnv      -- ^ data 声明累积出来的构造子/类型环境，跨批保留
    , prImp  :: IFrame    -- ^ 隐式参数候选栈（implicit def），跨批保留
    , prFix  :: FixTab    -- ^ 运算符 fixity 表，跨批保留
    , prFld  :: FieldTab  -- ^ 记录字段表，跨批保留（丢了它上一批的 data 字段就废了）
    , prSyns :: SynTable  -- ^ 类型同义词表，跨批保留
    , prTys  :: M.Map Int StmtTy
    , prVals :: M.Map Int (Either (Located EvalError) V')
    }

-- | ⚠️ 手写 Show，**不能** derive。
--
--   `Env = Map Text V'`、`V' = VClosure Text E' Env`，而 Eval 给递归 def 打结
--   （闭包捕获的环境里就有它自己）：于是 `show` 任何一个含 def 的 Env 都会
--   无限展开 —— 不是打印得难看，是**挂死并吃光内存**。
--
--   这不是假想的：hspec 的 `shouldSatisfy` / `shouldBe` 失败时会把实际值
--   `show` 进失败消息，所以只要有一条断言在这一层失败，整个 spec.exe 就
--   变成「卡住 + OOM」（2026-09-28 实测，见 TODO 14）。环境字段一律只打大小。
instance Show ProgRes where
    show s = "ProgRes { prTEnv = <" <> show (M.size (prTEnv s)) <> " defs>"
        <> ", prEnv = <" <> show (M.size (prEnv s)) <> " closures>"
        <> ", prNext = " <> show (prNext s)
        <> ", prDEnv = <" <> show (M.size (denvCtors (prDEnv s))) <> " ctors>"
        <> ", prImp = <" <> show (length (prImp s)) <> " implicits>"
        <> ", prFix = <" <> show (M.size (prFix s)) <> " fixities>"
        <> ", prFld = <" <> show (M.size (prFld s)) <> " fields>"
        <> ", prSyns = <" <> show (M.size (prSyns s)) <> " synonyms>"
        <> ", prTys = " <> show (prTys s)
        <> ", prVals = <" <> show (M.size (prVals s)) <> " values> }"

-- | 空会话 = 只有内置函数的起点，和 app/Main.hs 用 initSession 起的会话一致。
emptyProg :: ProgRes
emptyProg = ProgRes (sTEnv initSession) (sEnv initSession) (sNext initSession) (sDEnv initSession)
                   (sImp initSession) (sFixities initSession) (sFields initSession) (sSyns initSession) M.empty M.empty

-- | 跑一段源码，返回新的会话。任一步失败就 Left（带上渲染好的消息）。
--
--   语句下标是 0 起的**序号**，不是源码行号 —— 和 programChecker / evalProgram
--   的索引一致。app/Main.hs 里 printBatch 要打 N: 前缀时得先换算成行号。
progRun :: ProgRes -> Text -> Either Text ProgRes
progRun s src = case runProgWith (Tabs (prFix s) (prFld s) M.empty M.empty) src of
    Left perr -> Left ("Parse error: " <> perr)
    Right (tb, lprs) ->
        -- 与 app/Main.hs 的 execBatch 同构：先展开类型同义词（跨批累积 syns）。
        case expandProgram (prSyns s) (map snd lprs) of
            Left msg -> Left ("Type error: " <> msg)
            Right (syns', prs) ->
                let
                    -- 与 app/Main.hs 的 execBatch 完全同构：用 buildProgramDEnv（会登记
                    -- ability/effect/operation，buildDEnv 不会）构建本批 denv，再 mergeDEnv
                    -- 到上一批之上，结果只用于存入新会话。programChecker 只接收【上一批】的
                    -- prDEnv s —— 本批 data 由它内部自行合并；若在这里预先并入本批再传进去，
                    -- DN-013 的重复声明检查会把本批 data 误判成"已存在"而报 Duplicate。
                    denv = mergeDEnv (buildProgramDEnv prs) (prDEnv s)
                    (tcRes, n') = runState (runExceptT (runReaderT (programChecker (prTEnv s) (prImp s) prs) (prDEnv s))) (prNext s)
                in case tcRes of
                    -- ⚠️ 注意实参顺序：renderLocated 的实现是 (batchName, src)，
                    -- 而 prettyTypeErrorWith 的签名却写成 (src, batchName) —— 两者都是 Text，
                    -- 编译器分不出来。这里必须按【实现】的顺序传：batchName 在前。
                    -- Spec 里的 span 名是 runProg 用的 ""，所以插入符照常渲染。
                    Left terr -> Left ("Type error: " <> prettyTypeErrorWith "" src terr)
                    Right checked -> case defFailure src (cTypes checked) of
                        -- 一个 def 没通过（或因为依赖失败而没检查），这一批就不算成功。
                        -- 和 app/Main.hs 的 execBatch 同构：只报错，不求值。
                        Just msg -> Left ("Type error: " <> msg)
                        Nothing ->
                            let tenv' = cTEnv checked
                                tys   = cTypes checked
                                -- ⚠️ 求值必须用 **elaborate 过的** cProgram，不是原始 prs：
                                --    implicit parameters 那轮之后，类型检查器会把字典实参
                                --    注入到 AST 里（Var 的 scheme 带 Pred 时前面补 ImpHole 并
                                --    在 closeBinding 里替换成隐藏参数/候选）。拿原始 prs 求值会
                                --    在需要字典的地方报 unbound variable。
                                --    和 app/Main.hs 的 execBatch'（用 cProgram checked）一致。
                                (evRes, _) = runState
                                    (runReaderT (runExceptT (evalCheckedProgram checked)) (prEnv s)) emptyRuntime
                            in case evRes of
                                Left eerr -> Left ("Eval error: " <> prettyEvalErrorWith "" src eerr)
                                Right (env', vals) -> Right ProgRes
                                    { prTEnv = M.union tenv' (prTEnv s)   -- 新定义遮蔽旧定义
                                    , prEnv  = env'
                                    , prNext = n'
                                    , prDEnv = denv
                                    , prImp  = cIFrame checked <> filter (`notElem` cIFrame checked) (prImp s)
                                    , prFix  = tbFix tb
                                    , prFld  = tbFld tb
                                    , prSyns = syns'
                                    , prTys  = tys
                                    , prVals = vals
                                    }

-- | per-SCC 恢复（2026-09-28）之后，一批里有一个坏 def 不再让 programChecker
--   整体 Left —— 它返回 Right，把每个 def 的结果分别放进 prTys，于是一批里的
--   **所有** def 错误都能报出来，而不是只报第一个（见 app/Main.hs 的 printBatch）。
--
--   但「这一批算不算成功」不能跟着放宽：类型没定下来的程序求值没有意义，
--   而且闭包环境是自指的，`show` 一个求值结果会挂死。所以这里把 def 级失败
--   重新收成 Left。取**第一个**坏 def（M.elems 按语句下标升序，即最早那个）；
--   正常情况下 TyDefFailed 必然存在（有 def 被 skip 就说明它的依赖失败了）。
--
--   ⚠️ 因此本文件**依赖** test/rev/stage2b-scc.patch 引进的三个构造子
--      （TyDefFailed / TyDefSkipped / CalleeNotChecked）。补丁还没进 src/ 时
--      `test/run-spec.sh` 会**编译失败**（不是用例红，是压根编不过）——
--      那是缺补丁，不是 src 有类型错误。先打补丁，或跑
--      `SRC=test/rev/s2c/src bash test/run-spec.sh` 用影子副本验。
defFailure :: Text -> M.Map Int StmtTy -> Maybe Text
defFailure src tys = case [e | TyDefFailed e <- M.elems tys] of
    (e: _)  -> Just (prettyTypeErrorWith "" src e)
    []      -> case [ns | TyDefSkipped ns <- M.elems tys, not (null ns)] of
        (ns: _) -> Just ("not checked: " <> T.intercalate ", " ns)
        []      -> Nothing

-- | 多行会话：一行一次 progRun（模拟 REPL 逐行提交），
--   返回每一行跑完之后的会话；ss !! 0 是第一行之后的。任一行出错就 Left。
--
--   注意：**每行是一个独立的 Program**，所以语句下标每行都从 0 重来。
--   互递归的 def 必须写在同一次 progRun 里（同一份文件 = 同一个批），
--   逐行喂给它们只会得到 unbound variable。
progSteps :: [Text] -> Either Text [ProgRes]
progSteps srcs = case preludeState of
    Left e   -> Left e
    Right s0 -> go s0 srcs
  where
    go _ []     = Right []
    go s (x:xs) = case progRun s x of
        Left e   -> Left e
        Right s' -> (s' :) <$> go s' xs

-- | 取第 i 行跑完之后的会话；越界时给一个空会话（断言会以"<无值>"的形式报出来）。
at :: Int -> [ProgRes] -> ProgRes
at i ss = case drop i ss of
    (s:_) -> s
    []    -> emptyProg

-- | 期待全程不出错；出错就直接把消息当作断言失败打出来。
okSteps :: [Text] -> IO [ProgRes]
okSteps srcs = case progSteps srcs of
    Right ss -> return ss
    Left e   -> do
        expectationFailure ("不该出错：" <> T.unpack e)
        return []

-- | 单次 progRun（一份多行源码 = 一个批），出错就当作断言失败。
okProg :: Text -> IO ProgRes
okProg src = case preludeState >>= \s -> progRun s src of
    Right s -> return s
    Left e  -> do
        expectationFailure ("不该出错：" <> T.unpack e)
        return emptyProg

-- | 把 test/fixtures/stdlib/prelude.itr 跑进一个会话。
--
--   2026-09-30 排查轮加：隐式参数那一组需要 prelude 里的 `data Ord` / `Ordering`
--   与 `implicit def ordInt` 真的在会话里。读失败（比如从别的目录跑测试）
--   就当作断言失败，不要静默跳过 —— 静默跳过会让整组断言变成空转。
okPrelude :: IO ProgRes
okPrelude = case progRun emptyProg preludeText of
    Right s -> return s
    Left e  -> do
        expectationFailure ("prelude 不该出错：" <> T.unpack e)
        return emptyProg

-- | 在同一进程里把 prelude **读一次**，供纯函数助手同步使用。
--
--   unsafePerformIO 在这里是安全的：只读一个不会变的文件，没有时序依赖，
--   也没有可观察的副作用。用它是因为 `progRun` 系列都是纯函数，而这一组
--   断言需要 prelude 的类型/候选在会话里。
preludeText :: Text
preludeText = T.pack (unsafePerformIO (SIO.readFile "test/fixtures/stdlib/prelude.itr"))
{-# NOINLINE preludeText #-}

-- | 「带 prelude 的 progRun」：先吃 prelude，再跑这一段。
progRunP :: ProgRes -> Text -> Either Text ProgRes
progRunP s src = case progRun s preludeText of
    Left e   -> Left ("prelude: " <> e)
    Right s' -> progRun s' src

-- | 「带 prelude 的 okProg」。
okProgP :: Text -> IO ProgRes
okProgP src = case progRunP emptyProg src of
    Right s -> return s
    Left e  -> do
        expectationFailure ("不该出错：" <> T.unpack e)
        return emptyProg

dictTypeErrorP :: Int -> Text -> IO (Located TypeError)
dictTypeErrorP i src = do
    st <- okProgP src
    case M.lookup i (prTys st) of
        Just (TyExpr (Left e)) -> return e
        _ -> expectationFailure "expected a call type error" >> fail "missing call error"

-- | 第 i 条语句的类型文本：def 打泛化后的 scheme，表达式打实例化的 T'。
stmtType :: Int -> ProgRes -> Text
stmtType i s = case M.lookup i (prTys s) of
    Just (TyDef _ sch)      -> prettyS' sch
    Just (TyDefFailed e)    -> "Type error: " <> tcMsg e
    Just (TyDefSkipped ns)  -> "Skipped: " <> T.intercalate ", " ns
    Just (TyExpr (Right t)) -> prettyT' t
    Just (TyExpr (Left e))  -> "Type error: " <> tcMsg e
    Nothing                 -> "<无类型>"

-- | 第 i 条语句的值文本；def 没有值，表达式出错就打出错消息。
stmtVal :: Int -> ProgRes -> Text
stmtVal i s = case M.lookup i (prVals s) of
    Just (Right v) -> prettyV' v
    Just (Left e)  -> "Eval error: " <> evMsg e
    Nothing        -> "<无值>"

---------------------------------------------------------------------------
-- 断言助手
---------------------------------------------------------------------------

-- | 期待 Parse error，且消息里含某段文字。
parseErr :: Text -> Text -> Expectation
parseErr needle src = case runSrc src of
    ParseErr e -> e `shouldSatisfy` T.isInfixOf needle
    other      -> expectationFailure $ "期待 Parse error，实际是: " <> show other

-- | parseErr 的整段源码版：runSrc 走的是单表达式入口 run，认不出 def / 多行，
--   所以带 def 的解析错误要用这个（走的才是 REPL 与文件路径用的 runProg）。
progParseErr :: Text -> Text -> Expectation
progParseErr needle src = case runProg src of
    Left e   -> e `shouldSatisfy` T.isInfixOf needle
    Right _  -> expectationFailure "期待 Parse error，实际解析通过了"

-- | 同上的反面：报错里**不许**出现某段文字（专治「误报成 reserved symbol」这类回归）。
progParseErrNot :: Text -> Text -> Expectation
progParseErrNot banned src = case runProg src of
    Left e   -> e `shouldNotSatisfy` T.isInfixOf banned
    Right _  -> expectationFailure "期待 Parse error，实际解析通过了"

typeErr :: Text -> Expectation
typeErr src = case runSrc src of
    TypeErr _ -> return ()
    other     -> expectationFailure $ "期待 Type error，实际是: " <> show other

evalErr :: Text -> Text -> Expectation
evalErr needle src = case runSrc src of
    EvalErr e -> e `shouldSatisfy` T.isInfixOf needle
    other     -> expectationFailure $ "期待 Eval error，实际是: " <> show other

-- | 断言「是个 Type error，且消息里含某段文字」。
hasTypeErrText :: Text -> Outcome -> Bool
hasTypeErrText needle o = case o of
    TypeErr t -> needle `T.isInfixOf` t
    _         -> False

-- | 错误渲染里应当出现插入符定位。
rendersCaret :: Text -> Text -> Expectation
rendersCaret needle src = case run src of
    Left _ -> expectationFailure "不该是 Parse error"
    Right ast -> case tcRun ast of
        Left terr -> do
            let txt = prettyTypeErrorWith "" src terr
            txt `shouldSatisfy` T.isInfixOf "^"
            txt `shouldSatisfy` T.isInfixOf needle
        Right _ -> expectationFailure "期待 Type error"

---------------------------------------------------------------------------

loggedEval :: Text -> Either Text (Either Text [(Int, Either Text Text)], Runtime)
loggedEval source = do
    session <- preludeState
    (_, linesAndStatements) <- runProgWith (Tabs (prFix session) (prFld session) M.empty M.empty) source
    let program = map snd linesAndStatements
        -- 同 progRun：programChecker 只收上一批 denv，本批 data 由它内部合并，
        -- 否则 DN-013 的重复声明检查会误报。
        (typed, _) = runState (runExceptT (runReaderT
            (programChecker (prTEnv session) (prImp session) program) (prDEnv session))) (prNext session)
    checked <- either (Left . prettyTypeErrorWith "" source) Right typed
    case defFailure source (cTypes checked) of
        Just message -> Left message
        Nothing -> do
            let (result, runtime) = runState (runReaderT (runExceptT
                    (evalCheckedProgram checked)) (prEnv session)) emptyRuntime
                rendered = case result of
                    Left e -> Left (prettyEvalErrorWith "" source e)
                    Right (_, values) -> Right
                        [(i, either (Left . prettyEvalErrorWith "" source) (Right . prettyV') v)
                        | (i, v) <- M.toAscList values]
            return (rendered, runtime)

expectOutput :: Text -> [OutputEvent] -> Expectation
expectOutput source events = case loggedEval source of
    Left message -> expectationFailure (T.unpack message)
    Right (_, runtime) -> do
        toList (rtLog runtime) `shouldBe` events
        rtDepth runtime `shouldBe` 0

main :: IO ()
main = do
    -- 让中文断言消息在 Windows 控制台也能正常输出
    SIO.hSetEncoding SIO.stdout SIO.utf8
    hspec spec

spec :: Spec
spec = do
  describe "H3R1" $ do
    -- Keep the fixture independent of the Functor and instances in Prelude.
    let functor = "ability FixtureFunctor f = FixtureFunctor { mapFixture' :: (a -> b) -> f a -> f b } derived;\n"
        rejectAt i needle src = do
            let msg = either id (stmtType i) (preludeState >>= (\s -> progRun s src))
            msg `shouldSatisfy` T.isInfixOf needle
        check src = do
            [s] <- okStepsP [src]
            return s
    it "Compose, Fix, higher-order heads and partially applied constructors" $ do
        st <- check $ T.unlines
            [ "data Compose f g a = Compose (f (g a));"
            , "data Fix f = Fix (f (Fix f));"
            , "data Higher h f a = Higher (h f a) (f a);"
            , "data Wrap f a = Wrap (f a);"
            , "Higher (Wrap [true]) [false] :: Higher Wrap List Bool;"
            , "Compose (Just [1,2]) :: Compose Maybe List Int;"
            , "Wrap (Right true) :: Wrap (Either String) Bool;" ]
        stmtType 4 st `shouldBe` "Higher Wrap List Bool"
        stmtType 5 st `shouldBe` "Compose Maybe List Int"
        stmtType 6 st `shouldBe` "Wrap (Either String) Bool"
    it "one dictionary, independent method types and derived calls" $ do
        st <- check $ functor <> T.unlines
            [ "implicit def fm = FixtureFunctor { mapFixture' = fmapMaybe } :: FixtureFunctor Maybe;"
            , "implicit def fl = FixtureFunctor { mapFixture' = map } :: FixtureFunctor List;"
            , "def both {d :: FixtureFunctor f} (xs :: f Int) (ys :: f Bool) = (d.mapFixture' (lambda x -> x > 0) xs, d.mapFixture' (lambda x -> if x then 1 else 0) ys);"
            , "both (Just 42) (Just false);"
            , "both [1,2] [true,false];"
            , "mapFixture (lambda x -> x > 1) [1,2,3];" ]
        stmtVal 5 st `shouldBe` "((Just true), (Just 0))"
        stmtVal 6 st `shouldBe` "([true, true], [1, 0])"
        stmtVal 7 st `shouldBe` "[false, true, true]"
    it "explicit forall and separate field scopes" $ do
        st <- check $ T.unlines
            [ "ability Poly = Poly { one :: forall a. a -> a, two :: forall a. a -> a };"
            , "def p = Poly { one = id, two = id };"
            , "(p.one true, p.one 1, p.two [true]);" ]
        stmtVal 2 st `shouldBe` "(true, 1, [true])"
    it "keeps parameter kinds consistent across fields" $
        rejectAt 0 "Kind error" "data Bad f a = Bad (f a) f;"
    it "rejects an infinite kind" $
        rejectAt 0 "infinite kind" "data Bad f = Bad (f f);"
    it "rejects Functor Int" $
        rejectAt 2 "Kind error" (functor <> "def bad (x :: FixtureFunctor Int) = x;")
    it "rejects a constructor with too many arguments remaining" $
        rejectAt 2 "Kind error" (functor <> "def bad (x :: FixtureFunctor Either) = x;")
    it "shares kinds across argument annotations" $
        rejectAt 0 "Kind error" "def bad (x :: f a) (y :: f) = x;"
    it "rejects specialized methods" $
        rejectAt 1 "Type mismatch" "ability P = P { run :: a -> a }; def p = P { run = lambda x -> true };"
    it "rejects escaping skolems through captured parameters" $
        rejectAt 1 "escapes" "ability P = P { run :: a -> a }; def p g = P { run = g };"
    it "rejects bare constructors with polymorphic fields" $
        rejectAt 1 "fully applied" "ability P = P { run :: a -> a }; def p = P;"
    it "rejects a monomorphic record update" $
        rejectAt 2 "Type mismatch" "ability P = P { run :: a -> a }; def p = P id; def bad = p { run = lambda x -> false };"
    it "rejects effectful initialization" $
        rejectAt 1 "initialization" "ability P = P { run :: a -> a }; def p = P (do { putStrLn \"bad\"; id });"
    it "rejects generic updates of polymorphic fields" $
        rejectAt 3 "generic setter" "ability P = P { run :: a -> a }; def p = P id; def update x y = x {run = y}; update p (lambda x -> true);"
    it "rejects an integer-only fmap implementation" $
        rejectAt 2 "escapes" (functor <> "def bad = FixtureFunctor { mapFixture' = lambda f xs -> [f 1] } :: FixtureFunctor List;")
    it "accepts the unprimed Functor spelling across batches" $ do
        [_,s] <- okStepsP
            [ "ability FixtureFunctor f = FixtureFunctor { mapFixture :: (a -> b) -> f a -> f b };"
            , "def d = FixtureFunctor { mapFixture = fmapMaybe } :: FixtureFunctor Maybe; (d.mapFixture id (Just true), d.mapFixture id (Just 1));" ]
        stmtVal 1 s `shouldBe` "((Just true), (Just 1))"
    it "does not silently allow an effectful callback" $
        rejectAt 3 "Effect mismatch" (functor <> "implicit def fl = FixtureFunctor map :: FixtureFunctor List; mapFixture putStrLn [\"x\"];")
    it "does not leak implicit quantification into data" $
        runProg "data Bad = Bad { op :: a -> a };" `shouldSatisfy` isLeft


  -------------------------------------------------------------------------
  describe "词法与空白" $ do

    it "整数独占一行可以解析" $
        runSrc "123" `shouldBe` Ok "Int" "123"

    it "整数后面紧跟字母是 Parse error（不是把它当函数应用）" $
        parseErr "unexpected" "123abc"

    it "保留字不能当变量名" $
        parseErr "reserved" "let in = 1 in 2"

    it "单表达式入口 run 不认 def —— 它只在程序模式里合法" $
        parseErr "reserved" "def x = 1"

    it "标识符可以带数字、下划线和撇号" $
        runSrc "lambda x1' -> x1'" `shouldBe` Ok "a0 -> a0" "<closure x1' :: ...>"

    it "不带行首空白的普通表达式" $
        runSrc "1 + 2" `shouldBe` Ok "Int" "3"

  -------------------------------------------------------------------------
  describe "模块头解析（含跨行导出列表）" $ do

    let headerOf = moduleHeaderOf "probe.itr"

    it "单行模块头 + 导出列表" $
        headerOf "module Map (empty, height);\ndef empty = 1;"
        `shouldBe` Right (Just ("Map", Just [ExportLocal "empty", ExportLocal "height"]))

    it "导出列表跨行" $
        headerOf "module Map (\n    empty,\n    height\n);\ndef empty = 1;"
        `shouldBe` Right (Just ("Map", Just [ExportLocal "empty", ExportLocal "height"]))

    it "跨行导出列表可混用本地、限定和整模块项" $
        headerOf "module B (local, A.foo, A.(+++),\n    module X);"
        `shouldBe` Right (Just ("B", Just [ExportLocal "local", ExportFrom "A" "foo",
            ExportFrom "A" "+++", ExportModule "X"]))

    it "无导出列表 → 第二项是 Nothing" $
        headerOf "module Data.Map;\ndef empty = 1;"
        `shouldBe` Right (Just ("Data.Map", Nothing))

    it "跨行模块头剥离后行数不变、正文仍在原行" $ do
        let src = "module Map (\n    empty,\n    height\n);\ndef empty = 1;"
            stripped = stripModuleHeader src
        T.lines stripped `shouldBe` ["", "", "", "", "def empty = 1;"]
        stripModuleHeader "def x = 1;" `shouldBe` "def x = 1;\n"

    it "模块头行尾不能再跟正文" $
        headerOf "module Map (empty); def empty = 1;"
        `shouldBe` Left "probe.itr:1: unexpected content after the `module` header"

    it "多个模块头报错" $
        headerOf "module A;\nmodule B;"
        `shouldBe` Left "probe.itr:1: multiple `module` headers"

  -------------------------------------------------------------------------
  describe "优先级与结合性" $ do

    it "乘号比加号紧"      $ runSrc "1 + 2 * 3" `shouldBe` Ok "Int" "7"
    it "幂号比乘号紧"      $ runSrc "2 * 3 ^ 2" `shouldBe` Ok "Int" "18"
    it "加号左结合"        $ runSrc "1 - 2 - 3" `shouldBe` Ok "Int" "-4"
    it "幂号右结合"        $ runSrc "2 ^ 3 ^ 2" `shouldBe` Ok "Int" "512"
    it "整除是向下取整"    $ runSrc "div 10 3"    `shouldBe` Ok "Int" "3"

  -------------------------------------------------------------------------
  describe "一元负号" $ do

    it "裸负数"                $ runSrc "-3"         `shouldBe` Ok "Int" "-3"
    it "连续负号"              $ runSrc "- -3"       `shouldBe` Ok "Int" "3"
    it "负号比幂号松"          $ runSrc "-2 ^ 2"     `shouldBe` Ok "Int" "-4"
    it "括号改变结合"          $ runSrc "(-2) ^ 2"   `shouldBe` Ok "Int" "4"
    it "减一个负数"            $ runSrc "2 - -3"     `shouldBe` Ok "Int" "5"

  -------------------------------------------------------------------------
  describe "Float 与数值字面量" $ do

    it "浮点字面量与运算" $
        runSrc "1.5 + 2.5" `shouldBe` Ok "Float" "4.0"

    it "浮点除法是真除" $
        runSrc "7.0 / 2.0" `shouldBe` Ok "Float" "3.5"

    it "5 + 1.2：整数字面量按上下文变 Float" $
        runSrcP "5 + 1.2" `shouldBe` Ok "Float" "6.2"

    it "do 绑定共享数值字面量变量" $
        runSrcP "do { a = 5 + 2; b = a + 1.2; b }" `shouldBe` Ok "Float" "8.2"

    it "未受 Float 约束的字面量默认 Int" $
        runSrc "5 + 2" `shouldBe` Ok "Int" "7"

    it "标注 Float 的参数接受整数字面量" $ do
        st <- okProgP "def f (x :: Float) = x * 2.0;\nf 5;"
        stmtType 0 st `shouldBe` "Float -> Float"
        stmtVal 1 st `shouldBe` "10.0"

    it "Float 的比较与显示" $ do
        runSrcP "1.5 < 2.5" `shouldBe` Ok "Bool" "true"
        runSrcP "show 1.5" `shouldBe` Ok "String" "\"1.5\""

    it "readFloat 解析失败给 None" $ do
        runSrcP "readFloat \"abc\"" `shouldBe` Ok "Maybe Float" "None"
        runSrcP "readFloat \"3.25\"" `shouldBe` Ok "Maybe Float" "(Just 3.25)"

    it "整数字面量落进非数值类型要报错" $
        runSrcP "if 1 then 2 else 3" `shouldSatisfy` hasTypeErrText "Type mismatch"

    -- 字面量重载只在上下文已确定时生效；保留 MR：无注解的函数仍默认 Int。
    -- 方案 A：字面量带 Num 约束并随有参 def 泛化（Haskell 式）；无参 def 仍走 MR。
    it "有参 def 的字面量随参数泛化" $ do
        st <- okProgP "def inc x = x + 1;"
        stmtType 0 st `shouldBe` "Forall a0. {Num a0} => a0 -> a0"

    it "泛型 inc 可以作用在 Float 上" $ do
        st <- okProgP "def inc x = x + 1;\ninc 2.5;"
        stmtType 1 st `shouldBe` "Float"
        stmtVal  1 st `shouldBe` "3.5"

    it "无参 def 仍 MR 默认：def n5 = 5 是 Int" $ do
        st <- okProgP "def n5 = 5;"
        stmtType 0 st `shouldBe` "Int"

    it "小数字面量的类型是 Float（默认化）" $ do
        st <- okProgP "def half = 1.5;"
        stmtType 0 st `shouldBe` "Float"

    -- 默认化遇到 Fractional/Floating 约束时选 Float（Haskell 默认 Double 的同款规则）：
    -- 不再先默认 Int 再报「缺 Fractional Int」。
    it "Fractional 约束下默认 Float（/ 与 sqrt）" $ do
        runSrcP "2 / 3" `shouldBe` Ok "Float" "0.6666666666666666"
        runSrcP "sqrt 2" `shouldBe` Ok "Float" "1.4142135623730951"

    it "有参 def 的 Fractional 字面量也随参数泛化" $ do
        st <- okProgP "def half x = x / 2;"
        stmtType 0 st `shouldBe`
            "Forall a0. {Fractional a0, Num a0} => a0 -> a0"

    -- 闭合且本环境无候选的字典不能装成“纯函数”藏起来：类型里要看得见。
    it "闭合且无候选的字典约束显示在 def 类型里" $ do
        st <- okProgP "data Foo = Foo;\ndef bad (x :: Foo) = x / x;"
        stmtType 1 st `shouldSatisfy` T.isInfixOf "Fractional Foo"

    it "非字面量的 Int 与 Float 混用仍是类型错" $
        case progRunP emptyProg "def g (x :: Int) = x + 1;\ndef bad = g 1.5;" of
            Left msg -> msg `shouldSatisfy` T.isInfixOf "Type mismatch"
            Right _  -> expectationFailure "期待 Type error"

    -- 内层边界（let）不得替外层绑定做默认化：字段投影的行约束 `{f : v | r}`
    -- 把 v 连到环境里的 r，v 就不是本边界的新变量。少了这条，实例体里
    -- 一个 let 会把 Floating (Dual a) 塌成 Floating (Dual Float)。
    it "let 不把外层变量的数值约束默认掉" $ do
        st <- okProgP "data Dual a = Dual { primal :: a, tangent :: a };\n\
            \def sq x = let b = x.primal ** x.primal in Dual b b;"
        stmtType 1 st `shouldBe`
            "Forall a0 a1. {Floating a0, {primal : a0 | a1}} => a1 -> Dual a0"

    it "实例体里的 let 之后仍是泛化实例" $ do
        st <- okProgP "data Dual a = Dual { primal :: a, tangent :: a };\n\
            \implicit def floatingDual = Floating { sqrt' = lambda x -> x\
            \, log' = lambda x -> x, exp' = lambda x -> x\
            \, powF' = lambda x y -> let b = x.primal ** y.primal in Dual b b }\
            \ :: Floating (Dual a);"
        stmtType 1 st `shouldBe`
            "Forall a0. {Floating a0} => Floating (Dual a0)"

  -------------------------------------------------------------------------
  describe "整数是 Integer，不是机器字" $ do

    it "2^100 精确" $
        runSrc "2 ^ 100" `shouldBe`
            Ok "Int" "1267650600228229401496703205376"

    it "2^63 不溢出" $
        runSrc "2 ^ 63" `shouldBe` Ok "Int" "9223372036854775808"

    it "超长字面量" $
        runSrc "99999999999999999999999" `shouldBe`
            Ok "Int" "99999999999999999999999"

    it "除零是 Eval error" $
        evalErr "Divided by zero" "div 1 0"

  -------------------------------------------------------------------------
  describe "比较运算符" $ do

    it "1 < 2"   $ runSrcP "1 < 2"   `shouldBe` Ok "Bool" "true"
    it "1 <= 2"  $ runSrcP "1 <= 2"  `shouldBe` Ok "Bool" "true"
    it "2 < 2"   $ runSrcP "2 < 2"   `shouldBe` Ok "Bool" "false"
    it "2 <= 2"  $ runSrcP "2 <= 2"  `shouldBe` Ok "Bool" "true"
    it "1 > 2"   $ runSrcP "1 > 2"   `shouldBe` Ok "Bool" "false"
    it "2 > 1"   $ runSrcP "2 > 1"   `shouldBe` Ok "Bool" "true"
    it "1 >= 2"  $ runSrcP "1 >= 2"  `shouldBe` Ok "Bool" "false"
    it "2 >= 2"  $ runSrcP "2 >= 2"  `shouldBe` Ok "Bool" "true"
    it "1 == 2"  $ runSrcP "1 == 2"  `shouldBe` Ok "Bool" "false"
    it "1 != 2"  $ runSrcP "1 != 2"  `shouldBe` Ok "Bool" "true"
    it "比较的结果是 Bool，可以参与运算（经 if）" $
        runSrcP "if 1 < 2 then 10 else 20" `shouldBe` Ok "Int" "10"

    -- 比较运算符的优先级低于 +-，所以右边整体是一个算术表达式。
    -- （这两条以前是「已知缺陷」，现已修正。）
    it "比较比 +- 松：1 < 2 + 3 解析成 1 < (2 + 3)" $
        runSrcP "1 < 2 + 3" `shouldBe` Ok "Bool" "true"

    it "比较比 +- 松：0 == 1 - 1 解析成 0 == (1 - 1)" $
        runSrcP "0 == 1 - 1" `shouldBe` Ok "Bool" "true"

    it "但 a + b < c 本来就对，所以旧缺陷很难察觉" $
        runSrcP "1 + 1 == 2" `shouldBe` Ok "Bool" "true"

    -- 2026-09-25：== / != 从「两侧无条件钉死 TInt」改成结构化比较，
    -- 下面两条于是从「已知缺陷」（断言类型错）翻面成正向断言。
    it "== 是多态的：Bool 之间也能比" $
        runSrcP "true == false" `shouldBe` Ok "Bool" "false"

    it "== 是多态的：比较结果也能再比" $
        runSrcP "(1 < 2) == true" `shouldBe` Ok "Bool" "true"

  -------------------------------------------------------------------------
  describe "Bool 与 if" $ do

    it "true"  $ runSrc "true"  `shouldBe` Ok "Bool" "true"
    it "false" $ runSrc "false" `shouldBe` Ok "Bool" "false"

    it "if 取 then 分支" $
        runSrc "if true then 1 else 2" `shouldBe` Ok "Int" "1"

    it "if 取 else 分支" $
        runSrc "if false then 1 else 2" `shouldBe` Ok "Int" "2"

    it "条件不是 Bool 要报错" $
        typeErr "if 1 then 2 else 3"

    it "两个分支类型不一致要报错" $
        typeErr "if true then 1 else false"

    it "两个分支都是函数时，类型统一" $
        runSrc "if true then lambda x -> x else lambda y -> y"
            `shouldSatisfy` \o -> case o of
                Ok t _ -> t == "a0 -> a0"   -- 显示层按首次出现重编号
                _      -> False

  -------------------------------------------------------------------------
  describe "lambda / 闭包 / 词法作用域" $ do

    it "单参数应用" $
        runSrc "(lambda x -> x * 2) 3" `shouldBe` Ok "Int" "6"

    it "柯里化两参数" $
        runSrc "(lambda x -> lambda y -> x + y - x * y) 3 4"
            `shouldBe` Ok "Int" "-5"

    it "裸 lambda 的类型是 a -> a" $
        runSrc "lambda x -> x" `shouldBe` Ok "a0 -> a0" "<closure x :: ...>"

    it "多参数缩写 lambda x y -> e 等价于柯里化" $
        runSrc "(lambda x y -> x - y) 7 2" `shouldBe` Ok "Int" "5"

    it "非函数被应用要报错" $
        typeErr "1 2"

    it "参数给多了要报错" $
        typeErr "(lambda x -> x) 1 2"

    it "自应用触发 occurs check" $
        typeErr "lambda x -> x x"

  -------------------------------------------------------------------------
  -- 这一组曾经是红的（Eval.hs 的 Let 无条件结绳），现已全绿。
  describe "let 求值" $ do

    it "let 绑非函数，取出来应当是那个值" $
        runSrc "let x = 3 in x" `shouldBe` Ok "Int" "3"

    it "let 绑非函数，参与算术" $
        runSrc "let x = 3 in x + 1" `shouldBe` Ok "Int" "4"

    it "嵌套 let" $
        runSrc "let a = 1 in let b = 2 in a + b * 3" `shouldBe` Ok "Int" "7"

    it "let 绑函数，应用它应当真的归约一层" $
        runSrc "let id = lambda x -> x in id 5" `shouldBe` Ok "Int" "5"

    it "let 绑柯里化函数" $
        runSrc "let k = lambda x -> lambda y -> x in k 1 2" `shouldBe` Ok "Int" "1"

    it "let 绑非函数，括号包裹" $
        runSrc "let x = 1 in(x)" `shouldBe` Ok "Int" "1"

    it "lambda 体内嵌 let" $
        runSrc "(lambda x -> let y = 5 in lambda z -> x - y + 2 * z) 2 7"
            `shouldBe` Ok "Int" "11"

    it "内层 let 遮蔽外层，且内层 RHS 看见的是外层 x" $
        runSrc "let x = 1 in let x = x + 1 in x" `shouldBe` Ok "Int" "2"

    it "两个并列的 let" $
        runSrc "let x = 3 in let y = 4 in x * y" `shouldBe` Ok "Int" "12"

    it "let 绑定的值只求值一次（共享）" $
        runSrc "let big = 12345 * 6789 in big + big"
            `shouldBe` Ok "Int" "167620410"

    it "递归函数：fact 5" $
        runSrc "let fact = lambda n -> if n == 0 then 1 else n * fact (n - 1) in fact 5"
            `shouldBe` Ok "Int" "120"

    it "递归函数：fact 20（不溢出）" $
        runSrc "let fact = lambda n -> if n == 0 then 1 else n * fact (n - 1) in fact 20"
            `shouldBe` Ok "Int" "2432902008176640000"

    it "let 绑定的函数是多态的（对 Bool 也能用）" $
        runSrc "let id = lambda x -> x in id true" `shouldBe` Ok "Bool" "true"

    it "多态 let 在同一次求值里用两种类型" $
        runSrc "let id = lambda x -> x in if id true then id 5 else 2"
            `shouldBe` Ok "Int" "5"

    it "词法作用域：闭包捕获定义处的 a，不是调用处的" $
        runSrc "let a = 1 in let f = lambda u -> a in let a = 2 in f 0"
            `shouldBe` Ok "Int" "1"

    -- 以前这是「已知缺陷」：类型侧对任意 RHS 都开递归（先把 t 放进环境再查 e1），
    -- 于是 `x` 在 `e1 = Var x` 里解析成自己、unify (tv, tv) 通过，类型检查放行；
    -- 求值侧只在 e1 是 lambda 时才结绳，于是求值才报未绑定。
    -- 现在两侧都对齐成「只有 lambda 才递归」，所以这条是正向断言。
    it "let 的非 lambda RHS 看不见自己：x = x 是未绑定，不是递归" $
        runSrc "let x = x in 1" `shouldBe` TypeErr "x is an unbound variable."

    -- 上面那条修好的前提是「非 lambda 时用外层 env」，而不是「一律不进环境」：
    -- 内层的 e1 必须看得见外层的 x。下面这条（同组开头也有一条等价的）就是它的哨兵。
    it "非 lambda RHS 仍然看得见外层的同名变量" $
        runSrc "let x = 1 in let y = x + 1 in y" `shouldBe` Ok "Int" "2"

  -------------------------------------------------------------------------
  -- 解构 let：绑定位置收不可反驳模式（变量 / _ / 元组，含嵌套）。
  -- 实现是纯解析器脱糖：
  --     let (a, b) = e in body
  --   ==> Let "$let@L:C" e (Match (Var "$let@L:C") [(PTuple [PVar a, PVar b], body)])
  -- 单变量仍走原来的 Let，所以「let 绑定的递归函数」那条特例不受影响。
  -- 可反驳的模式（Just x / [] / 1 / h: t）直接是 Parse error —— let 没有失败分支。
  describe "let 解构绑定" $ do

    it "二元组" $
        runSrc "let (a, b) = (1, 2) in a + b" `shouldBe` Ok "Int" "3"

    it "三元组" $
        runSrc "let (a, b, c) = (1, 2, 3) in a * b + c" `shouldBe` Ok "Int" "5"

    it "嵌套元组" $
        runSrc "let (a, (b, c)) = (1, (2, 3)) in a + b + c" `shouldBe` Ok "Int" "6"

    it "元组里的 _" $
        runSrc "let (a, _) = (1, 2) in a" `shouldBe` Ok "Int" "1"

    it "整个模式就是 _" $
        runSrc "let _ = 5 in 7" `shouldBe` Ok "Int" "7"

    -- 脱糖成 Match 之后，PTuple 通过合一反过来把 e 的类型钉住 —— 这条是它的哨兵。
    it "被绑定的分量类型由 e 决定（不是自由变量）" $
        runSrc "let (a, b) = (1, true) in b" `shouldBe` Ok "Bool" "true"

    -- 回归哨兵：单变量路径必须原样保留 TypeCheck 里 recEnv 的自递归特例。
    it "单变量 let 的自递归没被影响" $
        runSrc "let f = lambda n -> if n == 0 then 1 else n * f (n - 1) in f 5"
            `shouldBe` Ok "Int" "120"

    it "脱糖后的体会正常报类型错" $
        runSrc "let (a, b) = (1, 2) in c"
            `shouldBe` TypeErr "c is an unbound variable."

    it "e 不是元组 → 类型错" $
        runSrc "let (a, b) = 1 in a" `shouldSatisfy` hasTypeErrText "Type mismatch"

    -- 临时名以 $ 开头（用户打不出来）。它绝不该出现在报错里。
    it "脱糖临时名（$let@…）不泄漏进报错" $
        case runSrc "let (a, b) = 1 in a" of
            TypeErr t -> t `shouldNotSatisfy` T.isInfixOf "$let"
            other     -> expectationFailure $ "期待 Type error，实际是: " <> show other

    -- 可反驳模式：解析期就拒，错误文案指向模式起点（列 5，正是 ( 的位置）。
    it "Just x → Parse error" $
        parseErr "cannot be used as a `let` binding" "let Just x = 1 in x"

    it "[] → Parse error" $
        parseErr "cannot be used as a `let` binding" "let [] = 1 in 1"

    it "整数字面量 → Parse error" $
        parseErr "cannot be used as a `let` binding" "let 1 = 2 in 1"

    it "h: t → Parse error" $
        parseErr "cannot be used as a `let` binding" "let h: t = [1] in h"

  -------------------------------------------------------------------------
  describe "列表与元组" $ do

    it "列表字面量：类型与渲染" $
        runSrc "[1,2,3]" `shouldBe` Ok "[Int]" "[1, 2, 3]"

    it "空列表的类型是多态 [a]，不是 [Int]" $
        runSrc "[]" `shouldSatisfy` \o -> case o of
            Ok t v -> T.isPrefixOf "[a" t && T.isSuffixOf "]" t
                   && not ("Int" `T.isInfixOf` t) && v == "[]"
            _      -> False

    it "嵌套列表" $
        runSrc "[[1],[2,3]]" `shouldBe` Ok "[[Int]]" "[[1], [2, 3]]"

    it "列表元素类型必须一致：异构列表是类型错" $
        runSrc "[1,true]" `shouldSatisfy` hasTypeErrText "Type mismatch"

    it "元组字面量：类型与渲染" $
        runSrc "(1,true)" `shouldBe` Ok "(Int, Bool)" "(1, true)"

    it "嵌套元组" $
        runSrc "(1,(2,true))" `shouldBe` Ok "(Int, (Int, Bool))" "(1, (2, true))"

    it "元组的两个位置各自独立多态" $
        runSrc "(lambda x -> x) (1,true)" `shouldBe` Ok "(Int, Bool)" "(1, true)"

    it "元组长度必须一致（if 两侧）" $
        runSrc "if true then (1,2) else (1,2,3)"
            `shouldSatisfy` hasTypeErrText "Type mismatch"

    it "列表里的元组" $
        runSrc "[(1,true),(2,false)]"
            `shouldBe` Ok "[(Int, Bool)]" "[(1, true), (2, false)]"

    -- 这是 B4 那类「两侧规则不一致」在元组/列表上的同型复查：
    -- 非 lambda 的 let RHS 看不见自己，所以是未绑定，不是 occurs check。
    it "let 的非 lambda RHS 里自引用：未绑定（列表/元组不会改变这个结论）" $
        runSrc "let p = (1,p) in 1" `shouldBe` TypeErr "p is an unbound variable."

    it "occurs check 仍然生效（列表里放自己）" $
        runSrc "lambda x -> [x, x]" `shouldSatisfy` \o -> case o of
            Ok t _ -> T.isPrefixOf "a" t      -- (aN -> [aN])，不崩即可
            _      -> False

    -- 2026-09-25 翻面（原 B12 / TODO/08）：BOpr 不再把两侧钉死成 TInt，
    -- == / != 变成结构化比较 —— 列表、元组、Bool、用户 data 都能比。
    it "列表上的 == 是结构化比较：相同为 true" $
        runSrc "[1,2] == [1,2]" `shouldBe` Ok "Bool" "true"

    it "列表上的 == 是结构化比较：元素不同为 false" $
        runSrc "[1,2] == [1,3]" `shouldBe` Ok "Bool" "false"

    it "元组上的 == 是结构化比较：相同为 true" $
        runSrc "(1,2) == (1,2)" `shouldBe` Ok "Bool" "true"

    it "元组上的 != 是结构化比较：不同为 true" $
        runSrc "(1,2) != (1,3)" `shouldBe` Ok "Bool" "true"

  -------------------------------------------------------------------------
  -- 模式匹配（TODO/09-模式匹配.md）
  --
  -- 覆盖点按「哪一层负责」分组：
  --   * 求值    —— matchP 的形状匹配、臂的短路顺序、match 是表达式
  --   * cons    —— 中缀 `:` 脱糖 + VPrim 的归约。曾经的缺陷：实参补齐后
  --                判的是旧 args，于是 cons 一次都没归约，冒号构造的值
  --                是 VPrim，任何 cons 模式都匹配不上（2026-09-24 修好）。
  --   * 类型    —— 各臂结果类型统一、穷尽性的静态判定与「判不了就放行」
  --   * 查重    —— DuplicatePatVar。曾经的缺陷：checkDupPatVar 拿
  --                `S.toList . patVars` 去查重，Set 已经去过重，永远查不出
  --                （2026-09-24 修好，改走保序的 patVarsList）。
  -------------------------------------------------------------------------
  describe "模式匹配" $ do

    it "整数模式：从头往下试，第一个匹配的臂胜出" $
        runSrc "match 0 with 0 -> 1 | _ -> 2" `shouldBe` Ok "Int" "1"

    it "整数模式：前面的臂不匹配时落到后面的臂" $
        runSrc "match 1 with 0 -> 1 | _ -> 2" `shouldBe` Ok "Int" "2"

    it "Bool 模式" $
        runSrc "match true with false -> 1 | true -> 2" `shouldBe` Ok "Int" "2"

    it "列表模式：cons 臂绑定头与尾" $
        runSrc "match [1,2] with (x: xs) -> x | [] -> 0" `shouldBe` Ok "Int" "1"

    it "列表模式：空表臂" $
        runSrc "match [] with (x: xs) -> x | [] -> 0" `shouldBe` Ok "Int" "0"

    it "cons 模式不写括号也行（: 右结合，臂体不会把 | 吃掉）" $
        runSrc "match [1,2] with [] -> 0 | x : xs -> x" `shouldBe` Ok "Int" "1"

    it "元组模式：嵌套也能取到内层" $
        runSrc "match (1,(2,3)) with (x,(y,z)) -> y | _ -> 0" `shouldBe` Ok "Int" "2"

    it "通配符不绑定任何名字" $
        runSrc "match (1,2) with (x,_) -> x | _ -> 0" `shouldBe` Ok "Int" "1"

    it "臂体里可以用 if" $
        runSrc "match 1 with 0 -> 1 | _ -> if true then 2 else 3" `shouldBe` Ok "Int" "2"

    it "match 是表达式，能当实参" $
        runSrc "(lambda x -> x) (match 1 with _ -> 42)" `shouldBe` Ok "Int" "42"

    -- ---------------------------------------------------------------------
    -- cons / 中缀冒号
    -- ---------------------------------------------------------------------

    it "cons 是内置函数，实参够了就归约（不是留着不动的 VPrim）" $
        runSrc "cons 1 []" `shouldBe` Ok "[Int]" "[1]"

    it "中缀冒号脱糖成 cons" $
        runSrc "1 : 2 : []" `shouldBe` Ok "[Int]" "[1, 2]"

    it "cons 构造的值与列表字面量是同一种值（能被 cons 模式解构）" $
        runSrc "match (1 : [2, 3]) with (x: xs) -> x | [] -> 0" `shouldBe` Ok "Int" "1"

    it "cons 的元素类型跟着走（多态）" $
        runSrc "cons true []" `shouldBe` Ok "[Bool]" "[true]"

    -- ---------------------------------------------------------------------
    -- 类型侧
    -- ---------------------------------------------------------------------

    it "各臂的结果类型必须一致" $
        runSrc "match 1 with 0 -> 1 | _ -> true"
            `shouldSatisfy` hasTypeErrText "Type mismatch"

    it "元组模式的元数必须和 scrutinee 对得上" $
        runSrc "match (1,2) with (x,y,z) -> x | _ -> 0"
            `shouldSatisfy` hasTypeErrText "Type mismatch"

    it "列表模式不穷尽（只有 cons 臂）：类型检查就拒绝，不必等到运行期" $
        runSrc "match [1] with (x: xs) -> x"
            `shouldSatisfy` hasTypeErrText "not exhaustive"

    it "Bool 模式缺一半：类型检查拒绝" $
        runSrc "match true with true -> 1"
            `shouldSatisfy` hasTypeErrText "not exhaustive"

    -- 穷尽性判定是 best-effort：Int 上的字面量模式判不了，只能放行到运行期。
    it "Int 的穷尽性判不了 —— 放行，运行期报 Eval Error" $
        evalErr "not exhaustive" "match 5 with 0 -> 1"

    it "全通配臂能兜住任何类型" $
        runSrc "match (1,2) with _ -> 0" `shouldBe` Ok "Int" "0"

    -- ---------------------------------------------------------------------
    -- 重复绑定（DuplicatePatVar）
    -- ---------------------------------------------------------------------

    it "同一个模式里绑定两次：类型错" $
        runSrc "match (1, 2) with (x, x) -> x | _ -> 0"
            `shouldSatisfy` hasTypeErrText "bound more than once"

    it "嵌套模式里的重复也要抓到" $
        runSrc "match (1, (2, 3)) with (x, (x, z)) -> z | _ -> 0"
            `shouldSatisfy` hasTypeErrText "bound more than once"

    it "cons 模式里的重复也要抓到" $
        runSrc "match [1] with (x : x) -> x | _ -> 0"
            `shouldSatisfy` hasTypeErrText "bound more than once"

    it "报的是最先重复的那个名字" $
        runSrc "match (1, 2, 3) with (x, y, y) -> x | _ -> 0"
            `shouldSatisfy` hasTypeErrText "The variable y is"

    -- 下面两条是反向保护：查重必须【逐臂】做，不能跨臂、不能算上通配符。
    it "不同臂用同一个名字是合法的" $
        runSrc "match (1, 2) with (x, y) -> x | (x, y) -> y" `shouldBe` Ok "Int" "1"

    it "模式变量可以和外层同名（形参不算重复，臂内它是遮蔽的那个）" $ do
        ss <- okSteps ["def f x = match (x, 1) with (x, y) -> x + y | _ -> 0;", "f 2;"]
        stmtVal 0 (at 1 ss) `shouldBe` "3"

    -- ---------------------------------------------------------------------
    -- def + 模式匹配
    -- ---------------------------------------------------------------------

    it "def 里的 match：参数与结果都保持多态" $ do
        ss <- okSteps
            [ "def null l = match l with [] -> true | (x: xs) -> false;"
            , "null [1,2,3];"
            , "null [];" ]
        stmtType 0 (at 0 ss) `shouldBe` "Forall a0. [a0] -> Bool"
        stmtVal  0 (at 1 ss) `shouldBe` "false"
        stmtVal  0 (at 2 ss) `shouldBe` "true"

    -- 模式绑定的变量（y、xs）必须从 freeVars 里减掉，否则会污染 deps/SCC。
    it "模式绑定的变量不污染泛化：tail 能用在两种元素类型上" $ do
        ss <- okSteps
            [ "def tl2 l = match l with [] -> [] | (y: xs) -> xs;"
            , "tl2 [1,2];"
            , "tl2 [true];" ]
        stmtType 0 (at 0 ss) `shouldBe` "Forall a0. [a0] -> [a0]"
        stmtType 0 (at 1 ss) `shouldBe` "[Int]"
        stmtType 0 (at 2 ss) `shouldBe` "[Bool]"

    it "递归 + 模式：自己写的 length（作用在 cons 构造的值上）" $ do
        ss <- okSteps
            [ "def len l = match l with [] -> 0 | (x: xs) -> len xs + 1;"
            , "len (cons 1 (cons 2 (cons 3 [])));" ]
        stmtVal 0 (at 1 ss) `shouldBe` "3"

    -- ---------------------------------------------------------------------
    -- 解析错误的措辞
    --
    -- parseMatch 曾经是 `withSpan $ try $ ...`：match 内部一出错就整体回溯，
    -- 关键字接着被当成普通表达式重新解析，于是报出 `reserved symbol: "match"`
    -- 并且 caret 指在 match 自己身上 —— 离真正缺的 token 十万八千里
    -- （2026-09-24 修好：见到关键字就提交，不再整体 try）。
    -- 下面三条钉住「报在正确的位置、并且提到正确的 token」。
    -- ---------------------------------------------------------------------

    it "少写 with：报错要提到 with，不是 reserved symbol" $
        progParseErr "\"with\"" "def f l = match l wit [] -> true"

    it "臂里少写 ->：报错要提到 ->" $
        progParseErr "->" "def f l = match l with [] true"

    it "臂体为空：缺表达式的地方要报 unexpected" $
        progParseErr "unexpected" "def null l = match l with [] -> "

    -- 曾经这是「已知缺陷」：parseIf / parseLet 外面包着 `withSpan $ try $ ...`，
    -- 少个 else / in 时报的是 `reserved symbol: "if"` 并指在关键字上，离真正
    -- 缺的 token 十万八千里。parseMatch 已先修好，2026-09-27 这两条也修好了。
    it "少写 else / in：报 unexpected，不再误报 reserved symbol" $ do
        progParseErr    "unexpected"      "def f = if true then 1 else"
        progParseErrNot "reserved symbol" "def f = if true then 1 else"
        progParseErr    "unexpected"      "def f = let x = 1"
        progParseErrNot "reserved symbol" "def f = let x = 1"

  -------------------------------------------------------------------------
  describe "程序模式：def / SCC / 会话状态" $ do

    it "两个解析入口均跳过行首空白" $ do
        ss <- okSteps ["\n\n   1 + 2;\n"]
        stmtVal 0 (at 0 ss) `shouldBe` "3"
        runSrc "   1 + 2" `shouldBe` Ok "Int" "3"

    it "0 参 def：def x = 1 先定义，下一行的表达式取到它" $ do
        ss <- okSteps ["def x = 1;", "x;"]
        stmtType 0 (at 0 ss) `shouldBe` "Int"
        stmtVal  0 (at 1 ss) `shouldBe` "1"

    it "带参 def 的类型是泛化后的 scheme，不是实例化的 T'" $ do
        ss <- okSteps ["def id x = x;"]
        -- 编号由显示层（prettyS'''）按首次出现重排，所以永远是 a0；
        -- 计数器本身仍是会话全局单调的 —— 真正的单调性断言在下面的
        -- 「计数器跨行单调」里（那一条断的是 prNext，与显示无关）。
        stmtType 0 (at 0 ss) `shouldBe` "Forall a0. a0 -> a0"

    it "带参 def 能应用" $ do
        ss <- okSteps ["def f x = x + 1;", "f 10;"]
        stmtVal 0 (at 1 ss) `shouldBe` "11"

    it "多参数 def 等价于柯里化" $ do
        ss <- okSteps ["def add x y = x + y;", "add 3 4;"]
        stmtVal 0 (at 1 ss) `shouldBe` "7"

    -- ---------------------------------------------------------------------
    -- def 体里调用另一个 def
    --
    -- 这一组是 2026-09-23 补的：在此之前整套用例里**没有任何一条**让 def 体
    -- 去引用另一个 def，于是 Eval.hs 里「闭包只捕获本 SCC 的 knot」这个缺陷
    -- 从套件里溜了过去（用户报的 max2 is an unbound variable 就是它）。
    -- 下面这些在修好之前全红。
    -- ---------------------------------------------------------------------

    it "def 体能调用【同一个批】里更早定义的 def（两者不同 SCC）" $ do
        -- f 和 g 之间没有互相依赖，所以是两个独立的 AcyclicSCC。
        -- step 是拓扑序跑的，跑到 g 时 env 里已经有 f 了 —— 但 g 的闭包
        -- 捕获的必须是这个 env，而不是只含 g 自己的 knot。
        s <- okProg (T.unlines
            [ "def f x = x + 1;"
            , "def g x = f x;"
            , "g 1;" ])
        stmtVal 2 s `shouldBe` "2"

    it "def 体能调用【上一行】定义的 def（跨批，会话 Env 必须真的接上）" $ do
        ss <- okSteps ["def f x = x + 1;", "def g x = f x;", "g 1;"]
        stmtVal 0 (at 2 ss) `shouldBe` "2"

    it "跨批三级链 f → g → h" $ do
        ss <- okSteps ["def f x = x + 1;", "def g x = f x;", "def h x = g x;", "h 1;"]
        stmtVal 0 (at 3 ss) `shouldBe` "2"

    it "def 体能读到会话里 0 参 def 的值" $ do
        ss <- okSteps ["def k = 5;", "def g x = k + x;", "g 1;"]
        stmtVal 0 (at 2 ss) `shouldBe` "6"

    it "参数名遮蔽同名的外层 def：def b a = a + 1 里的 a 是参数" $ do
        ss <- okSteps ["def a x = x;", "def b a = a + 1;", "b 1;"]
        stmtVal 0 (at 2 ss) `shouldBe` "2"

    it "回归：用户报的 max2/max3 —— 两个 def 分两行，第三行调用" $ do
        ss <- okStepsP
            [ "def max2 a b = if a < b then b else a;"
            , "def max3 a b c = if max2 a b == a then if max2 a c == a then a else c else if max2 b c == b then b else c;"
            , "max3 1 4 3;" ]
        stmtType 0 (at 2 ss) `shouldBe` "Int"
        stmtVal  0 (at 2 ss) `shouldBe` "4"

    it "互递归：even/odd 在同一个批里由同一个 SCC 一起定型并一起结绳" $ do
        -- 互递归的两个 def 必须同属一个 Program：逐行喂（REPL 那样）时
        -- odd 还没定义，even 的闭包自然看不到它 —— 这是会话语义，不是缺陷。
        -- （同一个批里它们互相可见，靠的仍是 knot 本身。）
        s <- okProg (T.unlines
            [ "def even n = if n == 0 then true else odd (n - 1);"
            , "def odd  n = if n == 0 then false else even (n - 1);"
            , "even 4;" ])
        stmtType 2 s `shouldBe` "Bool"
        stmtVal  2 s `shouldBe` "true"

    it "会话里重定义遮蔽旧定义（TEnv 与 Env 都要覆盖）" $ do
        ss <- okSteps ["def x = 1;", "def x = 2;", "x;"]
        stmtVal 0 (at 2 ss) `shouldBe` "2"
        -- 类型环境里也只剩一份 x，且是新的那次
        stmtType 0 (at 1 ss) `shouldBe` "Int"

    it "计数器跨行单调：第二行的类型变量编号不回到 0" $ do
        ss1 <- okSteps ["lambda a -> a;"]
        ss2 <- okSteps ["lambda a -> a;", "lambda b -> b;"]
        -- 显示是 a0（每行独立重编号）；真正的"跨行单调"看 prNext。
        stmtType 0 (at 1 ss2) `shouldBe` "a0 -> a0"
        nextId (prNext (at 1 ss2)) `shouldSatisfy` (> nextId (prNext (at 0 ss1)))

    it "一行里只要有类型错误，整行不提交（调用方保留旧会话）" $ do
        ss <- okSteps ["def x = 1;"]
        let s1 = at 0 ss
        progRun s1 "def x = 1 + true;" `shouldSatisfy` isLeft
        -- 旧的会话没被污染：x 仍然是 1
        case progRun s1 "x;" of
            Right s3 -> stmtVal 0 s3 `shouldBe` "1"
            Left e   -> expectationFailure ("s1 应当还能用：" <> T.unpack e)

    it "def 绑定的语法是 =，lambda 参数用 ->（两者不一致，见报告）" $ do
        progRunP emptyProg "def f x = x + 1;"  `shouldSatisfy` isRight
        progRunP emptyProg "def f x -> x + 1;" `shouldSatisfy` isLeft

  -------------------------------------------------------------------------
  describe "ADT：data / 构造子 / 构造子模式" $ do

    -- 这一组是 TODO 12（ADT 6 阶段）的回归网。写的时候 6 个阶段已经落地，
    -- 但**带参数**的 data 声明整个解析不出来（parseData 用裸 varName 收参数，
    -- 不吃尾随空格，于是 `data Maybe a = ...` 在 '=' 前的空格上炸），
    -- 而且 `a -> b` 这类以小写类型变量结尾的箭头类型也解析不出来
    -- （parseTypeName 的 varName 分支不吃尾随空格）。两条都是 1 token 的修法：
    --     ps <- many (lexeme varName)
    --     n  <- lexeme (upperName <|> varName)
    -- 修好之前，这一组里的「带参」用例会红 —— 那正是它们的用途。

    it "零参 data：构造子是值，且类型就是 data 名" $ do
        ss <- okSteps ["data Color = Red | Green;", "Red;"]
        stmtType 0 (at 1 ss) `shouldBe` "Color"
        stmtVal  0 (at 1 ss) `shouldBe` "Red"

    it "带参 data 能声明（当前红：parseData 的 varName 不吃空格）" $ do
        ss <- okSteps ["data MyMaybe a = MyNone | MySome a;", "MySome 1;", "MyNone;"]
        stmtType 0 (at 1 ss) `shouldBe` "MyMaybe Int"
        stmtVal  0 (at 1 ss) `shouldBe` "(MySome 1)"

    it "构造子模式：match 能匹配构造子" $ do
        ss <- okSteps
            [ "data Color = Red | Green;"
            , "def f c = match c with Red -> 1 | Green -> 2;"
            , "f Green;" ]
        stmtType 0 (at 1 ss) `shouldBe` "Forall a0. {Num a0} => Color -> a0"
        stmtVal  0 (at 2 ss) `shouldBe` "2"

    it "ADT 让多态 head 第一次写得出来（这是整件事的收益）" $ do
        ss <- okSteps
            [ "data MyMaybe a = MyNone | MySome a;"
            , "def headM l = match l with [] -> MyNone | x: xs -> MySome x;"
            , "headM [1];" ]
        stmtType 0 (at 1 ss) `shouldBe` "Forall a0. [a0] -> MyMaybe a0"
        stmtType 0 (at 2 ss) `shouldBe` "MyMaybe Int"

    it "构造子部分应用：还差参数时不报错，饱和后就是值" $ do
        ss <- okSteps ["data Pair a b = MkPair a b;", "MkPair 1;"]
        stmtType 0 (at 1 ss) `shouldBe` "a0 -> Pair Int a0"

    it "构造子模式数量不符要报错" $
        -- 必须写在同一个 progRun 里：跨行的 ctor 靠 prDEnv 传（见上面 progRun 的 mergeDEnv）
        progSteps ["data MyMaybe a = MyNone | MySome a;\ndef bad m = match m with MySome x y -> x;"]
            `shouldSatisfy` \r -> case r of
                Left e  -> "expects 1 argument" `T.isInfixOf` e
                Right _ -> False

    it "未声明的构造子在模式里要报错" $ do
        progSteps ["data Color = Red;\ndef f c = match c with Blue -> 1;"]
            `shouldSatisfy` \r -> case r of
                Left e  -> "Unknown constructor" `T.isInfixOf` e
                Right _ -> False

    it "穷尽性：漏了构造子要报错" $ do
        progSteps ["data Color = Red | Green;\ndef f c = match c with Red -> 1;"]
            `shouldSatisfy` \r -> case r of
                Left e  -> "not exhaustive" `T.isInfixOf` e
                Right _ -> False

    it "重复的 data / 构造子名要报错" $ do
        progSteps ["data Color = Red | Green;\ndata Color = Blue;"]
            `shouldSatisfy` \r -> case r of
                Left e  -> "Duplicate data" `T.isInfixOf` e
                Right _ -> False
        progSteps ["data Color = Red;\ndata Other = Red;"]
            `shouldSatisfy` \r -> case r of
                Left e  -> "Duplicate constructor" `T.isInfixOf` e
                Right _ -> False

    -- occursIn 漏 TCon 分支的话（见 TODO 12 §5.2），这里不是报错而是**挂死**：
    -- apply 已经是递归的，循环替换会让求值转不出来。所以这条用例必须带超时跑，
    -- 挂死 = 红。
    it "occurs check：Node l l l 要报 Occurs check failed，不能挂死" $ do
        progSteps
            [ "data Tree a = Leaf | Node (Tree a) a (Tree a);\n\
              \def f x = match x with Leaf -> Leaf | Node l a r -> Node l l l;" ]
            `shouldSatisfy` \r -> case r of
                Left e  -> "Occurs check" `T.isInfixOf` e
                Right _ -> False

    it "标注 e :: T 的变量是新鲜的：不泄漏到外面" $ do
        ss <- okSteps ["def f x = x :: a;", "f 1;", "f true;"]
        stmtType 0 (at 0 ss) `shouldBe` "Forall a0. a0 -> a0"
        stmtType 0 (at 1 ss) `shouldBe` "Int"
        stmtType 0 (at 2 ss) `shouldBe` "Bool"

    it "标注写出了具体类型：对不上要报错" $ do
        progRun emptyProg "def f x = x :: Int;" `shouldSatisfy` isRight
        progRun emptyProg "1 :: Int;"           `shouldSatisfy` isRight
        runSrc "1 :: Bool" `shouldSatisfy` \o -> case o of
            TypeErr _ -> True
            _         -> False

  -------------------------------------------------------------------------
  describe "错误位置渲染（Span）" $ do

    it "未绑定变量：有插入符，且源行回显正确" $
        rendersCaret "zzz is an unbound variable." "zzz"

    it "插入符的列号 == 出错 token 在源码行里的列号" $ do
        let src = "1 + zzz"
            txt = case preludeState of
                    Right s0 -> case runWith (Tabs (prFix s0) (prFld s0) M.empty M.empty) src of
                        Right ast -> case runState (runExceptT (runReaderT (typeChecker (prTEnv s0) ast) (prDEnv s0))) (prNext s0) of
                            (Left terr, _) -> prettyTypeErrorWith "" src terr
                            _ -> ""
                        Left _ -> ""
                    Left _ -> ""
            ls = T.lines txt
        length ls `shouldBe` 3
        -- ls!!0 = "1 | 1 + zzz"（源码行回显）, ls!!1 = "  |     ^"
        T.findIndex (== '^') (ls !! 1) `shouldBe` T.findIndex (== 'z') (ls !! 0)

  -------------------------------------------------------------------------
  -- 下面这些断言的是【当前错误的行为】，所以今天是绿的。
  -- 哪天变红了 = 缺陷被修好，请把对应条目搬到上面「正确行为」去。
  -------------------------------------------------------------------------
  -- 递归与终止
  --
  -- 2026-09-23 补。起因：用户报 `def f n = if n == 0 then 1 else f n` 之后
  -- `f 1` 不终止。查下来是**深度守卫没接在递归路径上** —— evalwDepth 只包在
  -- 语句层，App 求值函数体走的是裸 eval，所以 maxDepth 永远够不着。
  -- 后果不只是"卡住"：实测失控递归以 ~250 MB/s 吃内存（6 秒 1.5 GB、
  -- 14 秒 3.3 GB），会把机器拖死。
  --
  -- 这一组只断言「合法递归必须正常终止」—— 有没有守卫它们都该绿。用途是
  -- 挡住"加守卫时把 maxDepth 设得太低、误伤真实程序"这个反向错误
  -- （实测把上限设成 1000 时，count 500 就会被误判成 RecursionLimited）。
  --
  -- 失控递归本身必须有超时才测得动，放在 test/run-golden.sh 的体检里，
  -- 不放这儿：hspec 里一个跑飞的用例会先把内存吃光。
  -------------------------------------------------------------------------
  describe "递归与终止" $ do

    it "阶乘" $ do
        s <- okProg (T.unlines
            [ "def fact n = if n == 0 then 1 else n * fact (n - 1);"
            , "fact 10;" ])
        stmtVal 1 s `shouldBe` "3628800"

    it "斐波那契" $ do
        s <- okProgP (T.unlines
            [ "def fib n = if n < 2 then n else fib (n - 1) + fib (n - 2);"
            , "fib 15;" ])
        stmtVal 1 s `shouldBe` "610"

    it "尾递归 5000 层" $ do
        s <- okProg (T.unlines
            [ "def count n = if n == 0 then 0 else count (n - 1);"
            , "count 5000;" ])
        stmtVal 1 s `shouldBe` "0"

    -- P0：尾调用走 Call 蹦床、不递增深度，旧实现 100000 上限会拦住这里。
    it "尾递归 150000 层（超过旧深度上限）" $ do
        s <- okProg (T.unlines
            [ "def count n = if n == 0 then 0 else count (n - 1);"
            , "count 150000;" ])
        stmtVal 1 s `shouldBe` "0"

    it "互递归 5000 层" $ do
        s <- okProg (T.unlines
            [ "def even n = if n == 0 then true else odd (n - 1);"
            , "def odd  n = if n == 0 then false else even (n - 1);"
            , "even 5000;" ])
        stmtVal 2 s `shouldBe` "true"

    it "高阶：把递归函数当参数传来传去" $ do
        s <- okProg (T.unlines
            [ "def applyN f n x = if n == 0 then x else applyN f (n - 1) (f x);"
            , "applyN (lambda y -> y + 1) 1000 0;" ])
        stmtVal 1 s `shouldBe` "1000"

    it "let 绑定的递归函数" $ do
        s <- okProg "let lf = lambda n -> if n == 0 then 0 else lf (n - 1) in lf 500;"
        stmtVal 0 s `shouldBe` "0"

    it "递归函数跨行定义后仍可调用（会话 Env 接得上）" $ do
        ss <- okSteps ["def count n = if n == 0 then 0 else count (n - 1);", "count 1000;"]
        stmtVal 0 (at 1 ss) `shouldBe` "0"

  describe "已知缺陷（断言当前行为，修好后请搬走）" $ do

    -- 曾经这里还有一条 `let x = x in 1 类型检查放行`，2026-09-24 修好后
    -- 已翻面成正向断言，搬去上面的「let 求值」组。

    it "互递归只有 def 支持；let 仍然不行（let 不是互递归结点）" $
        runSrc "let ev = lambda n -> if n == 0 then true else od (n - 1) in ev 4"
            `shouldSatisfy` \o -> case o of
                TypeErr t -> T.isInfixOf "od is an unbound variable" t
                _         -> False

    -- 2026-09-27：原来这里还有一条「if / let 少分支误报 reserved symbol」，
    -- 缺陷已修好，翻面成正向断言搬去「模式匹配」组（见那组最后三条）。

  -------------------------------------------------------------------------
  describe "属性测试（QuickCheck）" $ do

    it "加法全链路成立" $
        property $ forAll (choose (-1000, 1000) :: Gen Integer) $ \a ->
        forAll (choose (-1000, 1000) :: Gen Integer) $ \b ->
            runSrc (T.pack (show a) <> " + " <> T.pack (show b))
                === Ok "Int" (T.pack (show (a + b)))

    it "乘法全链路成立" $
        property $ forAll (choose (-1000, 1000) :: Gen Integer) $ \a ->
        forAll (choose (-1000, 1000) :: Gen Integer) $ \b ->
            runSrc (T.pack (show a) <> " * " <> T.pack (show b))
                === Ok "Int" (T.pack (show (a * b)))

    -- 注意实参要加括号：`f -3` 会被解析成减法 `f - 3`（Haskell 也是这样）
    it "恒等函数应用" $
        property $ forAll (choose (-10000, 10000) :: Gen Integer) $ \a ->
            runSrc ("(lambda x -> x) (" <> T.pack (show a) <> ")")
                === Ok "Int" (T.pack (show a))

    it "f -3 被解析成减法，不是「把 f 应用到 -3」" $
        typeErr "(lambda x -> x) -3"

    it "小于号与 Prelude 一致" $
        property $ forAll (choose (-1000, 1000) :: Gen Integer) $ \a ->
        forAll (choose (-1000, 1000) :: Gen Integer) $ \b ->
            runSrcP (T.pack (show a) <> " < " <> T.pack (show b))
                === Ok "Bool" (if a < b then "true" else "false")

    it "括号包裹不改变语义" $
        property $ forAll (choose (-1000, 1000) :: Gen Integer) $ \a ->
            runSrc (T.pack (show a)) === runSrc ("(" <> T.pack (show a) <> ")")

  -------------------------------------------------------------------------
  -- 隐式参数（implicit parameters）：2026-09-30 排查轮新增。
  --
  -- 这一组补的是「173 例里没有任何一条覆盖新特性」的回归缺口：在这之前，
  -- 隐式参数只有金标和 test/rev/probe-*.sh 在罩，而那些 .sh 在本机跑不了
  -- （bash/WSL 被策略挡住）。断言的措辞、预期与实际输出都对着
  -- build-tmp\probe-imp.ps1（22 条，全绿）核过。
  --
  -- ⚠️ 标了「当前行为（缺陷）」的几条 **固化的是坏行为**：它们变红说明缺陷被修好了，
  --    那是好消息 —— 更新断言并把它从这一组搬走，别当成回归。
  -------------------------------------------------------------------------
  describe "隐式参数" $ do

    -- 一份可用的 Ord Int 字典。注意 cmp 1 0 = GT（1 > 0）。
    let ordInt = "implicit def ordInt = Ord { cmp' = lambda a b -> _ordFromInt (intCompare a b) } :: Ord Int;"

    -- prelude 提供 Ord / Ordering / ordInt / ordStr，所以这一组要用 okProgP
    it "唯一的具体候选会被自动填入调用点" $ do
        s <- okProgP (ordInt <> "\ndef use {o :: Ord Int} x = o.cmp' x 0;\nuse 1;")
        stmtVal 2 s `shouldBe` "GT"

    it "候选写在后面也能解析（整批一起检查，与声明顺序无关）" $ do
        s <- okProgP ("def use {o :: Ord Int} x = o.cmp' x 0;\n" <> ordInt <> "\nuse 1;")
        stmtVal 2 s `shouldBe` "GT"

    it "具体字典以命名约束保留在调用接口" $ do
        s <- okProgP (ordInt <> "\ndef use {o :: Ord Int} x = o.cmp' x 0;")
        stmtType 1 s `shouldBe` "{o :: Ord Int} => Int -> Ordering"

    -- DN-033：开放字典留给调用方，但唯一候选头的重复变量能确定的绑定要提交，
    -- 否则可推的负载变量会被泛化出去（topologySort 的 a1 就是这么来的）。
    it "开放字典的实例改进：负载变量被重复变量头钉回元素类型" $ do
        let src = "ability Box c a = Box { pick' :: c -> a, wrap' :: a -> c };\n\
                  \implicit def boxList {o :: Ord a} = Box { pick' = lambda l -> match l with [] -> impossible | x: _ -> x, wrap' = lambda a -> if o.cmp' a a == EQ then [a] else [a] } :: Box [a] a;\n\
                  \def pick {b :: Box c a} = b.pick';\n\
                  \def wrap {b :: Box c a} = b.wrap';\n\
                  \def h (s :: [v]) = wrap (pick s) :: [v];"
        s <- okProgP src
        stmtType 4 s `shouldBe` "Forall a0. {Box [a0] a0} => [a0] -> [a0]"

    it "prelude 的 ordInt 真的能当候选被选中" $ do
        s0 <- okPrelude
        case progRun s0 "def use {o :: Ord Int} x = o.cmp' x 0;\nuse 1;" of
            Left e  -> expectationFailure ("不该出错：" <> T.unpack e)
            Right s -> stmtVal 1 s `shouldBe` "GT"

    it "缺字典在调用处报出需要的类型" $ do
        e <- dictTypeErrorP 2 "data Foo = Foo;\ndef use {o :: Ord Foo} x = o.cmp' x x;\nuse Foo;"
        tcMsg e `shouldSatisfy` T.isInfixOf "No implicit value of type Ord Foo is available."
    it "缺字典调用错误带位置" $ do
        let src = "data Foo = Foo;\ndef use {o :: Ord Foo} x = o.cmp' x x;\nuse Foo;"
        e <- dictTypeErrorP 2 src
        let msg = prettyTypeErrorWith "" src e
        msg `shouldSatisfy` T.isInfixOf "3 | use Foo;"
        msg `shouldSatisfy` T.isInfixOf "^"
    it "默认候选歧义在调用处报错" $ do
        let src = ordInt <> "\nimplicit def ordInt2 = Ord {cmp'=lambda a b->EQ} :: Ord Int;"
                  <> "\ndef use {o :: Ord Int} x = o.cmp' x 0;\nuse 1;"
        e <- dictTypeErrorP 3 src
        tcMsg e `shouldSatisfy` T.isInfixOf "More than one implicit value matches Ord Int"
        tcMsg e `shouldSatisfy` T.isInfixOf "ordInt2"

    it "用了参数才留下约束：def a {o :: Ord a} = o" $ do
        s <- okProgP "def a {o :: Ord a} = o;"
        stmtType 0 s `shouldBe` "Forall a0. {o :: Ord a0} => Ord a0"

    -- 当前行为（缺陷）：参数没被用上就**静默蒸发**，注解带进来的变量成了唯一的量化变量。
    it "当前行为（缺陷）：没用到隐式参数时它静默蒸发" $ do
        s <- okProgP "def a2 {o :: Ord a} = Ord { cmp' = lambda x y -> EQ } :: Ord [a];"
        stmtType 0 s `shouldBe` "Forall a0. Ord [a0]"

    -- 2026-10-30：旧缺陷（注解变量折到参数变量、得到自引用的 {Ord [a]} => Ord [a]）
    -- 已修复。o.cmp' 是 a->a->Ordering，而结果注解 Ord [a] 要求 [a]->[a]->Ordering，
    -- lambda 参数 x::[a] 与 a 合一触发 occurs check，现在被正确拒绝。
    it "包装式实例自引用被 occurs check 拒绝（旧缺陷已修复）" $ do
        let src = "def a2b {o :: Ord a} = Ord { cmp' = lambda x y -> o.cmp' x y } :: Ord [a];"
        case progRunP emptyProg src of
            Left e  -> e `shouldSatisfy` T.isInfixOf "Occurs check failed"
            Right s -> [prettyTypeErrorWith "" src e | TyExpr (Left e) <- M.elems (prTys s)]
                           `shouldSatisfy` T.isInfixOf "Occurs check failed" . T.unlines

    -- 2026-10-30：R5 递归字典求解 + DN-002 容器工厂落地后，带上下文的候选不再在声明处
    -- 被拒（旧文案 "cannot be an implicit candidate" / "requires Forall" 已不适用）。
    it "带上下文的候选现在被接受（R5 容器工厂）" $ do
        -- 自带 data 声明：这样 data Ord 与候选在**同一个批**里，
        -- 记录字面量的字段表在解析这一批时就已建立。
        let pre = "ability Ord a = Ord { cmp' :: a -> a -> Ordering };\ndata Ordering = LT | EQ | GT;\n"
            cand = "implicit def ordl {o :: Ord a} = Ord { cmp' = lambda x y -> EQ } :: Ord [a];"
        case progRun emptyProg (pre <> cand) of
            Left e  -> expectationFailure ("多态候选不应被拒绝：" <> T.unpack e)
            Right _ -> return ()

    -- 2026-10-30：TODO-38 自动槽命名 —— od 的显式 `o` 未被 body 使用而蒸发，
    -- 从 ev 传播上来的需求在 scheme 里有自动字典槽；显示层不再露出自动名。
    it "互递归：约束经传播到 od（自动字典名不在显示层露出）" $ do
        s <- okProgP "def ev {o :: Ord a} x = o.cmp' x x;\ndef od {o :: Ord a} x = ev x;"
        stmtType 1 s `shouldSatisfy` T.isInfixOf "{Ord a0}"

    it "一个坏 def 不会阻止同批后面的 def 被检查" $ do
        case progRunP emptyProg "def bad {o :: Ord Foo} x = o.cmp' x x;\n" of
            Left e  -> e `shouldSatisfy` T.isInfixOf "Unknown type: Foo"
            Right _ -> expectationFailure "坏 def 竟然通过了"

  -------------------------------------------------------------------------
  -- 自定义操作符（infix）：2026-09-30 排查轮新增。
  -- 与 build-tmp\probe-op.ps1 的 A/B 两组同源。
  -------------------------------------------------------------------------
  describe "自定义操作符" $ do

    it "def 符号名 + infixr 声明" $ do
        s <- okProg "def <+> a b = a * 100 + b;\ninfixr 5 <+>;\n1 <+> 2;"
        stmtVal 2 s `shouldBe` "102"

    it "只 def 不声明：默认 infixl 9" $ do
        s <- okProg "def <+> a b = a * 100 + b;\n1 <+> 2;"
        stmtVal 1 s `shouldBe` "102"

    it "括号写法 def (<+>) 等价" $ do
        s <- okProg "def (<+>) a b = a * 100 + b;\ninfixl 6 <+>;\n3 <+> 4;"
        stmtVal 2 s `shouldBe` "304"

    it "声明能在 def 前面（顺序无关）" $ do
        s <- okProg "infixl 6 <+>;\ndef <+> a b = a * 100 + b;\n1 <+> 2;"
        stmtVal 2 s `shouldBe` "102"

    it "★ 声明真的在动优先级：infixl 9 紧过 +" $ do
        s <- okProg "def <+> a b = a * 10 + b;\ninfixl 9 <+>;\n1 + 2 <+> 3;"
        stmtVal 2 s `shouldBe` "24"

    it "★ 声明真的在动优先级：infixl 1 松过 +" $ do
        s <- okProg "def <+> a b = a * 10 + b;\ninfixl 1 <+>;\n1 + 2 <+> 3;"
        stmtVal 2 s `shouldBe` "33"

    it "infixr 是右结合" $ do
        s <- okProg "def <+> a b = a - b;\ninfixr 6 <+>;\n10 <+> 3 <+> 1;"
        stmtVal 2 s `shouldBe` "8"

    it "infix 链式被拒（不是悄悄左结合）" $ do
        case progRunP emptyProg "def <+> a b = a - b;\ninfix 6 <+>;\n1 <+> 2 <+> 3;" of
            Left e  -> e `shouldSatisfy` T.isInfixOf "non-associative"
            Right _ -> expectationFailure "非结合链竟然通过了"

    it "一元负号不吃用户操作符：-1 <+> 2" $ do
        s <- okProg "def <+> a b = a * 100 + b;\ninfixl 6 <+>;\n-1 <+> 2;"
        stmtVal 2 s `shouldBe` "-98"

    it "算术运算符已是普通用户操作符：单独声明 fixity 合法" $
        runProg "infixl 6 +;" `shouldSatisfy` isRight

    -- 2026-10-30：DN-013 复核后 isOpChar 纳入了 `|` 与 `$`，reservedOps 拒绝保留符号。
    -- 因此 `.`/`:`/`#` 仍"不是操作符名"；`|` 作为保留符号被拒（文案不同）；
    -- `$` 现在是合法用户操作符名。
    it "字符集：. : # 不是操作符名" $ do
        mapM_ (\c -> case runProg ("infixl 6 " <> c <> ";") of
                        Left e  -> e `shouldSatisfy` T.isInfixOf "is not an operator name"
                        Right _ -> expectationFailure ("操作符名竟然接受了 " <> T.unpack c))
              [".", ":", "#"]
    it "保留符号 | 不能作为用户操作符" $
        runProg "infixl 6 |;" `shouldSatisfy` (\r -> case r of
            Left _  -> True
            Right _ -> False)
    it "$ 现在是合法用户操作符名" $
        runProg "infixl 6 $;" `shouldSatisfy` (\r -> case r of
            Left _  -> False
            Right _ -> True)

    -- 当前行为（缺陷）：`def (+)` / `def (<)` 被接受，但记号仍走内建 —— 声明成了死代码。
    -- 而 `def <+>` 这条路是设计支持的。见 build-tmp\排查报告.md 的 F-8。
    it "def (+) 覆盖 prelude 的 +" $ do
        s <- okProg "def (+) a b = 999;\n1 + 2;"
        stmtVal 1 s `shouldBe` "999"

    it "def (<) 可以替换库比较函数" $ do
        s <- okProg "def (<) a b = true;\n1 < 2;"
        stmtVal 1 s `shouldBe` "true"

    -----------------------------------------------------------------------
    -- fixity 预扫描是按「行首第一个词」做的（2026-09-30 排查轮，BUG 1）
    --
    -- scanFixities/symDef/decl/declOf/bare（Parser.hs:517-563）只认
    -- 「行首是 infixl/infixr/infix」或「行首是 def <符号名>」，
    -- 而解析出来的 StmtInfix **从来不回填 FixTab**（runProgWith 只把预扫描的
    -- 表传出去）。于是扫描器没看见的声明是**纯空操作，却照样回显成生效**。
    -- 下面四条固化当前（错误）行为；修好后会变红 —— 那是好消息。
    -----------------------------------------------------------------------

    it "对照：声明独占一行时 fixity 生效" $ do
        s <- okProg "def <+> a b = a * 10 + b;\ninfixl 1 <+>;\n1 + 2 <+> 3;"
        stmtVal 2 s `shouldBe` "33"

    it "同一行写在 def 后面的 infix 声明生效" $ do
        -- 语句下标：0 = def <+>、1 = infixl 声明、2 = 表达式（同一行也算多条）
        s <- okProg "def <+> a b = a * 10 + b; infixl 1 <+>;\n1 + 2 <+> 3;"
        stmtVal 2 s `shouldBe` "33"

    it "同一行非法优先级 12 被拒" $ do
        runProg "def <+> a b = a + b; infixl 12 <+>;\n1 <+> 2;"
            `shouldSatisfy` (\r -> case r of
                Left e -> "single digit" `T.isInfixOf` e
                Right _ -> False)

    it "合法单行声明可以解析" $ do
        progRunP emptyProg "infixl 1 <+>; def <+> a b = a * 10 + b;\n1 + 2 <+> 3;"
            `shouldSatisfy` isRight


  describe "DictCall 精确字典传参与递归接口" $ do
    it "default" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\nu 1 2;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["(LT, LT)"]
    it "only-o1" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\nu @{o1=rev} 1 2;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["(GT, LT)"]
    it "only-o2" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\nu @{o2=rev} 1 2;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["(LT, GT)"]
    it "both-reversed" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\nu @{o2=ordInt} @{o1=rev} 1 2;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["(GT, LT)"]
    it "argument-position" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\nu 1 @{o1=rev} 2;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["(GT, LT)"]
    it "lexical-isolation" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\nlet o1=1 in u @{o1=rev} o1 2;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["(GT, LT)"]
    it "ordinary-argument-isolation" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\ndef value {o1::Ord Int} x = if o1.cmp' x x == EQ then 1 else 2;\nu @{o1=rev} (value 1) 2;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["(GT, LT)"]
    it "rhs-isolation" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\ndef make {o1::Ord Int} = Ord {cmp'=lambda x y->o1.cmp' x y};\nu @{o1=rev,o2=make} 1 2;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["(GT, LT)"]
    it "wrapper" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\ndef wrap x y=u @{o1=rev} x y;\nwrap 1 2;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["(GT, LT)"]
    -- 2026-10-30：TODO-38/LangRef §6 —— let alias=u 会重新推导接口，把同类型的
    -- o1/o2（都是 Ord Int）合并成一个自动命名槽 ord0，因此无法再分别指定 o1；
    -- 传 ord0=rev 会同时替换两处，得到 (GT, GT)。
    it "alias" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\nlet alias=u in alias @{ord0=rev} 1 2;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["(GT, GT)"]
    it "partial" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\nlet half=u @{o1=rev} 1 in half 2;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["(GT, LT)"]
    it "parenthesized-partial" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\n(u 1) @{o1=rev} 2;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["(GT, LT)"]
    it "no-ordinary-args" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\nlet half=u @{o1=rev} in half 1 2;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["(GT, LT)"]
    it "unknown-label" $ do
        case progRunP emptyProg "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\nu @{wrong=rev} 1 2;" of
            Left msg -> do
                msg `shouldSatisfy` T.isInfixOf "Unknown dictionary argument `wrong`"
                msg `shouldSatisfy` T.isInfixOf "o1"
                msg `shouldSatisfy` T.isInfixOf "o2"
                msg `shouldSatisfy` T.isInfixOf "^"
            Right st -> do
                let errors = [prettyTypeErrorWith "" "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\nu @{wrong=rev} 1 2;" e | TyExpr (Left e) <- M.elems (prTys st)]
                errors `shouldSatisfy` (not . null)
                T.unlines errors `shouldSatisfy` T.isInfixOf "Unknown dictionary argument `wrong`"
                T.unlines errors `shouldSatisfy` T.isInfixOf "o1"
                T.unlines errors `shouldSatisfy` T.isInfixOf "o2"
                T.unlines errors `shouldSatisfy` T.isInfixOf "^"
    it "duplicate-label" $ do
        case progRunP emptyProg "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\nu @{o1=rev} @{o1=ordInt} 1 2;" of
            Left msg -> do
                msg `shouldSatisfy` T.isInfixOf "duplicate named dictionary argument"
            Right st -> do
                let errors = [prettyTypeErrorWith "" "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\nu @{o1=rev} @{o1=ordInt} 1 2;" e | TyExpr (Left e) <- M.elems (prTys st)]
                errors `shouldSatisfy` (not . null)
                T.unlines errors `shouldSatisfy` T.isInfixOf "duplicate named dictionary argument"
    it "wrong-type" $ do
        case progRunP emptyProg "data Foo = Foo;\nimplicit def ordF1 = Ord {cmp' = lambda x y -> EQ} :: Ord Foo;\ndef ordF2 = Ord {cmp' = lambda x y -> GT} :: Ord Foo;\ndef use {oi :: Ord a} {of :: Ord Foo} x y = (oi.cmp' x y, of.cmp' Foo Foo);\nuse @{oi=ordF2} (1 :: Int) 2;" of
            Left msg -> do
                msg `shouldSatisfy` T.isInfixOf "Dictionary argument `oi` has type Ord Foo, but expected Ord Int."
                msg `shouldSatisfy` T.isInfixOf "^"
            Right st -> do
                let errors = [prettyTypeErrorWith "" "data Foo = Foo;\nimplicit def ordF1 = Ord {cmp' = lambda x y -> EQ} :: Ord Foo;\ndef ordF2 = Ord {cmp' = lambda x y -> GT} :: Ord Foo;\ndef use {oi :: Ord a} {of :: Ord Foo} x y = (oi.cmp' x y, of.cmp' Foo Foo);\nuse @{oi=ordF2} (1 :: Int) 2;" e | TyExpr (Left e) <- M.elems (prTys st)]
                errors `shouldSatisfy` (not . null)
                T.unlines errors `shouldSatisfy` T.isInfixOf "Dictionary argument `oi` has type Ord Foo, but expected Ord Int."
                T.unlines errors `shouldSatisfy` T.isInfixOf "^"
    it "missing-global" $ do
        st <- okProgP "data Foo=Foo;\ndef f {o::Ord Foo} x=o.cmp' x x;\nf @{o=Ord {cmp'=lambda x y->EQ} :: Ord Foo} Foo;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["EQ"]
    it "legacy-rejected" $ do
        case progRunP emptyProg "let implicit x=ordInt in min 1 2;" of
            Left msg -> do
                msg `shouldSatisfy` T.isInfixOf "reserved symbol:"
            Right st -> do
                let errors = [prettyTypeErrorWith "" "let implicit x=ordInt in min 1 2;" e | TyExpr (Left e) <- M.elems (prTys st)]
                errors `shouldSatisfy` (not . null)
                T.unlines errors `shouldSatisfy` T.isInfixOf "reserved symbol:"
    it "scc-single-direction" $ do
        st <- okProgP "def f x=g x;\ndef g x=if true then min x x else f x;\nf 3;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["3"]
    it "recursive-default" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\ndef f {o::Ord Int} n=if n==0 then o.cmp' 1 2 else f (n-1);\nf 3;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["LT"]
    it "recursive-explicit" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\ndef f {o::Ord Int} n=if n==0 then o.cmp' 1 2 else f @{o=rev} (n-1);\nf 3;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["GT"]
    it "recursive-inferred" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\ndef f n=if n==0 then min 1 2 else f @{ord0=rev} (n-1);\nf 3;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["2"]
    it "recursive-let-explicit" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\nlet go=lambda n->if n==0 then min 1 2 else go @{ord0=rev} (n-1) in go 3;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["2"]
    it "recursive-unknown" $ do
        case progRunP emptyProg "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\ndef f n=if n==0 then 0 else f @{wrong=rev} (n-1);\nf 3;" of
            Left msg -> do
                msg `shouldSatisfy` T.isInfixOf "Unknown dictionary argument `wrong`"
            Right st -> do
                let errors = [prettyTypeErrorWith "" "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\ndef f n=if n==0 then 0 else f @{wrong=rev} (n-1);\nf 3;" e | TyExpr (Left e) <- M.elems (prTys st)]
                errors `shouldSatisfy` (not . null)
                T.unlines errors `shouldSatisfy` T.isInfixOf "Unknown dictionary argument `wrong`"
    it "mutual-explicit" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\ndef f {o::Ord Int} n=if n==0 then o.cmp' 1 2 else g @{o=rev} (n-1);\ndef g {o::Ord Int} n=if n==0 then o.cmp' 1 2 else f (n-1);\nf 3;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["GT"]
    -- 2026-10-30：DN-002 同名类型变量共享 —— {o1::Ord a} {o2::Ord a} 共享同一个 a，
    -- 于是 x/y 必须同类型，`uu ... 1 "1"` 反而失败。要真正测"非共享类型"，两个隐式
    -- 参数须用不同类型变量 a/b，此时 o1::Ord a0、o2::Ord a1 相互独立。
    it "unshared-types" $ do
        st <- okProgP "def rev = Ord {cmp' = lambda x y -> GT} :: Ord Int;\ndef u {o1 :: Ord Int} {o2 :: Ord Int} x y = (o1.cmp' x y, o2.cmp' x y);\ndef uu {o1::Ord a} {o2::Ord b} x y=(o1.cmp' x x,o2.cmp' y y);\nuu @{o1=rev} 1 \"1\";\nuu @{o1=rev} 1 1;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["(GT, EQ)", "(GT, EQ)"]
    it "highorder-rejected" $ do
        case progRunP emptyProg "def apply f x=f @{o=ordInt} x;" of
            Left msg -> do
                msg `shouldSatisfy` T.isInfixOf "no named dictionary interface"
            Right st -> do
                let errors = [prettyTypeErrorWith "" "def apply f x=f @{o=ordInt} x;" e | TyExpr (Left e) <- M.elems (prTys st)]
                errors `shouldSatisfy` (not . null)
                T.unlines errors `shouldSatisfy` T.isInfixOf "no named dictionary interface"
    it "foo-four" $ do
        st <- okProgP "data Foo = Foo;\nimplicit def ordF1 = Ord {cmp' = lambda x y -> EQ} :: Ord Foo;\ndef ordF2 = Ord {cmp' = lambda x y -> GT} :: Ord Foo;\ndef use {oi :: Ord a} {of :: Ord Foo} x y = (oi.cmp' x y, of.cmp' Foo Foo);\nuse 1 2;\nuse @{of=ordF2} 1 2;\nuse @{oi=Ord {cmp'=lambda x y->EQ}::Ord Int} 1 2;\nuse @{oi=Ord {cmp'=lambda x y->EQ}::Ord Int} @{of=ordF2} 1 2;"
        let actual = [prettyV' v | (_, Right v) <- M.toAscList (prVals st)]
        actual `shouldBe` ["(LT, EQ)", "(LT, GT)", "(EQ, EQ)", "(EQ, GT)"]

  describe "R0 收尾与 R2 操作符" $ do
    it "r0-trailing" $ do
        st <- okProgP "1 + 2; -- result\n3;"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["3", "3"]
    it "r0-string" $ do
        st <- okProgP "\"a -- b\"; -- outside"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["\"a -- b\""]
    it "r0-apostrophe" $ do
        st <- okProgP "def x' = 4; -- variable\nx';"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["4"]
    it "r0-minus" $ do
        st <- okProgP "1 - -1; -- result"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["2"]
    it "r0-semicolon-string" $ do
        st <- okProgP "\"a;--b\"; -- result\n2;"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["\"a;--b\"", "2"]
    it "r0-offset" $ do
        case progRunP emptyProg "-- first\n1; -- good\nunknown;" of
            Left msg -> do
                msg `shouldSatisfy` T.isInfixOf "3 | unknown;"
                msg `shouldSatisfy` T.isInfixOf "^"
            Right st -> do
                let errs = [prettyTypeErrorWith "" "-- first\n1; -- good\nunknown;" e | TyExpr (Left e) <- M.elems (prTys st)]
                errs `shouldSatisfy` (not . null)
                T.unlines errs `shouldSatisfy` T.isInfixOf "3 | unknown;"
                T.unlines errs `shouldSatisfy` T.isInfixOf "^"
    it "r0-fix-error" $ do
        case progRunP emptyProg "infixl 12 <+>;" of
            Left msg -> do
                msg `shouldSatisfy` T.isInfixOf "single digit"
            Right st -> do
                let errs = [prettyTypeErrorWith "" "infixl 12 <+>;" e | TyExpr (Left e) <- M.elems (prTys st)]
                errs `shouldSatisfy` (not . null)
                T.unlines errs `shouldSatisfy` T.isInfixOf "single digit"
    -- 2026-10-31：字段多态 Stage 1 —— 跨 data 同名字段现已合法，字段访问/更新改为
    -- 类型检查期按 scrutinee 的具体类型解析。原 r0-record-error 断言的是旧的
    -- "already a field" 拒绝行为，随该特性一并更新为正向 + 新错误用例。
    it "跨 data 同名字段合法，按 scrutinee 类型解析" $ do
        st <- okProgP "data A = A {v :: Int};\ndata B = B {v :: Bool};\n(A 7).v;\n(B true).v;"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["7", "true"]
    it "同名字段可以有不同类型（Int vs String）" $ do
        st <- okProgP "data A = A {v :: Int};\ndata B = B {v :: String};\n(A 7).v;\n(B \"hi\").v;"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["7", "\"hi\""]
    it "具体类型的记录更新 r { f = v } 保留未更新字段" $ do
        st <- okProgP "data P = P {x :: Int, y :: Int};\ndef p = P {x = 1, y = 2};\n(p {x = 10}).x;\n(p {x = 10}).y;"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["10", "2"]
    it "记录构造缺字段：错误带行:列定位（不再指向文件开头）" $ do
        let src = "ability Box c = Box { a :: c, b :: c };\nimplicit def broken = Box { a = 1 } :: Box Int;"
        case progRunP emptyProg src of
            Left msg -> do
                msg `shouldSatisfy` T.isInfixOf "still needs field"
                -- 定位前缀指向第二条语句里记录字面量的起止（不被外层前缀吞掉）
                msg `shouldSatisfy` T.isInfixOf "2:23:2:37:"
            Right _ -> expectationFailure "缺字段的构造应当被拒绝"
    it "访问不属于该 data 的字段被拒绝" $ do
        let src = "data A = A {v :: Int};\ndata B = B {w :: Int};\n(A 1).w;"
        case progRunP emptyProg src of
            Left msg -> msg `shouldSatisfy` T.isInfixOf "is not a field of"
            Right st -> do
                let errs = [prettyTypeErrorWith "" src e | TyExpr (Left e) <- M.elems (prTys st)]
                errs `shouldSatisfy` (not . null)
                T.unlines errs `shouldSatisfy` T.isInfixOf "is not a field of"
    it "r0-same-line" $ do
        st <- okProgP "def (<+>)a b=a*10+b; infixl 1 <+>;\n1+2 <+>3;"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["33"]
    it "r2-reference" $ do
        st <- okProgP "(<) 1 2;"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["true"]
    it "r2-right" $ do
        st <- okProgP "(< 3) 2; (< 3) 4;"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["true", "false"]
    it "r2-left" $ do
        st <- okProgP "(3 <) 4; (3 <) 2;"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["true", "false"]
    it "r2-map" $ do
        st <- okProgP "map (< 3) [1,3,5];"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["[true, false, false]"]
    it "r2-strings" $ do
        st <- okProgP "\"a\" < \"b\"; (> \"a\") \"b\";"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["true", "true"]
    it "r2-ordering" $ do
        st <- okProgP "LT < EQ; EQ <= EQ; GT > EQ; GT >= GT;"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["true", "true", "true", "true"]
    it "r2-arithmetic-ref" $ do
        st <- okProgP "(+) 2 3; (* 2) 4; (div 8) 2; (== 3) 3;"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["5", "8", "4", "true"]
    it "r2-minus-power" $ do
        st <- okProgP "-2 ^ 2; (-2); (10 -) 3; flip (-) 2 7;"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["-4", "-2", "7", "5"]
    it "r2-precedence" $ do
        st <- okProgP "1+2 < 4; 1<2+3;"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["true", "true"]
    it "r2-chained" $ do
        case progRunP emptyProg "1 < 2 < 3;" of
            Left msg -> do
                msg `shouldSatisfy` T.isInfixOf "non-associative"
            Right st -> do
                let errs = [prettyTypeErrorWith "" "1 < 2 < 3;" e | TyExpr (Left e) <- M.elems (prTys st)]
                errs `shouldSatisfy` (not . null)
                T.unlines errs `shouldSatisfy` T.isInfixOf "non-associative"
    it "r2-override" $ do
        st <- okProgP "def rev=Ord {cmp'=lambda a b->GT}::Ord Int; (<) @{o=rev} 1 2; (<) 1 2;"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["false", "true"]
    it "r2-user-no-space" $ do
        st <- okProgP "def (<)a b=false; 1<2; (<) 1 2;"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["false", "false"]
    it "r2-custom-sections" $ do
        st <- okProgP "def (<+>)a b=a*10+b; infixl 6 <+>; (<+>) 2 3; (2 <+>)3; (<+> 3)2;"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["23", "23", "23"]
    -- 2026-10-30：prelude 现在带递归容器实例 ordList :: Ord [a]（R5/DN-002 容器工厂），
    -- 所以 [1] < [2] 不再是"无候选"，而是按字典序求得 true。旧断言（期望 "No implicit"）
    -- 是 prelude 尚无列表实例时写的，已过时。
    it "r2-list-ord-recursive-candidate" $ do
        st <- okProgP "[1] < [2];"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["true"]
    it "r2-sort" $ do
        st <- okProgP "sort [3,1,2]; sort [\"c\",\"a\",\"b\"];"
        [prettyV' v | (_, Right v) <- M.toAscList (prVals st)] `shouldBe` ["[1, 2, 3]", "[\"a\", \"b\", \"c\"]"]
    it "comment masking preserves exact CRLF and offsets" $ do
        let source = "def x' = 1; -- note\r\nx';"
        maskComments source `shouldBe` "def x' = 1;        \r\nx';"
        T.length (maskComments source) `shouldBe` T.length source
    it "escaped quotes do not start comments" $
        maskComments "\"a\\\" -- b\"; -- tail" `shouldBe` "\"a\\\" -- b\";        "
    it "single expression comments use the same scanner" $
        runSrc "1 + 2 -- comment" `shouldBe` Ok "Int" "3"
    -- 2026-10-30：TODO-38 —— 引用 (<) 并包进 def 时，传播来的隐式槽自动命名为 ord0
    -- （(<) 单独查询仍是 {o :: Ord a0}）。
    it "operator reference retains its propagated dictionary scheme" $ do
        st <- okProgP "def less = (<);"
        stmtType 0 st `shouldBe` "Forall a0. {Ord a0} => a0 -> a0 -> Bool"
    it "fixity rejects multi-digit zero" $
        runProg "infixl 00 <+>;" `shouldSatisfy` (\r -> case r of
            Left e -> "single digit" `T.isInfixOf` e
            Right _ -> False)

  describe "R3 pure output log" $ do
    it "putStr returns the existing Unit constructor" $ do
        st <- okProgP "putStr \"hello\";"
        stmtType 0 st `shouldBe` "Unit"
        stmtVal 0 st `shouldBe` "Unit"
    it "putStr keeps its bytes without adding newline" $
        expectOutput "putStr \"hello\";" [WriteText "hello"]
    it "putStrLn stores the newline request separately" $
        expectOutput "putStrLn \"hello\";" [WriteLine "hello"]
    it "empty output and embedded newline remain observable events" $
        expectOutput "putStr \"\"; putStrLn \"a\\nb\";" [WriteText "", WriteLine "a\nb"]
    it "expression events preserve evaluation order" $
        expectOutput "putStr \"a\"; putStrLn \"b\"; putStr \"c\";"
            [WriteText "a", WriteLine "b", WriteText "c"]
    it "lambda depth restoration does not drop output" $
        expectOutput "def say text=putStrLn text; say \"inside\";" [WriteLine "inside"]
    it "ordinary let shares one evaluated output request" $
        expectOutput "let x=putStr \"once\" in (x,x);" [WriteText "once"]
    it "an unused branch produces no request" $
        expectOutput "if true then Unit else putStrLn \"no\";" []
    it "left to right tuple evaluation preserves requests" $
        expectOutput "(putStr \"left\",putStrLn \"right\");" [WriteText "left", WriteLine "right"]
    it "map can invoke the new ordinary function" $
        expectOutput "map putStrLn [\"a\",\"b\"];" [WriteLine "a", WriteLine "b"]
    it "recursive output preserves every request" $
        expectOutput "def count n=if n==0 then Unit else let _=putStrLn (_showInt n) in count (n-1); count 3;"
            [WriteLine "3", WriteLine "2", WriteLine "1"]
    it "a non-function definition initializes output once" $
        expectOutput "def x=putStrLn \"init\"; x; x;" [WriteLine "init"]
    it "a deferred closure does not execute merely by definition" $
        expectOutput "def say text=putStrLn text; say;" []
    it "prefix output survives a caught expression failure" $
        expectOutput "let u=putStrLn \"prefix\" in div 1 0; putStrLn \"after\";"
            [WriteLine "prefix", WriteLine "after"]
    it "prefix output survives fatal definition initialization failure" $ do
        let source="def bad=let u=putStrLn \"prefix\" in div 1 0;"
        case loggedEval source of
            Right (Left message, runtime) -> do
                message `shouldSatisfy` T.isInfixOf "Divided by zero"
                toList (rtLog runtime) `shouldBe` [WriteLine "prefix"]
                rtDepth runtime `shouldBe` 0
            _ -> expectationFailure "expected a fatal initializer failure"
    it "ill-typed nested output never executes raw source" $
        expectOutput "putStr (putStrLn \"never\"); putStrLn \"yes\";" [WriteLine "yes"]
    it "ill-typed output argument does not produce a request" $
        expectOutput "putStr 1;" []
    it "each evaluation starts with a fresh output log" $ do
        expectOutput "putStrLn \"first\";" [WriteLine "first"]
        expectOutput "1+1;" []
    it "Unicode and escapes remain decoded text in the event" $
        expectOutput "putStrLn \"你好\\t世界\";" [WriteLine "你好\t世界"]
    it "many requests preserve sequence length and order" $ do
        let source=T.concat (replicate 400 "putStr \"x\";")
        expectOutput source (replicate 400 (WriteText "x"))
    it "missing Unit cannot enqueue an invalid output request" $ do
        let (result,runtime)=runState (runReaderT (runExceptT
                (evalwDepth (App (Var "putStr") (SLit "no")))) (sEnv initSession)) emptyRuntime
        result `shouldSatisfy` isLeft
        rtLog runtime `shouldBe` Seq.empty
        rtDepth runtime `shouldBe` 0

  -----------------------------------------------------------------------
  -- 参数化 effect、深 handler 与 do（DN-011 / R4，2df939b 起进主线）
  --
  -- 这组补的是长期缺口：handler / 参数化 effect / do 此前在 Spec.hs 里
  -- 没有任何细粒度断言，而它恰恰是最新、最没被测过的特性。每条断言都
  -- 先对着 exe 实测过当前行为再写死，绝不把 bug 当基线。
  -----------------------------------------------------------------------
  describe "参数化 effect、handler 与 do" $ do
    let stream = "effect Yield a { yield :: a -> Unit };\n\
                 \data Stream a = Stream { run :: Unit -> {Yield a} Unit };\n"
        each = "def eachList (xs :: [a]) = Stream (lambda u -> match xs with\n\
               \    [] -> Unit | x:r -> do { yield x; (eachList r).run Unit });\n"

    it "递归构造 Stream 保持纯，运行时才产生 Yield，可在首项中止" $ do
        st <- okProgP (stream <>
            "def repeat x = Stream (lambda u -> do { yield x; (repeat x).run Unit });\n\
            \handle Yield Int in (repeat 7).run Unit with { return u -> 0; yield x k -> x };")
        stmtType 2 st `shouldBe` "Forall a0. a0 -> Stream a0"
        stmtVal 3 st `shouldBe` "7"

    it "列表递归保留元素类型并能作为 Iterable 的多态方法" $ do
        st <- okProgP (stream <>
            "ability Iterable f = Iterable { each' :: f a -> Stream a } derived;\n\
            \implicit def iterableList = Iterable { each' = eachList } :: Iterable List;\n"
            <> each <>
            "def collect (Stream s) = handle Yield a in s Unit with { return u -> []; yield x k -> x : k Unit };\n\
            \(collect (each [1,2,3]), collect (each [true,false]));")
        stmtType 4 st `shouldBe` "Iterable List"
        stmtType 5 st `shouldBe` "Forall a0. [a0] -> Stream a0"
        stmtVal 7 st `shouldBe` "([1, 2, 3], [true, false])"

    it "互递归构造器不会把回调的 Yield 加到对方的调用上" $ do
        st <- okProgP (stream <>
            "def leftS x = Stream (lambda u -> do { yield x; (rightS x).run Unit });\n\
            \def rightS x = Stream (lambda u -> do { yield x; (leftS x).run Unit });")
        stmtType 2 st `shouldBe` "Forall a0. a0 -> Stream a0"
        stmtType 3 st `shouldBe` "Forall a0. a0 -> Stream a0"

    it "递归调用最终推断出 Console 时仍拒绝只允许 Yield 的回调" $ do
        let msg = either id (stmtType 2) $ progRunP emptyProg (stream <>
                    "def bad x = do { putStrLn \"build\"; Stream (lambda u -> do { yield x; (bad x).run Unit }) };")
        msg `shouldSatisfy` T.isInfixOf "Effect mismatch"
        msg `shouldSatisfy` T.isInfixOf "Console"

    it "递归分支返回 Stream 而非 Unit 时仍拒绝" $ do
        let msg = either id (stmtType 2) $ progRunP emptyProg (stream <> T.replace "(eachList r).run Unit" "eachList r" each)
        msg `shouldSatisfy` T.isInfixOf "Type mismatch"

    it "状态传递式深 handler 串起 get/set 并返回终态" $ do
        let src = "effect State s { get :: Unit -> s, set :: s -> Unit };\n\
                  \def runState initial action = (handle State a in action Unit with {\n\
                  \    return x -> lambda state -> (x, state);\n\
                  \    get u res -> lambda state -> res state state;\n\
                  \    set value res -> lambda state -> res Unit value;\n\
                  \}) initial;\n\
                  \def prog u = do { set (6); v = get Unit; set (v * 10); get Unit };\n\
                  \runState 5 prog;"
        st <- okProgP src
        stmtType 3 st `shouldBe` "(Int, Int)"
        stmtVal 3 st `shouldBe` "(60, 60)"

    it "resume 只能用一次：第二次 resume 报 EvalError" $ do
        let src = "effect Coin { flip :: Unit -> Int };\n\
                  \handle Coin in flip Unit with { return x -> x; flip u res -> res 1 + res 2 };"
        st <- okProgP src
        stmtVal 1 st `shouldSatisfy` T.isInfixOf "resumed at most once"

    it "handler 可以丢弃续体（abort），直接给答案" $ do
        let src = "effect Coin { flip :: Unit -> Int };\n\
                  \handle Coin in flip Unit with { return x -> x; flip u res -> 42 };"
        st <- okProgP src
        stmtVal 1 st `shouldBe` "42"

    it "未处理的操作向内层 handler 之外转发（嵌套 handler 各管一个 effect）" $ do
        let src = "effect A { a :: Unit -> Int };\n\
                  \effect B { b :: Unit -> Int };\n\
                  \def comp u = do { x = a Unit; y = b Unit; x + y };\n\
                  \handle B in (handle A in comp Unit with { return x -> x; a uu r -> r 10 }) \
                  \with { return x -> x; b uu r -> r 100 };"
        st <- okProgP src
        stmtVal 3 st `shouldBe` "110"

    it "handler 必须恰好覆盖每个操作一次（静态拒绝漏 arm）" $ do
        let src = "effect Coin { flip :: Unit -> Int, peek :: Unit -> Int };\n\
                  \handle Coin in flip Unit with { return x -> x; flip u res -> res 1 };"
        st <- okProgP src
        stmtType 1 st `shouldSatisfy` T.isInfixOf "cover each operation exactly once"

    it "操作的类型带 effect row；def 引用后 row 保留" $ do
        let src = "effect State s { get :: Unit -> s, set :: s -> Unit };\n\
                  \def useGet u = get Unit;"
        st <- okProgP src
        stmtType 1 st `shouldBe` "Forall a0 a1. a0 -> {State a1} a1"

    it "处理掉一个 effect 后，另一个 effect 仍留在残余类型里" $ do
        let src = "effect A { a :: Unit -> Int };\n\
                  \effect B { b :: Unit -> Int };\n\
                  \def comp u = do { x = a Unit; y = b Unit; x + y };\n\
                  \def partial u = handle A in comp Unit with { return x -> x; a uu r -> r 10 };"
        st <- okProgP src
        stmtType 2 st `shouldBe` "Forall a0. a0 -> {A, B} Int"
        stmtType 3 st `shouldBe` "Forall a0. a0 -> {B} Int"

    it "用户 handler 能拦截内置 Console，吞掉输出" $ do
        let src = "def comp u = do { putStrLn \"hi\"; 42 };\n\
                  \handle Console in comp Unit with {\n\
                  \    return x -> x;\n\
                  \    putStr s res -> res Unit;\n\
                  \    putStrLn s res -> res Unit\n\
                  \};"
        expectOutput src []
        st <- okProgP src
        stmtVal 1 st `shouldBe` "42"

    it "FileIO handler：readFileRaw 的续体接受文件内容字符串（回归：曾因 readFileRaw 被误标成 Either String Unit 而拒绝）" $ do
        let src = "def comp u = do {\n\
                  \    c = readFileRaw \"whatever.txt\";\n\
                  \    match c with Left e -> \"err\" | Right content -> content\n\
                  \};\n\
                  \handle FileIO in comp Unit with {\n\
                  \    return x -> x;\n\
                  \    readFileRaw p res -> res (Right \"mocked\");\n\
                  \    writeFileRaw t res -> res (Right Unit)\n\
                  \};"
        st <- okProgP src
        stmtVal 1 st `shouldBe` "\"mocked\""

    it "do 从左到右求值，未使用的绑定也被强制初始化（StrictLet）" $ do
        let src = "effect Log { put :: Int -> Unit };\n\
                  \def runLog action = (handle Log in action Unit with {\n\
                  \    return x -> lambda acc -> (x, acc);\n\
                  \    put v res -> lambda acc -> res Unit (append acc [v])\n\
                  \}) [];\n\
                  \def comp u = do { put 1; unused = put 2; put 3; 0 };\n\
                  \runLog comp;"
        st <- okProgP src
        stmtVal 3 st `shouldBe` "(0, [1, 2, 3])"

    it "do 里后一个绑定可遮蔽前一个同名绑定" $ do
        st <- okProg "do { x = 1; x = x + 10; x };"
        stmtVal 0 st `shouldBe` "11"

    it "do 可以嵌套" $ do
        st <- okProg "do { a = do { b = 2; b * 3 }; a + 1 };"
        stmtVal 0 st `shouldBe` "7"

    it "空 do 块解析失败" $
        case runProg "do { };" of
            Left _  -> return ()
            Right _ -> expectationFailure "空 do 块不该解析通过"

    it "以绑定结尾的 do 块被拒绝（必须以表达式收尾）" $
        progParseErr "do must end with an expression" "do { x = 1; };"

  -- 2026-11-29：保守 A —— 效应行按 (effect 名, 载荷) 记实例。同名 effect 的不同载荷
  -- 不再被强行统一（旧实现是 normalizeEff 里两两 unify 再 take 1，轻则报
  -- Type mismatch、重则 Occurs check），而是并存为多条实例；handler 只摘掉自己
  -- 那一条，剩下的留在残差行里。见 docs/DesignNotes.md DN-025。
  describe "同名 effect 的多实例（保守 A）" $ do

    let decls :: T.Text
        decls = "effect Error e { raise :: e -> a };\n\
                \data E1 = E1 Int;\n\
                \data E2 = E2 String;\n\
                \def two x = match x with 0 -> raise (E1 1) | _ -> raise (E2 \"s\");\n\
                \def catchE act = handle Error e in act Unit with {\n\
                \    return x -> Right x; raise err res -> Left err };\n"

    it "两个不同载荷的 raise 在同一名下并存" $ do
        st <- okProgP decls
        stmtType 3 st `shouldBe`
            "Forall a0. Int -> {Error E1, Error E2} a0"

    it "handler 只消化自己的实例，其余留在残差行" $ do
        st <- okProgP (T.append decls
            "def half x = catchE (lambda u -> two x);\n")
        stmtType 5 st `shouldBe` "Forall a0. Int -> {Error E2} Either E1 a0"

    it "两层 handler 把两条实例都处理掉" $ do
        st <- okProgP (T.append decls
            "def both x = catchE (lambda u -> catchE (lambda v -> two x));\n")
        stmtType 5 st `shouldBe` "Forall a0. Int -> Either E2 (Either E1 a0)"

    it "能统一的载荷仍旧并成一条实例（旧行为不变）" $ do
        st <- okProgP ("effect Error e { raise :: e -> a };\n\
                       \data E1 = E1 Int;\n\
                       \def same x = match x with 0 -> raise (E1 1) | _ -> raise (E1 2);\n")
        stmtType 2 st `shouldBe`
            "Forall a0. Int -> {Error E1} a0"

  -- 2026-10-31：字段多态 Stage 2 —— 抽象 scrutinee 上的 r.x / r{x=v} 通过合成的
  -- getter/setter ability 约束（`$get_x` / `$set_x`，Pretty 里显示成记录行记法
  -- `{x : a | r}` / `{x := a | r}`）泛化，调用点记录类型具体化后由 resolveFieldWanted
  -- 解出字段类型并拼接投影/更新闭包。
  describe "字段多态（Stage 2）" $ do
    it "多态投影：同一函数作用于不同 data、不同字段类型" $ do
        st <- okProgP "data A = A {v :: Int};\ndata B = B {v :: String};\ndef getv r = r.v;\ngetv (A 7);\ngetv (B \"hi\");"
        stmtVal 3 st `shouldBe` "7"
        stmtVal 4 st `shouldBe` "\"hi\""

    it "多态投影的类型带 getter 记录行约束" $ do
        st <- okProgP "data A = A {v :: Int};\ndef getv r = r.v;"
        stmtType 1 st `shouldBe` "Forall a0 a1. {{v : a1 | a0}} => a0 -> a1"

    it "多态更新：r {v = x} 泛型作用，未改字段保留" $ do
        st <- okProgP "data A = A {v :: Int, w :: Bool};\ndef setv r x = r {v = x};\n(setv (A 1 true) 99).v;\n(setv (A 1 true) 99).w;"
        stmtVal 2 st `shouldBe` "99"
        stmtVal 3 st `shouldBe` "true"

    it "多态更新的类型带 setter 记录行约束" $ do
        st <- okProgP "data A = A {v :: Int};\ndef setv r x = r {v = x};"
        stmtType 1 st `shouldBe` "Forall a0 a1. {{v := a1 | a0}} => a0 -> a1 -> a0"

    it "多态投影可高阶传递：twice inc 把 n 加两次" $ do
        st <- okProgP "data P = P {n :: Int};\ndef inc p = P {n = p.n + 1};\ndef twice f x = f (f x);\n(twice inc (P 1)).n;"
        stmtVal 3 st `shouldBe` "3"

    it "链式读改：(p{v=..}).v 同时留下 getter 和 setter 约束" $ do
        st <- okProgP "data A = A {v :: Int};\ndef both r x = (r {v = x}).v;\nboth (A 1) 42;"
        stmtType 1 st `shouldBe` "Forall a0 a1 a2. {{v := a1 | a0}, {v : a2 | a0}} => a0 -> a1 -> a2"
        stmtVal 2 st `shouldBe` "42"

    it "多态投影到没有该字段的具体 data 报错" $ do
        let src = "data A = A {v :: Int};\ndata B = B {q :: Int};\ndef getv r = r.v;\ngetv (B 1);"
        msg <- either return (return . stmtType 3) (progRunP emptyProg src)
        msg `shouldSatisfy` T.isInfixOf "is not a field of"

    it "字段在任何 data 都不存在时，多态定义报友好错误（不泄漏内部名）" $ do
        let src = "def bump p = p {n = 1};"
        msg <- either return (return . stmtType 0) (progRunP emptyProg src)
        msg `shouldSatisfy` T.isInfixOf "No record type in scope has a field"

  -- 2026-10-31：显式参数类型标注 `(x :: T)` —— Param 带 Maybe T'，把参数类型钉住。
  -- 用于把「任何带该字段的类型都行」的多态投影，收窄成只接受某个具体类型。
  describe "显式参数类型标注 (x :: T)" $ do
    it "标注把字段访问钉成单态：def getNameP (r :: Person) = r.name" $ do
        st <- okProgP "data Person = Person {name :: String};\ndef getNameP (r :: Person) = r.name;\ngetNameP (Person \"Ann\");"
        stmtType 1 st `shouldBe` "Person -> String"
        stmtVal 2 st `shouldBe` "\"Ann\""

    it "标注后拒绝其它同名字段的类型（Cat 不是 Person）" $ do
        let src = "data Person = Person {name :: String};\ndata Cat = Cat {name :: String};\ndef getNameP (r :: Person) = r.name;\ngetNameP (Cat \"Tom\");"
        msg <- either return (return . stmtType 3) (progRunP emptyProg src)
        msg `shouldSatisfy` T.isInfixOf "expected Person but got Cat"

    it "标注基本类型 (x :: Int)" $ do
        st <- okProgP "def addOne (x :: Int) = x + 1;\naddOne 5;"
        stmtType 0 st `shouldBe` "Int -> Int"
        stmtVal 1 st `shouldBe` "6"

    it "标注里的未知类型报错" $ do
        let src = "def bad (y :: Nope) = 1;"
        msg <- either return (return . stmtType 0) (progRunP emptyProg src)
        msg `shouldSatisfy` T.isInfixOf "Unknown type: Nope"

    it "标注含类型变量时照常泛化 (o :: Ord a)" $ do
        st <- okProgP "def poly (o :: Ord a) x = o.cmp' x x;"
        stmtType 0 st `shouldBe` "Forall a0. Ord a0 -> a0 -> Ordering"

    it "对照：不标注时同一函数是多态的（带记录行约束）" $ do
        st <- okProgP "data Person = Person {name :: String};\ndef getv r = r.name;"
        stmtType 1 st `shouldBe` "Forall a0 a1. {{name : a1 | a0}} => a0 -> a1"

  -- 2026-12-08：def 的类型签名 `def f (x :: a) :: T = ...`（DN-027）。
  -- 复用已有的 `::` 注解语法：签名里的小写名隐式量化，约束和 effect 行仍由推断给出。
  -- 关键语义是「检查而非假设」：递归点按签名实例化（于是支持多态递归），
  -- 函数体却必须真的兑现签名的多态性，否则报错。
  describe "def 类型签名" $ do
    it "签名只钉类型：def idy (x :: a) :: a = x" $ do
        st <- okProgP "def idy (x :: a) :: a = x;\nidy \"hi\";"
        stmtType 0 st `shouldBe` "Forall a0. a0 -> a0"
        stmtVal 1 st `shouldBe` "\"hi\""

    it "多态递归：递归点的类型参数变复杂，HM 推不出、签名能给出" $ do
        let src = "data Nested a = NEmpty | NNode a (Nested (Maybe a));\n\
                  \def depth (n :: Nested a) :: Int = match n with\n\
                  \      NEmpty -> 0\n\
                  \    | NNode _ xs -> 1 + depth xs;\n\
                  \def mk x = NNode x (NNode (Just x) NEmpty);\n\
                  \depth (mk 1);"
        st <- okProgP src
        stmtType 1 st `shouldBe` "Forall a0. Nested a0 -> Int"
        stmtVal 3 st `shouldBe` "2"

    it "对照：同一个函数不写签名就倒在场展开上（Occurs check）" $ do
        let src = "data Nested a = NEmpty | NNode a (Nested (Maybe a));\n\
                  \def depth n = match n with NEmpty -> 0 | NNode _ xs -> 1 + depth xs;"
        msg <- either return (return . stmtType 1) (progRunP emptyProg src)
        msg `shouldSatisfy` T.isInfixOf "Occurs check"

    it "签名的箭头不要求纯：没写 effect 行就是开放行" $ do
        st <- okProgP "def logit (s :: String) :: Unit = putStrLn s;\nlogit \"x\";"
        stmtType 0 st `shouldBe` "String -> {Console} Unit"

    it "写出 effect 行就是上界：{FileIO} 挡不住 Console" $ do
        let src = "def risky (s :: String) :: String -> {FileIO} Unit = putStrLn;"
        msg <- either return (return . stmtType 0) (progRunP emptyProg src)
        msg `shouldSatisfy` T.isInfixOf "Effect mismatch"

    it "没标注的参数不算声明过的：钉成 Int 也不报签名过宽" $ do
        st <- okProgP "def g x :: Int = x + 1;\ng 2;"
        stmtType 0 st `shouldBe` "Int -> Int"
        stmtVal 1 st `shouldBe` "3"

    it "签名过宽（变量被函数体钉死）定向报错" $ do
        let src = "def bad (x :: a) :: a = \"s\";"
        msg <- either return (return . stmtType 0) (progRunP emptyProg src)
        msg `shouldSatisfy` T.isInfixOf "more general than the body allows"
        msg `shouldSatisfy` T.isInfixOf "fixes one of its type variables"

    it "签名过宽（两个变量被合并）定向报错" $ do
        let src = "def bad2 (x :: a) (y :: b) :: Bool = x == y;"
        msg <- either return (return . stmtType 0) (progRunP emptyProg src)
        msg `shouldSatisfy` T.isInfixOf "forces two type variables"

    it "签名与函数体不符时按普通类型不匹配报错" $ do
        let src = "def wrong (x :: Int) :: String = x;"
        msg <- either return (return . stmtType 0) (progRunP emptyProg src)
        msg `shouldSatisfy` T.isInfixOf "expected Int but got String"

    it "签名里的未知类型带定位注记" $ do
        let src = "def u x :: Nope = 1;"
        msg <- either return (return . stmtType 0) (progRunP emptyProg src)
        msg `shouldSatisfy` T.isInfixOf "Unknown type: Nope"
        msg `shouldSatisfy` T.isInfixOf "in the signature of `u`"

    it "隐式字典跟着签名走：递归点自己带约束也能算" $ do
        let src = "ability C a = C { cv :: a -> Int };\n\
                  \data L a = LNil | LCons a (L a);\n\
                  \def total { d :: C a } (l :: L a) :: Int = match l with\n\
                  \      LNil -> 0\n\
                  \    | LCons h t -> d.cv h + total t;\n\
                  \implicit def ci = C { cv = lambda x -> x } :: C Int;\n\
                  \total (LCons 1 (LCons 2 LNil));"
        st <- okProgP src
        stmtVal 4 st `shouldBe` "3"

    it "多条模式方程共用一个签名（只写在首行也覆盖全部）" $ do
        let src = "data NE a = NE | NN a (NE a);\n\
                  \def sz2 NE :: Int = 0;\n\
                  \def sz2 (NN _ xs) = 1 + sz2 xs;\n\
                  \sz2 (NN 1 (NN 2 NE));"
        st <- okProgP src
        stmtType 1 st `shouldBe` "Forall a0. NE a0 -> Int"
        stmtVal 2 st `shouldBe` "2"

    it "两条方程写出不一致的签名：定向报错" $ do
        let src = "data NE a = NE | NN a (NE a);\n\
                  \def sz NE :: Int = 0;\n\
                  \def sz (NN _ xs) :: String = \"x\";"
        msg <- either return (return . stmtType 1) (progRunP emptyProg src)
        msg `shouldSatisfy` T.isInfixOf "have different type signatures"

  -- 2026-12-08：无前提的隐式候选可以兑现**含变量**的目标（DN-028）。此前隐式搜索只接
  -- 受闭合目标（`isClosedType`），于是 `C [a]` 这种明明有全局实例的约束也被当成 def
  -- 的约束外抛；在多态递归点还会逐层加深，把 settle 的 64 轮燃料烧光。
  describe "无前提实例兑现含变量的目标" $ do
    let cdef :: T.Text
        cdef = "ability C a = C { cv :: a -> Int };\n\
               \def cvOf { d :: C a } (x :: a) :: Int = d.cv x;\n"

    it "有全局无前提实例就当场解掉，不外抛约束" $ do
        let src = cdef <> "implicit def cList = C { cv = lambda xs -> 7 } :: C [a];\n\
                          \def useList (xs :: [a]) :: Int = cvOf xs;\nuseList [1, 2];"
        st <- okProgP src
        stmtType 3 st `shouldBe` "Forall a0. [a0] -> Int"
        stmtVal 4 st `shouldBe` "7"

    it "多态递归的约束不再逐层加深（以前会烧光 64 轮燃料）" $ do
        let src = cdef <> "data N a = NEmpty | NNode a (N (Maybe a));\n\
                          \implicit def cInt = C { cv = lambda x -> x } :: C Int;\n\
                          \implicit def cMaybe = C { cv = lambda m -> 1 } :: C (Maybe a);\n\
                          \def go (n :: N a) :: Int = match n with\n\
                          \      NEmpty -> 0\n\
                          \    | NNode x xs -> cvOf x + go xs;\n\
                          \go (NNode 1 (NNode (Just 2) NEmpty));"
        st <- okProgP src
        stmtType 5 st `shouldBe` "Forall a0. {C a0} => N a0 -> Int"
        stmtVal 6 st `shouldBe` "2"

    it "有前提的实例不兑现：C (a, Int) 仍需调用方提供" $ do
        let src = cdef <> "implicit def cPair { d :: C a } = C { cv = lambda p -> d.cv (fst p) } :: C (a, Int);\n\
                          \def usePair (p :: (a, Int)) :: Int = cvOf p;"
        st <- okProgP src
        stmtType 3 st `shouldBe` "Forall a0. {C (a0, Int)} => (a0, Int) -> Int"

    it "候选歧义时不猜：两条同头无前提实例共存，约束原样保留" $ do
        let src = cdef <> "implicit def cL1 = C { cv = lambda xs -> 1 } :: C [a];\n\
                          \implicit def cL2 = C { cv = lambda xs -> 2 } :: C [a];\n\
                          \def useAmb (xs :: [a]) :: Int = cvOf xs;"
        st <- okProgP src
        stmtType 4 st `shouldBe` "Forall a0. {C [a0]} => [a0] -> Int"

    it "用户点名声明并使用的隐式参数不被实例顶掉" $ do
        let src = cdef <> "implicit def cList = C { cv = lambda xs -> 7 } :: C [a];\n\
                          \def usesBinder { d :: C [a] } (xs :: [a]) :: Int = d.cv xs + cvOf xs;"
        st <- okProgP src
        stmtType 3 st `shouldSatisfy` T.isInfixOf "{d :: C [a0]"

  -- 2026-12-14：两层不动点回归（DN-038）。实例体引用的普通 def、与普通 def
  -- 要被该实例兑现的前提互相牵制，必须收敛到配套的 scheme/body 且运行值正确。
  describe "实例与普通定义两层不动点（DN-038）" $ do
    it "普通 def 的前提被实例兑现、调用链两端方案一致" $ do
        let src = "ability C a = C { cv :: a -> Int };\n\
                  \def cvOf { d :: C a } (x :: a) :: Int = d.cv x;\n\
                  \def viaHelper (xs :: [a]) :: Int = helper xs;\n\
                  \def helper (xs :: [a]) :: Int = cvOf xs;\n\
                  \implicit def cList = C { cv = lambda xs -> 5 } :: C [a];\n\
                  \viaHelper [1, 2, 3];"
        st <- okProgP src
        stmtType 2 st `shouldBe` "Forall a0. [a0] -> Int"
        stmtType 3 st `shouldBe` "Forall a0. [a0] -> Int"
        stmtVal 5 st `shouldBe` "5"

  -- 2026-12-14：约束求解顺序无关（DN-039）。两个各自要隐式字典的 want 交换
  -- 出现次序，推断结果与运行值必须各自成立（有状态求解按规范键排序）。
  describe "约束求解顺序无关（DN-039）" $ do
    it "两个 want 交换出现顺序，类型与运行值一致" $ do
        let base = "ability C a = C { cv :: a -> Int };\n\
                   \def cvOf { d :: C a } (x :: a) :: Int = d.cv x;\n\
                   \implicit def cList = C { cv = lambda xs -> 7 } :: C [a];\n\
                   \implicit def cInt = C { cv = lambda n -> 3 } :: C Int;\n"
        stA <- okProgP (base <> "def pairA (xs :: [Int]) :: (Int, Int) = (cvOf xs, cvOf 5);\npairA [1];")
        stB <- okProgP (base <> "def pairB (xs :: [Int]) :: (Int, Int) = (cvOf 5, cvOf xs);\npairB [1];")
        stmtType 4 stA `shouldBe` "[Int] -> (Int, Int)"
        stmtType 4 stB `shouldBe` "[Int] -> (Int, Int)"
        stmtVal 5 stA `shouldBe` "(7, 3)"
        stmtVal 5 stB `shouldBe` "(3, 7)"

  -- 2026-12-14：约束求解工作列表（DN-040）。具名（用户声明的隐式参数）约束是 given：
  -- 闭合也不进 R1 局部解析，原样成为命名谓词由调用方供给。
  describe "约束求解工作列表（DN-040）" $ do
    it "具名闭合约束保留为命名谓词，不被局部实例顶掉" $ do
        let src = "ability C a = C { cv :: a -> Int };\n\
                  \implicit def cInt = C { cv = lambda n -> 1 } :: C Int;\n\
                  \def useN { d :: C Int } (x :: Int) :: Int = d.cv x;\n\
                  \useN 3;"
        st <- okProgP src
        stmtType 2 st `shouldBe` "{d :: C Int} => Int -> Int"
        stmtVal 3 st `shouldBe` "1"

  -- 2026-12-14：签名声明变量豁免默认化（DN-041）。无参 def 的 MR 会把歧义数值默认成
  -- Int，但签名里显式写下的变量（rigid）必须保留并在边界泛化。
  describe "签名声明变量豁免默认化（DN-041）" $ do
    it "无参 def 带签名：Num a => Poly1 a（fromInt 与字面量两种写法）" $ do
        let src = "data Poly1 a = Poly1 { coeffs :: [a] };\n\
                  \def var :: Poly1 a = Poly1 [fromInt 0, fromInt 1];\n\
                  \def varL :: Poly1 a = Poly1 [0, 1];\n\
                  \def asFloat (p :: Poly1 Float) = p.coeffs;\n\
                  \asFloat var;"
        st <- okProgP src
        stmtType 1 st `shouldBe` "Forall a0. {Num a0} => Poly1 a0"
        stmtType 2 st `shouldBe` "Forall a0. {Num a0} => Poly1 a0"
        stmtVal 4 st `shouldBe` "[0.0, 1.0]"

    it "对照：无签名无参 def 仍按 MR 默认 Int" $ do
        let src = "data Poly1 a = Poly1 { coeffs :: [a] };\n\
                  \def var = Poly1 [fromInt 0, fromInt 1];"
        st <- okProgP src
        stmtType 1 st `shouldBe` "Poly1 Int"

  -- 2026-12-14：lambda 体绑定不按 MR 单态默认（DN-042）。`let f = lambda n -> n + 1`
  -- 视同有参 def，随类型泛化；真正的无参值绑定仍 MR 默认。
  describe "lambda 体绑定视同有参 def（DN-042）" $ do
    it "let / 顶层 / do 里的 lambda 绑定泛化，数值不再默认成 Int" $ do
        let src = "def probe = let f = lambda n -> n + 1 in (f 0, f 1.5);\n\
                  \def lam = lambda x -> x + 1;\n\
                  \def dbl = do { f = lambda x -> x + 1; f 1.5 };\n\
                  \probe;"
        st <- okProgP src
        stmtType 0 st `shouldBe` "(Int, Float)"
        stmtType 1 st `shouldBe` "Forall a0. {Num a0} => a0 -> a0"
        stmtType 2 st `shouldBe` "Float"
        stmtVal 3 st `shouldBe` "(1, 2.5)"

    it "递归 let-lambda 泛化后仍按调用点定型" $ do
        let src = "def twice = let go = lambda n acc -> if n == 0 then acc else go (n - 1) (acc + 1) in go 2 0;\n\
                  \twice;\n\
                  \let h = lambda x -> x + 1 in h 1.5;"
        st <- okProgP src
        stmtType 0 st `shouldBe` "Int"
        stmtVal 1 st `shouldBe` "2"
        stmtType 2 st `shouldBe` "Float"
        stmtVal 2 st `shouldBe` "2.5"

    it "对照：无参非 lambda 值绑定仍 MR 默认" $ do
        st <- okProgP "def n5 = 5;\ndef h = 1.5;"
        stmtType 0 st `shouldBe` "Int"
        stmtType 1 st `shouldBe` "Float"

  -- 2026-12-14：默认化的 rootOf 必须看 zonk 后的类型（DN-043）。变量被替成含
  -- 其它变量的复合类型（a ↦ [b]）时，浅解析会漏掉 b，把结果类型里仍自由的 b 误默认成 Int。
  describe "默认化根集合看 zonk 后的类型（DN-043）" $ do
    it "内联 :: a 注解共享 + 结构替换：不误默认成 Int" $ do
        let src = "data Poly1 a = Poly1 { coeffs :: [a] };\n\
                  \def normalize l = reverse $ dropWhile (== 0) $ reverse l;\n\
                  \def mkPoly1 l = Poly1 $ normalize l;\n\
                  \def con x = mkPoly1 [x];\n\
                  \def _opr1 f (Poly1 l1) (Poly1 l2) = mkPoly1 (_zipWithLong f l1 l2);\n\
                  \def _zipWithLong f l1 l2 = match (l1, l2) with ([], _) -> l2 | (_, []) -> l1 | (x: xs, y: ys) -> f x y: _zipWithLong f xs ys;\n\
                  \def _times xs ys = match (xs, ys) with (_, []) -> [] | ([], _) -> [] | (x: rest, _) -> _zipWithLong (+) (map (* x) ys) (0: _times rest ys);\n\
                  \implicit def numPoly1 = Num {\n\
                  \    fromInt' = lambda n -> con (fromInt n :: a),\n\
                  \    plus' = _opr1 (+),\n\
                  \    minus' = _opr1 (-),\n\
                  \    times' = _opr1 _times,\n\
                  \    negate' = impossible, pow' = impossible, abs' = impossible, signum' = impossible\n\
                  \} :: Num (Poly1 a);"
        st <- okProgP src
        stmtType 7 st `shouldBe` "Forall a0. {Num [a0], Num a0} => Num (Poly1 [a0])"

  -- 2026-12-14：递归 let-lambda 的内层边界也要拆分与外层环境相连的 want（DN-044）。
  describe "递归 let-lambda 的外层隐式约束外抛（DN-044）" $ do
    it "与外层注解变量相连的 Fractional 约束上抛给包裹函数" $ do
        let src = "data Poly1 a = Poly1 { coeffs :: [a] };\n\
                  \def isZero (p :: Poly1 a) = match p with Poly1 [] -> true | _ -> false;\n\
                  \def f (x :: Poly1 a) = let go = lambda y -> if isZero y then y else go (y / x) in go x;"
        st <- okProgP src
        stmtType 2 st `shouldBe` "Forall a0. {Fractional (Poly1 a0)} => Poly1 a0 -> Poly1 a0"

  -- 2026-12-14：do 绑定里的自引用 lambda 与 let 同款递归打结（DN-045）；
  -- 外层同名不再被静默捕获，其余 do 绑定语义不变。
  describe "do 绑定自引用 lambda 按 let 递归（DN-045）" $ do
    it "do 里的 go = lambda … go … 递归自身，与 let 版本同型同值" $ do
        let src = "def fLet (x :: Int) = let go = lambda n -> if n <= 0 then 0 else go (n - 1) in go x;\n\
                  \def fDo (x :: Int) = do { go = lambda n -> if n <= 0 then 0 else go (n - 1); go x };\n\
                  \fDo 3;"
        st <- okProgP src
        stmtType 0 st `shouldBe` stmtType 1 st
        stmtVal 2 st `shouldBe` "0"

    it "外层同名 go 不再被捕获（自引用 = 递归）" $ do
        let src = "def go n = n + 100;\n\
                  \def f (x :: Int) = do { go = lambda n -> if n <= 0 then 0 else go (n - 1); go x };\n\
                  \f 2;"
        st <- okProgP src
        stmtVal 2 st `shouldBe` "0"

    it "非自引用 do 绑定语义不变（字面量共享默认 + lambda 绑定泛化）" $ do
        st <- okProgP "do { a = 5 + 2; b = a + 1.2; b };"
        stmtType 0 st `shouldBe` "Float"
        stmtVal 0 st `shouldBe` "8.2"
        st2 <- okProgP "do { f = lambda x -> x + 1; (f 1, f 1.5) };"
        stmtType 0 st2 `shouldBe` "(Int, Float)"
        stmtVal 0 st2 `shouldBe` "(2, 2.5)"

  -- 2026-12-08：`impossible`（DN-029）。穷尽检查要求写的兜底臂，用 raise 收场会把
  -- Error 泄进整条调用链的效果行；`impossible` 类型任意、不带 effect、跑到才抛带位置的错。
  describe "impossible 兜底臂" $ do
    it "兜底臂不再污染效果行" $ do
        let src = "data Digit a = One a | Two a a;\n\
                  \def toDigit l = match l with [a] -> One a | [a, b] -> Two a b | _ -> impossible;"
        st <- okProgP src
        stmtType 1 st `shouldBe` "Forall a0. [a0] -> Digit a0"

    it "对照：同一个位置用 raise 收场就会带上 Error 效果" $ do
        let src = "effect Error e { raise :: e -> a };\ndata Digit a = One a | Two a a;\n\
                  \def toDigit l = match l with [a] -> One a | _ -> raise 0;"
        st <- okProgP src
        stmtType 2 st `shouldSatisfy` T.isInfixOf "Error"

    it "跑到就报错，消息保留" $
        evalErr "marked impossible: 只支持 1"
            "match 5 with 1 -> \"one\" | _ -> impossible \"只支持 1\""

    it "不带消息也能用" $
        evalErr "branch marked impossible"
            "match 5 with 1 -> 1 | _ -> impossible"

    it "类型任意：元组位置也能填，调用不 trap 时正常返回" $ do
        let src = "def h (b :: Bool) :: (Int, String) = if b then (1, \"a\") else impossible;\n\
                  \h true;"
        st <- okProgP src
        stmtType 0 st `shouldBe` "Bool -> (Int, String)"
        stmtVal 1 st `shouldBe` "(1, \"a\")"

    it "底可以出现在任何类型位置：函数返回类型也能量化成 a" $ do
        st <- okProgP "def boom (x :: Unit) :: a = impossible;"
        stmtType 0 st `shouldBe` "Forall a0. Unit -> a0"

    it "没有削弱穷尽检查：漏臂照样报" $ do
        let src = "data D = D1 | D2;\ndef f d = match d with D1 -> 1;"
        msg <- either return (return . stmtType 1) (progRunP emptyProg src)
        msg `shouldSatisfy` T.isInfixOf "not exhaustive"

    it "保留字按词边界生效：impossibleThing 仍是普通名字" $ do
        st <- okProgP "def impossibleThing x = x;\nimpossibleThing 3;"
        stmtVal 1 st `shouldBe` "3"

  -- DN-036：ability derived —— 为尾撇字段 f' 自动生成访问器
  -- `def f { s :: A p… } = s.f';`。与手写访问器同构，冲突走 DuplicateDef。
  describe "ability derived 自动访问器" $ do
    it "尾撇字段生成同名访问器（scheme 与手写一致）" $ do
        s <- okProgP "ability Box a = Box { ab' :: a -> a } derived;"
        stmtType 1 s `shouldBe` "Forall a0. {s :: Box a0} => a0 -> a0"

    it "调用点由全局实例解字典并正常求值" $ do
        s <- okProgP "ability Box a = Box { ab' :: a -> a } derived;\n\
                     \implicit def boxInt = Box (lambda x -> x + 1) :: Box Int;\n\
                     \def apply1 x = ab x;\napply1 41;"
        stmtVal 4 s `shouldBe` "42"

    it "非尾撇字段不生成访问器" $ do
        case progRunP emptyProg "ability Box a = Box { raw :: a } derived;\ndef use x = raw x;" of
            Left msg -> msg `shouldSatisfy` T.isInfixOf "raw is an unbound variable"
            Right _  -> expectationFailure "raw 不该有自动访问器"

    it "没有 derived 时不生成" $ do
        case progRunP emptyProg "ability Box a = Box { ab' :: a -> a };\ndef use1 x = ab x;" of
            Left msg -> msg `shouldSatisfy` T.isInfixOf "ab is an unbound variable"
            Right _  -> expectationFailure "没写 derived 不该生成访问器"

    it "与手写同名定义冲突报 DuplicateDef" $ do
        case progRunP emptyProg "ability Box a = Box { ab' :: a -> a } derived;\ndef ab x = x;" of
            Left msg -> msg `shouldSatisfy` T.isInfixOf "Duplicated definition: ab"
            Right _  -> expectationFailure "重复定义应当被拒绝"

  -- 2026-10-31：guard 块（DN-008/E-05 第一版）。`guard { c1 -> e1; ...; else -> en }`
  -- 脱糖成嵌套 If，复用现有 If 的推断（条件必须 Bool）与求值；按源码顺序取第一个成立分支，
  -- 末尾必须 else 兜底。guard 与 if 一样不是 atom，只出现在表达式顶层或括号内。
  describe "guard 块" $ do
    it "基本分类：guard 作为 def body" $ do
        st <- okProgP "def classify n = guard { n < 0 -> \"neg\"; n == 0 -> \"zero\"; else -> \"pos\" };\nclassify (-5);\nclassify 0;\nclassify 7;"
        stmtVal 1 st `shouldBe` "\"neg\""
        stmtVal 2 st `shouldBe` "\"zero\""
        stmtVal 3 st `shouldBe` "\"pos\""

    it "首个成立分支优先（后面的真分支不取）" $ do
        st <- okProgP "def f n = guard { n == 1 -> \"one\"; n > 0 -> \"pos\"; else -> \"other\" };\nf 1;\nf 2;"
        stmtVal 1 st `shouldBe` "\"one\""
        stmtVal 2 st `shouldBe` "\"pos\""

    it "guard 可嵌套" $ do
        st <- okProgP "def g x = guard { x > 10 -> guard { x > 100 -> \"big\"; else -> \"mid\" }; else -> \"small\" };\ng 5;\ng 50;\ng 500;"
        stmtVal 1 st `shouldBe` "\"small\""
        stmtVal 2 st `shouldBe` "\"mid\""
        stmtVal 3 st `shouldBe` "\"big\""

    it "guard 是表达式：可作语句，也可括号内嵌进算式" $ do
        st <- okProgP "guard { 1 > 0 -> \"y\"; else -> \"n\" };\n1 + (guard { true -> 2; else -> 3 });"
        stmtVal 0 st `shouldBe` "\"y\""
        stmtVal 1 st `shouldBe` "3"

    it "条件强制为 Bool：guard { n -> .. } 使 n :: Bool" $ do
        st <- okProgP "def f n = guard { n -> 1; else -> 2 };"
        stmtType 0 st `shouldBe` "Forall a0. {Num a0} => Bool -> a0"

    it "缺 else 兜底被拒绝" $
        progParseErr "guard must end with an" "def f n = guard { n < 0 -> 1 };"

    it "else 只能出现一次且在最后" $
        progParseErr "must be the last branch" "def f n = guard { else -> 1; else -> 2 };"

    it "空 guard 块解析失败" $
        case runProg "def f n = guard { };" of
            Left _  -> return ()
            Right _ -> expectationFailure "空 guard 不该解析通过"

  -- 2026-10-31：模式函数方程（A1）。
  --   Stage 1：单个 def 的参数可以是模式（构造子/cons/list/tuple/record/字面量），
  --            parseDef 脱糖成 `def f $arg0 = match $arg0 with <pat> -> ...`，复用 match
  --            的推断/穷尽性/求值；因此与用户手写的 match 逐字等价。
  --   Stage 2：同一 parse 单元里同名的多条 def 合并成一个函数（多方程）——在 SCC 分组
  --            之前把各方程的单臂拼成对「参数元组」的一个 Match，顺序＝源码顺序，
  --            跨方程穷尽性交给 match。仅当组内至少一条是模式方程时才合并；全普通
  --            参数的重名仍保持既有 DuplicateDef 报错行为。
  describe "模式函数方程（A1）" $ do
    it "Stage1 构造子模式参数：与手写 match 等价" $ do
        st <- okProgP "data Person = Person { name :: String, age :: Int };\ndef getName (Person n a) = n;\ndef getNameOld p = match p with Person n a -> n;\ngetName (Person \"Ann\" 30);\ngetNameOld (Person \"Ann\" 30);"
        stmtType 1 st `shouldBe` "Person -> String"
        stmtType 2 st `shouldBe` "Person -> String"
        stmtVal 3 st `shouldBe` "\"Ann\""
        stmtVal 4 st `shouldBe` "\"Ann\""

    it "Stage1 record 模式参数：def getAge (Person { age = a }) = a" $ do
        st <- okProgP "data Person = Person { name :: String, age :: Int };\ndef getAge (Person { age = a }) = a;\ngetAge (Person \"Ann\" 30);"
        stmtType 1 st `shouldBe` "Person -> Int"
        stmtVal 2 st `shouldBe` "30"

    it "Stage1 tuple 模式参数：def sum2 (x, y) = x + y" $ do
        st <- okProgP "def sum2 (x, y) = x + y;\nsum2 (3, 4);"
        stmtType 0 st `shouldBe` "Forall a0. {Num a0} => (a0, a0) -> a0"
        stmtVal 1 st `shouldBe` "7"

    it "Stage1 标注与模式混合：(x :: Int) 仍钉住类型" $ do
        st <- okProgP "data Person = Person { name :: String, age :: Int };\ndef f (x :: Int) (Person n a) = x + a;\nf 5 (Person \"Ann\" 30);"
        stmtType 1 st `shouldBe` "Int -> Person -> Int"
        stmtVal 2 st `shouldBe` "35"

    it "Stage1 单方程非穷尽（多构造子只覆盖一个）被 match 现有检查拒绝" $ do
        let src = "data W = MkW Int | NoW;\ndef unsafe (MkW n) = n;"
        msg <- either return (return . stmtType 1) (progRunP emptyProg src)
        msg `shouldSatisfy` T.isInfixOf "exhaustive"

    it "Stage2 多方程覆盖多构造子后穷尽" $ do
        st <- okProgP "data Shape = Circle Int | Rect Int Int;\ndef area (Circle r) = r * r;\ndef area (Rect w h) = w * h;\narea (Circle 5);\narea (Rect 3 4);"
        stmtType 1 st `shouldBe` "Shape -> Int"
        stmtVal 2 st `shouldBe` "25"
        stmtVal 3 st `shouldBe` "12"

    it "Stage2 递归多方程（cons）" $ do
        st <- okProgP "def len [] = 0;\ndef len (x : xs) = 1 + len xs;\nlen [1, 2, 3];"
        stmtType 0 st `shouldBe` "Forall a0 a1. {Num a0} => [a1] -> a0"
        stmtVal 1 st `shouldBe` "3"

    it "Stage2 首个匹配优先：后面的死方程不取" $ do
        st <- okProgP "data W = MkW Int | NoW;\ndef g (MkW n) = n;\ndef g NoW = 0;\ndef g (MkW n) = n * 100;\ng (MkW 5);\ng NoW;"
        stmtVal 2 st `shouldBe` "5"
        stmtVal 3 st `shouldBe` "0"

    it "Stage2 字面量方程 + catch-all 兜底" $ do
        st <- okProgP "def f 0 = \"zero\";\ndef f 1 = \"one\";\ndef f n = \"many\";\nf 0;\nf 1;\nf 42;"
        stmtType 0 st `shouldBe` "Int -> String"
        stmtVal 1 st `shouldBe` "\"zero\""
        stmtVal 2 st `shouldBe` "\"one\""
        stmtVal 3 st `shouldBe` "\"many\""

    it "Stage2 互递归的多方程" $ do
        st <- okProgP "def isEven [] = true;\ndef isEven (x : xs) = isOdd xs;\ndef isOdd [] = false;\ndef isOdd (x : xs) = isEven xs;\nisEven [1, 2, 3, 4];\nisOdd [1, 2, 3, 4];"
        stmtType 0 st `shouldBe` "Forall a0. [a0] -> Bool"
        stmtVal 2 st `shouldBe` "true"
        stmtVal 3 st `shouldBe` "false"

    it "Stage2 算子也能多方程（列表拼接，递归）" $ do
        st <- okProgP "def (<+>) [] ys = ys;\ndef (<+>) (x : xs) ys = x : (xs <+> ys);\n[1, 2] <+> [3, 4];"
        stmtType 0 st `shouldBe` "Forall a0. [a0] -> [a0] -> [a0]"
        stmtVal 1 st `shouldBe` "[1, 2, 3, 4]"

    it "Stage2 与 guard 组合" $ do
        st <- okProgP "data W = MkW Int | NoW;\ndef classify (MkW n) = guard { n < 0 -> \"neg\"; n == 0 -> \"zero\"; else -> \"pos\" };\ndef classify NoW = \"none\";\nclassify (MkW (-3));\nclassify NoW;"
        stmtVal 2 st `shouldBe` "\"neg\""
        stmtVal 3 st `shouldBe` "\"none\""

    it "Stage2 隐式参数在多方程间一致时正常合并" $ do
        st <- okProgP "data W = MkW Int | NoW;\ndef cmpW {o :: Ord Int} (MkW n) = o.cmp' n 0;\ndef cmpW {o :: Ord Int} NoW = o.cmp' 0 0;\ncmpW (MkW 5);"
        stmtVal 2 st `shouldBe` "GT"

    it "Stage2 元数不一致：定向报错" $
        progParseErr "different numbers of arguments"
            "data W = MkW Int | NoW;\ndef h (MkW n) = n;\ndef h (MkW n) y = y;"

    it "Stage2 隐式参数不一致：定向报错" $
        progParseErr "inconsistent implicit parameters"
            "data W = MkW Int | NoW;\ndef d {o :: Ord Int} (MkW n) = n;\ndef d {p :: Ord Int} NoW = 0;"

    it "Stage2 合并后仍缺构造子：非穷尽报错" $ do
        let src = "data S = A Int | B Int | C;\ndef f (A n) = n;\ndef f (B n) = n;"
        msg <- either return (return . stmtType 1) (progRunP emptyProg src)
        msg `shouldSatisfy` T.isInfixOf "exhaustive"

    it "Stage2 多条同名模式方程合并成一个 def" $
        case runProg "data W = MkW Int | NoW;\ndef f (MkW n) = n;\ndef f NoW = 0;" of
            Right ss -> length [() | (_, StmtDef (Def n _ _ _)) <- ss, n == "f"] `shouldBe` 1
            Left e   -> expectationFailure ("不该解析失败：" <> T.unpack e)

    it "全普通参数的重名不合并（保留既有 DuplicateDef 行为）" $
        case runProg "def p x = 1;\ndef p x = 2;" of
            Right ss -> length [() | (_, StmtDef (Def n _ _ _)) <- ss, n == "p"] `shouldBe` 2
            Left e   -> expectationFailure ("不该解析失败：" <> T.unpack e)

  -- 2026-11-13：deps 参数误判回归（DN-014）。
  -- 依赖 = body 自由变量 − 本 def 参数；否则参数名与某个顶层 def 同名会造出假 SCC、
  -- 把双方按单态推断（历史上 `def ($) f x = f x` 的 `f` 撞上顶层 `def f`）。
  describe "编译器回归：deps 扣参数" $ do
    it "参数名与顶层 def 同名不造成假 SCC / 单态化" $ do
        st <- okProgP "def depH depTop = depTop;\ndef depTop = depH (lambda x -> x + 1) 1;\ndef depOther = depH (lambda x -> not x) true;\ndepTop;\ndepOther;"
        stmtType 0 st `shouldBe` "Forall a0. a0 -> a0"
        stmtVal 3 st `shouldBe` "2"
        stmtVal 4 st `shouldBe` "false"
