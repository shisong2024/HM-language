{-# LANGUAGE OverloadedStrings, LambdaCase, PatternSynonyms, InstanceSigs #-}
module Interp.Types where

import Data.Map (Map)
import Data.Text (Text)
import Data.Void (Void)
import Control.Monad.State.Strict (StateT)
import Data.Set (Set)
import Data.Sequence (Seq)

import qualified Data.Sequence as Seq
import qualified Data.Set as S

import Text.Megaparsec (Parsec, SourcePos)

data P'
    = PVar Text
    | PWild
    | PInt Integer
    | PBool Bool
    | PStr Text
    | PNil
    | PCons P' P'
    | PTuple [P']
    | PCtor Text [P']
    | PAt Span P'
    deriving (Show, Eq)

stripPAt :: P' -> P'
stripPAt (PAt _ p) = stripPAt p
stripPAt p = p

data E'
    = ILit Integer
    -- | 小数字面量的源节点：值、分子、分母（分母 = 10^小数位数）。
    | FLit Double Integer Integer
    -- | 字面量重载：推断后、定稿前的中间节点，携带字典表达式（初始是 ImpHole）。
    --   定稿阶段按 span 的最终类型消去：Int/Float 变常量，其它类型投影
    --   Num/Fractional 字典里的 fromInt'/fromRational' 现场构造。
    | NLit E' Integer
    | RLit E' Double Integer Integer
    | BLit Bool
    | SLit Text
    | Var Text
    | ListLit [E']
    | TupleLit [E']
    | Let Text E' E'
    | StrictLet Text E' E'
    | Handle E' Text [T'] Text E' [(Text, Text, Text, E')]
    | If E' E' E'
    | BOpr Opr E' E'
    | Lambda Text E'
    | App E' E'
    | Match E' [(P', E')]
    | DictCall E' [E'] [DictArg]
    | AnnT E' T'
    -- | `impossible` / `impossible "消息"`：穷尽检查要求写、但按构造到不了的分支。
    --   结果类型是新鲜变量（能填任何位置），不带任何 effect；真跑到就抛带位置的错误。
    | Impossible (Maybe Text)
    | At Span E'
    | ImpHole HoleId
    deriving (Show, Eq)

-- | 运算符只剩结构相等；算术/比较都由 prelude 的 ability 函数承担。
data Opr    = OCmp CmpOpr deriving (Show, Eq)
data CmpOpr = OpEq | OpNe deriving (Show, Eq)
data Assoc  = AssocL | AssocR | AssocN deriving (Show, Eq)
data Span   = Span SourcePos SourcePos deriving (Show, Eq, Ord)

type Lev = Int

data DictArg = DictArg
    { daName :: Text
    , daExpr :: E'
    , daSpan :: Span
    } deriving (Show, Eq)

data DictSlot = DictSlot
    { dsName :: Maybe Text
    , dsType :: T'
    , dsHole :: HoleId
    } deriving (Show, Eq)

data Fixity = Fixity { fixLev :: Lev, fixAssoc :: Assoc } deriving (Show, Eq)
type FixTab = Map Text Fixity

data FieldInfo = FieldInfo
    { fiCtor  :: Text
    , fiData  :: Text
    , fiIdx   :: Int
    , fiArity :: Int
    , fiSolo  :: Bool
    } deriving (Show, Eq)

-- | 一个字段名可属于多个 data（跨声明同名字段），故值是一个列表。
-- 记录构造 `C { f = v }` 与记录模式 `C { f = p }` 按构造子名过滤（'ctorFields'），
-- 天然无歧义；字段访问 `r.f` / 更新 `r { f = v }` 则在类型检查期按 scrutinee 的
-- 具体类型（data 名）解析，见 Infer.hs 的 'inferFieldAccess'/'inferFieldUpdate'。
type FieldTab = Map Text [FieldInfo]

data Tabs = Tabs
    { tbFix :: FixTab
    , tbFld :: FieldTab
    -- | 记录构造/模式里构造子名的「使用处拼写 → 规范名」依据：裸名（unqualified
    --   导入的 `C`）与别名限定名（`A.C`）都要能查到字段表，否则跨模块记录构造
    --   会被当成「不是 record constructor」（DN-030）。
    , tbAlias :: Map Text Text
    , tbBare  :: Map Text Text
    } deriving (Show, Eq)

data V'
    = VInt Integer
    | VFloat Double
    | VBool Bool
    | VStr Text
    | VList [V']
    | VTuple [V']
    | VClosure Text E' Env
    | VPrim Text Int [V']
    | VCtor Text Int [V']
    | VOperation Text Text
    | VResume Int Continuation
    deriving (Show, Eq)

newtype Continuation = Continuation (V' -> Computation)

data Computation
    = Done V'
    | Failed (Located EvalError)
    | Request Text Text V' (Maybe Span) Continuation
    | Primitive Text [V'] Env (Maybe Span) Continuation
    -- | 闭包调用的蹦床节点：函数体推迟到 runC 循环里求值。尾调用因此是
    --   循环迭代而不是宿主栈帧，深度守卫也只统计非尾调用链。
    | Call Env Depth E' Continuation
    | FreshResume (Int -> Computation)
    | UseResume Int (Maybe Span) Computation

instance Show Continuation where
    show :: Continuation -> String
    show _ = "<continuation>"

instance Eq Continuation where
    (==) :: Continuation -> Continuation -> Bool
    _ == _ = False

data EvalError
    = UnboundVariable Text
    | OprArgIsNotNum Opr V'
    | IsNotFunction V'
    | DividedByZero Integer
    | NegativeExponent Integer
    | IfNeedsBool V'
    | RecursionLimited Depth
    | RecursiveVarDef Text
    | NonExhaustiveMatch V'
    | ConsNeedsList V'
    | OprArgIsNotComparable V' V'
    | NotACodepoint Integer
    | DividedByZeroF Double
    | NotAFiniteFloat Double
    | PrimArgMismatch Text [V']
    | Unreachable (Maybe Text)
    | NoSuchField Text V'
    | UnhandledEff Text Text
    | ResumeAlreadyUsed Int
    | UnelaboratedDictCall
    deriving (Show, Eq)

data OutputEvent = WriteText Text | WriteLine Text deriving (Show, Eq)

data Runtime = Runtime
    { rtDepth :: Int
    , rtLog :: Seq OutputEvent
    , rtResumeNext :: Int
    , rtResumeUsed :: Set Int
    } deriving (Show, Eq)

emptyRuntime :: Runtime
emptyRuntime = Runtime 0 Seq.empty 0 S.empty

data Located e = Located (Maybe Span) e deriving (Show, Eq)

data T' 
    = TInt | TBool | TString | TFloat
    | TVar TypeVar 
    | TList T'
    | TTuple [T']
    | TFunc T' Eff T'
    | TApp T' T'
    | TCon Text [T']
    deriving (Show, Eq, Ord)

{-# COMPLETE TInt, TBool, TString, TFloat, TVar, TList, TTuple, TFunc, TApp, TCon #-}

-- Keep existing saturated named types and list syntax canonical. Only
-- variable-headed applications need an explicit spine in the solver.
typeApp :: T' -> T' -> T'
typeApp (TCon "List" []) t = TList t
typeApp (TCon n ts) t = TCon n (ts ++ [t])
typeApp h t = TApp h t

splitApp :: T' -> Maybe (T', T')
splitApp (TApp h t) = Just (h,t)
splitApp (TList t) = Just (TCon "List" [], t)
splitApp (TCon n ts) | not (null ts) = Just (TCon n (init ts), last ts)
splitApp _ = Nothing

data Kind = Star | KArr Kind Kind | KVar Int deriving (Eq,Show)

data StmtTy 
    = TyDef Text S'
    | TyDefFailed (Located TypeError)
    | TyDefSkipped [Text]
    | TyExpr (Either (Located TypeError) T') 
    deriving (Show, Eq)

data InferRes = InferRes 
    { irSub    :: TSub
    , irWanted :: [Wanted]
    , irType   :: T'
    , irExpr   :: E'
    , irNow    :: Eff
    } deriving (Show, Eq)

data CBinding = CBinding
    { cName   :: Text
    , cScheme :: S'
    , cBody   :: E'
    , cImp    :: Bool
    } deriving (Show, Eq)

data CProgram = CProgram
    { cSub     :: TSub
    , cTEnv    :: TEnv
    , cTypes   :: Map Int StmtTy
    , cProgram :: Program
    , cEffects :: Map Int Eff
    , cIFrame  :: IFrame
    -- ^ 编辑器 hover 用：[(span, 归一化后的类型)]，按最内层 span 供编辑器查询。
    , cSpanTypes :: [(Span, T')]
    } deriving (Show, Eq)

data Eff = EffRow
    { effLabs :: Set Text
    , effVars :: Set Int
    , effParams :: Map Text [[T']]
    , effExclusions :: Map Int (Set Text)
    } deriving (Show, Eq, Ord)

pattern Eff :: Set Text -> Set Int -> Eff
pattern Eff ls vs <- EffRow ls vs _ _ where
    Eff ls vs = EffRow ls vs mempty mempty
{-# COMPLETE Eff #-}

type TypeVar = Int
type Depth   = Int 
type HoleId  = Int
type HoleSol = Map HoleId E'

-- Kept only for inspection requests. The map keys are source occurrences,
-- not solver IDs (which change during retries and SCC inference).
data Evidence = Evidence
    { evSlot :: Maybe Text, evRequired :: T', evSelected :: Text
    , evExplicit :: Bool, evChildren :: [Evidence]
    } deriving (Show, Eq)

data Inspection = Inspection
    { selections :: Map (Span,Maybe Text) Evidence
    , references :: Map Span (Text,S')
    } deriving (Show, Eq)

emptyInspection :: Inspection
emptyInspection = Inspection mempty mempty

data Counter = Counter
    { nextId :: Int
    , effDefs :: Map Int Eff
    , effRels :: [(Eff, Eff)]
    -- Closed upper bounds waiting for recursive call effects to be unified.
    , pendingEffBounds :: Maybe [(Eff, Eff)]
    , effTypeSub :: TSub
    , effParamRows :: Set Int
    -- ^ 整数字面量的柔性变量：边界处未决则默认 Int。
    , numFlex :: Set Int
    -- ^ 小数字面量的柔性变量：边界处未决则默认 Float（与整数共享根时优先 Float）。
    , fracFlex :: Set Int
    -- ^ 编辑器 hover 用：记录带 span 的表达式在推断时得到的类型（原始、未替换；
    --   由 programCheckerCore 用最终替换 + normalizeT 归一化后放进 CProgram.cSpanTypes）。
    , spanTypes :: [(Span, T')]
    , inspection :: Maybe Inspection
    } deriving (Show, Eq)

data TypeError
    = UnboundVar Text
    | TypeMismatch T' T'
    | NumericLitMismatch T'
    | DuplicateDef Text
    | DuplicatePatVar Text
    | NonExhaustivePat T'
    | UnknownCtor Text
    | CtorArityMisMatch Text Int Int
    | DuplicateCtor Text
    | DuplicateData Text
    | UnknownTypeCtor Text
    | TypeCtorArityMisMatch Text Int Int
    | OccurCheck
    | SignatureNotMet T' S' Text
    | CalleeNote Text S' TypeError
    | WithNote Text TypeError
    | CalleeNotChecked Text
    | ViaInstance T' Text TypeError
    | NoImplicit T'
    | AmbiguousImp T' [Text]
    | AmbiguousImpType T'
    | ImpCandidateHasContext Text S'
    | EscapedImpHole HoleId
    | UnknownDictArg Text [Text]
    | DuplicateDictArg Text
    | AmbiguousDictArg Text
    | DictArgMismatch Text T' T' TypeError
    | DictInterfaceUnavailable
    | DictConstrainDidNotConverge
    | EffMismatch Eff Eff
    | EffUndetermined Eff Eff
    | InvalidImpCandidate Text Text
    | ImpResolutionCycle [T']
    | ImpResolutionDepth [T']
    | NotAnAbility T'
    | UnknownEff Text
    | DuplicateEff Text
    | DeclRoleChanged Text
    | HandleError Text
    | FieldError Text
    | KindError Text
    -- | 实例/普通定义两层不动点在轮数预算内没稳定（DN-038）。
    | InstanceFixpointNotConverged [Text]
    deriving (Show, Eq)

type Env  = Map Text V'
type TEnv = Map Text S'
type TSub = Map TypeVar T'

type SynTable = Map Text ([Text], T')
-- State outside Parsec rolls type references back on failed alternatives.
-- Only editor checks request them.
type Parser a = StateT (Maybe [(Text, Span)]) (Parsec Void Text) a

data Param
    = ExplicitParam Text (Maybe T')   -- ^ 显式参数，可选类型标注 `(x :: T)`
    | ImplicitParam Text T' 
    deriving (Show, Eq)

data Pred 
    = Implicit T' 
    | NameImplicit Text T' 
    | AutoImplicit Text T'
    deriving (Show, Eq, Ord)

data S' = Scheme
    { sVars     :: Set TypeVar
    , sPreds    :: [Pred]
    , sType     :: T'
    , sDictCall :: Eff
    , sEffCs    :: [(Eff, Eff)]
    , sInitEff :: Eff
    } deriving (Show, Eq)

pattern Forall :: Set TypeVar -> [Pred] -> T' -> S'
pattern Forall vs ps ty <- Scheme vs ps ty _ _ _ where
    Forall vs ps ty = Scheme vs ps ty emptyEff [] emptyEff

pureFunc :: T' -> T' -> T'
pureFunc a = TFunc a emptyEff

emptyEff :: Eff
emptyEff = Eff S.empty S.empty

{-# COMPLETE Forall #-}

predType :: Pred -> T'
predType= \case
    Implicit t       -> t
    NameImplicit _ t -> t
    AutoImplicit _ t -> t

predName :: Pred -> Maybe Text
predName = \case
    Implicit       _ -> Nothing
    NameImplicit n _ -> Just n
    AutoImplicit n _ -> Just n

predSearchName :: Pred -> Maybe Text
predSearchName = \case
    NameImplicit n _ -> Just n
    _ -> Nothing

-- | 一个函数声明。第三个字段是可选的**类型签名**（`def f x :: T = ...`）：
-- 只做「检查」不做「假设」——签名里的箭头行按开放处理（见 DN-027），
-- 约束与 effect 仍由推断给出，最后校验签名变量确实被泛化。
data Decl = Def Text [Param] (Maybe T') E' deriving (Show, Eq)

data Statement 
    = StmtDef Decl
    | StmtImp Decl
    | StmtExpr E' 
    | StmtData DataDecl
    | StmtAbility DataDecl
    | StmtEff Text
    | StmtType Text [Text] T'
    | StmtInfix Text Fixity
    | StmtOperations EffDecl
    deriving (Show, Eq)

type Program = [Statement]
type Binding = (Text, E')
type BatchName = Text

data DataDecl = DataDecl
    { dName   :: Text
    , dParams :: [Text]
    , dCtors  :: [(Text, [T'])]
    , dFields :: Map Text (Text, Int)
    , dDerived :: Bool   -- ^ ability only: 为尾撇字段自动生成访问器（DN-036）
    } deriving (Show, Eq)

data EffDecl = EffDecl
    { edName       :: Text
    , edParams     :: [Text]
    , edOperations :: [(Text, T')]
    } deriving (Show, Eq)

data Session = Session
    { sTrace    :: Seq OutputEvent
    , sTEnv     :: TEnv
    , sEnv      :: Env
    , sNext     :: Counter
    , sBatch    :: BatchName
    , sDEnv     :: DEnv
    , sSyns     :: SynTable
    , sFixities :: FixTab
    , sFields   :: FieldTab
    , sImp      :: IFrame
    , sResume   :: (Int, Set Int)
    , sImports  :: Map Text ModuleRef
    , sModAlias :: Map FilePath Text
    -- | 裸名导入的别名表：裸名 → 限定名（`a` → `N.a`）。
    --   execBatch 做类型/构造子引用改写，:unimport 时按前缀精确撤回。
    , sBare     :: Map Text Text
    } deriving (Show, Eq)

data CtorInfo = CtorInfo
    { ciTvs  :: Set TypeVar
    , ciRes  :: T'
    , ciArgs :: [T']
    } deriving (Show, Eq)

data DEnv = DEnv
    { denvKinds :: Either TypeError (Map Text Kind)
    , denvCtors      :: Map Text CtorInfo
    , denvDatas      :: Map Text [Text]
    , denvAbilities  :: Set Text
    , denvEffs       :: Set Text
    , denvOperations :: Map Text EffDecl
    -- | data 名 → (字段名 → (构造子名, 参数下标))。类型检查期按 scrutinee 的
    -- 具体类型解析字段访问/更新（见 Infer.inferFieldAccess）。
    , denvFields     :: Map Text (Map Text (Text, Int))
    } deriving (Show, Eq)

data Tops = Tops 
    { tVals  :: Set Text
    , tTypes :: Set Text
    , tCtors :: Set Text
    } deriving (Show, Eq)

data Wanted = Wanted
    { wtdHole   :: HoleId
    , wtdType   :: T'
    , wtdScope  :: IEnv
    , wtdSpan   :: Maybe Span
    , wtdBind   :: Maybe Text
    , wtdName   :: Maybe Text
    , wtdSearch :: Maybe Text
    , wtdLit    :: Bool  -- ^ 数值字面量产生的字典需求（Int/Float 时直接走常量）
    } deriving (Show, Eq)

type IFrame  = [Text]
type IEnv    = [IFrame]

data ImportDecl = ImportDecl
    { importName        :: Maybe Text   -- ^ 按名字导入：模块名（可 dotted）；路径导入时为 Nothing
    , importPath        :: FilePath     -- ^ 按路径导入时的路径；名字导入时为 ""
    , importAlias       :: Text         -- ^ 限定名前缀（名字导入可省略，默认取模块名最后一段）
    , importSel         :: Maybe [Text] -- ^ 正选择：只导入这些（仍带前缀）
    , importHiding      :: Maybe [Text] -- ^ 排除：导入除这些之外的（仍带前缀；可用于隐藏 implicit）
    , importUnqualified :: Bool         -- ^ 裸名：正选择的名字额外以裸名可用（仅正选择时允许）
    } deriving (Show, Eq)

data ExportItem = ExportLocal Text | ExportFrom Text Text | ExportModule Text
    deriving (Show, Eq)

data ModuleRef = ModuleRef
    { mrAlias     :: Text
    , mrName      :: Text
    , mrCanonical :: FilePath
    , mrPath      :: FilePath
    , mrExports   :: ModuleExports
    , mrHash      :: Maybe Text
    , mrPublic    :: Map Text Text -- public spelling -> original qualified identity
    , mrOrigins   :: Map Text FilePath -- module and global operator provenance
    , mrImport    :: Maybe ImportDecl -- selection to restore on :reload
    } deriving (Show, Eq)

data ModuleExports = ModuleExports
    { meVals   :: Set Text
    , meTypes  :: Set Text
    , meCtors  :: Set Text
    , meEffs   :: Set Text
    , meOps    :: Set Text
    , meAbils  :: Set Text
    , meSyns   :: Set Text
    , meFields :: Set Text
    , meFix    :: Set Text
    , meImps   :: Set Text
    } deriving (Show, Eq)

opTable :: [(Text, Opr)]
opTable = 
    [ ("==", OCmp OpEq)
    , ("!=", OCmp OpNe)
    ]