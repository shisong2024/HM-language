{-# LANGUAGE LambdaCase, OverloadedStrings #-}

module Interp.Qualify where

import Interp.Types
import Interp.Eval
import Interp.Parser (dataDeclsOf, isOpName)

import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.Text as T

import Data.Text (Text)
import Data.Bifunctor (Bifunctor(first))
import Text.Megaparsec (SourcePos (sourceLine, sourceColumn), unPos)

topsOf :: Program -> Tops
topsOf prs = Tops
    { tVals  = S.fromList ([n | stmt <- prs, Def n _ _ <- case stmt of StmtDef d -> [d]; StmtImp d -> [d]; _ -> [], not (isOpName n)]
        <> [n | StmtOperations d <- prs, (n, _) <- edOperations d])
    , tTypes = S.fromList (map dName (dataDeclsOf prs) ++ [n | StmtType n _ _ <- prs])
    , tCtors = S.fromList [c | d <- dataDeclsOf prs, (c, _) <- dCtors d]
    }

qualifyProgram :: Text -> Program -> Program
qualifyProgram a prs = map (stmt (topsOf prs)) prs
    where
        effs :: S.Set Text
        effs = S.fromList ([n | StmtEff n <- prs] <> [edName d | StmtOperations d <- prs])

        qual :: S.Set Text -> Text -> Text
        qual s n = if n `S.member` s then a <> "." <> n else n

        stmt :: Tops -> Statement -> Statement
        stmt t = \case
            StmtDef d -> StmtDef (decl t d)
            StmtExpr e -> StmtExpr (expr t S.empty e)
            StmtData d -> StmtData (dataDecl t d)
            StmtAbility d -> StmtAbility (dataDecl t d)
            StmtEff n -> StmtEff (if n `elem` ["Console", "FileIO"] then n else qual effs n)
            StmtOperations d -> StmtOperations d 
                { edName = if edName d `elem` ["Console", "FileIO"] then edName d else qual effs (edName d)
                , edOperations = [(qual (tVals t) o, typ t ty) | (o, ty) <- edOperations d]
                }
            StmtType n ps ty -> StmtType (qual (tTypes t) n) ps (typ t ty)
            StmtInfix n fx -> StmtInfix n fx
            StmtImp d -> StmtImp (decl t d)

        dataDecl :: Tops -> DataDecl -> DataDecl
        dataDecl t d = d
            { dName  = qual (tTypes t) (dName d)
            , dCtors = [(qual (tCtors t) c, map (typ t) as) | (c, as) <- dCtors d]
            , dFields = M.map (first (qual (tCtors t))) (dFields d)
            }

        decl :: Tops -> Decl -> Decl
        decl t (Def n ps body) = Def (qual (tVals t) n) (map (param t) ps) 
            (expr t (S.fromList (map paramName ps)) body)
        
        param :: Tops -> Param -> Param
        param t = \case
            ExplicitParam n mty -> ExplicitParam n (fmap (typ t) mty)
            ImplicitParam n ty -> ImplicitParam n (typ t ty)

        expr :: Tops -> S.Set Text -> E' -> E'
        expr t bs = \case
            Var n -> Var (if n `S.member` bs then n else qual (S.union (tVals t) (tCtors t)) n)
            ILit i -> ILit i
            FLit d -> FLit d
            BLit b -> BLit b
            SLit s -> SLit s
            ListLit es -> ListLit (map (expr t bs) es)
            TupleLit es -> TupleLit (map (expr t bs) es)
            Let n u v -> Let n (expr t bs u) (expr t (S.insert n bs) v)
            StrictLet n u v -> StrictLet n (expr t bs u) (expr t (S.insert n bs) v)
            DictCall h as ds -> DictCall (expr t bs h) (map (expr t bs) as)
                [d { daExpr = expr t bs (daExpr d) } | d <- ds]
            If b u v -> If (expr t bs b) (expr t bs u) (expr t bs v)
            BOpr o u v -> BOpr o (expr t bs u) (expr t bs v)
            Lambda n b -> Lambda n (expr t (S.insert n bs) b)
            App u v -> App (expr t bs u) (expr t bs v)
            Match s as -> Match (expr t bs s) 
                [(pat t p, expr t (S.union bs (S.fromList (patVarsList p))) b) | (p, b) <- as]
            AnnT e ty -> AnnT (expr t bs e) (typ t ty)
            At sp e -> At sp (expr t bs e)
            ImpHole h -> ImpHole h
            Handle b n ts r rb os -> Handle (expr t bs b) (if n `elem` ["Console","FileIO"] then n else qual effs n)
                (map (typ t) ts) r (expr t (S.insert r bs) rb)
                [(qual (operationNames n) o,x,k,expr t (S.insert x (S.insert k bs)) e) | (o,x,k,e) <- os]
        
        operationNames :: Text -> S.Set Text
        operationNames n = S.fromList [o | StmtOperations d <- prs, edName d == n, (o, _) <- edOperations d]

        pat :: Tops -> P' -> P'
        pat t = \case
            PCtor n ps -> PCtor (qual (tCtors t) n) (map (pat t) ps)
            PCons u v  -> PCons (pat t u) (pat t v)
            PTuple ps  -> PTuple (map (pat t) ps)
            PVar n     -> PVar n
            PWild      -> PWild
            PInt n     -> PInt n
            PBool b    -> PBool b
            PStr s     -> PStr s
            PNil       -> PNil

        typ :: Tops -> T' -> T'
        typ t = \case
            TCon n ts -> TCon (qual (tTypes t) n) (map (typ t) ts)
            TList u   -> TList (typ t u)
            TTuple ts -> TTuple (map (typ t) ts)
            TFunc u e v -> 
                TFunc (typ t u) (e 
                    { effLabs = S.map (\n -> if n == "Console" then n else qual effs n) (effLabs e)
                    , effParams = M.fromList [(qual effs n,map (map (typ t)) args) | (n,args) <- M.toList (effParams e)]
                    }) (typ t v)
            TInt      -> TInt
            TBool     -> TBool
            TString   -> TString
            TFloat    -> TFloat
            TVar i    -> TVar i

-- | 裸名引用改写：`import ... unqualified` 选中的构造子/类型/同义词在使用处
-- 换成限定名（`T` → `Alias.T`）。只改类型位置（TCon）与构造子位置（PCtor）：
-- 值名由会话 env 的裸名条目解析，无需改写，也避免碰绑定变量。
renameTypeRefs :: M.Map Text Text -> Program -> Program
renameTypeRefs m = map (renameTypeRefStmt m)

renameTypeRefStmt :: M.Map Text Text -> Statement -> Statement
renameTypeRefStmt m = stmt
    where
        rn :: Text -> Text
        rn n = M.findWithDefault n n m

        stmt :: Statement -> Statement
        stmt = \case
            StmtDef d -> StmtDef (decl d)
            StmtImp d -> StmtImp (decl d)
            StmtExpr e -> StmtExpr (expr e)
            StmtData d -> StmtData (dataDecl d)
            StmtAbility d -> StmtAbility (dataDecl d)
            StmtType n ps ty -> StmtType n ps (typ ty)
            StmtEff n -> StmtEff n
            StmtOperations d -> StmtOperations d
                { edOperations = [(o, typ ty) | (o, ty) <- edOperations d] }
            StmtInfix n fx -> StmtInfix n fx

        decl :: Decl -> Decl
        decl (Def n ps b) = Def n (map param ps) (expr b)

        param :: Param -> Param
        param = \case
            ExplicitParam n mty -> ExplicitParam n (fmap typ mty)
            ImplicitParam n ty -> ImplicitParam n (typ ty)

        dataDecl :: DataDecl -> DataDecl
        dataDecl d = d
            { dCtors = [(c, map typ as) | (c, as) <- dCtors d] }

        expr :: E' -> E'
        expr = \case
            Var n -> Var n
            ILit i -> ILit i
            FLit d -> FLit d
            BLit b -> BLit b
            SLit s -> SLit s
            ListLit es -> ListLit (map expr es)
            TupleLit es -> TupleLit (map expr es)
            Let n u v -> Let n (expr u) (expr v)
            StrictLet n u v -> StrictLet n (expr u) (expr v)
            DictCall h as ds -> DictCall (expr h) (map expr as)
                [da { daExpr = expr (daExpr da) } | da <- ds]
            If b u v -> If (expr b) (expr u) (expr v)
            BOpr o u v -> BOpr o (expr u) (expr v)
            Lambda n b -> Lambda n (expr b)
            App u v -> App (expr u) (expr v)
            Match s as -> Match (expr s) [(pat p, expr b) | (p, b) <- as]
            AnnT e ty -> AnnT (expr e) (typ ty)
            At sp e -> At sp (expr e)
            ImpHole h -> ImpHole h
            Handle b n ts r rb os -> Handle (expr b) n (map typ ts) r (expr rb)
                [(o, x, k, expr e) | (o, x, k, e) <- os]

        pat :: P' -> P'
        pat = \case
            PCtor n ps -> PCtor (rn n) (map pat ps)
            PCons u v -> PCons (pat u) (pat v)
            PTuple ps -> PTuple (map pat ps)
            PVar n -> PVar n
            PWild -> PWild
            PInt n -> PInt n
            PBool b -> PBool b
            PStr s -> PStr s
            PNil -> PNil

        typ :: T' -> T'
        typ = \case
            TCon n ts -> TCon (rn n) (map typ ts)
            TList u -> TList (typ u)
            TTuple ts -> TTuple (map typ ts)
            TFunc u e v -> TFunc (typ u) e { effParams = M.map (map (map typ)) (effParams e) } (typ v)
            TInt -> TInt
            TBool -> TBool
            TString -> TString
            TFloat -> TFloat
            TVar i -> TVar i

-- | 导入别名解析：把源码里的 `别名.x` 改写成模块规范名 `Data.Table.x`。
--   只改写「单段别名 + 单段名字」的形式，已经是规范名的引用（含多个点）不动。
--   覆盖值、构造子、类型与 effect 标签，使类型身份与运行期构造子名都落在规范名上。
resolveAliases :: M.Map Text Text -> Program -> Program
resolveAliases am = map (resolveAliasStmt am)

resolveAliasStmt :: M.Map Text Text -> Statement -> Statement
resolveAliasStmt am = stmt
  where
    rn :: Text -> Text
    rn n = case T.breakOn "." n of
        (pre, rest)
            | not (T.null rest)
            , T.count "." rest == 1
            , Just canon <- M.lookup pre am -> canon <> rest
        _ -> n

    stmt :: Statement -> Statement
    stmt = \case
        StmtDef d -> StmtDef (decl d)
        StmtImp d -> StmtImp (decl d)
        StmtExpr e -> StmtExpr (expr e)
        StmtData d -> StmtData (dataDecl d)
        StmtAbility d -> StmtAbility (dataDecl d)
        StmtType n ps ty -> StmtType n ps (typ ty)
        StmtEff n -> StmtEff n
        StmtOperations d -> StmtOperations d
            { edOperations = [(o, typ ty) | (o, ty) <- edOperations d] }
        StmtInfix n fx -> StmtInfix n fx

    decl :: Decl -> Decl
    decl (Def n ps b) = Def n (map param ps) (expr b)

    param :: Param -> Param
    param = \case
        ExplicitParam n mty -> ExplicitParam n (fmap typ mty)
        ImplicitParam n ty -> ImplicitParam n (typ ty)

    dataDecl :: DataDecl -> DataDecl
    dataDecl d = d { dCtors = [(c, map typ as) | (c, as) <- dCtors d] }

    expr :: E' -> E'
    expr = \case
        Var n -> Var (rn n)
        ILit i -> ILit i
        FLit d -> FLit d
        BLit b -> BLit b
        SLit s -> SLit s
        ListLit es -> ListLit (map expr es)
        TupleLit es -> TupleLit (map expr es)
        Let n u v -> Let n (expr u) (expr v)
        StrictLet n u v -> StrictLet n (expr u) (expr v)
        DictCall h as ds -> DictCall (expr h) (map expr as)
            [da { daExpr = expr (daExpr da) } | da <- ds]
        If b u v -> If (expr b) (expr u) (expr v)
        BOpr o u v -> BOpr o (expr u) (expr v)
        Lambda n b -> Lambda n (expr b)
        App u v -> App (expr u) (expr v)
        Match s as -> Match (expr s) [(pat p, expr b) | (p, b) <- as]
        AnnT e ty -> AnnT (expr e) (typ ty)
        At sp e -> At sp (expr e)
        ImpHole h -> ImpHole h
        Handle b n ts r rb os -> Handle (expr b) (rn n) (map typ ts) r (expr rb)
            [(o, x, k, expr e) | (o, x, k, e) <- os]

    pat :: P' -> P'
    pat = \case
        PCtor n ps -> PCtor (rn n) (map pat ps)
        PCons u v -> PCons (pat u) (pat v)
        PTuple ps -> PTuple (map pat ps)
        PVar n -> PVar n
        PWild -> PWild
        PInt n -> PInt n
        PBool b -> PBool b
        PStr s -> PStr s
        PNil -> PNil

    typ :: T' -> T'
    typ = \case
        TCon n ts -> TCon (rn n) (map typ ts)
        TList u -> TList (typ u)
        TTuple ts -> TTuple (map typ ts)
        TFunc u e v -> TFunc (typ u) (eff e) (typ v)
        TInt -> TInt
        TBool -> TBool
        TString -> TString
        TFloat -> TFloat
        TVar i -> TVar i

    eff :: Eff -> Eff
    eff e = e
        { effLabs = S.map rn (effLabs e)
        , effParams = M.fromList
            [(rn k, map (map typ) v) | (k, v) <- M.toList (effParams e)]
        , effExclusions = M.map (S.map rn) (effExclusions e)
        }

-- | 数值字面量定稿：按 span 的最终类型把整数字面量改写成 Float 字面量。
--   类型检查后调用（span 类型表来自检查器）；没有 span 的字面量保持原样。
floatifyLiterals :: M.Map (Int, Int, Int, Int) T' -> Program -> Program
floatifyLiterals tab = map stmt
  where
    isFloatAt (Span s e) =
        let (sl, sc) = (unPos (sourceLine s), unPos (sourceColumn s))
            (el, ec) = (unPos (sourceLine e), unPos (sourceColumn e))
        in case M.lookup (sl, sc, el, ec) tab of
            Just TFloat -> True
            _           -> False

    atExpr sp e = case e of
        ILit n | isFloatAt sp -> FLit (fromIntegral n)
        At sp' inner -> At sp' (atExpr sp' inner)
        _            -> expr e

    stmt = \case
        StmtDef d -> StmtDef (decl d)
        StmtImp d -> StmtImp (decl d)
        StmtExpr e -> StmtExpr (expr e)
        StmtData d -> StmtData d
        StmtAbility d -> StmtAbility d
        StmtType n ps ty -> StmtType n ps ty
        StmtEff n -> StmtEff n
        StmtOperations d -> StmtOperations d
        StmtInfix n fx -> StmtInfix n fx

    decl (Def n ps b) = Def n ps (expr b)

    expr = \case
        ILit i -> ILit i
        FLit d -> FLit d
        BLit b -> BLit b
        SLit s -> SLit s
        Var n -> Var n
        ListLit es -> ListLit (map expr es)
        TupleLit es -> TupleLit (map expr es)
        Let n u v -> Let n (expr u) (expr v)
        StrictLet n u v -> StrictLet n (expr u) (expr v)
        DictCall h as ds -> DictCall (expr h) (map expr as)
            [da { daExpr = expr (daExpr da) } | da <- ds]
        If b u v -> If (expr b) (expr u) (expr v)
        BOpr o u v -> BOpr o (expr u) (expr v)
        Lambda n b -> Lambda n (expr b)
        App u v -> App (expr u) (expr v)
        Match s as -> Match (expr s) [(p, expr b) | (p, b) <- as]
        AnnT e ty -> AnnT (expr e) ty
        At sp e -> At sp (atExpr sp e)
        ImpHole h -> ImpHole h
        Handle b n ts r rb os -> Handle (expr b) n ts r (expr rb)
            [(o, x, k, expr e) | (o, x, k, e) <- os]
