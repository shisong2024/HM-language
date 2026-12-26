{-# LANGUAGE LambdaCase, OverloadedStrings, TupleSections #-}

module Interp.Synonym where

import Interp.Types

import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.Text as T

import Control.Monad (foldM)
import Data.Text (Text)

expandProgram :: SynTable -> Program -> Either Text (SynTable, Program)
expandProgram tab0 prs = do
    tab <- foldM addSyn tab0 prs
    prs' <- mapM (expandStmt tab) prs
    return (tab, prs')
    where
        addSyn :: SynTable -> Statement -> Either Text SynTable
        addSyn tab = \case
            StmtType n ps t -> Right (M.insert n (ps, t) tab)
            _               -> Right tab

expandStmt :: SynTable -> Statement -> Either Text Statement
expandStmt tab = \case
    StmtDef d -> StmtDef <$> expandDecl tab d
    StmtExpr e           -> StmtExpr <$> expandE tab e
    StmtData d           -> do
        cs <- mapM (\(c, as) -> (,) c <$> mapM (expandT tab) as) (dCtors d)
        return $ StmtData d { dCtors = cs }
    StmtAbility d        -> do
        cs <- mapM (\(c, as) -> (,) c <$> mapM (expandT tab) as) (dCtors d)
        return $ StmtAbility d { dCtors = cs }
    StmtEff n            -> Right (StmtEff n)
    StmtType n ps t      -> StmtType n ps <$> expandT tab t
    StmtInfix n fx       -> Right (StmtInfix n fx)
    StmtImp d -> StmtImp <$> expandDecl tab d
    StmtOperations d -> do
        ops <- mapM (\(n, t) -> (,) n <$> expandT tab t) (edOperations d)
        return (StmtOperations d { edOperations = ops })

expandDecl :: SynTable -> Decl -> Either Text Decl
expandDecl tab (Def n ps sg body) =
    Def n <$> mapM expandParam ps <*> traverse (expandT tab) sg <*> expandE tab body
    where
        expandParam = \case
            ExplicitParam x mty -> ExplicitParam x <$> mapM (expandT tab) mty
            ImplicitParam x ty -> ImplicitParam x <$> expandT tab ty

expandE :: SynTable -> E' -> Either Text E'
expandE tab = \case
    Impossible m -> Right (Impossible m)
    ILit i -> Right (ILit i)
    FLit d n den -> Right (FLit d n den)
    NLit sc i -> Right (NLit sc i)
    RLit sc d n den -> Right (RLit sc d n den)
    BLit b -> Right (BLit b)
    SLit s -> Right (SLit s)
    Var n -> Right (Var n)
    ListLit es -> ListLit <$> mapM (expandE tab) es
    TupleLit es -> TupleLit <$> mapM (expandE tab) es
    Let n u v -> Let n <$> expandE tab u <*> expandE tab v
    StrictLet n u v -> StrictLet n <$> expandE tab u <*> expandE tab v
    DictCall h as ds -> DictCall <$> expandE tab h <*> mapM (expandE tab) as
        <*> mapM (\d -> expandE tab (daExpr d) >>= \e -> return d { daExpr = e }) ds
    If b u v -> If <$> expandE tab b <*> expandE tab u <*> expandE tab v
    BOpr o u v -> BOpr o <$> expandE tab u <*> expandE tab v
    Lambda n b -> Lambda n <$> expandE tab b
    App u v -> App <$> expandE tab u <*> expandE tab v
    Match s as -> Match <$> expandE tab s
        <*> mapM (\(p, b) -> (,) p <$> expandE tab b) as
    AnnT e ty -> AnnT <$> expandE tab e <*> expandT tab ty
    At sp e -> At sp <$> expandE tab e
    ImpHole h -> Right $ ImpHole h
    Handle b n ts r rb os -> Handle <$> expandE tab b <*> pure n <*> mapM (expandT tab) ts <*> pure r
        <*> expandE tab rb <*> mapM (\(o,x,k,e) -> (o,x,k,) <$> expandE tab e) os

expandT :: SynTable -> T' -> Either Text T'
expandT tab = go S.empty
    where
        go :: S.Set Text -> T' -> Either Text T'
        go seen = \case
            TInt      -> Right TInt
            TBool     -> Right TBool
            TString   -> Right TString
            TFloat    -> Right TFloat
            TVar i    -> Right (TVar i)
            TList t   -> TList <$> go seen t
            TTuple ts -> TTuple <$> mapM (go seen) ts
            TFunc a e b -> do
                args <- mapM (mapM (mapM (go seen))) (effParams e)
                TFunc <$> go seen a <*> pure (e { effParams = args }) <*> go seen b 
            TApp h t -> typeApp <$> go seen h <*> go seen t
            TCon n args -> case M.lookup n tab of
                Nothing -> TCon n <$> mapM (go seen) args
                Just (ps, rhs)
                    | n `S.member` seen -> Left $
                        "cyclic type synonym: " <> n <> " is defined in terms of itself."
                    | length ps /= length args -> Left $
                        "Type synonym " <> n <> " expects " <> tshow (length ps)
                        <> " argument(s) but got " <> tshow (length args) <> "."
                    | otherwise -> do
                        as <- mapM (go seen) args
                        go (S.insert n seen) (subst (M.fromList (zip [0 :: TypeVar ..] as)) rhs)

subst :: M.Map TypeVar T' -> T' -> T'
subst m = \case
    TInt      -> TInt
    TBool     -> TBool
    TString   -> TString
    TFloat    -> TFloat
    TVar i    -> M.findWithDefault (TVar i) i m
    TList t   -> TList (subst m t)
    TTuple ts -> TTuple (map (subst m) ts)
    TFunc a e b -> TFunc (subst m a) (e { effParams = M.map (map (map (subst m))) (effParams e) }) (subst m b)
    TApp h t -> typeApp (subst m h) (subst m t)
    TCon n as -> TCon n (map (subst m) as)

tshow :: Show a => a -> Text
tshow = T.pack . show
