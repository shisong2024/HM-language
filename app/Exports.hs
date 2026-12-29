{-# LANGUAGE OverloadedStrings #-}
module Exports (exportPlan, checkHeader, importView, aliasesOf, removeShared,
                originsOf, checkOrigins, publicName) where

import Control.Monad (foldM)
import qualified Data.Map as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Interp.Parser (dataDeclsOf, isOpName, moduleHeaderOf)
import Interp.Qualify (topsOf)
import Interp.Types

-- Public spellings are distinct from the declarations needed to type-check
-- their signatures. A reachable dependency is not an implicit re-export.
type Names = M.Map Text Text

publicName :: ModuleRef -> Text -> Text
publicName ref n = M.findWithDefault (mrName ref <> "." <> n) n (mrPublic ref)

aliasesOf :: [ModuleRef] -> Names
aliasesOf refs = M.unions [exact, blocked, prefixes]
  where
    first = M.fromListWith (flip const) [(mrAlias r,r) | r <- refs]
    prefixes = M.map mrName first
    exact = M.fromList [(a <> "." <> n, q) | (a,r) <- M.toList first,
                        (n,q) <- M.toList (mrPublic r), not (isOpName n)]
    -- The evaluator stores a single canonical binding. Its presence via
    -- another path must not make a hidden name visible or import its origin.
    forwarded = S.fromList [q | r <- refs, (n,q) <- M.toList (mrPublic r),
        not (isOpName n), q /= mrName r <> "." <> n]
    blocked = M.fromList [(path, path <> " (not imported)")
        | q <- S.toList forwarded
        , let (owner,suffix) = T.breakOnEnd "." q
        , path <- [q | T.count "." q == 1] <>
            [a <> "." <> suffix | (a,m) <- M.toList prefixes, m <> "." == owner]]

-- Keep track of which file defines each module and each global operator.
-- A diamond over the same file is fine, two files claiming that name are not.
originsOf :: FilePath -> Text -> [ModuleRef] -> ModuleExports -> M.Map Text FilePath
originsOf key name refs ex = M.insert name key (M.union modules operators)
  where
    deps = M.unions (map mrOrigins refs)
    owners = S.map (T.dropEnd 1 . fst . T.breakOnEnd ".")
        (S.unions [meVals ex, meTypes ex, meEffs ex, meSyns ex])
    modules = M.restrictKeys deps owners
    operators = M.fromSet (\op -> M.findWithDefault key op deps) (meFix ex)

checkOrigins :: [ModuleRef] -> Either Text ()
checkOrigins refs = () <$ foldM insert M.empty refs
  where
    insert seen ref =
        case M.keys (M.filter id (M.intersectionWith (/=) seen (mrOrigins ref))) of
            n:_ | isOpName n -> Left ("operator `" <> n <> "` is already defined in this session")
                | otherwise -> Left ("canonical module name `" <> n <> "` is provided by multiple files")
            [] -> Right (M.union seen (mrOrigins ref))

checkHeader :: FilePath -> Text -> Session -> Program -> Either Text ()
checkHeader file content s prs = do
    mh <- moduleHeaderOf file content
    case mh of
        Just (name,Just items) -> () <$ exportPlan name (Just items) prs (sDEnv s) (M.elems (sImports s))
        _ -> Right ()

-- Resolve export lists before evaluating any top-level expressions.
exportPlan :: Text -> Maybe [ExportItem] -> Program -> DEnv -> [ModuleRef] -> Either Text Names
exportPlan name specs prs denv refs = case specs of
    Nothing -> Right own
    Just items -> foldM add M.empty items
  where
    tops = topsOf prs
    qualify n = if isOpName n then n else name <> "." <> n
    own = M.fromSet qualify (S.unions [tVals tops, tTypes tops, tCtors tops,
        S.fromList ([edName d | StmtOperations d <- prs] <> [e | StmtEff e <- prs]
            <> [n | StmtDef (Def n _ _ _) <- prs] <> [n | StmtImp (Def n _ _ _) <- prs])])
    bundles = M.fromListWith (<>)
        ([(dName d, map fst (dCtors d)) | d <- dataDeclsOf prs] <>
         [(edName d, map fst (edOperations d)) | StmtOperations d <- prs])
    local n = case M.lookup n own of
        Nothing -> Left ("module export list names `" <> n
            <> "`, but it is neither defined in this module nor reachable through its exports")
        Just _ -> Right (M.restrictKeys own (S.fromList (n : M.findWithDefault [] n bundles)))
    source alias = case [r | r <- refs, mrAlias r == alias] of
        r:_ -> Right (mrPublic r)
        [] -> Left ("unknown module alias `" <> alias <> "` in export list of `" <> name <> "`")
    forward alias n = do
        names <- source alias
        q <- maybe (Left ("cannot re-export `" <> alias <> "." <> n
                    <> "`: name is not visible through this import")) Right (M.lookup n names)
        let ctors = M.findWithDefault [] q (denvDatas denv)
            ops = maybe [] (map fst . edOperations) (M.lookup q (denvOperations denv))
            keep = S.fromList (q : ctors <> ops)
        return (M.filter (`S.member` keep) names)
    add acc item = do
        extra <- case item of
            ExportLocal n -> local n
            ExportModule a -> source a
            ExportFrom a n -> forward a n
        case [(k,x,y) | (k,(x,y)) <- M.toList (M.intersectionWith (,) acc extra), x /= y] of
            (k,x,y):_ -> Left ("conflicting exports for `" <> k <> "` in `" <> name
                                <> "`: " <> x <> " and " <> y)
            [] -> Right (M.union acc extra)

-- A positive selection still imports implicit candidates for local search.
-- Only the names actually selected can be forwarded by 'module A'.
importView :: ImportDecl -> ModuleRef -> ModuleRef
importView d ref = ref { mrImport = Just d, mrPublic = names, mrExports = selected
    , mrOrigins = M.filterWithKey (\n _ -> not (isOpName n) || S.member n (meFix selected)) (mrOrigins ref) }
  where
    ex = mrExports ref
    names = case importSel d of
        Just ns -> M.restrictKeys (mrPublic ref) (S.fromList ns)
        Nothing -> M.withoutKeys (mrPublic ref) (S.fromList hidden)
    hidden = maybe [] id (importHiding d)
    removed = S.fromList (map (publicName ref) hidden)
    values = case importSel d of
        Just _ -> S.intersection (meVals ex) (S.fromList (M.elems names) <> meImps ex)
        Nothing -> meVals ex S.\\ removed
    selected = ex { meVals = values, meImps = meImps ex S.\\ removed,
                    meFix = S.intersection values (meFix ex) }

-- :unimport removes only the final reference to each canonical binding.
removeShared :: ModuleExports -> [ModuleRef] -> ModuleExports
removeShared ex refs = ModuleExports
    (remaining meVals) (remaining meTypes) (remaining meCtors) (remaining meEffs)
    (remaining meOps) (remaining meAbils) (remaining meSyns) (remaining meFields)
    (remaining meFix) (remaining meImps)
  where
    remaining f = f ex S.\\ S.unions (map (f . mrExports) refs)
