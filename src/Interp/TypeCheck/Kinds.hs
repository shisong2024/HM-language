{-# LANGUAGE OverloadedStrings, FlexibleContexts #-}
module Interp.TypeCheck.Kinds (inferKinds, checkKinds, kindOf, synonymKind) where

import Control.Monad (foldM, forM, forM_, replicateM)
import Control.Monad.State.Strict
import Control.Monad.Except (catchError)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Interp.Types

type KEnv = M.Map Text Kind
type Scope = M.Map TypeVar Kind
type Sub = M.Map Int Kind
type K = StateT (Int, Sub) (Either TypeError)

new :: K Kind
new = do
    (i,s) <- get
    put (i+1,s)
    pure (KVar i)

resolve :: Sub -> Kind -> Kind
resolve s k@(KVar i) = maybe k (resolve s) (M.lookup i s)
resolve s (KArr a b) = KArr (resolve s a) (resolve s b)
resolve _ Star = Star

render :: Kind -> Text
render Star = "Type"
render (KVar _) = "_"
render (KArr a b) = "(" <> render a <> " -> " <> render b <> ")"

equate :: Kind -> Kind -> K ()
equate x y = do
    (_,s) <- get
    case (resolve s x, resolve s y) of
        (a,b) | a == b -> pure ()
        (KArr a b,KArr c d) -> equate a c >> equate b d
        (KVar i,k) -> bind i k
        (k,KVar i) -> bind i k
        (a,b) -> bad ("incompatible kinds " <> render a <> " and " <> render b)
  where
    bad msg = lift (Left (KindError msg))
    bind i k | occurs i k = bad "infinite kind"
             | otherwise = modify' (\(j,s) -> (j,M.insert i k s))
    occurs i (KVar j) = i == j
    occurs i (KArr a b) = occurs i a || occurs i b
    occurs _ Star = False

-- All occurrences of one annotation variable share a kind. Method-local
-- variables use a new scope per field, declaration parameters share a scope.
infer :: KEnv -> T' -> StateT Scope K Kind
infer names = go
  where
    proper t = go t >>= lift . equate Star
    go (TVar i) = do
        scope <- get
        case M.lookup i scope of
            Just k -> pure k
            Nothing -> do
                k <- lift new
                put (M.insert i k scope)
                pure k
    go (TCon n as) = do
        k <- case M.lookup n names of
            Just k -> pure k
            Nothing | n == "List" -> pure (KArr Star Star)
                    | "$method@" `T.isPrefixOf` n || "$handlerRigid" `T.isPrefixOf` n -> pure Star
                    | otherwise -> lift (lift (Left (UnknownTypeCtor n)))
        foldM (step n) k as
    go (TApp h a) = go h >>= (\k -> step "type application" k a)
    go (TFunc a e b) = do
        mapM_ proper (concat (concat (M.elems (effParams e))))
        proper a >> proper b >> pure Star
    go (TTuple ts) = mapM_ proper ts >> pure Star
    go (TList t) = proper t >> pure Star
    go _ = pure Star
    step name k a = do
        ka <- go a
        r <- lift new
        (_,sub) <- lift get
        lift $ catchError (equate k (KArr ka r)) $ \err ->
            lift $ Left $ case (err,resolve sub k) of
                (KindError msg,KArr expected _) ->
                    KindError (name <> " expects an argument of kind " <> render expected
                        <> ", got " <> render (resolve sub ka) <> ". " <> msg)
                (KindError msg,Star) -> KindError (name <> " is already fully applied. " <> msg)
                _ -> err
        pure r

kindOf :: DEnv -> T' -> Either TypeError Kind
kindOf denv t = do
    names <- denvKinds denv
    (k,(_,s)) <- runStateT (evalStateT (infer names t) M.empty) (0,M.empty)
    pure (resolve s k)

-- Synonym parameters can themselves be type constructors. Infer their
-- kinds from the expanded RHS instead of assuming Type from the arity.
synonymKind :: DEnv -> Int -> T' -> Either TypeError Kind
synonymKind denv arity rhs = do
    names <- denvKinds denv
    flip evalStateT (0,M.empty) $ do
        params <- replicateM arity new
        result <- evalStateT (infer names rhs) (M.fromList (zip [0..] params))
        (_,s) <- get
        pure (closeKind (resolve s (foldr KArr result params)))

checkKinds :: KEnv -> [T'] -> Either TypeError ()
checkKinds names ts = evalStateT (evalStateT checks M.empty) (0,M.empty)
  where checks = forM_ ts $ \t -> infer names t >>= lift . equate Star

-- Allocate all heads before visiting bodies, including mutually recursive ADTs.
inferKinds :: KEnv -> M.Map Text [Text] -> M.Map Text CtorInfo -> Either TypeError KEnv
inferKinds old datas ctors = flip evalStateT (0,M.empty) $ do
    params <- forM datas $ \cs -> case [as | c <- cs, Just ci <- [M.lookup c ctors],
                                            TCon _ as <- [ciRes ci]] of
        as:_ -> replicateM (length as) new
        [] -> pure []
    let heads = M.map (foldr KArr Star) params
        names = M.union heads old
    forM_ (M.toList datas) $ \(n,cs) -> do
        let scope = M.fromList (zip [0..] (params M.! n))
        forM_ [t | c <- cs, Just ci <- [M.lookup c ctors], t <- ciArgs ci] $ \t ->
            evalStateT (infer names t) scope >>= equate Star
    (_,s) <- get
    pure (M.union (M.map (closeKind . resolve s) heads) old)

closeKind :: Kind -> Kind
closeKind (KArr a b) = KArr (closeKind a) (closeKind b)
closeKind _ = Star
