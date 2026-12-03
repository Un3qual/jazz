{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE TupleSections #-}

-- | Declaration-local kind inference. Solved metadata never contains variables.
module Jazz.Compiler.KindInference
  ( DataKindDeclaration,
    KindFailure (..),
    inferDataKinds,
    inferSignatureKinds,
  )
where

import Control.Applicative ((<|>))
import Control.DeepSeq (NFData)
import Control.Monad (foldM, replicateM, zipWithM_)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, evalStateT, get, mapStateT, modify')
import Data.Bifoldable (bifoldMap)
import Data.Bifunctor (first, second)
import Data.Foldable (toList)
import Data.Graph (flattenSCC, stronglyConnComp)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Void (Void, absurd)
import GHC.Generics (Generic)
import Jazz.Compiler.Invariant (invariantFailure)
import Jazz.Compiler.Name (ResolvedName)
import Jazz.Compiler.TypeRepresentation (Kind (..), SemanticType (..))

newtype KindVariableId = KindVariableId Int
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

data KindFailure
  = IncompatibleKinds (Kind KindVariableId) (Kind KindVariableId)
  | InfiniteKind KindVariableId (Kind KindVariableId)
  | UnknownKindConstructor ResolvedName
  | UnboundKindVariable
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

type KindCheck = StateT (Int, IntMap (Kind KindVariableId)) (Either KindFailure)

freshKind :: KindCheck (Kind KindVariableId)
freshKind = do
  (next, _) <- get
  let !next' = next + 1
  modify' (\(_, substitution) -> (next', substitution))
  pure (KindVariable (KindVariableId next))

resolveKind :: Kind KindVariableId -> KindCheck (Kind KindVariableId)
resolveKind kind = case kind of
  TypeKind -> pure TypeKind
  FunctionKind argument result -> FunctionKind <$> resolveKind argument <*> resolveKind result
  KindVariable (KindVariableId variable) -> do
    (_, substitution) <- get
    maybe (pure kind) resolveKind (IntMap.lookup variable substitution)

-- Unification exposes one constructor; recursive pairs handle their children.
dereferenceKind :: Kind KindVariableId -> KindCheck (Kind KindVariableId)
dereferenceKind kind = case kind of
  KindVariable (KindVariableId variable) -> do
    (_, substitution) <- get
    maybe (pure kind) dereferenceKind (IntMap.lookup variable substitution)
  _ -> pure kind

unifyKinds :: Kind KindVariableId -> Kind KindVariableId -> KindCheck ()
unifyKinds left right = do
  resolvedLeft <- dereferenceKind left
  resolvedRight <- dereferenceKind right
  case (resolvedLeft, resolvedRight) of
    (TypeKind, TypeKind) -> pure ()
    (KindVariable leftVariable, KindVariable rightVariable)
      | leftVariable == rightVariable -> pure ()
    (KindVariable variable, replacement) -> bind variable replacement
    (replacement, KindVariable variable) -> bind variable replacement
    (FunctionKind leftArgument leftResult, FunctionKind rightArgument rightResult) ->
      unifyKinds leftArgument rightArgument >> unifyKinds leftResult rightResult
    _ -> do
      failure <- IncompatibleKinds <$> resolveKind resolvedLeft <*> resolveKind resolvedRight
      lift (Left failure)
  where
    bind variable@(KindVariableId index) replacement = do
      resolved <- resolveKind replacement
      if variable `elem` resolved
        then lift (Left (InfiniteKind variable resolved))
        else modify' (second (IntMap.insert index resolved))

fixedKind :: Kind KindVariableId -> KindCheck (Kind Void)
fixedKind kind = defaultKind <$> resolveKind kind
  where
    defaultKind TypeKind = TypeKind
    defaultKind (FunctionKind argument result) = FunctionKind (defaultKind argument) (defaultKind result)
    defaultKind KindVariable {} = TypeKind

typeKind ::
  (Ord variable) =>
  (nominal -> Either KindFailure (Kind KindVariableId)) ->
  Map variable (Kind KindVariableId) ->
  SemanticType nominal variable ->
  KindCheck (Kind KindVariableId)
typeKind constructors variables = infer
  where
    infer expression = case expression of
      SemanticVariable variable -> maybe (lift (Left UnboundKindVariable)) pure (Map.lookup variable variables)
      SemanticNamedConstructor name -> lift (constructors name)
      SemanticListConstructor -> pure (FunctionKind TypeKind TypeKind)
      SemanticApplication constructor argument -> do
        constructorKind <- infer constructor
        argumentKind <- infer argument
        resultKind <- freshKind
        unifyKinds constructorKind (FunctionKind argumentKind resultKind)
        pure resultKind
      SemanticFunction argument result -> complete argument >> complete result >> pure TypeKind
      SemanticTuple elements -> mapM_ complete elements >> pure TypeKind
      _ -> pure TypeKind
    complete expression = infer expression >>= unifyKinds TypeKind

inferSignatureKinds ::
  (Ord variable) =>
  (nominal -> Either KindFailure (Kind Void)) ->
  [(origin, (SemanticType nominal variable, Kind variable))] ->
  Either (origin, KindFailure) (Map variable (Kind Void))
inferSignatureKinds _ [] = Right Map.empty
inferSignatureKinds constructors requirements@((firstOrigin, _) : _) = flip evalStateT (0, IntMap.empty) $ do
  let requiredVariables = foldMap (\(_, (expression, expected)) -> toList expression <> toList expected) requirements
      allVariables = Set.fromList requiredVariables
  variables <- withOrigin firstOrigin $ traverse (const freshKind) (Map.fromSet (const ()) allVariables)
  let expectedKind TypeKind = pure TypeKind
      expectedKind (FunctionKind argument result) = FunctionKind <$> expectedKind argument <*> expectedKind result
      expectedKind (KindVariable variable) =
        maybe (lift (Left UnboundKindVariable)) pure (Map.lookup variable variables)
  mapM_
    ( \(origin, (expression, expected)) -> withOrigin origin $ do
        actual <- typeKind (\name -> fmap (fmap absurd) (constructors name)) variables expression
        expectedKind expected >>= unifyKinds actual
    )
    requirements
  withOrigin firstOrigin (traverse fixedKind variables)
  where
    withOrigin origin = mapStateT (first (origin,))

-- | Data name, ordered type parameters, and flattened constructor field types.
type DataKindDeclaration variable = (ResolvedName, [variable], [SemanticType ResolvedName variable])

-- Each SCC is solved and defaulted before its consumers, preserving the
-- declaration-local defaulting boundary. Failure publishes no partial kind map.
inferDataKinds ::
  (Ord variable) =>
  (ResolvedName -> Maybe (Kind Void)) ->
  [DataKindDeclaration variable] ->
  Either (ResolvedName, KindFailure) (Map ResolvedName [Kind Void])
inferDataKinds inherited declarations = foldM inferGroup Map.empty groups
  where
    groups =
      map flattenSCC $
        stronglyConnComp
          [declarationGraphNode declaration | declaration <- declarations]
    inferGroup known group =
      case inferDataGroup lookupKind group of
        Left failure -> Left (firstName group, failure)
        Right kinds -> Right (kinds <> known)
      where
        lookupKind name = (foldr FunctionKind TypeKind <$> Map.lookup name known) <|> inherited name
    firstName ((name, _, _) : _) = name
    firstName [] = invariantFailure "empty datatype SCC"

declarationGraphNode :: DataKindDeclaration variable -> (DataKindDeclaration variable, ResolvedName, [ResolvedName])
declarationGraphNode declaration@(name, _, fields) =
  (declaration, name, Set.toList (foldMap referencedConstructors fields))
  where
    referencedConstructors = bifoldMap Set.singleton (const Set.empty)

inferDataGroup ::
  (Ord variable) =>
  (ResolvedName -> Maybe (Kind Void)) ->
  [DataKindDeclaration variable] ->
  Either KindFailure (Map ResolvedName [Kind Void])
inferDataGroup existing declarations = flip evalStateT (0, IntMap.empty) $ do
  skeletons <- traverse (\(name, parameters, _) -> (,) name <$> replicateM (length parameters) freshKind) declarations
  let parametersByName = Map.fromList skeletons
      recursive = fmap (foldr FunctionKind TypeKind) parametersByName
      constructors name = Map.lookup name recursive <|> fmap (fmap absurd) (existing name)
  zipWithM_ (checkDeclaration constructors) (map snd skeletons) declarations
  traverse (traverse fixedKind) parametersByName
  where
    checkDeclaration constructors kinds (_, parameters, fields) = do
      let variables = Map.fromList (zip parameters kinds)
          constructorKind name = maybe (Left (UnknownKindConstructor name)) Right (constructors name)
      fieldKinds <- traverse (typeKind constructorKind variables) fields
      mapM_ (`unifyKinds` TypeKind) fieldKinds
