{-# LANGUAGE OverloadedStrings #-}

-- | Shared constructor sources, visibility, and on-demand checked-column domains.
module Jazz.Compiler.Validation.PatternCoverage.Constructors
  ( ConstructorDomain (..),
    ConstructorInventory,
    ConstructorShape (..),
    constructorDomain,
    constructorInventoryFromBindings,
    constructorShape,
    emptyConstructorInventory,
    withPatternConstructors,
  )
where

import qualified Data.IntMap.Strict as IntMap
import Data.List (find)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jazz.Compiler.Identity (Declaration (..), ResolvedReference)
import Jazz.Compiler.SemanticDeclarations
  ( ConstructorDefinition (..),
    NominalType,
    SchemeBinderId,
    instantiateDeclarationType,
    nominalConstructors,
    nominalParameters,
  )
import Jazz.Compiler.TypeInference.Types
  ( ExpressionType,
    TypeEnv,
  )
import Jazz.Compiler.TypeRepresentation (SemanticType (..))
import Jazz.Compiler.Validation.PatternCoverage.Pattern
  ( CoverageConstructor (..),
    NominalConstructor (..),
    coverageInvariant,
  )

-- | Immutable sources shared with inference. A checked column requests only
-- its outer constructor layer; recursive fields are instantiated on demand.
data ConstructorInventory = ConstructorInventory
  { constructorInventoryWitnesses :: Set.Set ResolvedReference,
    constructorInventoryAvailable :: Set.Set ResolvedReference
  }

emptyConstructorInventory :: ConstructorInventory
emptyConstructorInventory = ConstructorInventory Set.empty Set.empty

constructorInventoryFromBindings ::
  TypeEnv ->
  ConstructorInventory
constructorInventoryFromBindings environment =
  let available = Map.keysSet environment
   in ConstructorInventory available available

withPatternConstructors :: Set.Set ResolvedReference -> ConstructorInventory -> ConstructorInventory
withPatternConstructors references inventory = inventory {constructorInventoryWitnesses = references}

-- Checked applications supply exactly one argument per declaration parameter.
constructorParameterSubstitution ::
  [SchemeBinderId] ->
  [ExpressionType] ->
  IntMap.IntMap ExpressionType
constructorParameterSubstitution parameters actualArguments
  | length parameters == length actualArguments = IntMap.fromList (zip (map fromEnum parameters) actualArguments)
  | otherwise = coverageInvariant "datatype argument arity"

data ConstructorShape = ConstructorShape
  { shapeConstructor :: CoverageConstructor,
    -- The spine supplies arity without expanding any recursive child domain.
    shapeFieldDomains :: [ConstructorDomain]
  }

-- A nominal definition supplies the full finite universe, including hidden
-- constructors. The lazy flag governs witness visibility, not reachability.
data ConstructorDomain
  = FiniteDomain [ConstructorShape] Bool
  | OpenDomain

constructorDomain :: ConstructorInventory -> ExpressionType -> ConstructorDomain
constructorDomain inventory expressionType = case expressionType of
  SemanticBool ->
    FiniteDomain
      [ ConstructorShape (CoverageBool False) [],
        ConstructorShape (CoverageBool True) []
      ]
      True
  SemanticList elementType ->
    FiniteDomain
      [ ConstructorShape CoverageListNil [],
        ConstructorShape CoverageListCons (map (constructorDomain inventory) [elementType, expressionType])
      ]
      True
  SemanticTuple [] -> FiniteDomain [ConstructorShape CoverageUnit []] True
  SemanticTuple fields ->
    FiniteDomain [ConstructorShape (CoverageTuple (length fields)) (map (constructorDomain inventory) fields)] True
  SemanticData typeName actualTypeArguments -> dataConstructorDomain inventory typeName actualTypeArguments
  _ -> OpenDomain

dataConstructorDomain ::
  ConstructorInventory ->
  NominalType ->
  [ExpressionType] ->
  ConstructorDomain
dataConstructorDomain inventory nominal actualTypeArguments =
  let typeArguments = constructorParameterSubstitution (nominalParameters nominal) actualTypeArguments
      complete =
        all
          ( \definition ->
              Set.member
                (declarationReference (constructorDeclaration definition))
                (constructorInventoryAvailable inventory)
          )
          (nominalConstructors nominal)
      shapes =
        [ ConstructorShape
            ( CoverageData $
                NominalConstructor name (Set.member reference (constructorInventoryWitnesses inventory))
            )
            ( map
                (constructorDomain inventory . instantiateDeclarationType name typeArguments)
                (constructorFields definition)
            )
        | definition <- nominalConstructors nominal,
          let declaration = constructorDeclaration definition,
          let name = declarationName declaration,
          let reference = declarationReference declaration
        ]
   in typeArguments `seq` FiniteDomain shapes complete

constructorShape ::
  ConstructorDomain ->
  CoverageConstructor ->
  ConstructorShape
constructorShape domain constructor =
  case constructor of
    -- Pattern checking already established compatibility. Literal patterns have
    -- no fields, even if a rejected body prevented their integer variable from
    -- reaching the component's defaulting boundary.
    CoverageLiteral _ -> ConstructorShape constructor []
    _ -> case domain of
      FiniteDomain shapes _ -> requiredShape shapes
      OpenDomain -> coverageInvariant "constructor in primitive open domain"
  where
    requiredShape shapes = case find ((== constructor) . shapeConstructor) shapes of
      Just shape -> shape
      Nothing -> coverageInvariant "constructor outside checked scrutinee domain"
