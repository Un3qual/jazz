{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Validated declaration templates, independent of a checker's solver state.
module Jazz.Compiler.SemanticDeclarations
  ( DeclarationEnvironment (..),
    ModuleEnvironment,
    DeclarationFacts,
    ClassMethodType (..),
    ClassDefinition (..),
    SuperclassRecipe,
    ConstructorArgumentType,
    ConstructorDefinition (..),
    constructorDefinitionName,
    NominalType,
    nominalName,
    nominalBinders,
    nominalConstructors,
    nominalParameters,
    nominalKind,
    linkNominalGroup,
    constructorScheme,
    ImplementationTemplate (..),
    implementationTarget,
    SchemeBinderId (..),
    SchemeVariable (..),
    IntegerLiteralRange (..),
    ScopeCapabilityFacts (..),
    SemanticBinding (..),
    SemanticScheme (..),
    SchemeBinder (..),
    monomorphicScheme,
    SchemeConstraint (..),
    schemeConstraintIdentity,
    normalizeConstraints,
    normalizedConstraintArguments,
    quantifiedScheme,
    abstractScheme,
    instantiateDeclarationType,
  )
where

import Control.DeepSeq (NFData (..))
import Data.Bifunctor (first)
import Data.Containers.ListUtils (nubOrdOn)
import qualified Data.IntMap.Strict as IntMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Void (Void)
import GHC.Generics (Generic)
import Jazz.Compiler.Diagnostics (SourceSpan)
import Jazz.Compiler.DictionaryRecipe (DictionaryRecipe)
import Jazz.Compiler.Identity
  ( CapabilityId,
    CapabilityMethodKey,
    Declaration (..),
    ImplId,
    ResolvedReference,
  )
import Jazz.Compiler.Invariant (invariantFailure)
import Jazz.Compiler.Name
  ( Identifier,
    ResolvedName,
  )
import Jazz.Compiler.TypeRepresentation
  ( Kind (..),
    SchemeBinderId (..),
    SemanticType (..),
    substituteSemanticVariables,
  )

-- Module interfaces contain closed bindings. Inference keeps its changing
-- value environment separate from the fixed type and capability indexes.
type ModuleEnvironment = DeclarationEnvironment (Map ResolvedReference (SemanticBinding Void))

type DeclarationFacts = DeclarationEnvironment ()

data DeclarationEnvironment values = DeclarationEnvironment
  { declarationValues :: values,
    declarationDataTypes :: Map ResolvedName NominalType,
    declarationCapabilities :: ScopeCapabilityFacts
  }
  deriving stock (Eq, Functor, Generic, Show)
  deriving anyclass (NFData)

instance (Semigroup values) => Semigroup (DeclarationEnvironment values) where
  left <> right =
    DeclarationEnvironment
      (declarationValues left <> declarationValues right)
      (declarationDataTypes left <> declarationDataTypes right)
      (declarationCapabilities left <> declarationCapabilities right)

instance (Monoid values) => Monoid (DeclarationEnvironment values) where
  mempty = DeclarationEnvironment mempty Map.empty mempty

-- | A checked method type with its class parameter explicitly bound.
-- Sealed invocation schemes carry the receiver constraint in slot zero.
data ClassMethodType = ClassMethodScheme
  { classMethodParameter :: SchemeBinderId,
    classMethodScheme :: SemanticScheme Void,
    classMethodHasDefault :: Bool
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

data ClassDefinition = ClassDefinition
  { classParameterKind :: Kind Void,
    classSuperclasses :: [CapabilityId],
    classMethods :: Map Identifier ClassMethodType
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

-- | Checked prerequisite positions and parent routes contain no inference types.
type SuperclassRecipe = DictionaryRecipe ImplId Int [Int]

-- | One checked instance declaration, shared by all of its methods.
data ImplementationTemplate = ImplementationTemplate
  { implementationIdentity :: ImplId,
    implementationSpan :: SourceSpan,
    implementationCapability :: CapabilityId,
    implementationScheme :: SemanticScheme Void,
    implementationSuperclasses :: Maybe [SuperclassRecipe]
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

implementationTarget :: ImplementationTemplate -> SemanticType NominalType (SchemeVariable Void)
implementationTarget = schemeResultType . implementationScheme

-- | Complete fields use only parameters bound by the enclosing declaration.
type ConstructorArgumentType = SemanticType NominalType SchemeBinderId

-- | One declaration owns the constructor's normalized payload. The value
-- environment, nominal definition and checked tree share this immutable record.
data ConstructorDefinition = ConstructorDefinition
  { constructorOwner :: NominalType,
    constructorDeclaration :: Declaration,
    constructorFields :: [ConstructorArgumentType]
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

constructorDefinitionName :: ConstructorDefinition -> ResolvedName
constructorDefinitionName = declarationName . constructorDeclaration

constructorScheme :: ConstructorDefinition -> SemanticScheme Void
constructorScheme definition = quantifiedScheme binders [] (foldr SemanticFunction result fields)
  where
    binders = nominalBinders (constructorOwner definition)
    result = SemanticData (constructorOwner definition) (map (SemanticVariable . schemeBinderVariable) binders)
    fields = constructorFields definition

-- Identity and finite payloads are completed by linkNominalGroup. The private
-- positional constructor prevents exported record updates from breaking that seal.
data NominalType
  = NominalType
      ResolvedName
      [SchemeBinder SchemeBinderId]
      [ConstructorDefinition]

nominalName :: NominalType -> ResolvedName
nominalName (NominalType name _ _) = name

nominalBinders :: NominalType -> [SchemeBinder SchemeBinderId]
nominalBinders (NominalType _ binders _) = binders

nominalConstructors :: NominalType -> [ConstructorDefinition]
nominalConstructors (NominalType _ _ constructors) = constructors

instance Eq NominalType where
  left == right = nominalName left == nominalName right

instance Ord NominalType where
  compare left right = compare (nominalName left) (nominalName right)

instance Show NominalType where
  showsPrec precedence = showsPrec precedence . nominalName

-- An edge forces identity/binders only. The factory materializes each local body
-- once, so recursive types terminate without retaining its temporary linking map.
instance NFData NominalType where
  rnf nominal = rnf (nominalName nominal) `seq` rnf (nominalBinders nominal)

nominalParameters :: NominalType -> [SchemeBinderId]
nominalParameters = map schemeBinderVariable . nominalBinders

nominalKind :: NominalType -> Kind Void
nominalKind = foldr (FunctionKind . schemeBinderKind) TypeKind . nominalBinders

-- All names, variables and kinds have been checked before tying this pure knot.
linkNominalGroup ::
  Map ResolvedName NominalType ->
  [ ( ResolvedName,
      [SchemeBinder SchemeBinderId],
      [(Declaration, [SemanticType ResolvedName SchemeBinderId])]
    )
  ] ->
  [NominalType]
linkNominalGroup imported declarations = materialized `seq` result
  where
    owned = Map.fromList [(name, build name binders members) | (name, binders, members) <- declarations]
    table = owned <> imported
    require name = case Map.lookup name table of
      Just nominal -> nominal
      Nothing -> invariantFailure ("validated nominal missing: " <> show name)
    build name binders members =
      NominalType
        name
        binders
        [ConstructorDefinition (require name) member (map (first require) fields) | (member, fields) <- members]
    materialized =
      foldr
        (\nominal rest -> rnf nominal `seq` rnf (nominalConstructors nominal) `seq` rest)
        ()
        owned
    result = [require name | (name, _, _) <- declarations]

instantiateDeclarationType ::
  ResolvedName ->
  IntMap.IntMap (SemanticType NominalType variable) ->
  SemanticType NominalType SchemeBinderId ->
  SemanticType NominalType variable
instantiateDeclarationType owner parameters = substituteSemanticVariables parameter
  where
    parameter binder = case IntMap.lookup (fromEnum binder) parameters of
      Just target -> target
      Nothing -> invariantFailure ("internal declaration invariant: unbound field parameter in " <> show owner)

-- | Local schemes can capture an enclosing inference variable. Checked module
-- declarations use Void for the free domain and therefore cannot capture one.
data SchemeVariable free
  = BoundVariable SchemeBinderId
  | FreeVariable free
  deriving stock (Eq, Functor, Generic, Ord, Show)
  deriving anyclass (NFData)

-- Each extreme keeps its literal's location when variable ranges merge.
data IntegerLiteralRange = IntegerLiteralRange !Integer !SourceSpan !Integer !SourceSpan
  deriving stock (Eq, Ord, Show)

data SemanticBinding free
  = SchemeTypeBinding (SemanticScheme free)
  | -- An active unsigned seed; module publication must reject this variant.
    RecursiveTypeBinding (SemanticType NominalType free)
  | MethodTypeBinding CapabilityMethodKey
  | ConstructorTypeBinding ConstructorDefinition
  deriving stock (Eq, Functor, Generic, Show)
  deriving anyclass (NFData)

-- | A checked quantifier retains its kind and authored signature location.
data SchemeBinder variable = SchemeBinder
  { schemeBinderVariable :: variable,
    schemeBinderKind :: Kind Void,
    schemeBinderSpan :: Maybe SourceSpan
  }
  deriving stock (Eq, Functor, Generic, Show)
  deriving anyclass (NFData)

data SemanticScheme free = SemanticScheme
  { schemeBinders :: [SchemeBinder SchemeBinderId],
    schemeClassConstraints :: [SchemeConstraint (SemanticType NominalType (SchemeVariable free))],
    schemeResultType :: SemanticType NominalType (SchemeVariable free)
  }
  deriving stock (Eq, Functor, Generic, Show)
  deriving anyclass (NFData)

-- | Retain shared local monotypes without quantifying their free variables.
monomorphicScheme :: SemanticType NominalType free -> SemanticScheme free
monomorphicScheme = SemanticScheme [] [] . fmap FreeVariable

-- | A declaration whose normalized variables already have bound identities.
quantifiedScheme ::
  [SchemeBinder SchemeBinderId] ->
  [SchemeConstraint (SemanticType NominalType SchemeBinderId)] ->
  SemanticType NominalType SchemeBinderId ->
  SemanticScheme free
quantifiedScheme binders constraints result =
  SemanticScheme binders (map (fmap (fmap BoundVariable)) constraints) (fmap BoundVariable result)

-- | Binding generalization is the sole conversion from metavariables to binders.
{-# INLINE abstractScheme #-}
abstractScheme ::
  (Ord free) =>
  [SchemeBinder free] ->
  [SchemeConstraint (SemanticType NominalType free)] ->
  SemanticType NominalType free ->
  SemanticScheme free
abstractScheme binders constraints result =
  SemanticScheme
    numbered
    (map (fmap (fmap abstract)) constraints)
    (substituteSemanticVariables (SemanticVariable . abstract) result)
  where
    numbered = zipWith (<$) [0 ..] binders
    variables = Map.fromList (zip (map schemeBinderVariable binders) (map schemeBinderVariable numbered))
    abstract = case binders of
      [] -> FreeVariable
      [binder] -> \v -> if v == schemeBinderVariable binder then BoundVariable 0 else FreeVariable v
      _ -> \v -> maybe (FreeVariable v) BoundVariable (Map.lookup v variables)

data SchemeConstraint typeValue
  = TypeSchemeConstraint CapabilityId typeValue
  deriving stock (Eq, Foldable, Functor, Generic, Show, Traversable)
  deriving anyclass (NFData)

schemeConstraintIdentity :: SchemeConstraint typeValue -> (CapabilityId, typeValue)
schemeConstraintIdentity (TypeSchemeConstraint capability target) = (capability, target)

data ScopeCapabilityFacts = ScopeCapabilityFacts
  { scopeClassFacts :: Map CapabilityId ClassDefinition,
    scopeImplementations :: Map ImplId ImplementationTemplate,
    scopeSuperclassRoutes :: Map CapabilityId (Map CapabilityId [Int]),
    scopeImplementationIndex :: Map (CapabilityId, SemanticType NominalType ()) (Map ImplId ImplementationTemplate)
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

instance Semigroup ScopeCapabilityFacts where
  leftFacts <> rightFacts =
    ScopeCapabilityFacts
      { scopeClassFacts = Map.union (scopeClassFacts leftFacts) (scopeClassFacts rightFacts),
        scopeImplementations = Map.union (scopeImplementations leftFacts) (scopeImplementations rightFacts),
        scopeSuperclassRoutes = Map.union (scopeSuperclassRoutes leftFacts) (scopeSuperclassRoutes rightFacts),
        scopeImplementationIndex =
          Map.unionWith Map.union (scopeImplementationIndex leftFacts) (scopeImplementationIndex rightFacts)
      }

instance Monoid ScopeCapabilityFacts where
  mempty = ScopeCapabilityFacts Map.empty Map.empty Map.empty Map.empty

normalizedConstraintArguments ::
  (Ord target) =>
  Map CapabilityId (Map CapabilityId [Int]) ->
  [SchemeConstraint target] ->
  [(Int, SchemeConstraint target)]
-- A lone constraint cannot be made redundant by another constraint.
normalizedConstraintArguments _ [constraint] = [(0, constraint)]
normalizedConstraintArguments routes constraints = filter (not . redundant . snd) unique
  where
    unique = nubOrdOn (schemeConstraintIdentity . snd) (zip [0 ..] constraints)
    ancestors =
      Map.fromListWith
        Set.union
        [ (target, Set.delete owner (Map.keysSet (Map.findWithDefault Map.empty owner routes)))
        | (_, constraint) <- unique,
          let (owner, target) = schemeConstraintIdentity constraint
        ]
    redundant constraint =
      let (capability, target) = schemeConstraintIdentity constraint
       in Set.member capability (Map.findWithDefault Set.empty target ancestors)

normalizeConstraints ::
  (Ord target) =>
  Map CapabilityId (Map CapabilityId [Int]) ->
  [SchemeConstraint target] ->
  [SchemeConstraint target]
normalizeConstraints routes = map snd . normalizedConstraintArguments routes
