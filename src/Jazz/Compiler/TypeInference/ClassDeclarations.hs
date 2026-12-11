{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TupleSections #-}

-- | Finalize each group of mutually dependent class headers before checking
-- its consumers. Method and value bodies see only fixed kinds.
module Jazz.Compiler.TypeInference.ClassDeclarations (checkClassDeclarations) where

import Control.Applicative ((<|>))
import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Graph (SCC (..), flattenSCC, stronglyConnComp)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Void (Void, absurd)
import Jazz.Compiler.AST
import Jazz.Compiler.Diagnostics (Diagnostic, SourceSpan)
import Jazz.Compiler.Diagnostics.Cause (SignatureTypeFailure (..), TypeErrorCause (..))
import Jazz.Compiler.Identity (CapabilityId (..), CapabilityMethodKey, Declaration (..), ResolvedBinder (..))
import Jazz.Compiler.Invariant (invariantFailure, requireInvariant)
import Jazz.Compiler.KindInference (inferSignatureKinds)
import Jazz.Compiler.Modules.Identity (SourceUnitOwner)
import Jazz.Compiler.Modules.Resolver.NameScope (NameResolution (..))
import Jazz.Compiler.Name
  ( Identifier,
    ResolvedName,
    identifierText,
    renderResolvedNameIn,
    resolvedNameIdentifier,
    resolvedNameMemberText,
  )
import Jazz.Compiler.SemanticDeclarations
  ( ClassDefinition (..),
    ClassMethodType (..),
    DeclarationEnvironment (..),
    NominalType,
    SchemeBinder (..),
    SchemeBinderId,
    SchemeConstraint (TypeSchemeConstraint),
    SchemeVariable (BoundVariable),
    ScopeCapabilityFacts (scopeClassFacts, scopeSuperclassRoutes),
    SemanticScheme (schemeClassConstraints),
    nominalKind,
    normalizeConstraints,
    quantifiedScheme,
    schemeConstraintIdentity,
  )
import Jazz.Compiler.TypeInference.Computation (mkInvalidCapabilityDeclarationError)
import Jazz.Compiler.TypeInference.TypeElaboration (LinkedSignature (..))
import qualified Jazz.Compiler.TypeInference.TypeElaboration as Elaboration
import Jazz.Compiler.TypeRepresentation
  ( Kind (..),
    SemanticType (..),
    pattern Constraint,
  )

-- Structural normalization precedes the mutually constrained class-kind check.
-- Only that check constructs published schemes with complete binder kinds.
data MethodHeader = MethodHeader
  { methodHeaderName :: ResolvedName,
    methodHeaderSpan :: SourceSpan,
    methodHeaderReceiver :: SchemeBinderId,
    methodHeaderSignature :: LinkedSignature
  }

data ClassHeader = ClassHeader
  { headerCapability :: CapabilityId,
    headerSpan :: SourceSpan,
    headerParents :: [CapabilityId],
    headerMethods :: [MethodHeader],
    headerDefaults :: Set Identifier
  }

type ClassKindVariable = Either CapabilityId (CapabilityMethodKey, SchemeBinderId)

checkClassDeclarations ::
  NameResolution ->
  DeclarationEnvironment free ->
  [(WorkSite, NominalDeclaration 'Resolved)] ->
  Either Diagnostic (DeclarationEnvironment free)
checkClassDeclarations names facts declarations = do
  headers <- traverse checkHeader declarations
  -- Only inheritance must be acyclic. Method signatures may refer to each other.
  ordered <- traverse acyclic (stronglyConnComp [(h, headerCapability h, headerParents h) | h <- headers])
  classes <- checkClassGroups owner facts headers
  pure facts {declarationCapabilities = sealClassHeaders (declarationCapabilities facts) ordered classes}
  where
    acyclic (AcyclicSCC header) = Right header
    acyclic (CyclicSCC (header : _)) =
      Left (mkInvalidCapabilityDeclarationError (headerSpan header) CyclicSuperclassDeclarations)
    acyclic (CyclicSCC []) = invariantFailure "empty superclass cycle"
    owner = nameResolutionSourceOwner names
    locals = Set.fromList [CapabilityId name | (_, NominalClass name _ _ _ _) <- declarations]
    known = locals <> Map.keysSet (scopeClassFacts (declarationCapabilities facts))
    invalid at = mkInvalidCapabilityDeclarationError at
    checkHeader (node, NominalClass name parameter signatures parents defaults) = do
      let at = workLocation node
          checkParent (Constraint parent _)
            | Set.member (CapabilityId parent) known = Right (CapabilityId parent)
            | otherwise = Left (invalid at (UnknownSuperclass (renderResolvedNameIn owner parent)))
      selectedParents <-
        traverse
          ( Elaboration.elaborateParameterConstraint
              (names {nameResolutionSpan = at})
              (Elaboration.bindTypeVariables [parameter])
          )
          parents
      checkedParents <- traverse checkParent selectedParents
      methods <- traverse (checkClassMethod names known facts name parameter) signatures
      pure
        ( ClassHeader
            (CapabilityId name)
            at
            checkedParents
            methods
            ( Set.fromList
                [resolvedNameIdentifier (declarationName (binderDeclaration method)) | Method _ method _ <- defaults]
            )
        )
    checkHeader (node, _) = Left (invalid (workLocation node) ExpectedClassDeclaration)

-- Borrowed classes already carry routes and invocation schemes. Local routes
-- follow authored parent order, retaining the first route through a diamond.
sealClassHeaders ::
  ScopeCapabilityFacts -> [ClassHeader] -> Map.Map CapabilityId ClassDefinition -> ScopeCapabilityFacts
sealClassHeaders facts ordered localClasses
  | Map.null localClasses = facts
  | otherwise =
      facts
        { scopeSuperclassRoutes = routes,
          scopeClassFacts = Map.mapWithKey seal localClasses <> scopeClassFacts facts
        }
  where
    -- Prefix each parent route with one slot, sharing its entire tail.
    routes = foldl' addClass (scopeSuperclassRoutes facts) ordered
    addClass known header =
      let capability = headerCapability header
          inherited =
            Map.unions
              [ Map.map (slot :) (requireInvariant "missing checked superclass" (Map.lookup parent known))
              | (slot, parent) <- zip [0 ..] (headerParents header)
              ]
       in Map.insert capability (Map.insert capability [] inherited) known
    seal capability definition = definition {classMethods = Map.map (sealMethod capability) (classMethods definition)}
    sealMethod capability method = method {classMethodScheme = scheme {schemeClassConstraints = receiver : remaining}}
      where
        scheme = classMethodScheme method
        receiver = TypeSchemeConstraint capability (SemanticVariable (BoundVariable (classMethodParameter method)))
        remaining =
          filter
            ((/= schemeConstraintIdentity receiver) . schemeConstraintIdentity)
            (normalizeConstraints routes (receiver : schemeClassConstraints scheme))

checkClassGroups ::
  SourceUnitOwner ->
  DeclarationEnvironment free ->
  [ClassHeader] ->
  Either Diagnostic (Map.Map CapabilityId ClassDefinition)
checkClassGroups owner facts headers = foldM checkNextGroup Map.empty groups
  where
    groups = map flattenSCC (stronglyConnComp [(h, headerCapability h, dependencies h) | h <- headers])
    dependencies h =
      headerParents h
        <> [ capability
           | method <- headerMethods h,
             constraint <- templateConstraints (methodHeaderSignature method),
             let (capability, _) = schemeConstraintIdentity constraint
           ]
    inherited = scopeClassFacts (declarationCapabilities facts)
    checkNextGroup checked group =
      (<> checked) <$> checkClassGroup owner (\key -> Map.lookup key checked <|> Map.lookup key inherited) group

checkClassGroup ::
  SourceUnitOwner ->
  (CapabilityId -> Maybe ClassDefinition) ->
  [ClassHeader] ->
  Either Diagnostic (Map.Map CapabilityId ClassDefinition)
checkClassGroup owner known group = do
  let groupKeys = Set.fromList (map headerCapability group)
      expected capability
        | Set.member capability groupKeys = KindVariable (Left capability)
        | Just definition <- known capability =
            fmap absurd (classParameterKind definition)
        | otherwise = invariantFailure "internal declaration invariant: unchecked class dependency"
      requirements = concatMap (classRequirements expected) group
  kinds <- first kindError (inferSignatureKinds (Right . nominalKind) requirements)
  pure $
    Map.fromList
      [ ( capability,
          ClassDefinition
            ( requireInvariant
                ("missing class kind for " <> show capability)
                (Map.lookup (Left capability) kinds)
            )
            (headerParents h)
            (Map.fromList (map (finishMethod kinds h) (headerMethods h)))
        )
      | h <- group,
        let capability = headerCapability h
      ]
  where
    kindError (at, failure) =
      mkInvalidCapabilityDeclarationError at (InvalidClassSignature owner (SignatureKindMismatch failure))

finishMethod :: Map.Map ClassKindVariable (Kind Void) -> ClassHeader -> MethodHeader -> (Identifier, ClassMethodType)
finishMethod kinds header method =
  (member, ClassMethodScheme receiver scheme hasDefault)
  where
    !hasDefault = Set.member member (headerDefaults header)
    member = resolvedNameIdentifier (methodHeaderName method)
    receiver = methodHeaderReceiver method
    scheme =
      quantifiedScheme
        [ SchemeBinder
            variable
            ( requireInvariant
                ("missing checked method kind for " <> show (methodHeaderName method, variable))
                (Map.lookup (methodKindVariable header method variable) kinds)
            )
            (Just (methodHeaderSpan method))
        | variable <- templateBinders (methodHeaderSignature method)
        ]
        (templateConstraints (methodHeaderSignature method))
        (templateResult (methodHeaderSignature method))

methodKindVariable :: ClassHeader -> MethodHeader -> SchemeBinderId -> ClassKindVariable
methodKindVariable header method variable
  | variable == receiver = Left capability
  | otherwise = Right ((capability, resolvedNameIdentifier (methodHeaderName method)), variable)
  where
    capability = headerCapability header
    receiver = methodHeaderReceiver method

classRequirements ::
  (CapabilityId -> Kind ClassKindVariable) ->
  ClassHeader ->
  [(SourceSpan, (SemanticType NominalType ClassKindVariable, Kind ClassKindVariable))]
classRequirements expected header =
  map
    (headerSpan header,)
    ( (SemanticVariable parameter, KindVariable parameter)
        : [(SemanticVariable parameter, expected capability) | capability <- headerParents header]
    )
    <> concatMap methodRequirements (headerMethods header)
  where
    parameter = Left (headerCapability header)
    methodRequirements method =
      map (methodHeaderSpan method,) $
        (rename (templateResult (methodHeaderSignature method)), TypeKind)
          : [ (rename target, expected capability)
            | constraint <- templateConstraints (methodHeaderSignature method),
              let (capability, target) = schemeConstraintIdentity constraint
            ]
      where
        rename = fmap (methodKindVariable header method)

checkClassMethod ::
  NameResolution ->
  Set CapabilityId ->
  DeclarationEnvironment free ->
  ResolvedName ->
  Identifier ->
  ClassMethodSignature 'Resolved ->
  Either Diagnostic MethodHeader
checkClassMethod names known facts capabilityName parameter (ClassMethodSignature at methodName payload) = do
  (variables, shape) <-
    Elaboration.elaborateSignature
      (names {nameResolutionSpan = at})
      methodKey
      (`Set.member` known)
      (declarationDataTypes facts)
      [parameter]
      payload
  let receiver =
        requireInvariant
          "class parameter is missing from its method"
          (Map.lookup (identifierText parameter) variables)
  pure (MethodHeader methodName at receiver shape)
  where
    methodKey =
      renderResolvedNameIn (nameResolutionSourceOwner names) capabilityName
        <> "::"
        <> resolvedNameMemberText methodName
