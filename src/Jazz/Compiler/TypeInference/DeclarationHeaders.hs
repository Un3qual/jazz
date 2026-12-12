{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | Prepare data, class, and implementation headers before recursive body checking.
module Jazz.Compiler.TypeInference.DeclarationHeaders
  ( prepareModuleDeclarations,
  )
where

import Control.Monad (foldM, unless, void, (>=>))
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Void (absurd)
import Jazz.Compiler.AST
  ( DataConstructor (..),
    FrontendPhase (Resolved),
    Method (..),
    NominalDeclaration (..),
    SourceParameterConstraint,
    SourceType,
    SurfaceName,
    WorkSite (workIdentity, workLocation),
  )
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    SourceSpan,
    typeErrorAt,
  )
import Jazz.Compiler.Diagnostics.Cause (SignatureTypeFailure (..), TypeErrorCause (..))
import Jazz.Compiler.Identity
  ( CapabilityId (CapabilityId),
    Declaration (..),
    ImplId (ImplId),
    ResolvedBinder (..),
    renderCapabilityMethodKeyIn,
  )
import Jazz.Compiler.Invariant
  ( invariantFailure,
    requireInvariant,
  )
import Jazz.Compiler.KindInference (inferDataKinds)
import Jazz.Compiler.Modules.Identity (SourceUnitOwner)
import Jazz.Compiler.Modules.Resolver.NameScope (NameResolution (..))
import Jazz.Compiler.Name
  ( Identifier,
    NameNamespace (CapabilityNamespace),
    ResolvedName,
    renderResolvedNameIn,
    resolvedNameIdentifier,
    resolvedNameMemberText,
  )
import Jazz.Compiler.SemanticDeclarations
  ( ClassDefinition (classMethods, classParameterKind, classSuperclasses),
    ClassMethodType (classMethodHasDefault),
    DeclarationEnvironment (..),
    DeclarationFacts,
    ImplementationTemplate (ImplementationTemplate),
    ModuleEnvironment,
    NominalType,
    SchemeBinder (SchemeBinder),
    SchemeBinderId,
    SchemeConstraint (TypeSchemeConstraint),
    ScopeCapabilityFacts
      ( scopeClassFacts,
        scopeSuperclassRoutes
      ),
    SemanticBinding (ConstructorTypeBinding),
    constructorDeclaration,
    linkNominalGroup,
    nominalConstructors,
    nominalKind,
    nominalName,
    normalizeConstraints,
    quantifiedScheme,
  )
import Jazz.Compiler.TypeInference.Capabilities
  ( checkImplementationSuperclasses,
    registerImplementation,
  )
import Jazz.Compiler.TypeInference.ClassDeclarations
  ( checkClassDeclarations,
  )
import Jazz.Compiler.TypeInference.State
  ( checkedClass,
  )
import qualified Jazz.Compiler.TypeInference.TypeElaboration as Elaboration
import Jazz.Compiler.TypeInference.Types (TypeEnv)
import Jazz.Compiler.TypeRepresentation
  ( Constraint (Constraint),
    Kind,
    SemanticType
      ( SemanticApplication,
        SemanticData,
        SemanticFunction,
        SemanticList,
        SemanticTuple,
        SemanticVariable
      ),
  )

checkImplementationTemplate ::
  NameResolution ->
  Map ResolvedName NominalType ->
  ScopeCapabilityFacts ->
  WorkSite ->
  SurfaceName ->
  (SourceType, [SourceParameterConstraint]) ->
  [Method 'Resolved] ->
  Either Diagnostic ImplementationTemplate
checkImplementationTemplate names dataTypes capabilities node source (arguments, prerequisites) methods = do
  capabilityName <- Elaboration.resolveTypeName context CapabilityNamespace source
  let capability = CapabilityId capabilityName
      capabilityNameText = renderResolvedNameIn owner capabilityName
      variables = Elaboration.bindTypeVariables (toList arguments)
      parameters = Elaboration.typeBinders variables
  definition <-
    maybe
      (Left (invalid (MissingClassDeclaration capabilityNameText)))
      Right
      (Map.lookup capability (scopeClassFacts capabilities))
  target <-
    Elaboration.elaborateType
      context
      variables
      (Elaboration.knownType invalidTarget dataTypes)
      arguments
  unless
    (supportedImplementationHead target)
    (Left (invalid UnsupportedImplHead))
  constraints <-
    traverse
      ( Elaboration.elaborateParameterConstraint context variables
          >=> checkImplementationPrerequisite owner capabilities spanValue
      )
      prerequisites
  kinds <-
    first
      invalidTarget
      ( Elaboration.signatureVariableKinds
          (implementationKindRequirements capabilities definition target constraints)
      )
  let provided =
        Set.fromList
          [resolvedNameIdentifier (declarationName (binderDeclaration binder)) | Method _ binder _ <- methods]
      template =
        ImplementationTemplate
          identity
          spanValue
          capability
          ( quantifiedScheme
              [ SchemeBinder
                  parameter
                  ( requireInvariant
                      ("missing implementation kind for " <> show (capability, parameter))
                      (Map.lookup parameter kinds)
                  )
                  (Just spanValue)
              | parameter <- parameters
              ]
              (normalizeConstraints (scopeSuperclassRoutes capabilities) constraints)
              target
          )
          (if null (classSuperclasses definition) then Just [] else Nothing)
  case [ (name, methodNode)
       | Method methodNode binder _ <- methods,
         let name = declarationName (binderDeclaration binder),
         Map.notMember (resolvedNameIdentifier name) (classMethods definition)
       ] of
    (name, at) : _ ->
      Left (typeErrorAt at (UnknownImplementationMethod (resolvedNameMemberText name)))
    [] -> Right ()
  case [ method
       | (method, signature') <- Map.toAscList (Map.withoutKeys (classMethods definition) provided),
         not (classMethodHasDefault signature')
       ] of
    method : _ ->
      Left (invalid (MissingImplMethodBody (renderCapabilityMethodKeyIn owner (capability, method))))
    [] -> Right ()
  pure template
  where
    spanValue = workLocation node
    invalid = typeErrorAt spanValue
    invalidTarget = invalid . InvalidImplTarget owner
    identity = ImplId (owner, workIdentity node)
    owner = nameResolutionSourceOwner names
    context = names {nameResolutionSpan = spanValue}

checkImplementationPrerequisite ::
  SourceUnitOwner ->
  ScopeCapabilityFacts ->
  SourceSpan ->
  Constraint ResolvedName SchemeBinderId ->
  Either Diagnostic (SchemeConstraint (SemanticType NominalType SchemeBinderId))
checkImplementationPrerequisite owner facts at (Constraint name parameter)
  | Map.member (CapabilityId name) (scopeClassFacts facts) =
      Right (TypeSchemeConstraint (CapabilityId name) (SemanticVariable parameter))
  | otherwise =
      Left (typeErrorAt at (MissingClassDeclaration (renderResolvedNameIn owner name)))

supportedImplementationHead :: SemanticType NominalType SchemeBinderId -> Bool
supportedImplementationHead target
  | concrete target = True
  | otherwise = case target of
      SemanticList argument -> distinctVariables [argument]
      SemanticTuple fields -> distinctVariables fields
      SemanticData _ fields -> distinctVariables fields
      _ -> False
  where
    concrete value = case value of
      SemanticVariable {} -> False
      SemanticFunction {} -> False
      SemanticApplication constructor argument -> concrete constructor && concrete argument
      SemanticTuple fields -> all concrete fields
      _ -> True
    distinctVariables fields = case traverse variable fields of
      Just names -> length names == Set.size (Set.fromList names)
      Nothing -> False
    variable (SemanticVariable name) = Just name
    variable _ = Nothing

implementationKindRequirements ::
  ScopeCapabilityFacts ->
  ClassDefinition ->
  SemanticType NominalType SchemeBinderId ->
  [SchemeConstraint (SemanticType NominalType SchemeBinderId)] ->
  [(SemanticType NominalType SchemeBinderId, Kind SchemeBinderId)]
implementationKindRequirements facts definition target constraints =
  (target, fmap absurd (classParameterKind definition))
    : [ (argument, fmap absurd (classParameterKind (checkedClass facts name)))
      | TypeSchemeConstraint name argument <- constraints
      ]

-- Module headers are checked exactly once before bodies. Local scope inference
-- receives this environment without preparing or restoring declaration registries.
prepareModuleDeclarations ::
  NameResolution ->
  [(WorkSite, NominalDeclaration 'Resolved)] ->
  ModuleEnvironment ->
  Either Diagnostic (TypeEnv, DeclarationFacts)
prepareModuleDeclarations names statements initial = do
  let owner = nameResolutionSourceOwner names
  withData <- prepareDataDeclarations names statements initial
  withClasses <- checkClassDeclarations names (void withData) [s | s@(_, NominalClass {}) <- statements]
  let dataTypes = declarationDataTypes withClasses
      capabilities = declarationCapabilities withClasses
  templates <-
    sequence
      [ checkImplementationTemplate names dataTypes capabilities node capability signature methods
      | (node, NominalImplementation capability signature methods) <- statements
      ]
  let registered = foldl' (flip registerImplementation) capabilities templates
  checked <- foldM (checkImplementationSuperclasses owner) registered templates
  pure (declarationValues withData, withClasses {declarationCapabilities = checked})

prepareDataDeclarations ::
  NameResolution ->
  [(WorkSite, NominalDeclaration 'Resolved)] ->
  ModuleEnvironment ->
  Either Diagnostic (DeclarationEnvironment TypeEnv)
prepareDataDeclarations names statements facts = do
  payloads <-
    prepareDataTypes
      names
      (declarationDataTypes facts)
      [ (workLocation node, name, parameters, [definition | DataConstructor _ definition <- constructors])
      | (node, NominalData name parameters constructors) <- statements
      ]
  let register current binding =
        current
          { declarationValues = foldl' publish (declarationValues current) (nominalConstructors binding),
            declarationDataTypes = Map.insert (nominalName binding) binding (declarationDataTypes current)
          }
      imported = fmap (fmap absurd) (declarationValues facts)
  pure (foldl' register (facts {declarationValues = imported}) payloads)
  where
    publish current definition =
      Map.insert (declarationReference (constructorDeclaration definition)) (ConstructorTypeBinding definition) current

prepareDataTypes ::
  NameResolution ->
  Map ResolvedName NominalType ->
  [(SourceSpan, ResolvedName, [Identifier], [(Declaration, [SourceType])])] ->
  Either Diagnostic [NominalType]
prepareDataTypes names existing declarations = do
  normalized <- traverse normalize declarations
  kinds <-
    first kindFailure $
      inferDataKinds
        (\name -> nominalKind <$> Map.lookup name existing)
        [(name, parameters, concatMap snd constructors) | (_, name, parameters, constructors) <- normalized]
  pure $
    linkNominalGroup
      existing
      [ let parameterKinds = requireInvariant "missing checked datatype kind" (Map.lookup name kinds)
            binders = zipWith (\parameter kind -> SchemeBinder parameter kind (Just at)) parameters parameterKinds
         in (name, binders, constructors)
      | (at, name, parameters, constructors) <- normalized
      ]
  where
    owner = nameResolutionSourceOwner names
    headers = Map.keysSet existing <> Set.fromList [name | (_, name, _, _) <- declarations]
    report at failure = typeErrorAt at $ case failure of
      UnknownNamedType name -> UnknownConstructorPayloadType (renderResolvedNameIn owner name)
      _ -> InvalidConstructorPayloadType owner failure
    normalize (at, name, parameters, constructors) = do
      let variables = Elaboration.bindTypeVariables parameters
          known target =
            if Set.member target headers
              then Right target
              else Left (report at (UnknownNamedType target))
          elaborate = Elaboration.elaborateType (names {nameResolutionSpan = at}) variables known
      fields <- traverse (\(constructor, types) -> (constructor,) <$> traverse elaborate types) constructors
      pure (at, name, Elaboration.typeBinders variables, fields)
    kindFailure (name, failure) = case [at | (at, candidate, _, _) <- declarations, candidate == name] of
      at : _ -> report at (SignatureKindMismatch failure)
      [] -> invariantFailure "datatype kind failure has no source declaration"
