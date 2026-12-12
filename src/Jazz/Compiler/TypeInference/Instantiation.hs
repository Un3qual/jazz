{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Resolve value bindings and freshen their types at each use site.
module Jazz.Compiler.TypeInference.Instantiation
  ( lookupValueBinding,
    typeBindingScheme,
    instantiateEnvBinding,
    inferValueUse,
  )
where

import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import Data.Void (absurd)
import Jazz.Compiler.AST
  ( Expr (..),
    FrontendPhase (..),
    SourceType,
    expressionNode,
  )
import Jazz.Compiler.Diagnostics (SourceSpan, mkTypeErrorDiagnostic)
import Jazz.Compiler.Diagnostics.Cause (TypeErrorCause (..))
import Jazz.Compiler.Identity
  ( ResolvedReference (..),
    SelectedOccurrence (..),
    selectedName,
    selectedReference,
  )
import Jazz.Compiler.Invariant (invariantFailure)
import Jazz.Compiler.Modules.Resolver.NameScope (NameResolution (nameResolutionSpan))
import Jazz.Compiler.SemanticDeclarations
  ( ClassMethodType (classMethodScheme),
    DeclarationEnvironment (..),
    DeclarationFacts,
    SchemeBinder (..),
    ScopeCapabilityFacts,
    SemanticBinding (..),
    SemanticScheme (..),
    constructorScheme,
    monomorphicScheme,
  )
import Jazz.Compiler.TypeInference.Capabilities (requireConstraints, requireRecursiveEvidence)
import Jazz.Compiler.TypeInference.Computation
  ( Check,
    TypedExpr,
    checkedVariable,
    context,
    recordMarkedUse,
    step,
    typeError,
  )
import Jazz.Compiler.TypeInference.Schemes
  ( InstantiatedScheme (..),
    builtinTypeScheme,
    instantiateConstructorBinding,
    instantiateScheme,
    instantiateTypeScheme,
  )
import Jazz.Compiler.TypeInference.State
  ( CheckContext (contextDeclarations, contextNames),
    SolverState,
    lookupClassMethod,
  )
import Jazz.Compiler.TypeInference.TypeElaboration (checkTypeArgument)
import Jazz.Compiler.TypeInference.Types
  ( ExpressionType,
    TypeBinding,
    TypeEnv,
    TypeScheme,
    TypeSchemeConstraint,
  )
import Jazz.Compiler.TypeRepresentation
  ( SemanticType (..),
  )

lookupValueBinding :: TypeEnv -> SelectedOccurrence -> Maybe TypeBinding
lookupValueBinding env occurrence = case selectedReference occurrence of
  BuiltinReference symbol -> Just (SchemeTypeBinding (builtinTypeScheme symbol))
  CapabilityMethodReference capability method -> Just (MethodTypeBinding (capability, method))
  reference -> Map.lookup reference env

typeBindingScheme :: ScopeCapabilityFacts -> TypeBinding -> TypeScheme
typeBindingScheme facts binding = case binding of
  SchemeTypeBinding scheme -> scheme
  RecursiveTypeBinding target -> monomorphicScheme target
  ConstructorTypeBinding definition -> fmap absurd (constructorScheme definition)
  MethodTypeBinding method -> case lookupClassMethod facts method of
    Just checked -> fmap absurd (classMethodScheme checked)
    Nothing -> invariantFailure ("internal declaration invariant: missing checked method " <> show method)

instantiateEnvBinding ::
  ScopeCapabilityFacts -> TypeBinding -> SolverState -> ((ExpressionType, [TypeSchemeConstraint]), SolverState)
instantiateEnvBinding _ (ConstructorTypeBinding definition) state =
  let ((fields, result), allocated) = instantiateConstructorBinding definition state
   in ((foldr SemanticFunction result fields, []), allocated)
instantiateEnvBinding facts binding state = instantiateTypeScheme (typeBindingScheme facts binding) state

-- Both written forms complete one selected occurrence, including purity and evidence.
inferValueUse :: TypeEnv -> Expr 'Resolved -> Check TypedExpr
inferValueUse env expression = do
  (node, occurrence, supplied) <- case expression of
    EVar variable selected -> pure (variable, selected, Nothing)
    ETypeApplication _ (EVar variable selected) at argument -> pure (variable, selected, Just (at, argument))
    ETypeApplication {} -> invalidTypeApplicationTarget
    _ -> invariantFailure "non-reference passed to value-use inference"
  declarations <- context contextDeclarations
  binding <- case lookupValueBinding env occurrence of
    Just selected -> pure selected
    Nothing | Just _ <- supplied -> invalidTypeApplicationTarget
    Nothing ->
      invariantFailure
        ("internal inference invariant: missing resolved binding " <> show (selectedName occurrence))
  (target, constraints) <- instantiateValueUse declarations binding supplied
  recordMarkedUse node occurrence target
  evidence <- case (binding, selectedReference occurrence) of
    (RecursiveTypeBinding _, LexicalReference binder) ->
      requireRecursiveEvidence (expressionNode expression) binder
    _ -> requireConstraints (expressionNode expression) constraints
  pure (target, checkedVariable node occurrence evidence)

instantiateValueUse ::
  DeclarationFacts ->
  TypeBinding ->
  Maybe (SourceSpan, SourceType) ->
  Check (ExpressionType, [TypeSchemeConstraint])
instantiateValueUse declarations binding supplied = case supplied of
  Nothing -> step (instantiateEnvBinding (declarationCapabilities declarations) binding)
  Just (at, argument) -> do
    let scheme = typeBindingScheme (declarationCapabilities declarations) binding
    case schemeBinders scheme of
      [] -> invalidTypeApplicationTarget
      binder : _ -> do
        names <- context contextNames
        explicitType <-
          either
            typeError
            (pure . fmap absurd)
            ( checkTypeArgument
                (names {nameResolutionSpan = at})
                (declarationDataTypes declarations)
                (schemeBinderKind binder)
                argument
            )
        instantiated <-
          step $
            instantiateScheme
              SemanticVariable
              (IntMap.singleton (fromEnum (schemeBinderVariable binder)) explicitType)
              scheme
        pure (instantiatedType instantiated, instantiatedConstraints instantiated)

invalidTypeApplicationTarget :: Check a
invalidTypeApplicationTarget = typeError (mkTypeErrorDiagnostic InvalidExplicitTypeApplicationTarget)
