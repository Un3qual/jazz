-- | Freshen checked binders and substitute one complete scheme at a use site.
module Jazz.Compiler.TypeInference.Schemes
  ( InstantiatedScheme (..),
    instantiateScheme,
    instantiateTypeScheme,
    builtinTypeScheme,
    instantiateConstructorBinding,
    instantiateMethodSignature,
  )
where

import qualified Control.Monad.Trans.State.Strict as State
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.Void (Void, absurd)
import Jazz.Compiler.BuiltinCatalog (BuiltinSymbol, PrimitiveSignature (..), builtinSignature)
import Jazz.Compiler.Invariant (invariantFailure)
import Jazz.Compiler.SemanticDeclarations
  ( ConstructorDefinition (..),
    SchemeBinder (..),
    SchemeBinderId,
    SchemeVariable (..),
    SemanticScheme (..),
    constructorDefinitionName,
    instantiateDeclarationType,
    nominalBinders,
    quantifiedScheme,
  )
import Jazz.Compiler.TypeInference.Solver (freshSchemeVariable, resolveType)
import Jazz.Compiler.TypeInference.State (SolverState)
import Jazz.Compiler.TypeInference.Types
  ( ExpressionType,
    TypeScheme,
    TypeSchemeConstraint,
  )
import Jazz.Compiler.TypeRepresentation
  ( InferenceVariable,
    Kind (..),
    SemanticType (..),
    substituteSemanticVariables,
  )

-- | Fresh variables used to check one body or occurrence; this is not a scheme.
data InstantiatedScheme = InstantiatedScheme
  { instantiatedVariables :: [InferenceVariable],
    instantiatedArguments :: IntMap.IntMap ExpressionType,
    instantiatedConstraints :: [TypeSchemeConstraint],
    instantiatedType :: ExpressionType
  }

{-# INLINE instantiateScheme #-}
instantiateScheme ::
  (Eq free) =>
  (free -> ExpressionType) ->
  IntMap.IntMap ExpressionType ->
  SemanticScheme free ->
  SolverState ->
  (InstantiatedScheme, SolverState)
instantiateScheme captured supplied scheme state =
  let (fresh, bindings, allocated) = instantiateBinders supplied (schemeBinders scheme) state
      variable (BoundVariable binder) = case IntMap.lookup (fromEnum binder) bindings of
        Just target -> target
        Nothing -> invariantFailure ("internal scheme invariant: undeclared quantified binder " <> show binder)
      variable (FreeVariable free) = captured free
      substitute = substituteSemanticVariables variable
      -- Fresh binder entries already detach their IDs and have no substitutions.
      resolved variable'@(BoundVariable binder)
        | IntMap.notMember (fromEnum binder) supplied = variable variable'
      resolved variable' = resolveType allocated (variable variable')
   in ( InstantiatedScheme
          fresh
          bindings
          (map (fmap substitute) (schemeClassConstraints scheme))
          (substituteSemanticVariables resolved (schemeResultType scheme)),
        allocated
      )

instantiateBinders ::
  IntMap.IntMap ExpressionType ->
  [SchemeBinder SchemeBinderId] ->
  SolverState ->
  ([InferenceVariable], IntMap.IntMap ExpressionType, SolverState)
instantiateBinders supplied binders state =
  let remaining = filter (\binder -> IntMap.notMember (fromEnum (schemeBinderVariable binder)) supplied) binders
      (paired, allocated) = State.runState (traverse allocate remaining) state
      freshEntry (key, variable) = (key, variable `seq` SemanticVariable variable)
   in (map snd paired, supplied <> IntMap.fromList (map freshEntry paired), allocated)
  where
    allocate binder = State.state $ \current ->
      case freshSchemeVariable binder current of
        (variable, allocated) -> ((fromEnum (schemeBinderVariable binder), variable), allocated)

instantiateTypeScheme :: TypeScheme -> SolverState -> ((ExpressionType, [TypeSchemeConstraint]), SolverState)
instantiateTypeScheme scheme state =
  let (instantiated, allocated) = instantiateScheme SemanticVariable IntMap.empty scheme state
   in ((instantiatedType instantiated, instantiatedConstraints instantiated), allocated)

-- Patterns and ordinary constructor occurrences consume the checked fields directly.
-- Checked binders are distinct, so their fresh list has declaration order.
instantiateConstructorBinding ::
  ConstructorDefinition -> SolverState -> (([ExpressionType], ExpressionType), SolverState)
instantiateConstructorBinding definition state =
  let (fresh, bindings, allocated) =
        instantiateBinders IntMap.empty (nominalBinders (constructorOwner definition)) state
      field value =
        instantiateDeclarationType (constructorDefinitionName definition) bindings value
      result =
        SemanticData
          (constructorOwner definition)
          (map SemanticVariable fresh)
   in ((map field (constructorFields definition), result), allocated)

builtinTypeScheme :: BuiltinSymbol -> SemanticScheme free
builtinTypeScheme symbol =
  let PrimitiveSignature arguments result = builtinSignature symbol
      callable = fromIntegral <$> foldr SemanticFunction result arguments
   in quantifiedScheme
        [SchemeBinder variable TypeKind Nothing | variable <- nubOrd (toList callable)]
        []
        callable

-- Target binders precede method-local binders; normalize after instantiation.
instantiateMethodSignature ::
  SemanticScheme Void ->
  SchemeBinderId ->
  SemanticScheme Void ->
  SolverState ->
  ((InstantiatedScheme, IntSet.IntSet), SolverState)
instantiateMethodSignature targetScheme parameter methodScheme initial =
  let (target, allocated) = instantiateScheme absurd IntMap.empty targetScheme initial
      (method, final) =
        instantiateScheme
          absurd
          (IntMap.singleton (fromEnum parameter) (instantiatedType target))
          methodScheme
          allocated
      variables = IntSet.fromList (map fromEnum (instantiatedVariables target <> instantiatedVariables method))
      instantiated = method {instantiatedConstraints = instantiatedConstraints method <> instantiatedConstraints target}
   in ((instantiated, variables), final)
