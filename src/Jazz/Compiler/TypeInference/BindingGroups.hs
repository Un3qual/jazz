{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE TupleSections #-}

-- | Binding component preparation, generalization, and evidence publication.
module Jazz.Compiler.TypeInference.BindingGroups
  ( BindingPlan (..),
    BindingExpectation (..),
    plannedName,
    BindingCheck (..),
    ComponentPlan (componentBindings),
    prepareComponent,
    completeComponent,
  )
where

import Data.Containers.ListUtils (nubIntOn, nubOrd)
import qualified Data.Foldable as Foldable
import Data.Graph (flattenSCC, stronglyConnComp)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Void (absurd)
import Jazz.Compiler.AST
  ( NodeId,
    ResolvedBinding (..),
    SourceSignature,
    WorkSite (workLocation),
    resolvedBindingName,
    workIdentity,
  )
import Jazz.Compiler.CheckedSyntax
  ( CheckedBinding,
  )
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    DiagnosticContext (CheckingBinding),
    SourceSpan,
    mkTypeErrorDiagnostic,
    setDiagnosticPrimarySpan,
  )
import Jazz.Compiler.Diagnostics.Cause (TypeErrorCause (..))
import Jazz.Compiler.Identity
  ( BinderId,
    Declaration (..),
    ResolvedBinder (..),
    binderIdentity,
    renderCapabilityIdIn,
  )
import Jazz.Compiler.Invariant (requireInvariant)
import Jazz.Compiler.Modules.Identity (SourceUnitOwner)
import Jazz.Compiler.Modules.Resolver.NameScope (NameResolution (nameResolutionSpan))
import Jazz.Compiler.Name (ResolvedName, resolvedNameMemberText)
import Jazz.Compiler.SemanticDeclarations
  ( DeclarationEnvironment (..),
    SchemeBinder (SchemeBinder),
    SchemeConstraint (TypeSchemeConstraint),
    ScopeCapabilityFacts (scopeSuperclassRoutes),
    SemanticBinding (RecursiveTypeBinding, SchemeTypeBinding),
    abstractScheme,
    normalizeConstraints,
    schemeConstraintIdentity,
  )
import Jazz.Compiler.TypeInference.Capabilities
  ( assumptionEvidence,
    constraintEntailed,
    requireConstraints,
    resolveTypeSchemeConstraint,
    solveRequirements,
  )
import Jazz.Compiler.TypeInference.Computation
  ( Check,
    Requirement (..),
    Requirements,
    TypedExpr,
    capture,
    checkedBinding,
    context,
    defaultIntegerLiterals,
    emit,
    get,
    mkUndeclaredSignatureConstraintError,
    requirementConstraints,
    step,
    typeError,
    withDiagnosticContext,
  )
import Jazz.Compiler.TypeInference.Evidence (bindingExecution)
import Jazz.Compiler.TypeInference.Solver
  ( freshTypeVar,
    resolveType,
    variableIsOuter,
    variableKind,
  )
import Jazz.Compiler.TypeInference.State
  ( CheckContext (..),
    SolverState (solverNextTypeVar),
  )
import Jazz.Compiler.TypeInference.TypeElaboration
  ( CheckedSignature (..),
    signatureVariableOrder,
  )
import qualified Jazz.Compiler.TypeInference.TypeElaboration as Elaboration
import Jazz.Compiler.TypeInference.TypeOps
  ( freeTypeVariables,
  )
import Jazz.Compiler.TypeInference.Types
  ( ExpressionType,
    TypeBinding,
    TypeEnv,
    TypeScheme,
    TypeSchemeConstraint,
    insertResolvedTypeBinding,
  )
import Jazz.Compiler.TypeRepresentation (InferenceVariable, SemanticType (SemanticVariable))

data BindingPlan = BindingPlan
  { plannedSite :: WorkSite,
    plannedBinder :: ResolvedBinder,
    plannedExpectation :: BindingExpectation
  }

data BindingExpectation
  = InferBinding
  | CheckSignature CheckedSignature
  | CheckRecursiveSeed ExpressionType

plannedName :: BindingPlan -> ResolvedName
plannedName = declarationName . binderDeclaration . plannedBinder

data ComponentPlan = ComponentPlan
  { componentBindings :: NonEmpty BindingPlan,
    componentOuterLevel :: Int
  }

data BindingCheck = BindingCheck
  { checkedBindingPlan :: BindingPlan,
    checkedBindingValue :: TypedExpr,
    checkedBindingRequirements :: Requirements
  }

data GeneralizedBinding = GeneralizedBinding
  { generalizedScheme :: TypeScheme,
    generalizedConstraints :: [TypeSchemeConstraint]
  }

-- Complete the already-checked component under one solver/defaulting boundary.
completeComponent ::
  TypeEnv -> ComponentPlan -> [BindingCheck] -> Check (TypeEnv, [(NodeId, CheckedBinding)])
completeComponent preparedEnv component checked = do
  bodyState <- get
  let outside = variableIsOuter (componentOuterLevel component) bodyState
  defaultIntegerLiterals (componentOuterLevel component) (const False)
  checkComponentUniversals component
  completedState <- get
  facts <- context (declarationCapabilities . contextDeclarations)
  let routes = scopeSuperclassRoutes facts
      propagated = propagateRecursiveConstraints outside completedState (normalizeConstraints routes) checked
      constraints member = case checked of
        [_] -> \quantified ->
          normalizeConstraints routes $
            filter (quantifiesConstraint quantified . constraintVariables) (directBindingConstraints completedState member)
        _ -> const (Map.findWithDefault [] (memberBinder member) propagated)
      completed =
        [(member, closeComponentBinding outside (constraints member) completedState member) | member <- checked]
  let recursive =
        Map.fromList
          [ (binderIdentity (plannedBinder plan), generalizedConstraints binding)
          | (member, binding) <- completed,
            let plan = checkedBindingPlan member,
            CheckRecursiveSeed _ <- [plannedExpectation plan]
          ]
  residual <- traverse (uncurry (solveComponentBinding recursive outside)) completed
  emit (Foldable.fold residual)
  let published =
        foldl'
          ( \env (member, binding) ->
              publishComponentBinding
                (checkedBindingPlan member)
                (SchemeTypeBinding (generalizedScheme binding))
                env
          )
          preparedEnv
          completed
  pure (published, checkedComponentBindings completed)

prepareComponent ::
  Bool -> NonEmpty ResolvedBinding -> TypeEnv -> Check (ComponentPlan, TypeEnv)
prepareComponent recursive members environment = do
  initial <- get
  prepared <- traverse prepare members
  let publish env plan = case plannedExpectation plan of
        CheckSignature signature ->
          publishComponentBinding
            plan
            (SchemeTypeBinding (generalizedScheme (generalizedExplicitSignatureBinding initial signature)))
            env
        CheckRecursiveSeed seed -> publishComponentBinding plan (RecursiveTypeBinding seed) env
        InferBinding -> env
  pure (ComponentPlan prepared (fromEnum (solverNextTypeVar initial)), foldl' publish environment prepared)
  where
    prepare binding = do
      expectation <- case resolvedBindingSignature binding of
        Just signature -> CheckSignature <$> inferBindingSignature (resolvedBindingName binding) signature
        Nothing
          | recursive -> CheckRecursiveSeed <$> step freshTypeVar
          | otherwise -> pure InferBinding
      pure (BindingPlan (resolvedBindingSite binding) (resolvedBindingBinder binding) expectation)

inferBindingSignature ::
  ResolvedName -> (SourceSpan, SourceSignature) -> Check CheckedSignature
inferBindingSignature name (at, payload) = do
  inputs <- context id
  checked <-
    step
      ( Elaboration.checkSignature
          ((contextNames inputs) {nameResolutionSpan = at})
          (contextDeclarations inputs)
          (resolvedNameMemberText name)
          payload
      )
  signature <- either typeError pure checked
  (_, owned) <-
    capture $
      requireConstraints
        at
        [constraint | constraint <- signatureConstraints signature, all Foldable.null constraint]
  _ <- solveRequirements Nothing Map.empty [] (const False) owned
  pure signature

checkedComponentBindings :: [(BindingCheck, GeneralizedBinding)] -> [(NodeId, CheckedBinding)]
checkedComponentBindings completed = map build completed
  where
    build (member, binding) =
      let plan = checkedBindingPlan member
       in ( workIdentity (plannedSite plan),
            checkedBinding
              (plannedBinder plan)
              (bindingExecution (generalizedScheme binding))
              (snd (checkedBindingValue member))
          )

-- Every promised quantifier is validated after peer equations and literal defaults.
checkComponentUniversals :: ComponentPlan -> Check ()
checkComponentUniversals component = do
  checked <- get
  case [ (plannedName plan, signature)
       | plan <- Foldable.toList (componentBindings component),
         CheckSignature signature <- [plannedExpectation plan],
         not
           ( Elaboration.universalVariablesValid
               (IntSet.fromList (map fromEnum (signatureVariableOrder signature)))
               (componentOuterLevel component)
               checked
           )
       ] of
    [] -> pure ()
    (name, signature) : _ ->
      typeError $
        setDiagnosticPrimarySpan
          (signatureSpan signature)
          (mkTypeErrorDiagnostic (InvalidUniversalSignature (resolvedNameMemberText name)))

closeComponentBinding ::
  (InferenceVariable -> Bool) ->
  (IntSet.IntSet -> [TypeSchemeConstraint]) ->
  SolverState ->
  BindingCheck ->
  GeneralizedBinding
closeComponentBinding outside requirements state member =
  case plannedExpectation (checkedBindingPlan member) of
    CheckSignature signature -> generalizedExplicitSignatureBinding state signature
    _ -> generalizedOrdinaryBinding outside requirements state (fst (checkedBindingValue member))

solveComponentBinding ::
  Map.Map BinderId [TypeSchemeConstraint] ->
  (InferenceVariable -> Bool) ->
  BindingCheck ->
  GeneralizedBinding ->
  Check Requirements
solveComponentBinding recursive outside member binding =
  withDiagnosticContext
    (CheckingBinding (resolvedNameMemberText (plannedName plan)))
    (workLocation (plannedSite plan))
    $ do
      initial <- get
      inputs <- context id
      let diagnostics = case plannedExpectation plan of
            CheckSignature signature ->
              undeclaredSignatureConstraintErrors
                (contextOwner inputs)
                (declarationCapabilities (contextDeclarations inputs))
                (resolvedNameMemberText (plannedName plan))
                recursive
                owned
                signature
                initial
            _ -> []
      case diagnostics of
        [] ->
          solveRequirements
            (Just (binderIdentity (plannedBinder plan)))
            recursive
            (generalizedConstraints binding)
            outside
            owned
        diagnostic : _ -> typeError diagnostic
  where
    plan = checkedBindingPlan member
    owned = checkedBindingRequirements member

publishComponentBinding ::
  BindingPlan ->
  TypeBinding ->
  TypeEnv ->
  TypeEnv
publishComponentBinding plan = insertResolvedTypeBinding (plannedBinder plan)

generalizedOrdinaryBinding ::
  (InferenceVariable -> Bool) ->
  (IntSet.IntSet -> [TypeSchemeConstraint]) ->
  SolverState ->
  ExpressionType ->
  GeneralizedBinding
generalizedOrdinaryBinding outside requirements state expressionType =
  let resolvedType = resolveType state expressionType
      variables = generalizationVariables outside resolvedType
      schemeVariables = IntSet.fromList (map fromEnum variables)
      inferredClassConstraints = requirements schemeVariables
   in GeneralizedBinding
        ( abstractScheme
            [ SchemeBinder
                variable
                (variableKind state variable)
                Nothing
            | variable <- variables
            ]
            inferredClassConstraints
            resolvedType
        )
        inferredClassConstraints

generalizedExplicitSignatureBinding ::
  SolverState ->
  CheckedSignature ->
  GeneralizedBinding
generalizedExplicitSignatureBinding state signature =
  GeneralizedBinding
    (fmap absurd (signatureDeclaration signature))
    (map (resolveTypeSchemeConstraint state) (signatureConstraints signature))

undeclaredSignatureConstraintErrors ::
  SourceUnitOwner ->
  ScopeCapabilityFacts ->
  Text ->
  Map.Map BinderId [TypeSchemeConstraint] ->
  Requirements ->
  CheckedSignature ->
  SolverState ->
  [Diagnostic]
undeclaredSignatureConstraintErrors owner facts name recursive requirements signature state = map report missing
  where
    variables =
      foldMap
        (freeTypeVariables . resolveType state . SemanticVariable)
        (signatureVariableOrder signature)
    declared = assumptionEvidence facts state (map (,()) (signatureConstraints signature))
    missing =
      nubOrd
        [ requirement
        | owned <- Foldable.toList requirements,
          original <- requirementConstraints recursive owned,
          let requirement = resolveTypeSchemeConstraint state original,
          let (capability, target) = schemeConstraintIdentity requirement,
          not (Foldable.null target),
          all ((`IntSet.member` variables) . fromEnum) target,
          not (constraintEntailed declared capability target)
        ]
    report requirement =
      let (capability, target) = schemeConstraintIdentity requirement
       in mkUndeclaredSignatureConstraintError
            owner
            name
            (renderCapabilityIdIn owner capability)
            target
            (signatureSpan signature)

generalizationVariables :: (InferenceVariable -> Bool) -> ExpressionType -> [InferenceVariable]
generalizationVariables outside = nubIntOn fromEnum . filter (not . outside) . Foldable.toList

constraintVariables :: TypeSchemeConstraint -> IntSet.IntSet
constraintVariables = freeTypeVariables . snd . schemeConstraintIdentity

quantifiesConstraint :: IntSet.IntSet -> IntSet.IntSet -> Bool
quantifiesConstraint quantified variables =
  not (IntSet.null variables) && variables `IntSet.isSubsetOf` quantified

memberBinder :: BindingCheck -> BinderId
memberBinder = binderIdentity . plannedBinder . checkedBindingPlan

directBindingConstraints :: SolverState -> BindingCheck -> [TypeSchemeConstraint]
directBindingConstraints state member =
  [ TypeSchemeConstraint capability (resolveType state target)
  | DictionaryRequirement _ _ capability target <- Foldable.toList (checkedBindingRequirements member)
  ]

-- A constraint crosses only calls to unsigned recursive seeds. An explicit
-- signature is instantiated at each occurrence and already emits its own requests.
propagateRecursiveConstraints ::
  (InferenceVariable -> Bool) ->
  SolverState ->
  ([TypeSchemeConstraint] -> [TypeSchemeConstraint]) ->
  [BindingCheck] ->
  Map.Map BinderId [TypeSchemeConstraint]
propagateRecursiveConstraints outside state normalize members =
  Map.map lookupNormalized assigned
  where
    lookupNormalized indices =
      requireInvariant "missing normalized recursive constraints" (Map.lookup indices normalized)
    unsigned =
      [ (memberBinder member, member)
      | member <- members,
        CheckRecursiveSeed _ <- [plannedExpectation (checkedBindingPlan member)]
      ]
    quantified =
      Map.fromList
        [ (binder, IntSet.fromList (map fromEnum (generalizationVariables outside target)))
        | (binder, member) <- unsigned,
          let target = resolveType state (fst (checkedBindingValue member))
        ]
    callees =
      Map.fromListWith
        Set.union
        [ (caller, Set.singleton callee)
        | (caller, member) <- unsigned,
          RecursiveRequirement _ _ callee <- Foldable.toList (checkedBindingRequirements member)
        ]
    authored =
      zip
        [0 ..]
        [ (binder, constraint)
        | (binder, member) <- unsigned,
          constraint <- directBindingConstraints state member
        ]
    byIndex = IntMap.fromDistinctAscList [(index, constraint) | (index, (_, constraint)) <- authored]
    originsByVariables =
      Map.fromListWith
        (Map.unionWith IntSet.union)
        [ (variables, Map.singleton binder (IntSet.singleton index))
        | (index, (binder, constraint)) <- authored,
          let variables = constraintVariables constraint,
          not (IntSet.null variables)
        ]
    originsByEligibleBinders =
      Map.fromListWith
        (Map.unionWith IntSet.union)
        [ (Map.keysSet (Map.filter (IntSet.isSubsetOf variables) quantified), direct)
        | (variables, direct) <- Map.toList originsByVariables
        ]
    assigned = Map.foldlWithKey' collect Map.empty originsByEligibleBinders
    collect earlier eligible direct = Map.unionWith IntSet.union earlier (propagate eligible direct)
    constraintAt index = requireInvariant "unknown recursive constraint index" (IntMap.lookup index byIndex)
    normalized =
      Map.fromSet
        (normalize . map constraintAt . IntSet.toAscList)
        (Set.fromList (Map.elems assigned))

    -- Requests with the same eligible bindings share an induced call graph. Every
    -- member of an eligible SCC receives the same obligations in source order.
    propagate eligible direct = foldl' publish Map.empty components
      where
        components =
          stronglyConnComp
            [ (binder, binder, Set.toList (dependencies binder))
            | binder <- Set.toList eligible
            ]
        dependencies binder = Map.findWithDefault Set.empty binder callees
        publish earlier component =
          let binders = flattenSCC component
              required = foldMap (requirementsOf earlier) binders
           in if IntSet.null required
                then earlier
                else foldl' (\published binder -> Map.insert binder required published) earlier binders
        requirementsOf earlier binder =
          Map.findWithDefault IntSet.empty binder direct
            <> foldMap (\callee -> Map.findWithDefault IntSet.empty callee earlier) (dependencies binder)
