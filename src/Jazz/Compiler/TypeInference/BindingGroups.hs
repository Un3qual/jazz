{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE OverloadedStrings #-}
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
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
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
import Jazz.Compiler.Invariant
  ( requireInvariant,
  )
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
  )
import Jazz.Compiler.TypeInference.State
  ( CheckContext (..),
    SolverState (solverNextTypeVar, solverVariableKinds),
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
import Jazz.Compiler.TypeRepresentation (InferenceVariable)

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
  let requirements = foldMap checkedBindingRequirements checked
  bodyState <- get
  let outside = variableIsOuter (componentOuterLevel component) bodyState
  defaultIntegerLiterals (componentOuterLevel component) (const False)
  checkComponentUniversals component
  completedState <- get
  facts <- context (declarationCapabilities . contextDeclarations)
  let indexed = indexComponentRequirements facts completedState requirements
      completed = [(member, closeComponentBinding outside indexed completedState member) | member <- checked]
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
  (InferenceVariable -> Bool) -> ComponentRequirements -> SolverState -> BindingCheck -> GeneralizedBinding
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
  ComponentRequirements ->
  SolverState ->
  ExpressionType ->
  GeneralizedBinding
generalizedOrdinaryBinding environmentVariables requirements state expressionType =
  let resolvedType = resolveType state expressionType
      variables =
        nubIntOn fromEnum $
          filter (not . environmentVariables) (Foldable.toList resolvedType)
      schemeVariables = IntSet.fromList (map fromEnum variables)
      inferredClassConstraints = componentConstraintsFor schemeVariables requirements
   in GeneralizedBinding
        ( abstractScheme
            [ SchemeBinder
                variable
                ( requireInvariant
                    ("missing generalized variable kind " <> show variable)
                    (IntMap.lookup (fromEnum variable) (solverVariableKinds state))
                )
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
  Requirements ->
  CheckedSignature ->
  SolverState ->
  [Diagnostic]
undeclaredSignatureConstraintErrors owner facts name requirements signature state = map report missing
  where
    variables = IntSet.fromList (map fromEnum (signatureVariableOrder signature))
    declared = assumptionEvidence facts state (map (,()) (signatureConstraints signature))
    missing =
      nubOrd
        [ requirement
        | owned <- Foldable.toList requirements,
          original <- requirementConstraints owned,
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

-- A solved component owns one constraint index. Members select only constraints
-- whose variables they quantify; unrelated peers do not rescan every requirement.
type ComponentRequirements = IntMap.IntMap (IntMap.IntMap (IntSet.IntSet, TypeSchemeConstraint))

indexComponentRequirements :: ScopeCapabilityFacts -> SolverState -> Requirements -> ComponentRequirements
indexComponentRequirements facts state requirements =
  IntMap.fromListWith
    IntMap.union
    [ (variable, IntMap.singleton index (variables, constraint))
    | (index, constraint) <- zip [0 ..] normalized,
      let variables = freeTypeVariables (snd (schemeConstraintIdentity constraint)),
      -- A member that quantifies the whole set must also quantify its least variable.
      Just variable <- [IntSet.lookupMin variables]
    ]
  where
    normalized =
      normalizeConstraints
        (scopeSuperclassRoutes facts)
        [ TypeSchemeConstraint capability (resolveType state target)
        | owned <- Foldable.toList requirements,
          constraint <- requirementConstraints owned,
          let (capability, target) = schemeConstraintIdentity constraint
        ]

componentConstraintsFor :: IntSet.IntSet -> ComponentRequirements -> [TypeSchemeConstraint]
componentConstraintsFor quantified indexed =
  [constraint | (variables, constraint) <- IntMap.elems selected, variables `IntSet.isSubsetOf` quantified]
  where
    selected =
      IntMap.unions [IntMap.findWithDefault IntMap.empty variable indexed | variable <- IntSet.toList quantified]
