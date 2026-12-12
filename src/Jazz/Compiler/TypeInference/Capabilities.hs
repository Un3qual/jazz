{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Capability requirement solving and evidence construction.
module Jazz.Compiler.TypeInference.Capabilities
  ( requireConstraints,
    requireRecursiveEvidence,
    validateClosedConstraint,
    solveRequirements,
    constraintEntailed,
    assumptionEvidence,
    resolveTypeSchemeConstraint,
    registerImplementation,
    implementationsOverlap,
    validateImplementationCoherence,
    checkImplementationSuperclasses,
    implementationCandidates,
    resolveCapabilityEvidence,
  )
where

import Control.DeepSeq (rnf)
import qualified Control.Monad.Trans.State.Strict as Trial
import Data.Foldable (toList, traverse_)
import Data.Functor.Identity (runIdentity)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.List ((!?))
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import qualified Data.Sequence as Seq
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    DiagnosticContext (SatisfyingConstraint),
    SourceSpan,
    setDiagnosticPrimarySpan,
  )
import Jazz.Compiler.Diagnostics.Cause
  ( TypeErrorCause (MissingExplicitConstraintImpl, OverlappingConstraintImplementations),
  )
import Jazz.Compiler.DictionaryRecipe (DictionaryRecipe (..), traverseDictionaryRecipe)
import Jazz.Compiler.Identity
  ( BinderId,
    CapabilityId,
    ImplId,
    ResolvedReference (EvidenceParameterReference),
    renderCapabilityIdIn,
  )
import Jazz.Compiler.Invariant
  ( requireInvariant,
  )
import Jazz.Compiler.Modules.Identity (SourceUnitOwner)
import Jazz.Compiler.SemanticDeclarations
  ( ClassDefinition (..),
    DeclarationEnvironment (..),
    ImplementationTemplate (..),
    SchemeConstraint (..),
    ScopeCapabilityFacts (..),
    SemanticScheme (schemeClassConstraints),
    SuperclassRecipe,
    schemeConstraintIdentity,
  )
import Jazz.Compiler.TypeInference.Capabilities.Declarations
  ( freshImplementation,
    implementationCandidates,
    implementationsOverlap,
    matchImplementationHead,
    registerImplementation,
    validateImplementationCoherence,
  )
import Jazz.Compiler.TypeInference.Computation
  ( Check,
    Requirement (..),
    Requirements,
    capture,
    context,
    emit,
    get,
    mkAmbiguousConstraintError,
    mkInferenceTypeError,
    modifyEvidence,
    put,
    stepEvidence,
    typeError,
    withDiagnosticContext,
  )
import Jazz.Compiler.TypeInference.Evidence (EvidenceHoleId (..))
import Jazz.Compiler.TypeInference.Schemes (InstantiatedScheme (..))
import Jazz.Compiler.TypeInference.Solver
  ( dereferenceType,
    diagnosticType,
    integerLiteralRangeFor,
    resolveType,
  )
import Jazz.Compiler.TypeInference.State
  ( CheckContext (..),
    EvidenceState (evidenceNextHole, evidenceTerms),
    SolverState (..),
    checkedClass,
    initialSolverState,
    restoreRigidTypeVariables,
    setRigidTypeVariables,
  )
import Jazz.Compiler.TypeInference.TypeOps (freeTypeVariables)
import Jazz.Compiler.TypeInference.Types
  ( ExpressionType,
    TypeSchemeConstraint,
  )
import Jazz.Compiler.TypeRepresentation
  ( InferenceVariable,
    SemanticType (..),
    semanticApplicationSpine,
  )

resolveTypeSchemeConstraint :: SolverState -> TypeSchemeConstraint -> TypeSchemeConstraint
resolveTypeSchemeConstraint state = fmap (resolveType state)

requireConstraints :: SourceSpan -> [TypeSchemeConstraint] -> Check [EvidenceHoleId]
requireConstraints _ [] = pure []
requireConstraints at constraints = do
  holes <- allocateEvidenceHoles (length constraints)
  emit (Seq.fromList (zipWith wanted holes constraints))
  pure holes
  where
    wanted hole (TypeSchemeConstraint capability target) = DictionaryRequirement hole at capability target

requireRecursiveEvidence :: SourceSpan -> BinderId -> Check [EvidenceHoleId]
requireRecursiveEvidence at binder = do
  holes <- allocateEvidenceHoles 1
  emit (Seq.fromList [RecursiveRequirement hole at binder | hole <- holes])
  pure holes

allocateEvidenceHoles :: Int -> Check [EvidenceHoleId]
allocateEvidenceHoles !count = stepEvidence $ \output ->
  let !first = evidenceNextHole output
   in (map EvidenceHoleId (take count [first ..]), output {evidenceNextHole = first + count})

-- A closed signature must be satisfiable even if nobody calls the binding.
-- Only occurrences need a proof in the evidence table.
validateClosedConstraint :: SourceSpan -> TypeSchemeConstraint -> Check ()
validateClosedConstraint at (TypeSchemeConstraint capability argument) = do
  inputs <- context id
  current <- get
  let owner = contextOwner inputs
      facts = declarationCapabilities (contextDeclarations inputs)
  _ <- commitEvidence owner at capability (resolveCapabilityEvidence owner facts [] capability argument current)
  pure ()

commitEvidence ::
  SourceUnitOwner -> SourceSpan -> CapabilityId -> Either Diagnostic (proof, SolverState) -> Check proof
commitEvidence owner at capability result = case result of
  Left diagnostic ->
    withDiagnosticContext (SatisfyingConstraint (renderCapabilityIdIn owner capability)) at $
      typeError (setDiagnosticPrimarySpan at diagnostic)
  Right (selected, next) -> put next >> pure selected

-- Seeds stay requests until their component knows the callee's final constraints.
-- A nested owner cannot quantify the captured monotype, so it forwards that use.
solveRequirements ::
  Maybe BinderId ->
  Map.Map BinderId [TypeSchemeConstraint] ->
  [TypeSchemeConstraint] ->
  (InferenceVariable -> Bool) ->
  Requirements ->
  Check Requirements
solveRequirements binding recursive assumptions outer requirements = do
  initial <- get
  inputs <- context id
  let facts = declarationCapabilities (contextDeclarations inputs)
      owner = contextOwner inputs
      given = zip assumptions [EvidenceParameterReference binder index | Just binder <- [binding], index <- [0 ..]]
      supplied = assumptionEvidence facts initial given
      mustDefer capability target variables =
        any (outer . toEnum) (IntSet.toList variables)
          && not (constraintEntailed supplied capability target)
      deferred requirement = case requirement of
        DictionaryRequirement _ _ capability argument ->
          let target = resolveType initial argument
           in mustDefer capability target (freeTypeVariables target)
        RecursiveRequirement _ _ binder -> Map.notMember binder recursive
      select capability target variables current =
        case Map.lookup (capability, target) supplied of
          Just proof | not (null target) -> Right (proof, current)
          -- Earlier requests may have changed the representatives in the givens.
          _ -> resolveEvidenceForTarget owner facts given capability target variables current
      satisfy at capability target variables current =
        commitEvidence owner at capability (select capability target variables current)
      satisfyRecursive at (TypeSchemeConstraint capability argument) = do
        current <- get
        let target = resolveType current argument
        satisfy at capability target (freeTypeVariables target) current
      publish hole selected =
        rnf selected `seq`
          modifyEvidence (\output -> output {evidenceTerms = IntMap.insert hole selected (evidenceTerms output)})
      solve requirement = case requirement of
        DictionaryRequirement (EvidenceHoleId hole) at capability argument -> do
          current <- get
          -- Consecutive requests for an operator chain often share a long
          -- substitution tail. Reuse the unifier's path compression.
          let (root, compressed) = dereferenceType current argument
              target = resolveType compressed root
              variables = freeTypeVariables target
          if mustDefer capability target variables
            then emit (Seq.singleton requirement)
            else do
              selected <- satisfy at capability target variables compressed
              publish hole [selected]
        RecursiveRequirement (EvidenceHoleId hole) at binder -> case Map.lookup binder recursive of
          Nothing -> emit (Seq.singleton requirement)
          -- These parameters quantify only variables local to this component.
          -- Requirements on an outer type remain ordinary deferred requests.
          Just constraints -> traverse (satisfyRecursive at) constraints >>= publish hole
  -- A wholly deferred batch has no effects; preserve its existing sequence.
  if all deferred requirements
    then pure requirements
    else snd <$> capture (traverse_ solve requirements)

assumptionEvidence ::
  ScopeCapabilityFacts ->
  SolverState ->
  [(TypeSchemeConstraint, parameter)] ->
  Map.Map (CapabilityId, ExpressionType) (DictionaryRecipe ImplId parameter [Int])
assumptionEvidence facts state assumptions =
  Map.fromList
    [ ((capability, resolveType state target), DictionaryParameter parameter path)
    | (constraint, parameter) <- assumptions,
      let (owner, target) = schemeConstraintIdentity constraint,
      (capability, path) <- Map.toAscList (Map.findWithDefault Map.empty owner (scopeSuperclassRoutes facts))
    ]

constraintEntailed :: Map.Map (CapabilityId, ExpressionType) proof -> CapabilityId -> ExpressionType -> Bool
constraintEntailed supplied capability target = Map.member (capability, target) supplied

-- Every candidate starts from the same immutable state. Only the uniquely
-- selected head's substitutions and prerequisite checks may continue.
resolveCapabilityEvidence ::
  SourceUnitOwner ->
  ScopeCapabilityFacts ->
  [(TypeSchemeConstraint, parameter)] ->
  CapabilityId ->
  ExpressionType ->
  SolverState ->
  Either Diagnostic (DictionaryRecipe ImplId parameter [Int], SolverState)
resolveCapabilityEvidence owner facts assumptions capability argument state =
  resolveEvidenceForTarget owner facts assumptions capability target (freeTypeVariables target) state
  where
    target = resolveType state argument

resolveEvidenceForTarget ::
  SourceUnitOwner ->
  ScopeCapabilityFacts ->
  [(TypeSchemeConstraint, parameter)] ->
  CapabilityId ->
  ExpressionType ->
  IntSet.IntSet ->
  SolverState ->
  Either Diagnostic (DictionaryRecipe ImplId parameter [Int], SolverState)
resolveEvidenceForTarget owner facts assumptions capability target variables state
  | not (IntSet.null variables),
    Just given <- Map.lookup (capability, target) (assumptionEvidence facts state assumptions) =
      Right (given, state)
  | SemanticVariable variable <- fst (semanticApplicationSpine target),
    isNothing (integerLiteralRangeFor state variable) =
      Left ambiguous
  | otherwise = case candidates of
      [] | not (IntSet.null unresolvedTargetVariables) -> Left ambiguous
      [] ->
        Left (mkInferenceTypeError owner (MissingExplicitConstraintImpl name (diagnosticType state target)))
      [(template, instantiated, matched)] -> do
        let headTarget = instantiatedType instantiated
            prerequisites = instantiatedConstraints instantiated
        (required, supplied) <- Trial.runStateT (traverse solvePrerequisite prerequisites) matched
        (parents, checked) <- case implementationSuperclasses template of
          Just recipes -> Right (map (instantiateSuperclass facts required) recipes, supplied)
          -- Header validation may consult a later implementation before its plan
          -- is published. All successful checked declarations retain the result.
          Nothing ->
            Trial.runStateT
              ( traverse
                  solvePrerequisite
                  [ TypeSchemeConstraint superclass headTarget
                  | superclass <- classSuperclasses (checkedClass facts capability)
                  ]
              )
              supplied
        let arguments = required <> parents
        Right (DictionaryImplementation (implementationIdentity template) arguments, checked)
      _
        | IntSet.null variables ->
            Left (mkInferenceTypeError owner (OverlappingConstraintImplementations name target))
        | otherwise -> Left ambiguous
  where
    name = renderCapabilityIdIn owner capability
    unresolvedTargetVariables =
      IntSet.filter
        (isNothing . integerLiteralRangeFor state . toEnum)
        variables
    ambiguous = mkAmbiguousConstraintError owner capability target
    templates = implementationCandidates facts capability target
    candidates =
      [ (template, instantiated, matched)
      | template <- templates,
        Just (instantiated, matched) <- [Trial.runStateT (trial template) state]
      ]
    trial template = do
      Trial.modify' $ \current ->
        setRigidTypeVariables (solverRigidTypeVars current <> unresolvedTargetVariables) current
      instantiated <- matchImplementationHead target template
      Trial.modify' (restoreRigidTypeVariables state)
      pure instantiated
    solvePrerequisite constraint =
      let (requiredCapability, required) = schemeConstraintIdentity constraint
       in Trial.StateT (resolveCapabilityEvidence owner facts assumptions requiredCapability required)

-- Validate the generic promise once, then abstract its selected evidence over
-- the declaration's own binders. No inference variables escape this boundary.
checkImplementationSuperclasses ::
  SourceUnitOwner -> ScopeCapabilityFacts -> ImplementationTemplate -> Either Diagnostic ScopeCapabilityFacts
checkImplementationSuperclasses owner facts template
  | Just _ <- implementationSuperclasses template = Right facts
  | otherwise = do
      let (instantiated, allocated) = Trial.runState (freshImplementation template) initialSolverState
          target = instantiatedType instantiated
          rigid = setRigidTypeVariables (IntSet.fromList (map fromEnum (toList target))) allocated
      (recipes, _) <- Trial.runStateT (traverse (check instantiated) parents) rigid
      rnf recipes `seq` pure (publish recipes)
  where
    parents = classSuperclasses (checkedClass facts (implementationCapability template))
    publish recipes = registerImplementation (template {implementationSuperclasses = Just recipes}) facts
    check instantiated parent =
      Trial.StateT $
        resolveCapabilityEvidence
          owner
          facts
          (reverse (zip (instantiatedConstraints instantiated) [0 ..]))
          parent
          (instantiatedType instantiated)

-- Projection preserves the target of its supplied dictionary, so templates need
-- no bound-type substitution or fresh metavariables during instantiation.
instantiateSuperclass ::
  ScopeCapabilityFacts ->
  [DictionaryRecipe ImplId parameter [Int]] ->
  SuperclassRecipe ->
  DictionaryRecipe ImplId parameter [Int]
instantiateSuperclass facts arguments =
  runIdentity . traverseDictionaryRecipe pure parameter
  where
    parameter index path = pure (project path (at index arguments))
    project [] evidence = evidence
    project path (DictionaryParameter argument supplied) = DictionaryParameter argument (supplied <> path)
    project (slot : rest) (DictionaryImplementation identity prerequisites) =
      let selected =
            requireInvariant
              "missing superclass implementation"
              (Map.lookup identity (scopeImplementations facts))
          offset = length (schemeClassConstraints (implementationScheme selected))
       in project rest (at (offset + slot) prerequisites)
    at index = requireInvariant "missing superclass evidence argument" . (!? index)
