{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

module Jazz.Compiler.Semantics.BindingSignature.InferenceOwnershipTests
  ( inferenceOwnershipTests,
  )
where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Control.Monad (void)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.Diagnostics (diagnosticPrimarySpan, diagnosticTypeError)
import Jazz.Compiler.Diagnostics.Cause (TypeErrorCause (UnificationError), UnificationFailure (..))
import Jazz.Compiler.Identity
  ( BinderId (..),
    CapabilityId (..),
    Declaration (..),
    NodeId (..),
    ResolvedBinder (..),
    ResolvedReference (..),
    SelectedOccurrence (..),
  )
import Jazz.Compiler.Modules.Identity (SourceUnitOwner (..), standaloneModulePath)
import Jazz.Compiler.Modules.Resolver.NameScope (NameResolution)
import Jazz.Compiler.Name
  ( NameNamespace (CapabilityNamespace, ValueNamespace),
    QualifiedName (..),
    ResolvedName,
    mkIdentifier,
    resolvedLocalName,
  )
import Jazz.Compiler.SemanticDeclarations
  ( IntegerLiteralRange (..),
    SchemeBinder (..),
    SchemeConstraint (..),
    SchemeVariable (..),
    SemanticBinding (..),
    SemanticScheme (..),
    monomorphicScheme,
  )
import Jazz.Compiler.Semantics.BindingSignature.Shared (assertSourceSingleErrorContainsWithoutPrelude)
import Jazz.Compiler.SourceSpan (pointSpan)
import Jazz.Compiler.TypeInference.Capabilities (requireConstraints)
import qualified Jazz.Compiler.TypeInference.Computation as Check
import Jazz.Compiler.TypeInference.Evidence (EvidenceHoleId (..))
import Jazz.Compiler.TypeInference.Instantiation (instantiateEnvBinding)
import Jazz.Compiler.TypeInference.Schemes (InstantiatedScheme (..), instantiateScheme)
import Jazz.Compiler.TypeInference.Solver
  ( applySubstitution,
    freshTypeVar,
    freshTypeVariableOfKind,
    freshTypeVars,
    recordIntegerLiteral,
    resolveType,
    resolveTypeHead,
    unifyTypes,
    variableIsOuter,
  )
import Jazz.Compiler.TypeInference.State
  ( CheckContext (..),
    CheckState (..),
    EvidenceState (..),
    SolverState (..),
    initialCheckState,
    initialSolverState,
  )
import Jazz.Compiler.TypeInference.TypeElaboration
  ( CheckedSignature (..),
    checkSignature,
    signatureVariableOrder,
    universalVariablesValid,
  )
import Jazz.Compiler.TypeInference.TypeOps
  ( freeTypeVariables,
  )
import Jazz.Compiler.TypeInference.Types (insertResolvedTypeBinding)
import Jazz.Compiler.TypeRepresentation
  ( Kind (..),
    NumericType (..),
    SemanticType (..),
    pattern SemanticFunction,
    pattern SemanticList,
    pattern SemanticNamedConstructor,
    pattern SemanticVariable,
  )
import qualified Jazz.Compiler.TypeRepresentation as TypeRep
import Jazz.Compiler.Validation (emptyValidationFacts, firstValidationError)
import qualified Jazz.Compiler.Validation.Purity as Purity
import Jazz.TestCore (fixtureNames)
import Jazz.TestHarness
  ( NamedTest,
    assertContains,
    assertEqual,
    failTest,
  )

inferenceOwnershipTests :: [NamedTest]
inferenceOwnershipTests =
  [ ("invalid implementation bodies reject their module", testImplChecksPreserveRollback),
    ("bulk variable allocation preserves order and solver constraints", testFreshTypeVarsPreservesSolverState),
    ("scalar allocation leaves unrelated inference inputs lazy", testScalarAllocationDemand),
    ("validation collection and completion leave unrelated inputs lazy", testValidationDemand),
    ("monomorphic use sites share variables without fresh allocation", testMonomorphicUseSitesShareVariables),
    ("scheme instantiation resolves replacements and preserves raw constraints", testSchemeInstantiationReplacements),
    ("fresh scheme types detach their allocation identity", testFreshSchemeTypeDemand),
    ("solver resolves long substitution chains and compound types", testSolverResolvesLongSubstitutionChains),
    ("type substitution inserts replacements without rewriting them", testSubstitutionPreservesReplacement),
    ("unification path-compresses traversed substitution chains", testUnificationPathCompressesSubstitutionChains),
    ("solver preserves occurs, rigid, and numeric constraints", testSolverPreservesBindingConstraints),
    ("implicit and explicit instantiation reject incompatible kinds", testInstantiationRejectsKindMismatch),
    ("type operations collect recursive free variables", testTypeOpsCollectRecursiveFreeVariables),
    ("levels lower reachable variables and reject escaping quantifiers", testInferenceLevels),
    ("numeric completion respects levels, terminal results and rigidity", testNumericCompletionOwnership),
    ("coalesced numeric bounds retain a located range failure", testNumericCompletionProvenance),
    ("binding publication removes shadowed identities", testResolvedBindingShadowing),
    ("checked signature instantiation allocates ordered variables", testSignatureInstantiationAllocatesOrderedVariables),
    ("rejected signature checking preserves solver state", testRejectedSignaturePreservesSolverState)
  ]

testInstantiationRejectsKindMismatch :: IO ()
testInstantiationRejectsKindMismatch =
  mapM_
    (\call -> assertSourceSingleErrorContainsWithoutPrelude (definition <> call) "kind mismatch")
    ["left (Box [True]).", "(left @Box) (Box [True])."]
  where
    definition = "data Box f = Box f(Bool).\nleft : f(a) -> Bool.\nleft = \\(_) -> True.\n"

-- A representative's allocation ID can be new even when its owner is outer.
testNumericCompletionOwnership :: IO ()
testNumericCompletionOwnership = do
  let at = pointSpan 3 5
      allocated = snd (freshTypeVars 7 initialSolverState)
      constrained =
        foldr
          (\index -> recordIntegerLiteral at index 1)
          allocated
          [0, 3, 4, 5, 6]
      guarded =
        constrained
          { solverVariableLevels = IntMap.singleton 3 0,
            solverRigidTypeVars = IntSet.singleton 6
          }
      complete boundary protected solver =
        Check.runCheck
          (error "successful numeric completion demanded context")
          (initialCheckState {checkSolver = solver})
          (Check.defaultIntegerLiterals boundary protected)
  case complete 3 (== 5) guarded of
    Left failure -> failTest (Text.pack (show failure))
    Right ((), wanted, next) -> do
      assertEqual "numeric completion emits no dictionary requests" True (Seq.null wanted)
      assertEqual
        "only the eligible representative defaults to Int64"
        (SemanticNumeric NumericInt64)
        (resolveType (checkSolver next) (SemanticVariable 4))
      assertEqual
        "old, lowered, terminal and rigid restrictions remain"
        [0, 3, 5, 6]
        (IntMap.keys (solverLiteralRanges (checkSolver next)))
  let migrated =
        recordIntegerLiteral at 2 1 $
          (snd (freshTypeVars 9 initialSolverState)) {solverVariableLevels = IntMap.singleton 8 0}
  case unifyTypes (SemanticVariable 2) (SemanticVariable 8) migrated of
    Left failure -> failTest (Text.pack (show failure))
    Right linked -> case complete 4 (const False) linked of
      Left failure -> failTest (Text.pack (show failure))
      Right ((), _, next) -> do
        assertEqual "restriction follows the lowered representative" [8] (IntMap.keys (solverLiteralRanges linked))
        assertEqual
          "a newer ID does not override outer ownership"
          (SemanticVariable 8)
          (resolveType (checkSolver next) (SemanticVariable 8))

testNumericCompletionProvenance :: IO ()
testNumericCompletionProvenance = do
  let origin = pointSpan 3 5
      incoming = pointSpan 7 2
      huge = 2 ^ (80 :: Int)
      constrained =
        recordIntegerLiteral incoming 4 huge $
          recordIntegerLiteral origin 1 1 $
            snd (freshTypeVars 5 initialSolverState)
      unused = error "numeric range failure demanded declaration inputs"
      inputs = CheckContext (StandaloneSourceUnit standaloneModulePath) unused unused unused Nothing
  case unifyTypes (SemanticVariable 4) (SemanticVariable 1) constrained of
    Left failure -> failTest (Text.pack (show failure))
    Right linked -> do
      let expected = IntMap.singleton 1 (IntegerLiteralRange 1 origin huge incoming)
      assertEqual "merging removes the obsolete representative" expected (solverLiteralRanges linked)
      let completion =
            Check.runCheck
              inputs
              (initialCheckState {checkSolver = linked})
              (Check.defaultIntegerLiterals 0 (const False))
      case completion of
        Right _ -> failTest "out-of-range default accepted"
        Left failure -> do
          assertEqual "failure pinpoints the overflowing literal" (Just incoming) (diagnosticPrimarySpan failure)
          case diagnosticTypeError failure of
            Just (UnificationError Nothing (LiteralTypeViolation lower upper _)) ->
              assertEqual "failure retains the combined bounds" (1, huge) (lower, upper)
            _ -> failTest ("expected a numeric range failure: " <> Text.pack (show failure))
      assertEqual "rejected completion leaves its input snapshot intact" expected (solverLiteralRanges linked)

testInferenceLevels :: IO ()
testInferenceLevels = do
  let (outer, root) = freshTypeVar initialSolverState
      (inner, nested) = freshTypeVar root
      (rigid, _, allocated) = freshTypeVariableOfKind TypeKind nested
      variables = IntSet.singleton (fromEnum rigid)
      check current = case unifyTypes outer (SemanticFunction inner (SemanticVariable rigid)) current of
        Left failure -> error (show failure)
        Right next -> ((), snd (freshTypeVar next))
      (_, lowered) = check allocated
      (_, checked) = check allocated
  assertEqual "fresh inner variable is local" False (variableIsOuter 1 allocated rigid)
  assertEqual "linking from the outer variable lowers the rigid target" True (variableIsOuter 1 lowered rigid)
  assertEqual "linking lowers every compound child" True (all (variableIsOuter 1 lowered) inner)
  assertEqual "signature escape is rejected" False (universalVariablesValid variables 1 checked)

testResolvedBindingShadowing :: IO ()
testResolvedBindingShadowing = do
  let owner = StandaloneSourceUnit standaloneModulePath
      name = resolvedLocalName ValueNamespace (mkIdentifier "captured")
      reference index = LexicalReference (BinderId (owner, NodeId index))
      original = reference 0
      shared = reference 1
      replacement = reference 2
      captured = SchemeTypeBinding (monomorphicScheme (SemanticVariable 0))
      closed = SchemeTypeBinding (monomorphicScheme SemanticBool)
      environment = Map.fromList [(original, captured), (shared, captured)]
      binder = ResolvedBinder (Declaration replacement name) (Just original)
      shadowedEnvironment = insertResolvedTypeBinding binder closed environment
  assertEqual
    "shadow publication retains the new closed binding"
    [shared, replacement]
    (Map.keys shadowedEnvironment)

testSchemeInstantiationReplacements :: IO ()
testSchemeInstantiationReplacements = do
  let supplied = SemanticTuple [SemanticVariable 0, SemanticBool]
      captured _ = SemanticList (SemanticVariable 1)
      capability = CapabilityId (capabilityName "Equatable")
      scheme :: SemanticScheme Int
      scheme =
        SemanticScheme
          [SchemeBinder 0 TypeKind Nothing, SchemeBinder 1 TypeKind Nothing]
          [ TypeSchemeConstraint capability $
              SemanticTuple [SemanticVariable (BoundVariable 0), SemanticVariable (FreeVariable 0)]
          ]
          ( SemanticFunction
              (SemanticVariable (BoundVariable 0))
              (SemanticTuple [SemanticVariable (FreeVariable 0), SemanticVariable (BoundVariable 1)])
          )
      state =
        initialSolverState
          { solverNextTypeVar = 8,
            solverSubstitution = IntMap.fromList [(0, SemanticChar), (1, SemanticText)]
          }
      (instantiated, allocated) = instantiateScheme captured (IntMap.singleton 0 supplied) scheme state
  assertEqual "only unsupplied binders allocate" [8] (instantiatedVariables instantiated)
  assertEqual "fresh identity after instantiation" 9 (solverNextTypeVar allocated)
  assertEqual
    "binder mappings retain raw supplied types"
    (IntMap.fromList [(0, supplied), (1, SemanticVariable 8)])
    (instantiatedArguments instantiated)
  assertEqual
    "constraints retain unresolved replacements"
    [TypeSchemeConstraint capability (SemanticTuple [supplied, captured (0 :: Int)])]
    (instantiatedConstraints instantiated)
  assertEqual
    "result resolves compounds in distinct bound and free domains"
    ( SemanticFunction
        (SemanticTuple [SemanticChar, SemanticBool])
        (SemanticTuple [SemanticList SemanticText, SemanticVariable 8])
    )
    (instantiatedType instantiated)
  let unused :: SemanticScheme Int
      unused = SemanticScheme [] [] SemanticBool
      (constant, _) = instantiateScheme (error "unused capture was demanded") IntMap.empty unused state
  assertEqual "unused capture remains undemanded" SemanticBool (instantiatedType constant)

testFreshSchemeTypeDemand :: IO ()
testFreshSchemeTypeDemand = do
  let scheme :: SemanticScheme Int
      scheme =
        SemanticScheme [SchemeBinder 0 TypeKind Nothing] [] (SemanticVariable (BoundVariable 0))
      state =
        initialSolverState {solverNextTypeVar = error "fresh allocation cursor"}
      (instantiated, _) = instantiateScheme (const SemanticBool) IntMap.empty scheme state
  -- A lazy identity here can retain the allocator even after exposing the type's constructor.
  result <- try (void (evaluate (instantiatedType instantiated))) :: IO (Either ErrorCall ())
  case result of
    Left failure ->
      assertContains "fresh identity demand" "fresh allocation cursor" (Text.pack (displayException failure))
    Right _ -> failTest "fresh scheme type deferred its allocation identity"

testMonomorphicUseSitesShareVariables :: IO ()
testMonomorphicUseSitesShareVariables = do
  let (variable, allocated) = freshTypeVar initialSolverState
      binding = SchemeTypeBinding (monomorphicScheme variable)
      ((firstUse, _), afterFirst) = instantiateEnvBinding mempty binding allocated
      ((secondUse, _), afterSecond) = instantiateEnvBinding mempty binding afterFirst
  assertEqual "first and second uses retain the same variable" (variable, variable) (firstUse, secondUse)
  case unifyTypes firstUse SemanticBool afterSecond of
    Right solved -> do
      let ((thirdUse, _), _) = instantiateEnvBinding mempty binding solved
      assertEqual "a later use observes the shared substitution" SemanticBool thirdUse
    _ -> failTest "expected the monomorphic variable to accept Bool"

testTypeOpsCollectRecursiveFreeVariables :: IO ()
testTypeOpsCollectRecursiveFreeVariables =
  assertEqual
    "recursive free variables"
    (IntSet.fromList [1, 2, 3])
    ( freeTypeVariables
        (SemanticFunction (SemanticList (SemanticVariable 1)) (SemanticTuple [SemanticVariable 2, SemanticList (SemanticVariable 3)]))
    )

testFreshTypeVarsPreservesSolverState :: IO ()
testFreshTypeVarsPreservesSolverState = do
  let initialState = recordIntegerLiteral (pointSpan 1 1) 0 1 initialSolverState
      (_, seededState) = freshTypeVar initialState
      (variables, allocatedState) = freshTypeVars 3 seededState
  assertEqual "allocated identities" (map SemanticVariable [1, 2, 3]) variables
  assertEqual "next unused identity" 4 (solverNextTypeVar allocatedState)
  assertEqual
    "retained literal range"
    (IntMap.singleton 0 (IntegerLiteralRange 1 (pointSpan 1 1) 1 (pointSpan 1 1)))
    (solverLiteralRanges allocatedState)
  mapM_
    ( \count -> do
        let (emptyVariables, unchangedState) = freshTypeVars count allocatedState
        assertEqual "nonpositive allocation" [] emptyVariables
        assertEqual "nonpositive allocation retains next identity" 4 (solverNextTypeVar unchangedState)
        assertEqual
          "nonpositive allocation retains constraints"
          (IntMap.singleton 0 (IntegerLiteralRange 1 (pointSpan 1 1) 1 (pointSpan 1 1)))
          (solverLiteralRanges unchangedState)
    )
    [0, -1]

testScalarAllocationDemand :: IO ()
testScalarAllocationDemand = do
  let unused = error "scalar allocation demanded an unrelated input"
      solverState =
        initialSolverState
          { solverNextTypeVar = 17,
            solverSubstitution = unused,
            solverVariableKinds = unused
          }
      (variable, variableType, _) = freshTypeVariableOfKind unused solverState
      allocation = Check.step (\solver -> let (identity, _, next) = freshTypeVariableOfKind unused solver in (identity, next))
      scalarResult = Check.runCheck unused (CheckState solverState unused unused) allocation
      outputState =
        initialCheckState
          { checkSolver = unused,
            checkEvidence = (checkEvidence initialCheckState) {evidenceNextHole = 23},
            checkValidation = unused
          }
      noResult = Check.runCheck unused unused (requireConstraints unused [])
      result = Check.runCheck unused outputState (requireConstraints unused [unused, unused])
      holeId (EvidenceHoleId hole) = hole
  (noEvidence, noRequirements, _) <- either (const (fail "empty constraints rejected")) pure noResult
  (evidence, _, allocated) <- either (const (fail "constraint allocation rejected")) pure result
  (scalar, _, _) <- either (const (fail "scalar allocation rejected")) pure scalarResult
  assertEqual "fresh identity" 17 variable
  assertEqual "fresh type" (SemanticVariable 17) variableType
  assertEqual "solver steps leave context, evidence and validation lazy" 17 scalar
  assertEqual "empty constraints need no state or context" 0 (length noEvidence)
  assertEqual "empty constraints produce no requirements" True (Seq.null noRequirements)
  assertEqual "holes do not demand constraint payloads" [23, 24] (map holeId evidence)
  assertEqual "hole cursor" 25 (evidenceNextHole (checkEvidence allocated))

testValidationDemand :: IO ()
testValidationDemand = do
  let unused = error "validation demanded an unrelated input"
      unmarked = resolvedLocalName ValueNamespace (mkIdentifier "value")
      marked = resolvedLocalName ValueNamespace (mkIdentifier "value!")
      occurrence name spelling = SelectedOccurrence (Declaration unused name) unused spelling
      run action = case Check.runCheck unused unused action of
        Left _ -> failTest "purity fast path rejected"
        Right ((), _, _) -> pure ()
      missingContext = CheckContext unused unused unused unused Nothing
      knownFunction = initialSolverState {solverSubstitution = unused}
      linkedFunction =
        initialSolverState
          { solverSubstitution =
              IntMap.fromList [(0, SemanticVariable 1), (1, SemanticFunction unused unused)]
          }
      functionHead state target = case resolveTypeHead state target of
        SemanticFunction {} -> True
        _ -> False
  run (Check.recordMarkedUse unused (occurrence unmarked Nothing) unused)
  run (Check.recordMarkedUse unused (occurrence unused (Just "+")) unused)
  case Check.runCheck missingContext unused (Check.recordMarkedUse unused (occurrence marked Nothing) unused) of
    Left _ -> failTest "missing purity context rejected"
    Right ((), _, _) -> pure ()
  assertEqual "empty validation does not read substitutions" Nothing (firstValidationError Nothing unused emptyValidationFacts)
  assertEqual "empty purity does not read substitutions" Nothing (Purity.firstMarkedUseError Nothing unused [])
  assertEqual
    "known function leaves substitutions and fields lazy"
    True
    (functionHead knownFunction (SemanticFunction unused unused))
  assertEqual
    "linked function classification leaves fields lazy"
    True
    (functionHead linkedFunction (SemanticVariable 0))

testSolverResolvesLongSubstitutionChains :: IO ()
testSolverResolvesLongSubstitutionChains =
  assertEqual
    "resolved compound substitution"
    (SemanticTuple [SemanticList (SemanticNumeric NumericInt64), SemanticFunction (SemanticNumeric NumericInt64) SemanticBool])
    ( applySubstitution
        substitution
        (SemanticTuple [SemanticList (SemanticVariable 0), SemanticFunction (SemanticVariable 0) SemanticBool])
    )
  where
    substitution =
      IntMap.fromList
        ([(typeVar, SemanticVariable (toEnum (typeVar + 1))) | typeVar <- [0 .. 62]] ++ [(63, (SemanticNumeric NumericInt64))])

testSubstitutionPreservesReplacement :: IO ()
testSubstitutionPreservesReplacement = do
  assertEqual
    "a replacement's variables are not substituted again"
    (SemanticFunction (SemanticTuple [SemanticVariable (1 :: Int)]) (SemanticVariable 2) :: SemanticType () Int)
    (TypeRep.substituteSemanticVariables replace (SemanticFunction (SemanticVariable 0) (SemanticVariable 1)))
  -- The two zeros compare equal, but a substitution can observe their signs.
  let zeros = SemanticTuple [SemanticVariable 0, SemanticVariable (-0.0)] :: SemanticType () Double
  assertEqual
    "substitution preserves distinguishable pair fields"
    (SemanticTuple [SemanticVariable False, SemanticVariable True])
    (TypeRep.substituteSemanticVariables (SemanticVariable . isNegativeZero) zeros)
  where
    replace 0 = SemanticTuple [SemanticVariable 1]
    replace variable = SemanticVariable (variable + 1)

testUnificationPathCompressesSubstitutionChains :: IO ()
testUnificationPathCompressesSubstitutionChains =
  case unifyTypes (SemanticVariable 0) (SemanticNumeric NumericInt64) chainState of
    Left _ -> failTest "expected chained variable to unify with Int"
    Right nextState -> do
      assertEqual
        "compressed root substitution"
        (Just (SemanticNumeric NumericInt64))
        (IntMap.lookup 0 (solverSubstitution nextState))
      assertEqual
        "compressed middle substitution"
        (Just (SemanticNumeric NumericInt64))
        (IntMap.lookup 1 (solverSubstitution nextState))
      assertEqual "resolved root type" (SemanticNumeric NumericInt64) (resolveType nextState (SemanticVariable 0))
  where
    chainState =
      initialSolverState
        { solverSubstitution =
            IntMap.fromList
              [ (0, SemanticVariable 1),
                (1, SemanticVariable 2),
                (2, (SemanticNumeric NumericInt64))
              ]
        }

testSolverPreservesBindingConstraints :: IO ()
testSolverPreservesBindingConstraints = do
  assertEqual
    "a failed compound equation retains the types from the attempted substitution"
    (Left (IncompatibleTypes (SemanticList SemanticBool) SemanticText))
    ( void $
        unifyTypes
          (SemanticFunction (SemanticVariable 0) (SemanticList (SemanticVariable 0)))
          (SemanticFunction SemanticBool SemanticText)
          initialSolverState
    )
  assertEqual
    "a rejected trial cannot publish the tentative substitution"
    (SemanticVariable 0)
    (resolveType initialSolverState (SemanticVariable 0))
  case unifyTypes (SemanticVariable 0) (SemanticList (SemanticVariable 0)) initialSolverState of
    Left _ -> pure ()
    Right _ -> failTest "expected occurs check to reject a recursive type"
  let recursive = SemanticTuple [SemanticVariable 1, SemanticVariable 0]
  assertEqual
    "a late cycle takes precedence over the source's literal restriction"
    (Left (InfiniteType (SemanticVariable 0) recursive))
    (void (unifyTypes (SemanticVariable 0) recursive numericState))
  case unifyTypes (SemanticVariable 0) (SemanticNumeric NumericInt64) rigidState of
    Left _ -> pure ()
    Right _ -> failTest "expected rigid type variable unification to fail"
  case unifyTypes (SemanticVariable 0) (SemanticVariable 1) numericState of
    Left _ -> failTest "expected constrained variables to unify"
    Right linkedState -> do
      case unifyTypes (SemanticVariable 1) (SemanticNumeric NumericFloat64) linkedState of
        Left _ -> pure ()
        Right _ -> failTest "expected integral constraint to reject Float"
      case unifyTypes (SemanticVariable 1) (SemanticNumeric NumericInt64) linkedState of
        Left _ -> failTest "expected integral constraint to accept Int"
        Right resolvedState ->
          assertEqual "resolved constrained root" (SemanticNumeric NumericInt64) (resolveType resolvedState (SemanticVariable 0))
  where
    rigidState =
      initialSolverState
        { solverRigidTypeVars = IntSet.singleton 0
        }
    numericState =
      recordIntegerLiteral (pointSpan 1 1) 0 1 initialSolverState

signatureNames :: NameResolution
signatureNames = fixtureNames (StandaloneSourceUnit standaloneModulePath) mempty

testSignatureInstantiationAllocatesOrderedVariables :: IO ()
testSignatureInstantiationAllocatesOrderedVariables =
  case checkSignature signatureNames mempty "signature" payload initialSolverState of
    (Left _, _) -> failTest "expected signature payload normalization"
    (Right normalized, _) -> do
      case signatureType normalized of
        SemanticFunction (SemanticVariable argument) (SemanticList (SemanticVariable element)) -> do
          assertEqual "repeated variable shares its type" argument element
          assertEqual "quantifier refers to the declared variable" [argument] (signatureVariableOrder normalized)
        actual -> failTest ("expected a -> [a], got " <> Text.pack (show actual))
      assertEqual "normalized constraints" [] (signatureConstraints normalized)
  where
    payload =
      TypeRep.SignatureType (SemanticFunction (SemanticVariable "a") (SemanticList (SemanticVariable "a")))

testRejectedSignaturePreservesSolverState :: IO ()
testRejectedSignaturePreservesSolverState =
  case checkSignature signatureNames mempty "signature" payload initialSolverState of
    (Left _, nextState) -> do
      assertEqual "rollback allocation" 0 (solverNextTypeVar nextState)
      assertEqual "rollback substitutions" IntMap.empty (solverSubstitution nextState)
      case checkSignature
        signatureNames
        mempty
        "signature"
        (TypeRep.SignatureType (SemanticList (TypeRep.SemanticNumeric TypeRep.NumericInt64)))
        nextState of
        (Right normalized, _) -> assertEqual "later normalization" (SemanticList (SemanticNumeric NumericInt64)) (signatureType normalized)
        (Left _, _) -> failTest "failed normalization contaminated a subsequent signature"
    (Right _, _) -> failTest "expected signature payload normalization failure"
  where
    payload = TypeRep.SignatureType (SemanticNamedConstructor (QualifiedName "Missing" (pointSpan 1 1) []))

capabilityName :: Text -> ResolvedName
capabilityName = resolvedLocalName CapabilityNamespace . mkIdentifier

-- The first tuple unification would bind a variable before failing on Bool.
-- A rejected method stops checking its module.
testImplChecksPreserveRollback :: IO ()
testImplChecksPreserveRollback =
  assertSourceSingleErrorContainsWithoutPrelude
    "class Probe(a) { first : (Int, Int). second : a -> a. }. impl Probe(Int) { first = (1, True). second = \\(x) -> x. }."
    "method 'Probe::first'"
