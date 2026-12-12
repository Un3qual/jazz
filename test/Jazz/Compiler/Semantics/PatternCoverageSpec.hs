{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (evaluate, try)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.AST
  ( Expr (..),
    FrontendPhase (..),
    Literal (..),
    MatchRow (..),
    NodeId (..),
    Pattern (..),
    ResolvedScope (..),
  )
import Jazz.Compiler.Checking (checkResolvedModule)
import Jazz.Compiler.Checking.Result (checkDiagnostics)
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    diagnosticCode,
    diagnosticSummary,
    isErrorDiagnostic,
  )
import Jazz.Compiler.Diagnostics.Catalog (diagnosticCodeText)
import Jazz.Compiler.Diagnostics.Warnings
  ( WarningSettings,
    defaultWarningSettings,
    resolveWarningSettings,
  )
import Jazz.Compiler.Driver
  ( CompilerOptions (..),
    compileErrors,
    compileSource,
    compileWarnings,
    defaultCompilerOptions,
  )
import Jazz.Compiler.Identity (BinderId (..), Declaration (..), ResolvedReference (..), SelectedOccurrence (..))
import Jazz.Compiler.Invariant (CompilerInvariantViolation)
import Jazz.Compiler.Modules.Identity (SourceUnitOwner (StandaloneSourceUnit), mkModulePath, moduleIdentity, standaloneModulePath, standaloneSourceFile)
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Modules.Interface
  ( emptyCompileInputs,
  )
import Jazz.Compiler.Modules.Resolved.Internal (moduleFromScope)
import Jazz.Compiler.Name
  ( NameNamespace (ConstructorNamespace, TypeNamespace, ValueNamespace),
    ResolvedName,
    mkIdentifier,
    resolvedAmbientName,
    resolvedImportedName,
    resolvedLocalName,
  )
import Jazz.Compiler.NominalFixtures (nominalFixtures)
import Jazz.Compiler.SemanticDeclarations
  ( ConstructorDefinition (..),
    DeclarationEnvironment (..),
    ModuleEnvironment,
    NominalType,
    SchemeBinder (..),
    SchemeBinderId,
    SemanticBinding (..),
    constructorDefinitionName,
    monomorphicScheme,
    nominalConstructors,
    nominalName,
  )
import Jazz.Compiler.SourceSpan (pointSpan)
import Jazz.Compiler.TypeInference.Types
  ( ExpressionType,
  )
import Jazz.Compiler.TypeRepresentation
  ( Kind (..),
    NumericType (..),
    SemanticType (..),
  )
import Jazz.Compiler.Validation.PatternCoverage
  ( ConstructorInventory,
    CoverageArm (..),
    CoverageConstructor (..),
    CoveragePattern (..),
    NominalConstructor (..),
    PatternCoverageFailure (..),
    constructorInventoryFromBindings,
    coverageList,
    coverageLiteral,
    emptyConstructorInventory,
    renderCoveragePattern,
  )
import qualified Jazz.Compiler.Validation.PatternCoverage as Coverage
import Jazz.TestCore (fixtureNames, fixturePatternLiteral)
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    noPreludeOptions,
    runTestSuite,
  )
import System.Environment (getArgs)
import System.Timeout (timeout)

main :: IO ()
main = do
  args <- getArgs
  runTestSuite "PatternCoverage" (tests <> if "--skip-performance" `elem` args then [] else performanceTests)

tests :: [NamedTest]
tests =
  [ ("malformed checked coverage shapes fail as compiler invariants", testMalformedCoverage),
    ("total patterns and witness arity leave child domains undemanded", testLazyChildDomains),
    ("empty Bool match reports the first missing constructor", testEmptyBoolMatch),
    ("both Bool constructors are exhaustive", testCompleteBoolMatch),
    ("duplicate Bool arm is unreachable", testDuplicateBoolArm),
    ("open integer literals require a fallback", testOpenIntegerDomain),
    ("unguarded wildcard makes a later arm unreachable", testWildcardShadowing),
    ("guarded arms do not contribute coverage", testGuardedArmDoesNotCover),
    ("guarded arms do not shadow later arms", testGuardedArmDoesNotShadow),
    ("unit has one exhaustive tuple pattern", testUnitCoverage),
    ("tuple coverage decomposes element domains", testTupleCoverage),
    ("redundant tuple rows retain a valid deterministic missing witness", testRedundantTupleWitness),
    ("nil and cons cover every list", testListCoverage),
    ("missing cons reports a list witness", testMissingListCons),
    ("visible ADT constructors form a closed domain", testAdtCoverage),
    ("missing ADT constructor reports its fields", testMissingAdtConstructor),
    ("ADT payloads decompose nested constructor spaces", testNestedAdtCoverage),
    ("hidden ADT constructors keep the domain open", testHiddenAdtConstructor),
    ("exact lists specialize through cons cells", testExactListShadowing),
    ("as-patterns contribute their inner coverage", testAsPatternCoverage),
    ("or-pattern alternatives form a coverage union", testOrPatternCoverage),
    ("partly useful or-pattern arm stays reachable", testPartlyUsefulOrPattern),
    ("wholly covered or-pattern arm is unreachable", testCoveredOrPattern),
    ("source pipeline accepts an exhaustive match", testCompleteSourceMatch),
    ("higher-kinded constructor arguments preserve coverage", testHigherKindedConstructorArgumentCoverage),
    ("source pipeline rejects a non-exhaustive match", testIncompleteSourceMatch),
    ("source pipeline rejects an unreachable arm", testUnreachableSourceArm),
    ("independent source matches report the earlier site", testIndependentSourceMatches),
    ("nested source matches retain traversal order", testNestedSourceMatches),
    ("rejected bodies stop module coverage", testCoverageSuppression),
    ("source pipeline closes locally declared ADTs", testLocalAdtCoverage),
    ("pattern lambdas share source coverage", testPatternLambdaCoverage),
    ("guarded source arms do not contribute coverage", testGuardedSourceCoverage),
    ("recursive inference records one source match", testRecursiveMatchRecordedOnce),
    ("nested constructor witnesses render unambiguously", testNestedWitnessRendering),
    ("imported witnesses render source-accessible constructor names", testImportedWitnessRendering),
    ("source reachability covers every strict arm case", testStrictSourceReachability),
    ("repeated guarded arms remain reachable", testRepeatedGuardedSourceArms),
    ("coverage failure suppresses ordinary module warnings", testWarningsDoNotSuppressCoverage),
    ("hidden imported constructors stay out of witnesses", testHiddenImportedConstructorCoverage)
  ]

performanceTests :: [NamedTest]
performanceTests =
  [ ("large repeated integer arms preserve diagnostic order", testLargeRepeatedIntegerArmOrder),
    ("nested or-pattern products stay symbolic", testNestedOrPatternProductCoverage),
    ("jointly exhaustive product alternatives stay symbolic", testJointlyExhaustiveProductAlternatives),
    ("duplicate non-total alternatives stay symbolic", testDuplicateNonTotalAlternatives),
    ("repeated distinct non-total alternatives stay symbolic", testRepeatedDistinctNonTotalAlternatives),
    ("reordered non-total alternatives share canonical coverage", testReorderedNonTotalAlternatives),
    ("constructor inventories materialize only reachable data types", testTypeScopedConstructorInventory),
    ("constructor bucket sorting leaves unrelated names undemanded", testUnrelatedConstructorBuckets)
  ]

testMalformedCoverage :: IO ()
testMalformedCoverage =
  mapM_
    check
    [ (emptyConstructorInventory, SemanticBool, [arm (orPattern [])]),
      (maybeInventory, SemanticData (fixtureType "Maybe") [], []),
      ( maybeInventory,
        SemanticData (fixtureType "Maybe") [SemanticBool],
        [arm (constructorPattern "Just" [])]
      )
    ]
  where
    check (inventory, target, arms) = do
      result <-
        try (evaluate (length (show (analyzePatternCoverage inventory target arms)))) ::
          IO (Either CompilerInvariantViolation Int)
      case result of
        Left failure
          | "internal pattern coverage invariant" `Text.isInfixOf` Text.pack (show failure) -> pure ()
        _ -> fail "malformed coverage input did not report its internal invariant"

testLazyChildDomains :: IO ()
testLazyChildDomains = do
  let target = SemanticTuple [error "wildcard field type was demanded", SemanticBool]
  assertCoverage
    "wildcard field beside inspected Bool"
    target
    [ arm
        ( tuplePattern
            [ wildcardPattern,
              orPattern [literalPattern (LBool False), literalPattern (LBool True)]
            ]
        )
    ]
    []
  assertCoverage "missing tuple only requires arity" target [] [missing "(_, _)"]
  assertCoverage
    "recursive list tail is inspected only on demand"
    (SemanticList (error "wildcard list element type was demanded"))
    [arm (orPattern [listPattern [], consListPattern wildcardPattern wildcardPattern])]
    []

testEmptyBoolMatch :: IO ()
testEmptyBoolMatch =
  assertCoverage
    "empty Bool"
    SemanticBool
    []
    [missing "False"]

testCompleteBoolMatch :: IO ()
testCompleteBoolMatch =
  assertCoverage
    "complete Bool"
    SemanticBool
    [arm (literalPattern (LBool False)), arm (literalPattern (LBool True))]
    []

testDuplicateBoolArm :: IO ()
testDuplicateBoolArm =
  assertCoverage
    "duplicate Bool"
    SemanticBool
    [arm (literalPattern (LBool False)), arm (literalPattern (LBool False)), arm wildcardPattern]
    [unreachable 2]

testOpenIntegerDomain :: IO ()
testOpenIntegerDomain =
  assertCoverage
    "open integer"
    (SemanticNumeric NumericInt64)
    [arm (literalPattern (LInt 0))]
    [missing "_"]

testLargeRepeatedIntegerArmOrder :: IO ()
testLargeRepeatedIntegerArmOrder =
  assertCoverage
    "large repeated integer arms"
    (SemanticNumeric NumericInt64)
    (map (arm . literalPattern . LInt) ([0 .. 63] <> replicate 1024 0))
    (map unreachable [65 .. 1088] <> [missing "_"])

testWildcardShadowing :: IO ()
testWildcardShadowing =
  assertCoverage
    "wildcard shadowing"
    (SemanticNumeric NumericInt64)
    [arm wildcardPattern, arm (literalPattern (LInt 1))]
    [unreachable 2]

testGuardedArmDoesNotCover :: IO ()
testGuardedArmDoesNotCover =
  assertCoverage
    "guarded coverage"
    SemanticBool
    [guardedArm (literalPattern (LBool False)), arm (literalPattern (LBool True))]
    [missing "False"]

testGuardedArmDoesNotShadow :: IO ()
testGuardedArmDoesNotShadow = do
  let tag n = literalPattern (LInt n)
  assertCoverage
    "flat guards, duplicates and a following or-pattern"
    (SemanticNumeric NumericInt64)
    [ guardedArm (tag 1),
      arm (tag 1),
      arm (tag 2),
      guardedArm (tag 1),
      arm (orPattern [tag 2, tag 1]),
      arm (tag 2)
    ]
    [unreachable 4, unreachable 5, unreachable 6, missing "_"]
  assertCoverage
    "guarded shadowing"
    SemanticBool
    [ guardedArm (literalPattern (LBool False)),
      arm (literalPattern (LBool False)),
      arm (literalPattern (LBool True))
    ]
    []

testUnitCoverage :: IO ()
testUnitCoverage =
  assertCoverageWith
    emptyConstructorInventory
    "unit"
    (SemanticTuple [])
    [arm (tuplePattern [])]
    []

testTupleCoverage :: IO ()
testTupleCoverage =
  assertCoverageWith
    emptyConstructorInventory
    "tuple"
    (SemanticTuple [SemanticBool, SemanticBool])
    [ arm (tuplePattern [literalPattern (LBool False), wildcardPattern]),
      arm (tuplePattern [literalPattern (LBool True), wildcardPattern])
    ]
    []

testRedundantTupleWitness :: IO ()
testRedundantTupleWitness = do
  let target = SemanticTuple [SemanticBool, SemanticBool]
      arms =
        [ arm (tuplePattern [wildcardPattern, literalPattern (LBool False)]),
          arm (tuplePattern [literalPattern (LBool False), literalPattern (LBool False)])
        ]
      result = analyzePatternCoverage emptyConstructorInventory target arms
  case result of
    [UnreachablePatternArm 2, NonExhaustivePattern witness] -> do
      let rendered = renderCoveragePattern witness
      assertEqual "witness is uncovered" True (rendered `elem` ["(False, True)", "(True, True)"])
      assertEqual "witness remains deterministic" result (analyzePatternCoverage emptyConstructorInventory target arms)
    _ -> fail ("unexpected redundant tuple coverage: " <> show result)

testListCoverage :: IO ()
testListCoverage =
  assertCoverageWith
    emptyConstructorInventory
    "list"
    (SemanticList (SemanticNumeric NumericInt64))
    [arm (listPattern []), arm (consListPattern wildcardPattern wildcardPattern)]
    []

testMissingListCons :: IO ()
testMissingListCons =
  assertCoverageWith
    emptyConstructorInventory
    "missing list cons"
    (SemanticList (SemanticNumeric NumericInt64))
    [arm (listPattern [])]
    [missing "[_ | _]"]

testAdtCoverage :: IO ()
testAdtCoverage =
  assertCoverageWith
    maybeInventory
    "ADT"
    maybeIntType
    [ arm (constructorPattern "Nothing" []),
      arm (constructorPattern "Just" [wildcardPattern])
    ]
    []

testMissingAdtConstructor :: IO ()
testMissingAdtConstructor =
  assertCoverageWith
    maybeInventory
    "missing ADT constructor"
    maybeIntType
    [arm (constructorPattern "Nothing" [])]
    [missing "Just _"]

testNestedAdtCoverage :: IO ()
testNestedAdtCoverage =
  assertCoverageWith
    maybeInventory
    "nested ADT"
    (SemanticData (fixtureType "Maybe") [SemanticBool])
    [ arm (constructorPattern "Nothing" []),
      arm (constructorPattern "Just" [literalPattern (LBool False)])
    ]
    [missing "Just True"]

testHiddenAdtConstructor :: IO ()
testHiddenAdtConstructor =
  assertCoverageWith
    hiddenMaybeInventory
    "hidden ADT constructor"
    maybeIntType
    [arm (constructorPattern "Nothing" [])]
    [missing "_"]

testExactListShadowing :: IO ()
testExactListShadowing =
  assertCoverageWith
    emptyConstructorInventory
    "exact list shadowing"
    (SemanticList SemanticBool)
    [ arm (listPattern []),
      arm (consListPattern wildcardPattern wildcardPattern),
      arm (listPattern [literalPattern (LBool True)])
    ]
    [unreachable 3]

testAsPatternCoverage :: IO ()
testAsPatternCoverage =
  assertCoverageWith
    emptyConstructorInventory
    "as-pattern"
    SemanticBool
    [ arm (asPattern "whole" (literalPattern (LBool False))),
      arm (literalPattern (LBool True))
    ]
    []

testOrPatternCoverage :: IO ()
testOrPatternCoverage =
  assertCoverageWith
    emptyConstructorInventory
    "or-pattern"
    SemanticBool
    [arm (orPattern [literalPattern (LBool False), literalPattern (LBool True)])]
    []

testNestedOrPatternProductCoverage :: IO ()
testNestedOrPatternProductCoverage = do
  completed <-
    timeout 5000000 $
      evaluate
        ( null
            ( analyzePatternCoverage
                emptyConstructorInventory
                (SemanticTuple (replicate fieldCount SemanticBool))
                [arm productPattern]
            )
        )
  assertEqual "nested or-pattern product" (Just True) completed
  where
    fieldCount = 30
    booleanAlternative =
      orPattern [literalPattern (LBool False), literalPattern (LBool True)]
    productPattern = tuplePattern (replicate fieldCount booleanAlternative)

testJointlyExhaustiveProductAlternatives :: IO ()
testJointlyExhaustiveProductAlternatives = do
  completed <-
    timeout 5000000 $
      evaluate
        ( null
            ( analyzePatternCoverage
                emptyConstructorInventory
                (SemanticTuple (replicate fieldCount productType))
                [arm (tuplePattern (replicate fieldCount productAlternative))]
            )
        )
  assertEqual "jointly exhaustive product alternatives" (Just True) completed
  where
    fieldCount = 30
    productType = SemanticTuple [SemanticBool, SemanticBool]
    productAlternative =
      orPattern
        [ tuplePattern [literalPattern (LBool False), wildcardPattern],
          tuplePattern [literalPattern (LBool True), wildcardPattern]
        ]

testDuplicateNonTotalAlternatives :: IO ()
testDuplicateNonTotalAlternatives = do
  completed <-
    timeout 5000000 $
      evaluate
        ( UnreachablePatternArm 2
            `elem` analyzePatternCoverage
              emptyConstructorInventory
              (SemanticTuple (replicate fieldCount SemanticBool))
              [arm repeatedPattern, arm repeatedPattern]
        )
  assertEqual "duplicate non-total alternatives" (Just True) completed
  where
    fieldCount = 30
    duplicateFalse =
      orPattern [literalPattern (LBool False), literalPattern (LBool False)]
    repeatedPattern = tuplePattern (replicate fieldCount duplicateFalse)

testRepeatedDistinctNonTotalAlternatives :: IO ()
testRepeatedDistinctNonTotalAlternatives = do
  completed <-
    timeout 5000000 $
      evaluate
        ( UnreachablePatternArm 2
            `elem` analyzePatternCoverage
              emptyConstructorInventory
              (SemanticTuple (replicate fieldCount (SemanticNumeric NumericInt64)))
              [arm repeatedPattern, arm repeatedPattern]
        )
  assertEqual "repeated distinct non-total alternatives" (Just True) completed
  where
    fieldCount = 30
    zeroOrOne =
      orPattern [literalPattern (LInt 0), literalPattern (LInt 1)]
    repeatedPattern = tuplePattern (replicate fieldCount zeroOrOne)

testReorderedNonTotalAlternatives :: IO ()
testReorderedNonTotalAlternatives = do
  completed <-
    timeout 5000000 $
      evaluate
        ( UnreachablePatternArm 2
            `elem` analyzePatternCoverage
              emptyConstructorInventory
              (SemanticTuple (replicate fieldCount (SemanticNumeric NumericInt64)))
              [arm firstPattern, arm reorderedPattern]
        )
  assertEqual "reordered non-total alternatives" (Just True) completed
  where
    fieldCount = 30
    zeroOrOne =
      orPattern [literalPattern (LInt 0), literalPattern (LInt 1)]
    oneOrZero =
      orPattern [literalPattern (LInt 1), literalPattern (LInt 0)]
    firstPattern = tuplePattern (replicate fieldCount zeroOrOne)
    reorderedPattern = tuplePattern (replicate fieldCount oneOrZero)

testTypeScopedConstructorInventory :: IO ()
testTypeScopedConstructorInventory = do
  _ <- evaluate (Map.size dataTypes)
  completed <-
    timeout 5000000 $
      evaluate
        ( and
            [ null
                ( analyzePatternCoverage
                    (constructorInventoryFromBindings (fixtureTypes (environment siteIndex)))
                    targetType
                    [arm (constructorPattern "Only" [])]
                )
            | siteIndex <- [1 .. siteCount]
            ]
        )
  assertEqual "type-scoped constructor inventory" (Just True) completed
  where
    siteCount :: Int
    siteCount = 300

    dataTypeCount :: Int
    dataTypeCount = 100000
    targetType = SemanticData (dataTypes Map.! sourceTypeName "Target") []
    dataTypes =
      nominalFixtures
        [ (sourceTypeName owner, [], [(resolvedLocalName ConstructorNamespace (mkIdentifier "Only"), [])])
        | owner <- "Target" : ["Unused" <> Text.pack (show index) | index <- [1 .. dataTypeCount]]
        ]
    environment siteIndex =
      Map.insert
        (resolvedLocalName ValueNamespace (mkIdentifier ("value" <> Text.pack (show siteIndex))))
        (SchemeTypeBinding (monomorphicScheme (SemanticNumeric NumericInt64)))
        (Map.singleton (resolvedLocalName ConstructorNamespace (mkIdentifier "Only")) (ConstructorTypeBinding (constructorIn (dataTypes Map.! sourceTypeName "Target") (resolvedLocalName ConstructorNamespace "Only"))))

testUnrelatedConstructorBuckets :: IO ()
testUnrelatedConstructorBuckets =
  assertEqual
    "only the selected nominal constructor payload is demanded"
    []
    (analyzePatternCoverage inventory (SemanticData target []) [arm (constructorPattern "Only" [])])
  where
    target = fixtureType "Target"
    inventory = constructorInventoryFromBindings (Map.fromList (map entry definitions))
    definitions = [fixtureConstructor "Target" "Only", fixtureConstructor "Unused" "First", fixtureConstructor "Unused" "Second"]
    entry definition =
      ( declarationReference (constructorDeclaration definition),
        ConstructorTypeBinding
          ( if constructorOwner definition == target
              then definition
              else definition {constructorDeclaration = (constructorDeclaration definition) {declarationName = error "unrelated constructor spelling was demanded"}}
          )
      )

testPartlyUsefulOrPattern :: IO ()
testPartlyUsefulOrPattern =
  assertCoverageWith
    emptyConstructorInventory
    "partly useful or-pattern"
    SemanticBool
    [ arm (literalPattern (LBool False)),
      arm (orPattern [literalPattern (LBool False), literalPattern (LBool True)])
    ]
    []

testCoveredOrPattern :: IO ()
testCoveredOrPattern =
  assertCoverageWith
    emptyConstructorInventory
    "covered or-pattern"
    SemanticBool
    [ arm (literalPattern (LBool False)),
      arm (literalPattern (LBool True)),
      arm (orPattern [literalPattern (LBool False), literalPattern (LBool True)])
    ]
    [unreachable 3]

testCompleteSourceMatch :: IO ()
testCompleteSourceMatch = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      "x = case True of { | False -> 0. | True -> 1. }."
  assertEqual "complete source diagnostics" [] (compileErrors result)

testHigherKindedConstructorArgumentCoverage :: IO ()
testHigherKindedConstructorArgumentCoverage = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      ( Text.unlines
          [ "data Maybe a = Nothing | Just a.",
            "data Wrapped f a = Wrapped f(a).",
            "x = Wrapped (Just 1).",
            "case x of { | Wrapped y -> y. }."
          ]
      )
  assertEqual "higher-kinded coverage compiles" [] (compileErrors result)

testIncompleteSourceMatch :: IO ()
testIncompleteSourceMatch = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      "x = case True of { | True -> 1. }."
  assertEqual
    "incomplete source diagnostics"
    [("E2018", "non-exhaustive pattern match; missing pattern: False")]
    (diagnosticIdentities (compileErrors result))

testUnreachableSourceArm :: IO ()
testUnreachableSourceArm = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      "x = case True of { | False -> 0. | False -> 1. | True -> 2. }."
  assertEqual
    "unreachable source diagnostics"
    [("E2019", "pattern arm 2 is unreachable because earlier unguarded arms cover it")]
    (diagnosticIdentities (compileErrors result))

testIndependentSourceMatches :: IO ()
testIndependentSourceMatches = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      "case True of { | True -> 0. }.\ncase False of { | False -> 0. }."
  assertEqual
    "independent source matches"
    [("E2018", "non-exhaustive pattern match; missing pattern: False")]
    (diagnosticIdentities (compileErrors result))

testNestedSourceMatches :: IO ()
testNestedSourceMatches = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      "x = case True of { | True -> case False of { | False -> 0. }. }."
  assertEqual
    "nested source diagnostics"
    [("E2018", "non-exhaustive pattern match; missing pattern: False")]
    (diagnosticIdentities (compileErrors result))

testCoverageSuppression :: IO ()
testCoverageSuppression =
  mapM_
    check
    [ ("x = case True of { | 0 -> 1 True. }.", ["E2011"]),
      ("x = case True of { | _ | 0 -> 1. }.", ["E2011"]),
      ("x = case True of { | True if 1 -> 1. }.", ["E2001"]),
      ("x = case (1 True) of { | True -> 1. }.", ["E2006"]),
      ("x = case True of { | True -> 1 True. }.", ["E2006"]),
      ("x = case True of { | 0 -> 1. }. y = case True of { | True -> 1. }.", ["E2011"])
    ]
  where
    check (source, codes) = do
      result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions source
      assertEqual
        "matching validity and independent coverage"
        codes
        (map (diagnosticCodeText . diagnosticCode) (compileErrors result))

diagnosticIdentities :: [Diagnostic] -> [(Text, Text)]
diagnosticIdentities =
  map
    ( \diagnostic ->
        ( diagnosticCodeText (diagnosticCode diagnostic),
          diagnosticSummary diagnostic
        )
    )

testLocalAdtCoverage :: IO ()
testLocalAdtCoverage = do
  completeResult <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      "data Maybe a = Nothing | Just a. x = case Just True of { | Nothing -> 0. | Just False -> 1. | Just True -> 2. }."
  assertEqual "complete local ADT diagnostics" [] (compileErrors completeResult)
  incompleteResult <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      "data Maybe a = Nothing | Just a. x = case Just True of { | Just item -> 1. }."
  assertEqual
    "incomplete local ADT diagnostics"
    [("E2018", "non-exhaustive pattern match; missing pattern: Nothing")]
    (diagnosticIdentities (compileErrors incompleteResult))

testPatternLambdaCoverage :: IO ()
testPatternLambdaCoverage = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      "choose = \\(True) -> 1. x = choose True."
  assertEqual
    "pattern lambda diagnostics"
    [("E2018", "non-exhaustive pattern match; missing pattern: False")]
    (diagnosticIdentities (compileErrors result))

testGuardedSourceCoverage :: IO ()
testGuardedSourceCoverage = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      "x = case True of { | False if True -> 0. | True -> 1. }."
  assertEqual
    "guarded source diagnostics"
    [("E2018", "non-exhaustive pattern match; missing pattern: False")]
    (diagnosticIdentities (compileErrors result))

testRecursiveMatchRecordedOnce :: IO ()
testRecursiveMatchRecordedOnce = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      "f = \\(item) -> case item of { | True -> if item then 1 else f item. }. x = f True."
  assertEqual
    "recursive source diagnostics"
    [("E2018", "non-exhaustive pattern match; missing pattern: False")]
    (diagnosticIdentities (compileErrors result))

testNestedWitnessRendering :: IO ()
testNestedWitnessRendering =
  assertEqual
    "nested witness"
    "[(True, True) | []]"
    ( renderCoveragePattern
        ( firstMissing
            emptyConstructorInventory
            (SemanticList (SemanticTuple [SemanticBool, SemanticBool]))
            [ arm (listPattern []),
              arm (consListPattern (tuplePattern [literalPattern (LBool False), wildcardPattern]) wildcardPattern),
              arm (consListPattern (tuplePattern [literalPattern (LBool True), literalPattern (LBool False)]) wildcardPattern)
            ]
        )
    )

testImportedWitnessRendering :: IO ()
testImportedWitnessRendering =
  assertEqual
    "imported witness"
    "Only"
    (renderCoveragePattern (firstMissing importedWitnessInventory (SemanticData choiceType []) []))
  where
    importedName =
      resolvedImportedName
        (mkModulePath (mkIdentifier "Lib" :| [mkIdentifier "Choice"]))
        ConstructorNamespace
        (mkIdentifier "Only")
    choiceType = nominalFixtures [(sourceTypeName "Choice", [], [(importedName, [])])] Map.! sourceTypeName "Choice"
    importedWitnessInventory =
      constructorInventoryFromBindings
        (fixtureTypes (Map.fromList [(importedName, ConstructorTypeBinding member) | member <- nominalConstructors choiceType]))

testStrictSourceReachability :: IO ()
testStrictSourceReachability =
  mapM_
    assertUnreachableArm
    [ ( "constructor arm",
        2,
        "data Maybe a = Nothing | Just a. x = case Just 1 of { | Just _ -> 0. | Just item -> 1. | Nothing -> 2. }."
      ),
      ( "exact list arm",
        3,
        "x = case [1] of { | [] -> 0. | [_ | _] -> 1. | [item] -> 2. }."
      ),
      ( "guarded arm",
        2,
        "x = case True of { | _ -> 0. | True if False -> 1. }."
      )
    ]
  where
    assertUnreachableArm :: (Text, Int, Text) -> IO ()
    assertUnreachableArm (label, armIndex, source) = do
      result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions source
      assertEqual
        (label <> " diagnostics")
        [("E2019", "pattern arm " <> Text.pack (show armIndex) <> " is unreachable because earlier unguarded arms cover it")]
        (diagnosticIdentities (compileErrors result))

testRepeatedGuardedSourceArms :: IO ()
testRepeatedGuardedSourceArms = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      "x = case True of { | True if False -> 0. | True if True -> 1. | _ -> 2. }."
  assertEqual "repeated guarded diagnostics" [] (compileErrors result)

testWarningsDoNotSuppressCoverage :: IO ()
testWarningsDoNotSuppressCoverage = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      (defaultCompilerOptions {compilerWarnings = unusedWarningSettings})
      "unused = 1. case True of { | True -> 1. }."
  assertEqual
    "coverage alongside warnings"
    ["E2018"]
    (map (diagnosticCodeText . diagnosticCode) (compileErrors result))
  assertEqual "failed modules suppress warnings" True (null (compileWarnings result))

unusedWarningSettings :: WarningSettings
unusedWarningSettings =
  case resolveWarningSettings ["-Wunused-binding"] Nothing Nothing Nothing of
    Right settings -> settings
    Left diagnostic -> error (show diagnostic)

testHiddenImportedConstructorCoverage :: IO ()
testHiddenImportedConstructorCoverage = do
  result <-
    evaluate $
      checkResolvedModule
        (emptyCompileInputs defaultWarningSettings)
        False
        hiddenConstructorEnvironment
        ( moduleFromScope
            (moduleIdentity standaloneModulePath standaloneSourceFile)
            (fixtureNames (StandaloneSourceUnit standaloneModulePath) mempty)
            (NodeId 0)
            ( ResolvedScope
                []
                []
                (Just (resolvedPatternCase (constructorPattern "Nothing" [])))
                Map.empty
                mempty
                []
                mempty
            )
            []
            mempty
        )
  assertEqual
    "hidden constructor pipeline diagnostics"
    [("E2018", "non-exhaustive pattern match; missing pattern: _")]
    (diagnosticIdentities (filter isErrorDiagnostic (checkDiagnostics result)))

hiddenConstructorEnvironment :: ModuleEnvironment
hiddenConstructorEnvironment =
  DeclarationEnvironment
    { declarationValues =
        Map.fromList
          [ (hiddenSubjectReference, SchemeTypeBinding (monomorphicScheme (SemanticData hiddenMaybeType [SemanticNumeric NumericInt64]))),
            (declarationReference (constructorDeclaration importedNothing), ConstructorTypeBinding importedNothing)
          ],
      declarationDataTypes = Map.singleton (nominalName hiddenMaybeType) hiddenMaybeType,
      declarationCapabilities = mempty
    }
  where
    importedNothing = constructorIn hiddenMaybeType (resolvedAmbientName ConstructorNamespace "Nothing")

hiddenSubjectReference :: ResolvedReference
hiddenSubjectReference = LexicalReference (BinderId (StandaloneSourceUnit standaloneModulePath, NodeId 2000))

hiddenMaybeType :: NominalType
hiddenMaybeType =
  nominalFixtures
    [ ( name,
        [SchemeBinder maybeTypeParameter TypeKind Nothing],
        [ (resolvedAmbientName ConstructorNamespace "Nothing", []),
          (resolvedAmbientName ConstructorNamespace "Just", [SemanticVariable maybeTypeParameter])
        ]
      )
    ]
    Map.! name
  where
    name = resolvedAmbientName TypeNamespace "Maybe"

data ExpectedCoverageFailure
  = ExpectedMissing Text
  | ExpectedUnreachable Int
  deriving (Eq, Show)

missing :: Text -> ExpectedCoverageFailure
missing = ExpectedMissing

unreachable :: Int -> ExpectedCoverageFailure
unreachable = ExpectedUnreachable

coverageFailureView :: PatternCoverageFailure -> ExpectedCoverageFailure
coverageFailureView failure =
  case failure of
    NonExhaustivePattern patternValue -> ExpectedMissing (renderCoveragePattern patternValue)
    UnreachablePatternArm armIndex -> ExpectedUnreachable armIndex

assertCoverage :: Text -> ExpressionType -> [CoverageArm] -> [ExpectedCoverageFailure] -> IO ()
assertCoverage label expressionType arms expected =
  assertCoverageWith emptyConstructorInventory label expressionType arms expected

assertCoverageWith :: ConstructorInventory -> Text -> ExpressionType -> [CoverageArm] -> [ExpectedCoverageFailure] -> IO ()
assertCoverageWith inventory label expressionType arms expected =
  assertEqual label expected (map coverageFailureView (analyzePatternCoverage inventory expressionType arms))

arm :: CoveragePattern -> CoverageArm
arm patternValue = CoverageArm patternValue False (pointSpan 1 1)

guardedArm :: CoveragePattern -> CoverageArm
guardedArm patternValue = CoverageArm patternValue True (pointSpan 1 1)

-- This one inference-boundary case supplies a deliberately partial import view.
resolvedPatternCase :: CoveragePattern -> Expr 'Resolved
resolvedPatternCase _ = ECase node subject (MatchRow node (patternValue :| []) Nothing (ELit node (LInt 0)) :| [])
  where
    node = pointSpan 1 1
    subjectName = resolvedAmbientName ValueNamespace (mkIdentifier "subject")
    subjectReference = hiddenSubjectReference
    subject = EVar node (SelectedOccurrence (Declaration subjectReference subjectName) Nothing Nothing)
    declaration = constructorDeclaration (constructorIn hiddenMaybeType (resolvedAmbientName ConstructorNamespace "Nothing"))
    patternValue = PConstructor (pointSpan 1 1) declaration []

wildcardPattern :: CoveragePattern
wildcardPattern = CoverageWildcard

literalPattern :: Literal -> CoveragePattern
literalPattern = coverageLiteral . fixturePatternLiteral

constructorPattern :: Text -> [CoveragePattern] -> CoveragePattern
constructorPattern name = CoverageConstructor (CoverageData (NominalConstructor (resolvedLocalName ConstructorNamespace (mkIdentifier name)) True))

listPattern :: [CoveragePattern] -> CoveragePattern
listPattern = coverageList

consListPattern :: CoveragePattern -> CoveragePattern -> CoveragePattern
consListPattern first rest = CoverageConstructor CoverageListCons [first, rest]

tuplePattern :: [CoveragePattern] -> CoveragePattern
tuplePattern [] = CoverageConstructor CoverageUnit []
tuplePattern fields = CoverageConstructor (CoverageTuple (length fields)) fields

asPattern :: Text -> CoveragePattern -> CoveragePattern
asPattern _ = id

orPattern :: [CoveragePattern] -> CoveragePattern
orPattern = CoverageOr

firstMissing :: ConstructorInventory -> ExpressionType -> [CoverageArm] -> CoveragePattern
firstMissing inventory expressionType arms =
  case analyzePatternCoverage inventory expressionType arms of
    NonExhaustivePattern patternValue : _ -> patternValue
    failures -> error ("expected missing pattern, got " <> show failures)

maybeIntType :: ExpressionType
maybeIntType = SemanticData (fixtureType "Maybe") [(SemanticNumeric NumericInt64)]

maybeInventory :: ConstructorInventory
maybeInventory =
  constructorInventoryFromBindings
    ( fixtureTypes $
        Map.fromList
          [ (resolvedLocalName ConstructorNamespace (mkIdentifier "Nothing"), ConstructorTypeBinding nothingConstructor),
            (resolvedLocalName ConstructorNamespace (mkIdentifier "Just"), ConstructorTypeBinding justConstructor)
          ]
    )

hiddenMaybeInventory :: ConstructorInventory
hiddenMaybeInventory =
  constructorInventoryFromBindings
    (fixtureTypes $ Map.singleton (resolvedLocalName ConstructorNamespace (mkIdentifier "Nothing")) (ConstructorTypeBinding nothingConstructor))

fixtureConstructor :: Text -> Text -> ConstructorDefinition
fixtureConstructor owner name = constructorIn (fixtureType owner) (resolvedLocalName ConstructorNamespace (mkIdentifier name))

constructorIn :: NominalType -> ResolvedName -> ConstructorDefinition
constructorIn nominal name = case [member | member <- nominalConstructors nominal, constructorDefinitionName member == name] of
  [member] -> member
  _ -> error "missing constructor fixture"

nothingConstructor :: ConstructorDefinition
nothingConstructor = fixtureConstructor "Maybe" "Nothing"

justConstructor :: ConstructorDefinition
justConstructor = fixtureConstructor "Maybe" "Just"

maybeTypeParameter :: SchemeBinderId
maybeTypeParameter = 0

sourceTypeName :: Text -> ResolvedName
sourceTypeName = resolvedLocalName TypeNamespace . mkIdentifier

fixtureType :: Text -> NominalType
fixtureType name = definitions Map.! sourceTypeName name
  where
    definitions =
      nominalFixtures
        [ ( sourceTypeName "Maybe",
            [SchemeBinder maybeTypeParameter TypeKind Nothing],
            [(member "Nothing", []), (member "Just", [SemanticVariable maybeTypeParameter])]
          ),
          (sourceTypeName "Target", [], [(member "Only", [])]),
          (sourceTypeName "Unused", [], [(member "First", []), (member "Second", [])])
        ]
    member = resolvedLocalName ConstructorNamespace . mkIdentifier

-- These partial inference inputs intentionally have no defining source unit;
-- the expected results are diagnostics, never a successful analyzed tree.
fixtureTypes :: Map.Map ResolvedName (SemanticBinding variable) -> Map.Map ResolvedReference (SemanticBinding variable)
fixtureTypes bindings =
  Map.fromList
    [ (reference index binding, binding)
    | (index, binding) <- zip [2000 ..] (Map.elems bindings)
    ]
  where
    reference _ (ConstructorTypeBinding definition) = declarationReference (constructorDeclaration definition)
    reference index _ = LexicalReference (BinderId (StandaloneSourceUnit standaloneModulePath, NodeId index))

-- Low-level matrix fixtures bypass inference deliberately; source cases exercise
-- construction of checked matching inputs and rejection of invalid matches.
analyzePatternCoverage :: ConstructorInventory -> ExpressionType -> [CoverageArm] -> [PatternCoverageFailure]
analyzePatternCoverage inventory target = map snd . Coverage.analyzePatternCoverage inventory target (pointSpan 1 1)
