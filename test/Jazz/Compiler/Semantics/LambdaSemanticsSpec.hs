{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Text (Text)
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Driver
  ( CompileResult,
    CompilerOptions (..),
    RunResult,
    compileErrors,
    compileSource,
    defaultCompilerOptions,
    runCompileErrors,
    runOutput,
    runRuntimeErrors,
    runRuntimeObservation,
    runSource,
    runWarnings,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.Runtime.Observation
  ( RuntimeObservationReport (..),
    RuntimeObservationRequest (RuntimeObservationStatistics),
    RuntimeStatistics (..),
  )
import Jazz.TestHarness
  ( NamedTest,
    assertContains,
    assertEqual,
    assertSingleDiagnosticCode,
    failTest,
    runTestSuite,
  )

main :: IO ()
main = runTestSuite "LambdaSemantics" tests

tests :: [NamedTest]
tests =
  [ ("one function row rejects duplicate parameter names", testDuplicateRowParameters),
    ("explicit nested functions can shadow parameter names", testNestedParameterShadowing),
    ("single-row patterns match at partial application while multiple rows wait", testPartialPatternTiming),
    ("Unit lambda signature and repeated applications run", testUnitLambdaRuntime),
    ("Unit lambda rejects a non-Unit argument", testUnitLambdaTypeMismatch),
    ("Unit case pattern runs", testUnitCasePatternRuntime),
    ("single-argument identity lambda runs", testIdentityLambdaRuntime),
    ("pattern-lambda delimiters isolate nested and surrounding expressions", testPatternLambdaDelimitersRuntime),
    ("multi-argument const lambda runs", testConstLambdaRuntime),
    ("explicit nested lambdas capture between curry boundaries", testExplicitNestedLambdaClosureCaptureRuntime),
    ("lambda captures defining scope before later rebinding", testClosureCaptureBeforeRebindingRuntime),
    ("lambda captures an outer value used by a local rebinding", testClosureCaptureForLocalRebindingRuntime),
    ("self-recursive lambda runs", testSelfRecursiveLambdaRuntime),
    ("wrapped self-recursive lambda runs", testWrappedSelfRecursiveLambdaRuntime),
    ("wrapped self-recursive lambda can use function-valued variable branch", testWrappedSelfRecursiveLambdaWithFunctionVariableBranchRuntime),
    ("wrapped self-recursive lambda can use section-valued alternate branch", testWrappedSelfRecursiveLambdaWithSectionBranchRuntime),
    ("pattern-case guarded self-recursive lambda body runs", testPatternCaseGuardedSelfRecursiveLambdaBodyRuntime),
    ("block-wrapped self-recursive lambda runs", testBlockWrappedSelfRecursiveLambdaRuntime),
    ("block-returned lambda alias can recurse at runtime", testBlockReturnedLambdaAliasRuntime),
    ("mutually recursive lambdas run", testMutualRecursiveLambdaRuntime),
    ("recursive peers capture the group declaration environment", testMutualRecursiveCaptureAfterRebindingRuntime),
    ("mutual recursion through alias bridge runs", testMutualRecursiveAliasBridgeRuntime),
    ("recursive type seeding preserves earlier outer rebinding", testRecursiveTypeSeedingPreservesOuterBindingRuntime),
    ("higher-order apply lambda runs", testHigherOrderApplyRuntime),
    ("tuple-pattern lambda parameter runs", testTuplePatternLambdaParameterRuntime),
    ("cons-like list lambda parameter runs", testConsLikeListPatternLambdaParameterRuntime),
    ("constructor-pattern lambda parameter runs", testConstructorPatternLambdaParameterRuntime),
    ("multiple pattern-shaped lambda parameters run", testMultiplePatternLambdaParametersRuntime),
    ("or-pattern lambda parameter runs", testOrPatternLambdaParameterRuntime),
    ("or-pattern lambda head followed by another parameter runs", testMultiParameterOrPatternLambdaRuntime),
    ("ordered pattern-lambda clauses run", testPatternLambdaClauseOrderRuntime),
    ("pattern-lambda clauses preserve partial application", testPatternLambdaClausePartialApplicationRuntime),
    ("recursive pattern-lambda clauses run", testRecursivePatternLambdaClausesRuntime),
    ("compiler rejects non-exhaustive pattern-lambda clauses", testCompilerRejectsNonExhaustivePatternLambdaClauses),
    ("explicit case dispatch inside an ordinary function runs", testExplicitCaseDispatchRuntime),
    ("wildcard lambda parameter runs", testWildcardPatternLambdaParameterRuntime),
    ("compiler rejects a non-exhaustive list-pattern lambda", testCompilerRejectsNonExhaustiveListPatternLambda),
    ("compiler rejects a non-exhaustive or-pattern lambda", testCompilerRejectsNonExhaustiveOrPatternLambda),
    ("pattern lambda parameter keeps binder type constraints", testPatternLambdaParameterTypeMismatch),
    ("signature-checked lambda rejects mismatched application", testLambdaSignatureMismatch),
    ("recursive lambda rejects mismatched recursive application", testRecursiveLambdaTypeMismatch),
    ("recursive binding mismatch reports binding-specific diagnostic", testRecursiveBindingMismatchDiagnostic),
    ("wrapped recursive lambda rejects mismatched recursive application", testWrappedRecursiveLambdaTypeMismatch),
    ("mixed wrapped recursive lambda rejects non-function alternate branch", testMixedWrappedRecursiveLambdaTypeMismatch),
    ("block-wrapped recursive lambda rejects mismatched recursive application", testBlockWrappedRecursiveLambdaTypeMismatch),
    ("block-returned lambda alias rejects mismatched recursive application", testBlockReturnedLambdaAliasTypeMismatch),
    ("lambda equality is rejected at source type checking", testLambdaEqualityRejected),
    ("lambda inequality is rejected at source type checking", testLambdaInequalityRejected),
    ("non-callable application still reports apply type error", testRejectsNonCallableApplication)
  ]

testDuplicateRowParameters :: IO ()
testDuplicateRowParameters =
  mapM_ check ["f = \\(x, x) -> x.", "f = \\{ | (x, x) -> x. }."]
  where
    check source = do
      result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions source
      assertSingleDiagnosticCode "duplicate row binder" "E2011" (compileErrors result)

testPartialPatternTiming :: IO ()
testPartialPatternTiming =
  mapM_
    check
    [ ("\\((discarded, kept), later) -> kept", 1),
      ("\\{ | ((discarded, kept), later) -> kept. }", 1),
      ("\\{ | (([], kept), later) -> kept. | ((_, kept), later) -> kept. }", 0)
    ]
  where
    check (function, attempts) = do
      result <-
        runSource
          SourceIdentity.standaloneSourceFile
          (defaultCompilerOptions {compilerObservation = RuntimeObservationStatistics})
          disabledRuntimeHost
          ("choose = " <> function <> ". choose ([1, 2], 42).")
      assertEqual "partial application compiles" [] (runCompileErrors result)
      assertEqual "partial application executes" [] (runRuntimeErrors result)
      case runRuntimeObservation result of
        Just report ->
          assertEqual
            "matching waits only for multiple rows"
            attempts
            (runtimePatternAttempts (runtimeObservationStatistics report))
        Nothing -> failTest "partial application omitted runtime statistics"

testNestedParameterShadowing :: IO ()
testNestedParameterShadowing = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      "f = \\(x) -> \\(x) -> x. f 1 True."
  assertEqual "nested shadowing errors" [] (runCompileErrors result)
  assertEqual "nested shadowing output" (Just "True") (runOutput result)

testUnitLambdaRuntime :: IO ()
testUnitLambdaRuntime = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      "thunk : () -> Int. thunk = \\() -> 42. (thunk (), thunk ())."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(42, 42)") (runOutput result)

testUnitLambdaTypeMismatch :: IO ()
testUnitLambdaTypeMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "thunk = \\() -> 42. thunk 1."
  assertSingleDiagnosticCode
    "Unit lambda type mismatch code"
    "E2006"
    (compileErrors result)
  case compileErrors result of
    compileError : _ ->
      assertContains
        "Unit lambda type rendering"
        "()"
        (renderDiagnostic compileError)
    [] ->
      failTest "expected Unit lambda type mismatch"

testUnitCasePatternRuntime :: IO ()
testUnitCasePatternRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "case () of { | () -> 42. }."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "42") (runOutput result)

testIdentityLambdaRuntime :: IO ()
testIdentityLambdaRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "id = \\(x) -> x. id 1."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "1") (runOutput result)

testConstLambdaRuntime :: IO ()
testConstLambdaRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "const = \\(x, y) -> x. const 1 2."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "1") (runOutput result)

testExplicitNestedLambdaClosureCaptureRuntime :: IO ()
testExplicitNestedLambdaClosureCaptureRuntime = do
  -- The nested surface is intentional: this test covers closure capture at
  -- each explicit unary lambda boundary rather than compact syntax.
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "makeAdder = \\(x) -> \\(y) -> x + y. add2 = makeAdder 2. add2 3."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "5") (runOutput result)

testClosureCaptureBeforeRebindingRuntime :: IO ()
testClosureCaptureBeforeRebindingRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "x = 1. addX = \\(y) -> x + y. { x = 100. addX 2. }."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "3") (runOutput result)

testClosureCaptureForLocalRebindingRuntime :: IO ()
testClosureCaptureForLocalRebindingRuntime = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      outer = 41.
      increment = \\() -> {
        x = outer + 1.
        x.
      }.
      increment ().
      """
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "42") (runOutput result)

testSelfRecursiveLambdaRuntime :: IO ()
testSelfRecursiveLambdaRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "countdown = \\(n) -> if n == 0 then 0 else countdown (n - 1). countdown 2."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "0") (runOutput result)

testWrappedSelfRecursiveLambdaRuntime :: IO ()
testWrappedSelfRecursiveLambdaRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost " countdown = if True then \\(n) -> if n == 0 then 0 else countdown (n - 1) else \\(n) -> n.  countdown 2."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "0") (runOutput result)

testWrappedSelfRecursiveLambdaWithFunctionVariableBranchRuntime :: IO ()
testWrappedSelfRecursiveLambdaWithFunctionVariableBranchRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "g = \\(n) -> n.  countdown = if True then \\(n) -> if n == 0 then 0 else countdown (n - 1) else g.  countdown 2."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "0") (runOutput result)

testWrappedSelfRecursiveLambdaWithSectionBranchRuntime :: IO ()
testWrappedSelfRecursiveLambdaWithSectionBranchRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost " countdown = if True then \\(n) -> if n == 0 then 0 else countdown (n - 1) else (1 +).  countdown 2."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "0") (runOutput result)

testPatternCaseGuardedSelfRecursiveLambdaBodyRuntime :: IO ()
testPatternCaseGuardedSelfRecursiveLambdaBodyRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost " countdown = case 0 of { | 0 if True -> \\(n) -> if n == 0 then 0 else countdown (n - 1). | _ -> \\(n) -> n. }.  countdown 2."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "0") (runOutput result)

testBlockWrappedSelfRecursiveLambdaRuntime :: IO ()
testBlockWrappedSelfRecursiveLambdaRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost " countdown = { \\(n) -> if n == 0 then 0 else countdown (n - 1). }.  countdown 2."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "0") (runOutput result)

testBlockReturnedLambdaAliasRuntime :: IO ()
testBlockReturnedLambdaAliasRuntime =
  mapM_
    check
    [ " countdown = { go = \\(n) -> if n == 0 then 0 else countdown (n - 1). go. }.  countdown 2.",
      " countdown = { go = \\(n) -> if equals n 0 then 0 else countdown (subtract n 1). go. }.  countdown 2."
    ]
  where
    check source = do
      result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost source
      assertEqual "warnings" [] (runWarnings result)
      assertEqual "compile errors" [] (runCompileErrors result)
      assertEqual "runtime errors" [] (runRuntimeErrors result)
      assertEqual "runtime output" (Just "0") (runOutput result)

testMutualRecursiveLambdaRuntime :: IO ()
testMutualRecursiveLambdaRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost " even = \\(n) -> if n == 0 then True else odd (n - 1). odd = \\(n) -> if n == 0 then False else even (n - 1).  even 4."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "True") (runOutput result)

testMutualRecursiveCaptureAfterRebindingRuntime :: IO ()
testMutualRecursiveCaptureAfterRebindingRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "x = 1. { x = 2. f = \\(n) -> if n == 0 then 0 else g (n - 1). g = \\(n) -> if n == 0 then x else f (n - 1). { x = 3. f 1. }. }."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "2") (runOutput result)

testMutualRecursiveAliasBridgeRuntime :: IO ()
testMutualRecursiveAliasBridgeRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost " f = \\(n) -> if n == 0 then 0 else h (n - 1). h = g. g = \\(n) -> if n == 0 then 1 else f (n - 1).  f 1."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "1") (runOutput result)

testRecursiveTypeSeedingPreservesOuterBindingRuntime :: IO ()
testRecursiveTypeSeedingPreservesOuterBindingRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "x = 1.  f = \\(n) -> if n == 0 then x + 1 else g (n - 1). g = f. { x = f. x 0. }."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "2") (runOutput result)

testHigherOrderApplyRuntime :: IO ()
testHigherOrderApplyRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "apply = \\(f, x) -> f x. apply (\\(n) -> n + 1) 2."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "3") (runOutput result)

testTuplePatternLambdaParameterRuntime :: IO ()
testTuplePatternLambdaParameterRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "sumPair = \\((left, right)) -> left + right. sumPair (1, 2)."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "3") (runOutput result)

testConsLikeListPatternLambdaParameterRuntime :: IO ()
testConsLikeListPatternLambdaParameterRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "sumFirstTwo = \\{ | ([head | tail]) -> head + hd tail. | (_) -> 0. }. sumFirstTwo [1, 2]."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "3") (runOutput result)

testConstructorPatternLambdaParameterRuntime :: IO ()
testConstructorPatternLambdaParameterRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "data Maybe = Nothing | Just Int. get = \\{ | (Just item) -> item. | (Nothing) -> 0. }. get (Just 41)."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "41") (runOutput result)

testMultiplePatternLambdaParametersRuntime :: IO ()
testMultiplePatternLambdaParametersRuntime = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      "data Maybe = Nothing | Just Int. sumFields = \\{ | ([head | _], Just item) -> head + item. | (_, _) -> 0. }. sumFields [1, 2] (Just 41)."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "42") (runOutput result)

testOrPatternLambdaParameterRuntime :: IO ()
testOrPatternLambdaParameterRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "data Maybe = Nothing | Just Int | Also Int. get = \\{ | (Just item | Also item) -> item. | (Nothing) -> 0. }. get (Also 41)."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "41") (runOutput result)

testMultiParameterOrPatternLambdaRuntime :: IO ()
testMultiParameterOrPatternLambdaRuntime = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      "data Maybe = Nothing | Just Int | Also Int. sumFields = \\{ | (Just item | Also item, extra) -> item + extra. | (Nothing, _) -> 0. }. sumFields (Also 40) 2."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "42") (runOutput result)

testPatternLambdaClauseOrderRuntime :: IO ()
testPatternLambdaClauseOrderRuntime = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      "pick = \\{ | (0) -> 10. | (_) -> 20. }. (pick 0, pick 1)."
  assertSuccessfulPatternLambdaRuntime "ordered pattern lambda clauses" (Just "(10, 20)") result

testPatternLambdaDelimitersRuntime :: IO ()
testPatternLambdaDelimitersRuntime =
  mapM_
    ( \(source, output) -> do
        result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost source
        assertSuccessfulPatternLambdaRuntime source (Just output) result
    )
    [ ( """
        choose = \\{
          | (True) -> \\{ | (x) -> x. }.
          | (False) -> \\(x) -> x + 2.
        }.
        (choose True 41, choose False 41).
        """,
        "(41, 43)"
      ),
      ( """
        chosen = if True then \\{ | () -> 42. } else \\{ | () -> 0. }.
        chosen ().
        """,
        "42"
      ),
      ("\\{ | (x) -> x + 1. } 41.", "42")
    ]

testPatternLambdaClausePartialApplicationRuntime :: IO ()
testPatternLambdaClausePartialApplicationRuntime = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      "data Maybe = Nothing | Just Int. choose = \\{ | (Nothing, fallback) -> fallback. | (Just item, _) -> item. }. keep = choose (Just 42). keep 0."
  assertSuccessfulPatternLambdaRuntime "partial pattern lambda application" (Just "42") result

testRecursivePatternLambdaClausesRuntime :: IO ()
testRecursivePatternLambdaClausesRuntime = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      "length = \\{ | ([]) -> 0. | ([_ | rest]) -> 1 + length rest. }. length [1, 2, 3, 4]."
  assertSuccessfulPatternLambdaRuntime "recursive pattern lambda clauses" (Just "4") result

testCompilerRejectsNonExhaustivePatternLambdaClauses :: IO ()
testCompilerRejectsNonExhaustivePatternLambdaClauses = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "onlyZero = \\{ | (0) -> 1. }. onlyZero 1."
  assertSingleDiagnosticCode
    "pattern lambda clause coverage code"
    "E2018"
    (runCompileErrors result)
  assertEqual "non-exhaustive runtime errors" [] (runRuntimeErrors result)
  assertEqual "non-exhaustive runtime output" Nothing (runOutput result)

testExplicitCaseDispatchRuntime :: IO ()
testExplicitCaseDispatchRuntime = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      length =
        \\(items) ->
          case items of {
            | [] -> 0.
            | [_ | rest] -> 1 + length rest.
          }.
      length [1, 2, 3].
      """
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "3") (runOutput result)

testWildcardPatternLambdaParameterRuntime :: IO ()
testWildcardPatternLambdaParameterRuntime = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "ignore = \\(_) -> 1. ignore True."
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "1") (runOutput result)

testCompilerRejectsNonExhaustiveListPatternLambda :: IO ()
testCompilerRejectsNonExhaustiveListPatternLambda = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "first = \\([head | tail]) -> head. first []."
  assertEqual "warnings" [] (runWarnings result)
  assertSingleDiagnosticCode
    "list-pattern lambda coverage code"
    "E2018"
    (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" Nothing (runOutput result)

testCompilerRejectsNonExhaustiveOrPatternLambda :: IO ()
testCompilerRejectsNonExhaustiveOrPatternLambda = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "data Maybe = Nothing | Just Int | Also Int. get = \\(Just item | Also item) -> item. get Nothing."
  assertEqual "warnings" [] (runWarnings result)
  assertSingleDiagnosticCode
    "or-pattern lambda coverage code"
    "E2018"
    (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" Nothing (runOutput result)

testPatternLambdaParameterTypeMismatch :: IO ()
testPatternLambdaParameterTypeMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "sumPair = \\((left, right)) -> left + right. sumPair (True, 1)."
  assertSingleDiagnosticCode
    "pattern lambda type mismatch code"
    "E2006"
    (compileErrors result)

testLambdaSignatureMismatch :: IO ()
testLambdaSignatureMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "id : Int -> Int. id = \\(x) -> x. id True."
  assertSingleDiagnosticCode
    "signature mismatch code"
    "E2006"
    (compileErrors result)

testRecursiveLambdaTypeMismatch :: IO ()
testRecursiveLambdaTypeMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "f = \\(x) -> f True. f 1."
  assertSingleDiagnosticCode
    "recursive lambda type mismatch code"
    "E2006"
    (compileErrors result)

testRecursiveBindingMismatchDiagnostic :: IO ()
testRecursiveBindingMismatchDiagnostic = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "f = \\(x) -> f + 1. f 1."
  case compileErrors result of
    compileError : _ -> do
      assertContains
        "recursive binding mismatch code"
        "E2006"
        (renderDiagnostic compileError)
      assertContains
        "recursive binding mismatch text"
        "while checking binding 'f'"
        (renderDiagnostic compileError)
    [] ->
      failTest "expected recursive binding mismatch diagnostic"

testWrappedRecursiveLambdaTypeMismatch :: IO ()
testWrappedRecursiveLambdaTypeMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions " f = if True then \\(x) -> f True else \\(x) -> x.  f 1."
  assertSingleDiagnosticCode
    "wrapped recursive lambda type mismatch code"
    "E2006"
    (compileErrors result)

testMixedWrappedRecursiveLambdaTypeMismatch :: IO ()
testMixedWrappedRecursiveLambdaTypeMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions " f = if True then \\(x) -> f x else 0.  f 1."
  case compileErrors result of
    [] ->
      failTest "expected mixed wrapped recursive lambda to fail compilation"
    compileError : _ ->
      assertContains
        "mixed wrapped recursive lambda type mismatch code"
        "E2006"
        (renderDiagnostic compileError)

testBlockWrappedRecursiveLambdaTypeMismatch :: IO ()
testBlockWrappedRecursiveLambdaTypeMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions " f = { \\(x) -> f True. }.  f 1."
  assertSingleDiagnosticCode
    "block-wrapped recursive lambda type mismatch code"
    "E2006"
    (compileErrors result)

testBlockReturnedLambdaAliasTypeMismatch :: IO ()
testBlockReturnedLambdaAliasTypeMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions " f = { g = \\(x) -> f True. g. }.  f 1."
  assertSingleDiagnosticCode
    "block-returned lambda alias type mismatch code"
    "E2006"
    (compileErrors result)

testLambdaEqualityRejected :: IO ()
testLambdaEqualityRejected = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      f : Int -> Int.
      f = \\(x) -> x.
      g : Int -> Int.
      g = \\(x) -> x.
      same = f == g.
      """
  assertCallableEqualityDiagnostic "lambda equality" result

testLambdaInequalityRejected :: IO ()
testLambdaInequalityRejected = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      f : Int -> Int.
      f = \\(x) -> x.
      g : Int -> Int.
      g = \\(x) -> x.
      different = f != g.
      """
  assertCallableEqualityDiagnostic "lambda inequality" result

testRejectsNonCallableApplication :: IO ()
testRejectsNonCallableApplication = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "x = 1 2."
  case compileErrors result of
    [] ->
      failTest "expected non-callable application to fail compilation"
    compileError : _ -> do
      assertContains
        "apply error code"
        "E2006"
        (renderDiagnostic compileError)
      assertContains
        "apply error text"
        "cannot apply function"
        (renderDiagnostic compileError)

assertSuccessfulPatternLambdaRuntime :: Text -> Maybe Text -> RunResult -> IO ()
assertSuccessfulPatternLambdaRuntime label expectedOutput result = do
  assertEqual (label <> " warnings") [] (runWarnings result)
  assertEqual (label <> " compile errors") [] (runCompileErrors result)
  assertEqual (label <> " runtime errors") [] (runRuntimeErrors result)
  assertEqual (label <> " output") expectedOutput (runOutput result)

assertCallableEqualityDiagnostic :: Text -> CompileResult -> IO ()
assertCallableEqualityDiagnostic label result =
  case compileErrors result of
    compileError : _ -> do
      assertContains
        (label <> " code")
        "E2009"
        (renderDiagnostic compileError)
      assertContains
        (label <> " callable text")
        "missing impl fact 'Equatable(Int64 -> Int64)'"
        (renderDiagnostic compileError)
    [] ->
      failTest ("expected " <> label <> " to fail compilation")
