{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Semantics.Runtime.RecursionTests
  ( recursionTests,
    recursionScaleTests,
  )
where

import Control.DeepSeq (force)
import Control.Exception
  ( SomeException,
    evaluate,
    try,
  )
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.AST
  ( Literal (..),
  )
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Driver
  ( CompilerOptions (compilerObservation),
    RunResult,
    defaultCompilerOptions,
    runCompileErrors,
    runOutput,
    runRuntimeErrors,
    runSource,
  )
import Jazz.Compiler.Lowering (runtimeDefinitionName)
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Name
  ( Identifier,
    Name (..),
    NameNamespace (ValueNamespace),
    ResolvedNameOrigin (CurrentModule),
    ResolvedUserName (..),
    mkIdentifier,
  )
import Jazz.Compiler.Runtime
  ( renderRuntimeValue,
  )
import Jazz.Compiler.Runtime.Host
  ( RuntimeHost (..),
    disabledRuntimeHost,
  )
import Jazz.Compiler.Runtime.Observation (RuntimeObservationRequest (..), RuntimeObservationResult (..), RuntimeOutcome (..))
import Jazz.Compiler.Semantics.Runtime.Fixtures
import Jazz.Compiler.Semantics.Runtime.ResolvedFixture
import Jazz.Compiler.SourceSpan (pointSpan)
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    assertSingleDiagnosticContains,
    failTest,
    noPreludeOptions,
  )
import Jazz.TestRuntime
  ( evaluatePreparedScopeObserved,
    prepareExpressionScope,
  )
import System.Timeout
  ( timeout,
  )

recursionScaleTests :: [NamedTest]
recursionScaleTests =
  [ ("prepared forward dependency chain executes without nested evaluators", testPreparedDependencyChain),
    ("tail-recursive closure is stack safe at 50,000 calls", testTailRecursiveClosureIsStackSafe),
    ("tail-recursive case arm is stack safe", testTailRecursiveCaseArmIsStackSafe),
    ("typed tail-recursive closure preserves result hints", testTypedTailRecursiveClosureIsStackSafe),
    ("100,000 explicit type applications render and apply stack safely", testExplicitResultHintsRenderAndApplyStackSafely)
  ]

recursionTests :: [NamedTest]
recursionTests =
  [ ("pure and host evaluators preserve diagnostic parity", testPureAndHostDiagnosticsMatch),
    ("escaped closures preserve captures across distinct invocations", testEscapedClosureCaptures),
    ("alias-only recursive cycle produces deterministic runtime diagnostic", testAliasOnlyRecursiveCycleRuntimeError),
    ("wrapped alias-only recursive cycle produces deterministic runtime diagnostic", testWrappedAliasOnlyRecursiveCycleRuntimeError),
    ("mixed wrapped alias cycle still produces deterministic runtime diagnostic", testMixedWrappedAliasCycleRuntimeError),
    ("wrapped alias cycle still evaluates wrapper condition first", testWrappedAliasCycleConditionRuntimeError),
    ("pattern-case alias-only recursive cycle produces deterministic runtime diagnostic", testPatternCaseAliasOnlyRecursiveCycleRuntimeError),
    ("pattern-case binder shadows recursive peer during alias resolution", testPatternCaseBinderDoesNotAliasRecursivePeer),
    ("standalone runtime owners do not impersonate the prelude", testStandaloneRuntimeOwnerIsNotPrelude),
    ("pattern-case binder preserves alias definition recursive visibility", testPatternCaseBinderPreservesAliasDefinitionRecursiveVisibility),
    ("builtin names stay outside self-recursive function visibility", testBuiltinNameDoesNotGainSelfRecursiveVisibility),
    ("pattern-case guard lambda does not classify non-function recursion", testPatternCaseGuardLambdaDoesNotClassifyNonFunctionRecursion),
    ("function-valued pattern guard self-reference produces recursion diagnostic", testFunctionPatternGuardSelfReferenceRuntimeError),
    ("block-wrapped alias-only recursive cycle produces deterministic runtime diagnostic", testBlockWrappedAliasOnlyRecursiveCycleRuntimeError),
    ("non-function recursive cycle produces deterministic runtime diagnostic", testNonFunctionRecursiveCycleRuntimeError),
    ("nested block alias cycle ignores later outer peer name", testNestedBlockAliasCycleIgnoresLaterOuterPeer),
    ( "nested recursive forward alias preserves callable recursion",
      testNestedRecursiveForwardAliasRuntimeSuccess
    ),
    ("recursive declared user operator applies at runtime", testRecursiveDeclaredUserOperatorRuntimeSuccess),
    ("recursive declared user operator itemValue alias produces deterministic runtime diagnostic", testRecursiveDeclaredUserOperatorValueAliasRuntimeError),
    ("indirect recursive declared user operator itemValue alias produces deterministic runtime diagnostic", testIndirectRecursiveDeclaredUserOperatorValueAliasRuntimeError),
    ("qualified method dispatch recursively defaults bound integer literals", testQualifiedMethodDispatchRecursivelyDefaultsBoundIntegerLiterals),
    ("qualified method dispatch rejects mutual method alias cycle", testQualifiedMethodDispatchRejectsMutualMethodAliasCycle)
  ]

testEscapedClosureCaptures :: IO ()
testEscapedClosureCaptures = mapM_ check [RuntimeObservationDisabled, RuntimeObservationStatistics]
  where
    check observation = do
      let source =
            "make = \\(x) -> { \\(ignored) -> x. }. first = make 1. x = 2. second = make x. (first (), second ())."
      result <-
        runSource
          SourceIdentity.standaloneSourceFile
          (noPreludeOptions {compilerObservation = observation})
          disabledRuntimeHost
          source
      assertEqual "escaped closure source compiles" [] (runCompileErrors result)
      assertEqual "escaped closure source executes" [] (runRuntimeErrors result)
      assertEqual "distinct invocations keep their lexical captures" (Just "(1, 2)") (runOutput result)

testStandaloneRuntimeOwnerIsNotPrelude :: IO ()
testStandaloneRuntimeOwnerIsNotPrelude = do
  let localName =
        UserName
          (ResolvedUserName CurrentModule ValueNamespace (mkIdentifier "itemValue"))
  assertEqual
    "standalone runtime owner"
    localName
    (runtimeDefinitionName (SourceIdentity.StandaloneSourceUnit SourceIdentity.standaloneModulePath) localName)

testTailRecursiveClosureIsStackSafe :: IO ()
testTailRecursiveClosureIsStackSafe =
  assertStackSafeRunResult
    "50,000-call pure tail recursion"
    ( runSource
        SourceIdentity.standaloneSourceFile
        defaultCompilerOptions
        disabledRuntimeHost
        ( "countDown = \\(remaining) -> "
            <> "if remaining == 0 then 0 else { "
            <> "next = remaining - 1. countDown next. }. "
            <> "countDown 50000."
        )
    )
    (Just "0")

testTailRecursiveCaseArmIsStackSafe :: IO ()
testTailRecursiveCaseArmIsStackSafe =
  assertStackSafeRunResult
    "10,000-call case-arm tail recursion"
    ( runSource
        SourceIdentity.standaloneSourceFile
        defaultCompilerOptions
        disabledRuntimeHost
        ( "countDown = \\(remaining) -> case remaining of { "
            <> "| 0 -> 0. | _ -> countDown (remaining - 1). }. "
            <> "countDown 10000."
        )
    )
    (Just "0")

testTypedTailRecursiveClosureIsStackSafe :: IO ()
testTypedTailRecursiveClosureIsStackSafe =
  assertStackSafeRunResult
    "10,000-call typed tail recursion"
    ( runSource
        SourceIdentity.standaloneSourceFile
        defaultCompilerOptions
        disabledRuntimeHost
        ( "countDown : Int -> Int. "
            <> "countDown = \\(remaining) -> "
            <> "if remaining == 0 then 0 else countDown (remaining - 1). "
            <> "countDown 10000."
        )
    )
    (Just "0")

testExplicitResultHintsRenderAndApplyStackSafely :: IO ()
testExplicitResultHintsRenderAndApplyStackSafely = do
  let source =
        "identity = \\(item) -> item. "
          <> "collect = \\(remaining) -> if remaining == 0 then \\(item) -> item "
          <> "else (identity @(Int -> Int)) (collect (remaining - 1)). "
      run suffix = runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost (source <> suffix)
  assertStackSafeRunResult "deep explicit instantiation returns a callable" (run "collect 100000.") (Just "<function>")
  assertStackSafeRunResult "deep explicit instantiation applies the callable" (run "collect 100000 7.") (Just "7")

assertStackSafeRunResult :: Text -> IO RunResult -> Maybe Text -> IO ()
assertStackSafeRunResult label action expectedOutput = do
  maybeOutcome <-
    timeout
      30000000
      ( try
          ( do
              result <- action
              _ <- evaluate (maybe 0 Text.length (runOutput result))
              pure result
          ) ::
          IO (Either SomeException RunResult)
      )
  case maybeOutcome of
    Nothing ->
      failTest (label <> " timed out")
    Just (Left err) ->
      failTest (label <> " leaked host exception: " <> Text.pack (show err))
    Just (Right result) -> do
      assertEqual (label <> " compile errors") [] (runCompileErrors result)
      assertEqual (label <> " runtime errors") [] (runRuntimeErrors result)
      assertEqual (label <> " output") expectedOutput (runOutput result)

diagnosticParityExpressions :: [FixtureExpr]
diagnosticParityExpressions =
  [ expressionVariable "missing",
    expressionIf (expressionLiteral (LInt 1)) (expressionLiteral (LInt 2)) (expressionLiteral (LInt 3)),
    expressionApply (expressionLiteral (LInt 1)) (expressionLiteral (LInt 2)),
    expressionPatternCase (expressionLiteral (LInt 1)) []
  ]

diagnosticParityHost :: RuntimeHost
diagnosticParityHost =
  RuntimeHost
    { runtimeHostReadText = \_ -> pure (Right ""),
      runtimeHostWriteText = \_ _ -> pure (Right ()),
      runtimeHostReadStdin = pure (Right ""),
      runtimeHostWriteStdout = \_ -> pure (Right ()),
      runtimeHostWriteStderr = \_ -> pure (Right ()),
      runtimeHostArguments = pure [],
      runtimeHostExit = \_ -> pure (Right ())
    }

testPureAndHostDiagnosticsMatch :: IO ()
testPureAndHostDiagnosticsMatch =
  mapM_ assertParity diagnosticParityExpressions
  where
    assertParity expression = do
      pureResult <- evaluateFixture expression
      hostResult <- evaluateFixtureWithHost diagnosticParityHost expression
      case (pureResult, hostResult) of
        (Left pureDiagnostic, Left hostDiagnostic) ->
          assertEqual
            "pure/host rendered diagnostic"
            (renderDiagnostic pureDiagnostic)
            (renderDiagnostic hostDiagnostic)
        _ ->
          failTest
            ( "expected matching diagnostic failures, found "
                <> Text.pack (show pureResult)
                <> " and "
                <> Text.pack (show hostResult)
            )

testAliasOnlyRecursiveCycleRuntimeError :: IO ()
testAliasOnlyRecursiveCycleRuntimeError = assertStaticCycle "even = odd. odd = even. even."

testWrappedAliasOnlyRecursiveCycleRuntimeError :: IO ()
testWrappedAliasOnlyRecursiveCycleRuntimeError = do
  maybeResult <- timeout 1000000 (try (runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost " f = if True then g else g. g = f.  f.") :: IO (Either SomeException RunResult))
  case maybeResult of
    Nothing ->
      failTest "expected wrapped alias-only recursive cycle to terminate with a runtime diagnostic, but evaluation timed out"
    Just (Left err) ->
      failTest ("expected deterministic runtime diagnostic for wrapped alias cycle, but evaluation raised " <> Text.pack (show err))
    Just (Right result) -> do
      assertEqual "compile errors" [] (runCompileErrors result)
      assertSingleDiagnosticContains
        "wrapped alias-only recursive cycle runtime code"
        "E3021"
        (runRuntimeErrors result)
      assertSingleDiagnosticContains
        "wrapped alias-only recursive cycle runtime text"
        "recursive binding"
        (runRuntimeErrors result)
      assertEqual "runtime output is suppressed on runtime failure" Nothing (runOutput result)

testMixedWrappedAliasCycleRuntimeError :: IO ()
testMixedWrappedAliasCycleRuntimeError = do
  maybeResult <- timeout 1000000 (try (runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost " f = if True then g else \\(x) -> x. g = f.  f 1.") :: IO (Either SomeException RunResult))
  case maybeResult of
    Nothing ->
      failTest "expected mixed wrapped alias cycle to terminate with a runtime diagnostic, but evaluation timed out"
    Just (Left err) ->
      failTest ("expected deterministic runtime diagnostic for mixed wrapped alias cycle, but evaluation raised " <> Text.pack (show err))
    Just (Right result) -> do
      assertEqual "compile errors" [] (runCompileErrors result)
      assertSingleDiagnosticContains
        "mixed wrapped alias cycle runtime code"
        "E3021"
        (runRuntimeErrors result)
      assertSingleDiagnosticContains
        "mixed wrapped alias cycle runtime text"
        "recursive binding"
        (runRuntimeErrors result)
      assertEqual "runtime output is suppressed on runtime failure" Nothing (runOutput result)

testWrappedAliasCycleConditionRuntimeError :: IO ()
testWrappedAliasCycleConditionRuntimeError = do
  maybeResult <- timeout 1000000 (try (runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost " f = if (1 / 0 == 0) then g else g. g = f.  f.") :: IO (Either SomeException RunResult))
  case maybeResult of
    Nothing ->
      failTest "expected wrapped alias cycle condition failure to terminate with a runtime diagnostic, but evaluation timed out"
    Just (Left err) ->
      failTest ("expected wrapped alias cycle condition failure to return a runtime diagnostic, but evaluation raised " <> Text.pack (show err))
    Just (Right result) -> do
      assertEqual "compile errors" [] (runCompileErrors result)
      assertSingleDiagnosticContains
        "wrapped alias cycle condition runtime code"
        "E3001"
        (runRuntimeErrors result)
      assertSingleDiagnosticContains
        "wrapped alias cycle condition runtime text"
        "division by zero"
        (runRuntimeErrors result)
      assertEqual "runtime output is suppressed on runtime failure" Nothing (runOutput result)

testPatternCaseAliasOnlyRecursiveCycleRuntimeError :: IO ()
testPatternCaseAliasOnlyRecursiveCycleRuntimeError = do
  maybeResult <- timeout 1000000 (try (runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost " x = case 0 of { | 0 -> y. | _ -> y. }. y = x.  x.") :: IO (Either SomeException RunResult))
  case maybeResult of
    Nothing ->
      failTest "expected pattern-case alias-only recursive cycle to terminate with a runtime diagnostic, but evaluation timed out"
    Just (Left err) ->
      failTest ("expected deterministic runtime diagnostic for pattern-case alias cycle, but evaluation raised " <> Text.pack (show err))
    Just (Right result) -> do
      assertEqual "compile errors" [] (runCompileErrors result)
      assertSingleDiagnosticContains
        "pattern-case alias cycle runtime code"
        "E3021"
        (runRuntimeErrors result)
      assertSingleDiagnosticContains
        "pattern-case alias cycle runtime text"
        "recursive binding"
        (runRuntimeErrors result)
      assertEqual "runtime output is suppressed on runtime failure" Nothing (runOutput result)

testPatternCaseBinderDoesNotAliasRecursivePeer :: IO ()
testPatternCaseBinderDoesNotAliasRecursivePeer = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "x = case 0 of { | y -> y. }. y = x. x."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "0") (runOutput result)

testPatternCaseBinderPreservesAliasDefinitionRecursiveVisibility :: IO ()
testPatternCaseBinderPreservesAliasDefinitionRecursiveVisibility = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost executableWitnessSource
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "0") (runOutput result)
  where
    executableWitnessSource =
      " f = { target = \\(x) -> if __kernel_equalsInt64 x 0 then 0 else f (__kernel_subtractInt64 x 1). alias = target. case True of { | target -> alias. }. }.  f 1."

testBuiltinNameDoesNotGainSelfRecursiveVisibility :: IO ()
testBuiltinNameDoesNotGainSelfRecursiveVisibility = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost witnessSource
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "[1]") (runOutput result)
  where
    witnessSource =
      "outerMap = map. { map = \\(items) -> outerMap (\\(item) -> item) items. map [1]. }."

testPatternCaseGuardLambdaDoesNotClassifyNonFunctionRecursion :: IO ()
testPatternCaseGuardLambdaDoesNotClassifyNonFunctionRecursion = do
  maybeResult <- timeout 1000000 (try (runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost " x = case 1 of { | 0 if (\\(itemValue) -> True) 0 -> 0. | _ -> x. }.  x.") :: IO (Either SomeException RunResult))
  case maybeResult of
    Nothing ->
      failTest "expected pattern-case guard-lambda recursion to terminate with a runtime diagnostic, but evaluation timed out"
    Just (Left err) ->
      failTest ("expected deterministic runtime diagnostic for guard-lambda recursion, but evaluation raised " <> Text.pack (show err))
    Just (Right result) -> do
      assertEqual "compile errors" [] (runCompileErrors result)
      assertSingleDiagnosticContains
        "guard-lambda recursion runtime code"
        "E3021"
        (runRuntimeErrors result)
      assertSingleDiagnosticContains
        "guard-lambda recursion runtime text"
        "no concrete value"
        (runRuntimeErrors result)
      assertEqual "runtime output is suppressed on runtime failure" Nothing (runOutput result)

testFunctionPatternGuardSelfReferenceRuntimeError :: IO ()
testFunctionPatternGuardSelfReferenceRuntimeError = do
  maybeResult <- timeout 1000000 (try (runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost " f = case 1 of { | 1 if f 0 == 0 -> \\(x) -> x. | _ -> \\(x) -> x. }.  f 1.") :: IO (Either SomeException RunResult))
  case maybeResult of
    Nothing ->
      failTest "expected function-valued pattern guard self-reference to terminate with a runtime diagnostic, but evaluation timed out"
    Just (Left err) ->
      failTest ("expected deterministic runtime diagnostic for function-valued pattern guard self-reference, but evaluation raised " <> Text.pack (show err))
    Just (Right result) -> do
      assertEqual "compile errors" [] (runCompileErrors result)
      assertSingleDiagnosticContains
        "function-valued pattern guard self-reference runtime code"
        "E3021"
        (runRuntimeErrors result)
      assertSingleDiagnosticContains
        "function-valued pattern guard self-reference runtime text"
        "no concrete value"
        (runRuntimeErrors result)
      assertEqual "runtime output is suppressed on runtime failure" Nothing (runOutput result)

testBlockWrappedAliasOnlyRecursiveCycleRuntimeError :: IO ()
testBlockWrappedAliasOnlyRecursiveCycleRuntimeError = assertStaticCycle "a = { b. }. b = { a. }. a."

testNonFunctionRecursiveCycleRuntimeError :: IO ()
testNonFunctionRecursiveCycleRuntimeError = assertStaticCycle "x = y + 1. y = x + 1. x."

testNestedBlockAliasCycleIgnoresLaterOuterPeer :: IO ()
testNestedBlockAliasCycleIgnoresLaterOuterPeer = assertStaticCycle "x = { y = z. z = y. y. }. z = x. x."

testNestedRecursiveForwardAliasRuntimeSuccess :: IO ()
testNestedRecursiveForwardAliasRuntimeSuccess = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost source
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "0") (runOutput result)
  where
    source =
      " f = {  a = b. b = if False then a else \\(x) -> if __kernel_equalsInt64 x 0 then 0 else f (__kernel_subtractInt64 x 1).  a. }.  f 3."

testRecursiveDeclaredUserOperatorRuntimeSuccess :: IO ()
testRecursiveDeclaredUserOperatorRuntimeSuccess = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      operator %% tier 2.
      (%%) = \\(left, right) -> if left == 0 then right else (left - 1) %% right.
      x = 2 %% 3.
      x.
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "3") (runOutput result)

testRecursiveDeclaredUserOperatorValueAliasRuntimeError :: IO ()
testRecursiveDeclaredUserOperatorValueAliasRuntimeError = assertStaticCycle "operator %% tier 2. (%%) = (%%). 1 %% 2."

testIndirectRecursiveDeclaredUserOperatorValueAliasRuntimeError :: IO ()
testIndirectRecursiveDeclaredUserOperatorValueAliasRuntimeError = assertStaticCycle "operator %% tier 2. (%%) = alias. alias = (%%). 1 %% 2."

testQualifiedMethodDispatchRecursivelyDefaultsBoundIntegerLiterals :: IO ()
testQualifiedMethodDispatchRecursivelyDefaultsBoundIntegerLiterals = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      ( """
        class RuntimeApply(a) {
        apply : (a -> Bool) -> Bool.
        }.
        impl RuntimeApply(Int) {
        apply = \\(fn) -> True.
        }.
        impl RuntimeApply(UInt8) {
        apply = \\(fn) -> False.
        }.
        eq1 = (1 ==).
        RuntimeApply::apply eq1.
        """
      )
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "True") (runOutput result)

testQualifiedMethodDispatchRejectsMutualMethodAliasCycle :: IO ()
testQualifiedMethodDispatchRejectsMutualMethodAliasCycle = do
  maybeResult <-
    timeout
      1000000
      ( try
          ( runSource
              SourceIdentity.standaloneSourceFile
              defaultCompilerOptions
              disabledRuntimeHost
              ( """
                class RuntimeFlag(a) {
                enabled : Bool.
                other : Bool.
                }.
                impl RuntimeFlag(Int) {
                enabled = (RuntimeFlag::other @Int).
                other = (RuntimeFlag::enabled @Int).
                }.
                (RuntimeFlag::enabled @Int).
                """
              )
          ) ::
          IO (Either SomeException RunResult)
      )
  case maybeResult of
    Nothing ->
      failTest "expected mutual qualified method alias cycle to terminate with a runtime diagnostic, but evaluation timed out"
    Just (Left err) ->
      failTest ("expected deterministic runtime diagnostic for mutual qualified method alias cycle, but evaluation raised " <> Text.pack (show err))
    Just (Right result) -> do
      assertEqual "compile errors" [] (runCompileErrors result)
      assertSingleDiagnosticContains
        "mutual qualified method alias runtime code"
        "E3021"
        (runRuntimeErrors result)
      assertSingleDiagnosticContains
        "mutual qualified method alias runtime text"
        "recursive dictionary binding"
        (runRuntimeErrors result)
      assertEqual "runtime output is suppressed on runtime failure" Nothing (runOutput result)

assertStaticCycle :: Text -> IO ()
assertStaticCycle source = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost source
  assertSingleDiagnosticContains "certain initialization cycle" "E2021" (runCompileErrors result)
  assertEqual "no runtime errors after static rejection" [] (runRuntimeErrors result)
  assertEqual "no output after static rejection" Nothing (runOutput result)

testPreparedDependencyChain :: IO ()
testPreparedDependencyChain = do
  let count = 12000 :: Int
      name :: Int -> Identifier
      name index = fromString ("value" <> show index)
      expression =
        resolveRuntimeFixture $
          expressionBlock $
            [ statementLet
                (name index)
                (pointSpan 1 1)
                (if index == count then expressionLiteral (LInt 7) else expressionVariable (name (index + 1)))
            | index <- [0 .. count]
            ]
              <> [statementExpression (pointSpan 2 1) (expressionVariable (name 0))]
  -- Resolve and force the compiler product before timing execution. Compiler
  -- traversal depth is not evidence about the interpreter's control stack.
  rawPrepared <- prepareExpressionScope (fixtureScope expression)
  prepared <- case rawPrepared of
    Left _ -> failTest "forward chain preparation failed"
    Right code -> evaluate (force code)
  result <- timeout 30000000 (evaluatePreparedScopeObserved RuntimeObservationDisabled disabledRuntimeHost prepared)
  case runtimeObservationOutcome <$> result of
    Just (RuntimeOutcomeCompleted value) -> assertEqual "forward chain result" (Just "7") (renderRuntimeValue <$> value)
    _ -> failTest "prepared forward chain did not complete"
