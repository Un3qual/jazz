{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Semantics.Runtime.ControlFlowTests
  ( controlFlowTests,
  )
where

import qualified Data.IntMap.Strict as IntMap
import qualified Data.Text as Text
import Jazz.Compiler.Diagnostics (diagnosticPrimarySpan)
import Jazz.Compiler.Diagnostics.Render (renderDiagnostic)
import Jazz.Compiler.Driver
  ( defaultCompilerOptions,
    runCompileErrors,
    runOutput,
    runRuntimeErrors,
    runSource,
  )
import Jazz.Compiler.Literal (LiteralAtom (..))
import Jazz.Compiler.MatchPattern (MatchPattern (..))
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Runtime.Executable
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.Runtime.Semantics (matchCaseArm)
import Jazz.Compiler.Runtime.Types (RuntimeValue (..))
import Jazz.Compiler.Semantics.Runtime.ResolvedFixture
import Jazz.Compiler.Semantics.Runtime.Shared
import Jazz.Compiler.SourceSpan (pointSpan, spanLine)
import Jazz.TestHarness
  ( NamedTest,
    assertContains,
    assertEqual,
    assertLeftDiagnosticCodeAndContains,
    assertSingleDiagnosticContains,
  )

controlFlowTests :: [NamedTest]
controlFlowTests =
  [ ("deep prepared patterns and alternatives use bounded host stack", testDeepPreparedPatterns),
    ("if with False condition skips then branch runtime failure", testIfFalseSkipsThenRuntimeFailure),
    ("if with True condition skips else branch runtime failure", testIfTrueSkipsElseRuntimeFailure),
    ("non-recursive missing bindings remain compile errors", testNonRecursiveMissingBindingRemainsCompileError),
    ("valid recursive branches receive complete analyzed facts", testValidRecursiveBranchesReceiveCompleteAnalyzedFacts),
    ("non-lambda self references fail before runtime", testNonLambdaSelfReferencesFailBeforeRuntime),
    ("function-valued pattern guard uses prior rebinding", testFunctionPatternGuardUsesPriorRebinding),
    ("runtime failures retain their expression location across continuations", testFailureLocations),
    ("pattern-case without a matching arm produces deterministic runtime diagnostic", testPatternCaseNoMatchRuntimeError)
  ]

testIfFalseSkipsThenRuntimeFailure :: IO ()
testIfFalseSkipsThenRuntimeFailure = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "if False then (1 / 0) else 2."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "2") (runOutput result)

testIfTrueSkipsElseRuntimeFailure :: IO ()
testIfTrueSkipsElseRuntimeFailure = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "if True then 1 else (1 / 0)."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "1") (runOutput result)

testNonRecursiveMissingBindingRemainsCompileError :: IO ()
testNonRecursiveMissingBindingRemainsCompileError = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "missing."
  assertSingleDiagnosticContains
    "non-recursive missing binding compile diagnostic"
    "E1001"
    (runCompileErrors result)
  assertSingleDiagnosticContains
    "non-recursive missing binding diagnostic text"
    "unbound variable 'missing'"
    (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" Nothing (runOutput result)

testValidRecursiveBranchesReceiveCompleteAnalyzedFacts :: IO ()
testValidRecursiveBranchesReceiveCompleteAnalyzedFacts = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      "if False then {  f = if True then (f + 1) else f.  0. } else 0."
  assertEqual "recursive branch compile errors" [] (runCompileErrors result)
  assertEqual "recursive branch runtime errors" [] (runRuntimeErrors result)
  assertEqual "recursive branch runtime output" (Just "0") (runOutput result)

testNonLambdaSelfReferencesFailBeforeRuntime :: IO ()
testNonLambdaSelfReferencesFailBeforeRuntime =
  mapM_
    check
    [ "f = { f + 1. f. }. 0.",
      "f = (\\(x) -> x) f. f 1."
    ]
  where
    check source = do
      result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost source
      assertContains
        "strict self reference is rejected during compilation"
        "E2021"
        (Text.unlines (map renderDiagnostic (runCompileErrors result)))
      assertEqual "no runtime errors after failed compilation" [] (runRuntimeErrors result)
      assertEqual "no execution after failed compilation" Nothing (runOutput result)

testFunctionPatternGuardUsesPriorRebinding :: IO ()
testFunctionPatternGuardUsesPriorRebinding = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "previous = \\(x) -> 0. f = case 1 of { | 1 if previous 0 == 0 -> \\(x) -> x. | _ -> \\(x) -> x + 1. }. f 1."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "1") (runOutput result)

testPatternCaseNoMatchRuntimeError :: IO ()
testPatternCaseNoMatchRuntimeError = do
  result <- evaluateFixture patternCaseNoMatchExpr
  assertLeftDiagnosticCodeAndContains
    "pattern-case no-match runtime code"
    "E3022"
    "matched no arms"
    result

testFailureLocations :: IO ()
testFailureLocations = mapM_ check cases
  where
    cases =
      [ ("if branch", 2, ["if True then", "  1 / 0", "else 2."]),
        ("closure body", 2, ["f = \\(x) ->", "  x / 0.", "f 1."]),
        ("scope action", 3, ["{", "  1.", "  1 / 0.", "}."]),
        ("list element", 3, ["[", "  1,", "  1 / 0", "]."]),
        ("tuple field", 3, ["(", "  1,", "  1 / 0", ")."]),
        ("case body", 2, ["case 1 of {", "  | _ -> 1 / 0.", "}."]),
        ("case guard", 2, ["case 1 of {", "  | _ if 1 / 0 == 0 -> 1.", "  | _ -> 2.", "}."]),
        ("application argument", 3, ["f = \\(x) -> x.", "f", "  (1 / 0)."])
      ]
    check (label, expectedLine, source) = do
      result <-
        runSource
          SourceIdentity.standaloneSourceFile
          defaultCompilerOptions
          disabledRuntimeHost
          (Text.unlines source)
      assertEqual (label <> " compile errors") [] (runCompileErrors result)
      assertSingleDiagnosticContains (label <> " failure") "division by zero" (runRuntimeErrors result)
      assertEqual
        (label <> " original expression line")
        [Just expectedLine]
        (map (fmap spanLine . diagnosticPrimarySpan) (runRuntimeErrors result))
      assertEqual (label <> " output") Nothing (runOutput result)

testDeepPreparedPatterns :: IO ()
testDeepPreparedPatterns = do
  let depth = 30000 :: Int
      body = Code (pointSpan 1 1) (Constant (IntegerConstant 1))
      (value, nested) =
        foldl'
          (\(inner, patternValue) _ -> (VTuple [inner], MatchTuple [patternValue]))
          (VInt 1, MatchLiteral (Right (IntegerAtom 1)))
          [1 .. depth]
      alternatives =
        foldl'
          (\inner _ -> Alternatives [MatchLiteral (Right (IntegerAtom 0)), inner])
          (MatchLiteral (Right (IntegerAtom 1)))
          [1 .. depth]
      matches candidate patternValue = case matchCaseArm candidate (ArmCode patternValue Nothing body) of
        Just (bindings, _, _) -> IntMap.null bindings
        Nothing -> False
  assertEqual "deep nested fields" True (matches value nested)
  assertEqual "deep alternative rollback and commit" True (matches (VInt 1) alternatives)
