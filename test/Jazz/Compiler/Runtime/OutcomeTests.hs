{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Runtime.OutcomeTests
  ( tests,
  )
where

import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    DiagnosticOrigin (RuntimeOrigin),
    mkErrorDiagnostic,
  )
import Jazz.Compiler.Diagnostics.Catalog (ErrorCode (..))
import Jazz.Compiler.Runtime.Outcome
  ( RuntimeControl (..),
    RuntimeOutcome (..),
    runtimeControlOutcome,
  )
import Jazz.TestHarness (NamedTest, assertEqual)

tests :: [NamedTest]
tests =
  [ ("runtime controls preserve completed values", testCompletedControl),
    ("runtime controls preserve diagnostic failures", testDiagnosticControl),
    ("runtime controls preserve requested exits", testExitControl)
  ]

testCompletedControl :: IO ()
testCompletedControl =
  assertEqual
    "completed control"
    (RuntimeOutcomeCompleted (42 :: Int))
    (runtimeControlOutcome (Right 42))

testDiagnosticControl :: IO ()
testDiagnosticControl =
  assertEqual
    "diagnostic control"
    (RuntimeOutcomeFailed sampleDiagnostic :: RuntimeOutcome Int)
    (runtimeControlOutcome (Left (RuntimeDiagnostic sampleDiagnostic)))

testExitControl :: IO ()
testExitControl =
  assertEqual
    "exit control"
    (RuntimeOutcomeExited 17 :: RuntimeOutcome Int)
    (runtimeControlOutcome (Left (RuntimeExitRequested 17)))

sampleDiagnostic :: Diagnostic
sampleDiagnostic =
  mkErrorDiagnostic E3001 RuntimeOrigin "sample runtime failure"
