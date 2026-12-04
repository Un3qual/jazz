{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Semantics.Runtime.ResolvedFixture
  ( observeFixture,
    evaluateFixture,
    evaluateFixtureWithHost,
    resolveRuntimeFixture,
  )
where

import qualified Data.Text as Text
import Jazz.Compiler.Diagnostics (Diagnostic, DiagnosticOrigin (RuntimeOrigin), mkErrorDiagnostic)
import Jazz.Compiler.Diagnostics.Catalog (ErrorCode (E3020))
import Jazz.Compiler.Modules.Identity
import Jazz.Compiler.Runtime (RuntimeValue)
import Jazz.Compiler.Runtime.Host (RuntimeHost, disabledRuntimeHost)
import Jazz.Compiler.Runtime.Observation
import Jazz.Compiler.Semantics.Runtime.Fixtures
import qualified Jazz.TestRuntime as Raw

observeFixture :: RuntimeObservationRequest -> FixtureExpr -> IO (RuntimeObservationResult (Maybe RuntimeValue))
observeFixture request =
  Raw.evaluateRuntimeExpressionObserved request disabledRuntimeHost . fixtureScope . resolveRuntimeFixture

evaluateFixture :: FixtureExpr -> IO (Either Diagnostic (Maybe RuntimeValue))
evaluateFixture =
  fmap (runtimeOutcomeAsDiagnosticResult . runtimeObservationOutcome) . observeFixture RuntimeObservationDisabled

evaluateFixtureWithHost :: RuntimeHost -> FixtureExpr -> IO (Either Diagnostic (Maybe RuntimeValue))
evaluateFixtureWithHost host expression =
  runtimeOutcomeAsDiagnosticResult . runtimeObservationOutcome
    <$> Raw.evaluateRuntimeExpressionObserved RuntimeObservationDisabled host (fixtureScope (resolveRuntimeFixture expression))

resolveRuntimeFixture :: FixtureExpr -> FixtureExpr
resolveRuntimeFixture = compileFixture (StandaloneSourceUnit standaloneModulePath)

runtimeOutcomeAsDiagnosticResult :: RuntimeOutcome value -> Either Diagnostic value
runtimeOutcomeAsDiagnosticResult outcome =
  case outcome of
    RuntimeOutcomeFailed diagnostic -> Left diagnostic
    RuntimeOutcomeExited status ->
      Left (runtimeExitNotRepresentableDiagnostic status)
    RuntimeOutcomeCompleted value -> Right value

runtimeExitNotRepresentableDiagnostic :: Integer -> Diagnostic
runtimeExitNotRepresentableDiagnostic status =
  mkErrorDiagnostic
    E3020
    RuntimeOrigin
    ("runtime exit status " <> Text.pack (show status) <> " cannot be represented by this legacy evaluator result")
