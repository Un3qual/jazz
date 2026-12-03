{-# LANGUAGE DeriveFunctor #-}

-- | Runtime termination shared by the evaluator, module runtime and observation.
module Jazz.Compiler.Runtime.Outcome
  ( RuntimeControl (..),
    RuntimeOutcome (..),
    runtimeControlOutcome,
  )
where

import Jazz.Compiler.Diagnostics (Diagnostic)

-- | Interpreter-internal non-local control. Runtime diagnostics and requested
-- process exits share the evaluator's unwind path without conflating exit with
-- an error visible to Jazz programs.
data RuntimeControl
  = RuntimeDiagnostic Diagnostic
  | RuntimeExitRequested Integer

-- | A runtime can complete with a value, fail with a diagnostic, or request
-- process termination. Exit is control flow rather than a diagnostic so hosts
-- can finalize observation artifacts before the CLI applies the status.
data RuntimeOutcome value
  = RuntimeOutcomeCompleted value
  | RuntimeOutcomeExited Integer
  | RuntimeOutcomeFailed Diagnostic
  deriving (Eq, Functor, Show)

runtimeControlOutcome :: Either RuntimeControl value -> RuntimeOutcome value
runtimeControlOutcome controlResult =
  case controlResult of
    Left (RuntimeDiagnostic diagnostic) -> RuntimeOutcomeFailed diagnostic
    Left (RuntimeExitRequested status) -> RuntimeOutcomeExited status
    Right value -> RuntimeOutcomeCompleted value
