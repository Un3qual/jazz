{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}

-- | Deliberately fallible preparation adapters for low-level runtime fixtures.
-- Whole-program integration tests obtain CompiledProgram through real analysis.
module Jazz.TestRuntime
  ( evaluateRuntimeExpressionObserved,
    prepareExpressionScope,
    evaluatePreparedScopeObserved,
  )
where

import Control.DeepSeq (force)
import Control.Exception (displayException, evaluate, try)
import Data.Bifunctor (first)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Text as Text
import Jazz.Compiler.Diagnostics (Diagnostic, DiagnosticOrigin (RuntimeOrigin), mkErrorDiagnostic)
import Jazz.Compiler.Diagnostics.Catalog (ErrorCode (E3020))
import Jazz.Compiler.Invariant (CompilerInvariantViolation)
import Jazz.Compiler.Runtime
import Jazz.Compiler.Runtime.Engine (evaluateScope)
import Jazz.Compiler.Runtime.Executable (ScopeCode)
import Jazz.Compiler.Runtime.Host (RuntimeHost)
import Jazz.Compiler.Runtime.Observation
  ( RuntimeObservationRequest (..),
    RuntimeObservationResult (..),
    RuntimeOutcome (..),
    finishRuntimeObservationResult,
    initialRuntimeObservationState,
  )
import Jazz.Compiler.Runtime.Outcome (runtimeControlOutcome)

prepareExpressionScope :: ScopeCode -> IO (Either Diagnostic ScopeCode)
prepareExpressionScope scope =
  first (mkErrorDiagnostic E3020 RuntimeOrigin . Text.pack . displayException)
    <$> try @CompilerInvariantViolation (evaluate (force scope))

evaluateRuntimeExpressionObserved ::
  RuntimeObservationRequest ->
  RuntimeHost ->
  ScopeCode ->
  IO (RuntimeObservationResult (Maybe RuntimeValue))
evaluateRuntimeExpressionObserved request host expression = do
  prepared <- prepareExpressionScope expression
  case prepared of
    Left diagnostic -> pure (RuntimeObservationResult (RuntimeOutcomeFailed diagnostic) Nothing)
    Right scope -> evaluatePreparedScopeObserved request host scope

evaluatePreparedScopeObserved ::
  RuntimeObservationRequest ->
  RuntimeHost ->
  ScopeCode ->
  IO (RuntimeObservationResult (Maybe RuntimeValue))
evaluatePreparedScopeObserved request host scope = do
  allocator <- newMemoAllocator
  (outcome, snapshot) <- evaluateScope allocator (initialRuntimeObservationState request) host IntMap.empty scope
  pure (finishRuntimeObservationResult (runtimeControlOutcome outcome) snapshot)
