-- | Run the opaque evaluation machine under one interruption and cleanup owner.
module Jazz.Compiler.Runtime.Engine (evaluateScope) where

import Control.Exception (allowInterrupt, evaluate, mask, onException)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (except)
import Data.Bifunctor (first)
import Jazz.Compiler.Runtime.Engine.Machine
import Jazz.Compiler.Runtime.Executable (ScopeCode, scopeActions, scopeFinal)
import Jazz.Compiler.Runtime.Host (RuntimeHost, mapRuntimeHost)
import Jazz.Compiler.Runtime.Observation
  ( RuntimeObservationState,
    runtimeObservationEnabled,
    runtimeObservationProfileEnabled,
    runtimeObservationStatisticsEnabled,
  )
import Jazz.Compiler.Runtime.Outcome (RuntimeControl (..))
import Jazz.Compiler.Runtime.ScopeCells (allocateScope)
import Jazz.Compiler.Runtime.Semantics (runtimeBoolean)
import Jazz.Compiler.Runtime.Types
  ( ExecutionEnv,
    MemoAllocator,
    RuntimeValue,
  )

evaluateScope ::
  MemoAllocator ->
  RuntimeObservationState ->
  RuntimeHost ->
  ExecutionEnv ->
  ScopeCode ->
  IO (Either RuntimeControl (Maybe RuntimeValue), RuntimeObservationState)
evaluateScope allocator initialObservation host initial scope = do
  environment <- allocateScope allocator initial scope
  let machine = scopeMachine environment (scopeActions scope) (scopeFinal scope)
  runEvaluationMachine allocator host initialObservation machine

-- The sole execution loop owns pending cell completion and interruption cleanup.
-- Cell transitions are masked so every started cell is present in a cleanup
-- frame. Host operations, Boolean demands and transition boundaries restore the
-- caller's masking state. A Boolean can force arbitrarily expensive native work;
-- evaluating it performs no cell mutation and is safe inside the existing handler.
runEvaluationMachine ::
  MemoAllocator ->
  RuntimeHost ->
  RuntimeObservationState ->
  EvaluationMachine ->
  IO (Either RuntimeControl (Maybe RuntimeValue), RuntimeObservationState)
runEvaluationMachine allocator host observationState initialMachine = mask $ \restore -> do
  let context =
        EvaluationContext
          { evaluationAllocator = allocator,
            evaluationHost = mapRuntimeHost restore host,
            evaluationCheckpoint = restore allowInterrupt,
            observationTransitionsEnabled = runtimeObservationEnabled observationState,
            observationStatisticsEnabled = runtimeObservationStatisticsEnabled observationState,
            observationProfileEnabled = runtimeObservationProfileEnabled observationState,
            demandBoolean = \booleanContext value -> do
              boolean <- except (first RuntimeDiagnostic (runtimeBoolean booleanContext value))
              liftIO (restore (evaluate boolean))
          }
      loop observed machine = do
        result <-
          ( {-# SCC "runtime:transition" #-}
            do
              restore allowInterrupt
              advanceEvaluationMachine context machine observed
          )
            `onException` abandonEvaluation machine
        case result of
          EvaluationFailed rawFailure nextObservation -> do
            failure <- failEvaluation rawFailure machine
            pure (Left failure, nextObservation)
          EvaluationFinished value nextObservation -> pure (Right value, nextObservation)
          EvaluationContinues nextMachine nextObservation -> loop nextObservation nextMachine
  context `seq` loop observationState initialMachine
