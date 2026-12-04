-- | Execute a completed program in a fresh invocation and finish its observations.
module Jazz.Compiler.Modules.Runtime
  ( ExecutableProgram (..),
    compiledExecutable,
    interpretExecutableProgram,
    interpretCompiledProgram,
    evaluateCompiledProgram,
  )
where

import qualified Data.IntMap.Strict as IntMap
import Jazz.Compiler.Modules.Compiler (CompiledProgram, compiledExecutable)
import Jazz.Compiler.Profiling (CompilerStage (..), withCompilerStage)
import Jazz.Compiler.Runtime
  ( RuntimeValue,
    newMemoAllocator,
  )
import Jazz.Compiler.Runtime.Engine (evaluateScope)
import Jazz.Compiler.Runtime.Executable
import Jazz.Compiler.Runtime.Host (RuntimeHost, disabledRuntimeHost)
import Jazz.Compiler.Runtime.Observation
  ( RuntimeObservationReport (..),
    RuntimeObservationRequest (..),
    RuntimeObservationResult (..),
    finishRuntimeObservationResult,
    initialRuntimeObservationState,
  )
import Jazz.Compiler.Runtime.Outcome (RuntimeOutcome (..), runtimeControlOutcome)

interpretExecutableProgram ::
  RuntimeObservationRequest ->
  RuntimeHost ->
  ExecutableProgram ->
  IO (RuntimeObservationResult (Maybe RuntimeValue))
interpretExecutableProgram request host executable = withCompilerStage EvaluationStage $ do
  allocator <- newMemoAllocator
  (outcome, snapshot) <-
    evaluateScope allocator (initialRuntimeObservationState request) host IntMap.empty (executableScope executable)
  let result =
        finishRuntimeObservationResult
          (runtimeControlOutcome outcome)
          snapshot
  -- Resolve the small tag so a report cannot retain the published outcome.
  case runtimeObservationReport result of
    Just report -> runtimeObservationTermination report `seq` pure result
    Nothing -> pure result

interpretCompiledProgram ::
  RuntimeObservationRequest ->
  RuntimeHost ->
  CompiledProgram ->
  IO (RuntimeObservationResult (Maybe RuntimeValue))
interpretCompiledProgram request host = interpretExecutableProgram request host . compiledExecutable

evaluateCompiledProgram :: CompiledProgram -> IO (RuntimeOutcome (Maybe RuntimeValue))
evaluateCompiledProgram =
  fmap runtimeObservationOutcome . interpretCompiledProgram RuntimeObservationDisabled disabledRuntimeHost
