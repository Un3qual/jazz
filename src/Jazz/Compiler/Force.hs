-- | Named strictness boundaries for compiler phases and benchmarks.
--
-- Pure compiler products use their declaration-local 'NFData' contracts.
-- Runtime output remains deliberately selective: only the rendered result is
-- forced, so closures do not need an 'NFData' instance.
module Jazz.Compiler.Force
  ( forceListWith,
    forceRuntimeOutputResult,
  )
where

import Control.DeepSeq (rnf)
import Jazz.Compiler.Runtime.Outcome (RuntimeOutcome (..))
import Jazz.Compiler.Runtime.Rendering (renderRuntimeValue)
import Jazz.Compiler.Runtime.Types (RuntimeValue)

forceRuntimeOutputResult :: RuntimeOutcome (Maybe RuntimeValue) -> ()
forceRuntimeOutputResult result =
  case result of
    RuntimeOutcomeFailed diagnostic -> rnf diagnostic
    RuntimeOutcomeExited status -> rnf status
    RuntimeOutcomeCompleted value ->
      maybe () forceRenderedRuntimeValue value

forceRenderedRuntimeValue :: RuntimeValue -> ()
forceRenderedRuntimeValue runtimeValue =
  rnf (renderRuntimeValue runtimeValue)

forceListWith :: (value -> ()) -> [value] -> ()
forceListWith forceValue values =
  case values of
    [] -> ()
    value : remaining -> forceValue value `seq` forceListWith forceValue remaining
