-- | Broken checked facts are compiler defects, never recoverable source errors.
module Jazz.Compiler.Invariant
  ( CompilerInvariantViolation,
    invariantFailure,
    requireInvariant,
  )
where

import Control.Exception (Exception (..), throw)
import Data.Maybe (fromMaybe)
import GHC.Stack (CallStack, HasCallStack, callStack, prettyCallStack)

data CompilerInvariantViolation = CompilerInvariantViolation String CallStack
  deriving (Show)

instance Exception CompilerInvariantViolation where
  displayException (CompilerInvariantViolation message stack) = message <> "\n" <> prettyCallStack stack

invariantFailure :: (HasCallStack) => String -> value
invariantFailure message = throw (CompilerInvariantViolation message callStack)

requireInvariant :: (HasCallStack) => String -> Maybe value -> value
requireInvariant message = fromMaybe (invariantFailure message)
