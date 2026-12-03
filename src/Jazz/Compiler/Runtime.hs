-- | Runtime values, allocation and rendering. Evaluation lives in Engine.
module Jazz.Compiler.Runtime
  ( MemoAllocator,
    newMemoAllocator,
    RuntimeEntry (..),
    RuntimeControl (..),
    RuntimeValue (..),
    renderRuntimeValue,
  )
where

import Jazz.Compiler.Runtime.Outcome (RuntimeControl (..))
import Jazz.Compiler.Runtime.Rendering (renderRuntimeValue)
import Jazz.Compiler.Runtime.ScopeCells (newMemoAllocator)
import Jazz.Compiler.Runtime.Types (MemoAllocator, RuntimeEntry (..), RuntimeValue (..))
