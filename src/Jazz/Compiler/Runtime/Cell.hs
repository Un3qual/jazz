-- | A binding owns its state. Completed cells release their suspended recipe;
-- there is no session-wide registry keeping unreachable bindings alive.
module Jazz.Compiler.Runtime.Cell
  ( Cell,
    CellState (..),
    newCell,
    readCell,
    beginCell,
    completeCell,
    abandonCell,
  )
where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Jazz.Compiler.Diagnostics (Diagnostic)

newtype Cell recipe outcome = Cell (IORef (CellState recipe outcome))

data CellState recipe outcome
  = Suspended recipe
  | Evaluating !Diagnostic
  | Completed outcome
  | Abandoned

newCell :: recipe -> IO (Cell recipe outcome)
newCell recipe = Cell <$> newIORef (Suspended recipe)

readCell :: Cell recipe outcome -> IO (CellState recipe outcome)
readCell (Cell state) = readIORef state

beginCell :: Cell recipe outcome -> Diagnostic -> IO ()
beginCell (Cell state) diagnostic = writeIORef state $! Evaluating diagnostic

completeCell :: Cell recipe outcome -> outcome -> IO ()
completeCell (Cell state) = writeIORef state . Completed

abandonCell :: Cell recipe outcome -> IO ()
abandonCell (Cell state) = writeIORef state Abandoned
