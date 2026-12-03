{-# LANGUAGE RecursiveDo #-}

-- | Allocate invocation-owned entries from immutable scope recipes.
module Jazz.Compiler.Runtime.ScopeCells (newMemoAllocator, allocateScope) where

import Data.Foldable (traverse_)
import Data.IORef (atomicModifyIORef', newIORef)
import qualified Data.IntMap.Lazy as LazyMap
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Jazz.Compiler.Diagnostics.Runtime
  ( RuntimeErrorCause (RecursiveBindingWithoutValue, RecursiveDictionaryWithoutValue),
  )
import Jazz.Compiler.Runtime.Cell (CellState (..), newCell, readCell)
import Jazz.Compiler.Runtime.Executable
import Jazz.Compiler.Runtime.Rendering (runtimeDiagnostic)
import Jazz.Compiler.Runtime.Semantics (preparedLiteralValue)
import Jazz.Compiler.Runtime.Types

-- | Share this allocator across invocations whose memoized entries can interact.
newMemoAllocator :: IO MemoAllocator
newMemoAllocator = MemoAllocator <$> newIORef 0

allocateScope :: MemoAllocator -> ExecutionEnv -> ScopeRecipe terminal -> IO ExecutionEnv
allocateScope allocator initial scope =
  {-# SCC "runtime:allocate-scope" #-}
  mdo
    bindings <- traverse (allocateBinding environment) (scopeBindings scope)
    declarations <- traverse (allocateDeclaration allocator environment) (scopeDeclarations scope)
    let environment = case declarations of
          [] -> LazyMap.fromList bindings <> initial
          _ -> LazyMap.fromList declarations <> LazyMap.fromList bindings <> initial
    -- Complete the recursive environment before materializing capture projections.
    traverse_ (traverse_ (materializeEntry . snd)) [bindings, declarations]
    pure environment
  where
    allocateBinding environment (reference, binding) = do
      value <- bindingEntry allocator environment binding
      pure (reference, value)

bindingEntry :: MemoAllocator -> ExecutionEnv -> BindingCode -> IO RuntimeEntry
bindingEntry allocator environment binding = case binding of
  BindingCode body parameters captures -> prepare False body parameters captures
  SelectionCode body parameters captures -> prepare True body parameters captures
  where
    -- Destructure once so deferred recipes retain fields, not selector thunks.
    prepare selected body parameters captures =
      let captured = IntMap.restrictKeys environment captures
          recipe diagnostic =
            DeferredRecipe
              { deferredRecursionDiagnostic = diagnostic,
                deferredExpression = body,
                deferredEnvironment = captured
              }
          -- Inspect only the capture projection; diagnostics must not keep a scope.
          recursionDiagnostic = case codeInstruction body of
            SupplyDictionaries receiver _ ->
              runtimeDiagnostic (receiverCause (IntMap.lookup receiver captured))
            _ -> runtimeDiagnostic RecursiveBindingWithoutValue
       in case parameters of
            Nothing
              | Constant literal <- codeInstruction body -> pure (ValueEntry (preparedLiteralValue literal))
              | Kernel symbol <- codeInstruction body -> pure (ValueEntry (VBuiltin symbol []))
            Nothing -> do
              cell <-
                newCell $!
                  recipe $
                    if selected then recursionDiagnostic else runtimeDiagnostic RecursiveBindingWithoutValue
              pure (DeferredEntry cell)
            Just incoming -> do
              cache <- newMemoOwner allocator
              pure
                ( DictionaryFunction
                    { recipeMemo = cache,
                      recipeParameters = incoming,
                      recipeBody = body,
                      recipeEnvironment = captured
                    }
                )
    receiverCause :: Maybe RuntimeEntry -> RuntimeErrorCause
    receiverCause (Just (AnnotatedEntry _ inner)) = receiverCause (Just inner)
    receiverCause (Just DictionaryFunction {}) = RecursiveDictionaryWithoutValue
    receiverCause (Just MethodEntry {}) = RecursiveDictionaryWithoutValue
    receiverCause _ = RecursiveBindingWithoutValue

allocateDeclaration ::
  MemoAllocator -> ExecutionEnv -> DeclarationCode -> IO (RuntimeAddress, RuntimeEntry)
allocateDeclaration allocator environment declaration = case declaration of
  Constructor reference shape -> pure (reference, ValueEntry (constructorRuntimeValue shape Seq.empty))
  MethodReference reference name slot -> pure (reference, MethodEntry name slot)
  Implementation reference projections methods -> do
    cells <- traverse (bindingEntry allocator environment) methods
    cache <- newMemoOwner allocator
    pure (reference, ImplementationEntry cache projections (Seq.fromList cells))

newMemoOwner :: MemoAllocator -> IO MemoOwner
newMemoOwner allocator@(MemoAllocator counter) = do
  identity <- atomicModifyIORef' counter (\previous -> let next = previous + 1 in (next, next))
  MemoOwner allocator identity <$> newIORef Map.empty

materializeEntry :: RuntimeEntry -> IO ()
materializeEntry entry = case entry of
  DeferredEntry cell -> do
    state <- readCell cell
    case state of
      Suspended recipe -> deferredEnvironment recipe `seq` pure ()
      _ -> pure ()
  DictionaryFunction {recipeEnvironment = captured} -> captured `seq` pure ()
  ImplementationEntry _ _ methods -> traverse_ materializeEntry methods
  _ -> pure ()
