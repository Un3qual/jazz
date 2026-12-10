{-# LANGUAGE OverloadedStrings #-}

-- | Execute prepared dictionary construction, projection and specialization.
module Jazz.Compiler.Runtime.Dictionaries
  ( applyDictionaryArguments,
    invalidDictionaryCode,
  )
where

import Control.Monad (foldM)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT, except)
import Data.IORef (modifyIORef', readIORef)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Data.Unique (newUnique)
import qualified Data.Vector as Vector
import Jazz.Compiler.Diagnostics (Diagnostic)
import Jazz.Compiler.Diagnostics.Runtime (RuntimeErrorCause (RecursiveDictionaryWithoutValue))
import Jazz.Compiler.DictionaryRecipe (DictionaryRecipe (..))
import Jazz.Compiler.Runtime.Callable (RuntimeCallableIdentity)
import Jazz.Compiler.Runtime.Cell (newCell)
import Jazz.Compiler.Runtime.Executable (DictionaryCode)
import Jazz.Compiler.Runtime.Rendering (runtimeDiagnostic, runtimeInvariant)
import Jazz.Compiler.Runtime.Types
  ( DeferredRecipe (..),
    ExecutionEnv,
    MemoEntry (..),
    MemoOwner (..),
    RuntimeDictionary (..),
    RuntimeEntry (..),
  )

resolveDictionary :: ExecutionEnv -> DictionaryCode -> ExceptT Diagnostic IO RuntimeDictionary
resolveDictionary env code =
  {-# SCC "runtime:resolve-dictionary" #-}
  case code of
    DictionaryParameter reference path -> do
      value <- lookupValue reference
      dictionary <- case value of
        DictionaryEntry selected -> pure selected
        _ -> except (Left invalidDictionaryCode)
      foldM
        ( \selected slot ->
            except
              ( maybe
                  (Left invalidDictionaryCode)
                  Right
                  (runtimeDictionarySuperclasses selected Vector.!? slot)
              )
        )
        dictionary
        path
    DictionaryImplementation reference arguments -> do
      required <- traverse (resolveDictionary env) arguments
      value <- lookupValue reference
      case value of
        ImplementationEntry cache projections methods -> do
          entry <- memoized cache required $ \owner -> do
            supers <- except (selectArguments (max 0) projections required)
            identity <- liftIO newUnique
            pure (MemoDictionary (RuntimeDictionary identity owner methods (Vector.fromList supers) required))
          case entry of
            MemoDictionary dictionary -> pure dictionary
            _ -> except (Left invalidDictionaryCode)
        _ -> except (Left invalidDictionaryCode)
  where
    lookupValue reference = except (maybe (Left invalidDictionaryCode) Right (IntMap.lookup reference env))

invalidDictionaryCode :: Diagnostic
invalidDictionaryCode = runtimeInvariant "missing or inconsistent checked capability evidence"

applyDictionaryArguments ::
  ExecutionEnv ->
  NonEmpty.NonEmpty DictionaryCode ->
  RuntimeEntry ->
  ExceptT Diagnostic IO RuntimeEntry
applyDictionaryArguments env references runtimeValue =
  {-# SCC "runtime:apply-dictionaries" #-}
  case runtimeValue of
    ValueEntry _ -> pure runtimeValue
    DeferredEntry _ -> pure runtimeValue
    AnnotatedEntry annotation inner -> AnnotatedEntry annotation <$> applyDictionaryArguments env references inner
    _ -> do
      dictionaries <-
        traverse (resolveDictionary env) (NonEmpty.toList references)
      applyDictionaries dictionaries runtimeValue

applyDictionaries :: [RuntimeDictionary] -> RuntimeEntry -> ExceptT Diagnostic IO RuntimeEntry
applyDictionaries dictionaries runtimeValue = case runtimeValue of
  AnnotatedEntry annotation inner -> AnnotatedEntry annotation <$> applyDictionaries dictionaries inner
  DictionaryFunction {} -> instantiateBinding dictionaries runtimeValue
  MethodEntry methodKey slot -> applySelectedMethod methodKey slot dictionaries
  ValueEntry _ -> pure runtimeValue
  DeferredEntry _ -> pure runtimeValue
  _ -> except (Left invalidDictionaryCode)

instantiateBinding ::
  [RuntimeDictionary] ->
  RuntimeEntry ->
  ExceptT Diagnostic IO RuntimeEntry
instantiateBinding
  dictionaries
  DictionaryFunction
    { recipeMemo = cache,
      recipeParameters = parameters,
      recipeBody = expression,
      recipeEnvironment = captured
    } =
    do
      selectedArguments <- except (selectArguments snd parameters dictionaries)
      entry <- memoized cache selectedArguments $ \_ -> liftIO $ do
        let extendedEnvironment =
              IntMap.fromList
                ( zipWith
                    (\(address, _) dictionary -> (address, DictionaryEntry dictionary))
                    parameters
                    selectedArguments
                )
                <> captured
        fresh <-
          newCell
            DeferredRecipe
              { deferredRecursionDiagnostic =
                  runtimeDiagnostic RecursiveDictionaryWithoutValue,
                deferredExpression = expression,
                deferredEnvironment = extendedEnvironment
              }
        pure (MemoBinding fresh)
      case entry of
        MemoBinding cell -> pure (DeferredEntry cell)
        _ -> except (Left invalidDictionaryCode)
instantiateBinding _ _ = except (Left invalidDictionaryCode)

-- Advance a shared cursor for ordered slots and restart for a backwards jump.
{-# INLINE selectArguments #-}
selectArguments ::
  (parameter -> Int) -> [parameter] -> [RuntimeDictionary] -> Either Diagnostic [RuntimeDictionary]
selectArguments slot parameters arguments = go 0 arguments parameters
  where
    go _ _ [] = Right []
    go offset remaining (parameter : rest)
      | index < 0 = Left invalidDictionaryCode
      | otherwise = case suffix of
          current@(dictionary : _) -> (dictionary :) <$> go index current rest
          [] -> Left invalidDictionaryCode
      where
        index = slot parameter
        suffix
          | index >= offset = drop (index - offset) remaining
          | otherwise = drop index arguments

applySelectedMethod :: RuntimeCallableIdentity -> Int -> [RuntimeDictionary] -> ExceptT Diagnostic IO RuntimeEntry
applySelectedMethod methodKey slot (selected : localRequirements) = do
  body <- except (maybe (Left invalidDictionaryCode) Right (Seq.lookup slot (runtimeDictionaryMethods selected)))
  let arguments = selected : localRequirements <> runtimeDictionaryPrerequisites selected
  AnnotatedEntry methodKey <$> applyDictionaries arguments body
applySelectedMethod _ _ _ = except (Left invalidDictionaryCode)

-- Builders run only on misses; ownership and both payload kinds share one protocol.
memoized ::
  MemoOwner ->
  [RuntimeDictionary] ->
  (MemoOwner -> ExceptT Diagnostic IO MemoEntry) ->
  ExceptT Diagnostic IO MemoEntry
memoized recipe arguments build = do
  owner <- except (foldM choose recipe arguments)
  let recipeId = memoIdentity recipe
      identities = map runtimeDictionaryIdentity arguments
      key = (recipeId, identities)
  existing <- liftIO (Map.lookup key <$> readIORef (memoEntries owner))
  case existing of
    Just entry -> pure entry
    Nothing -> do
      entry <- build owner
      -- Store identities without retaining the arguments that supplied them.
      liftIO $
        recipeId `seq`
          foldr seq () identities `seq`
            modifyIORef' (memoEntries owner) (Map.insert key entry)
      pure entry
  where
    choose owner argument
      | memoAllocator owner /= memoAllocator candidate =
          Left (runtimeInvariant "cannot combine capability evidence from different memo allocators")
      | memoIdentity owner > memoIdentity candidate = Right owner
      | otherwise = Right candidate
      where
        candidate = runtimeDictionaryOwner argument
