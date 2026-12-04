{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | Typed host capabilities used by effectful runtime evaluation. The record
-- keeps host I/O operations outside Jazz values and supplies production or
-- deterministic test implementations without changing the public Jazz modules.
module Jazz.Compiler.Runtime.Host
  ( HostIOCategory (..),
    RuntimeHost (..),
    mapRuntimeHost,
    disabledRuntimeHost,
    productionRuntimeHost,
    hostIOCategoryToken,
    hostIOFailureMessage,
  )
where

import Data.Bifunctor (first)
import qualified Data.ByteString as ByteString
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import GHC.IO.Exception
  ( IOErrorType (Interrupted, UnsupportedOperation),
  )
import Jazz.Compiler.Profiling
  ( CompilerStage (HostOperationStage),
    withCompilerStage,
  )
import System.Environment (getArgs)
import System.IO
  ( Handle,
    stderr,
    stdin,
    stdout,
  )
import System.IO.Error
  ( ioeGetErrorType,
    isAlreadyExistsError,
    isDoesNotExistError,
    isFullError,
    isIllegalOperation,
    isPermissionError,
    tryIOError,
  )

data HostIOCategory
  = HostNotFound
  | HostPermissionDenied
  | HostAlreadyExists
  | HostInvalidData
  | HostResourceExhausted
  | HostInterrupted
  | HostUnsupported
  | HostOther
  deriving (Eq, Ord, Show)

data RuntimeHost = RuntimeHost
  { runtimeHostReadText :: Text -> IO (Either HostIOCategory Text),
    runtimeHostWriteText :: Text -> Text -> IO (Either HostIOCategory ()),
    runtimeHostReadStdin :: IO (Either HostIOCategory Text),
    runtimeHostWriteStdout :: Text -> IO (Either HostIOCategory ()),
    runtimeHostWriteStderr :: Text -> IO (Either HostIOCategory ()),
    runtimeHostArguments :: IO [Text],
    -- A successful exit requests unwinding; the CLI applies it after artifacts are finalized.
    runtimeHostExit :: Integer -> IO (Either HostIOCategory ())
  }

mapRuntimeHost :: (forall value. IO value -> IO value) -> RuntimeHost -> RuntimeHost
mapRuntimeHost transform host =
  RuntimeHost
    { runtimeHostReadText = transform . runtimeHostReadText host,
      runtimeHostWriteText = \path contents -> transform (runtimeHostWriteText host path contents),
      runtimeHostReadStdin = transform (runtimeHostReadStdin host),
      runtimeHostWriteStdout = transform . runtimeHostWriteStdout host,
      runtimeHostWriteStderr = transform . runtimeHostWriteStderr host,
      runtimeHostArguments = transform (runtimeHostArguments host),
      runtimeHostExit = transform . runtimeHostExit host
    }

disabledRuntimeHost :: RuntimeHost
disabledRuntimeHost =
  RuntimeHost
    { runtimeHostReadText = \_ -> pure unsupported,
      runtimeHostWriteText = \_ _ -> pure unsupported,
      runtimeHostReadStdin = pure unsupported,
      runtimeHostWriteStdout = \_ -> pure unsupported,
      runtimeHostWriteStderr = \_ -> pure unsupported,
      runtimeHostArguments = pure [],
      runtimeHostExit = \_ -> pure unsupported
    }
  where
    unsupported = Left HostUnsupported

productionRuntimeHost :: RuntimeHost
productionRuntimeHost =
  mapRuntimeHost
    profileHostOperation
    RuntimeHost
      { runtimeHostReadText = readUtf8 . ByteString.readFile . Text.unpack,
        runtimeHostWriteText = writeUtf8File,
        runtimeHostReadStdin = readUtf8 (ByteString.hGetContents stdin),
        runtimeHostWriteStdout = writeUtf8Handle stdout,
        runtimeHostWriteStderr = writeUtf8Handle stderr,
        runtimeHostArguments = map Text.pack <$> getArgs,
        runtimeHostExit = \_ -> pure (Right ())
      }

profileHostOperation :: IO value -> IO value
profileHostOperation action =
  {-# SCC "jazz-stage:host-operation" #-}
  withCompilerStage HostOperationStage action

readUtf8 :: IO ByteString.ByteString -> IO (Either HostIOCategory Text)
readUtf8 action = do
  bytesResult <- captureHostIO action
  pure (bytesResult >>= decodeUtf8)

writeUtf8File :: Text -> Text -> IO (Either HostIOCategory ())
writeUtf8File path contents =
  captureHostIO
    (ByteString.writeFile (Text.unpack path) (TextEncoding.encodeUtf8 contents))

writeUtf8Handle :: Handle -> Text -> IO (Either HostIOCategory ())
writeUtf8Handle handle contents =
  captureHostIO (ByteString.hPut handle (TextEncoding.encodeUtf8 contents))

decodeUtf8 :: ByteString.ByteString -> Either HostIOCategory Text
decodeUtf8 = first (const HostInvalidData) . TextEncoding.decodeUtf8'

captureHostIO :: IO value -> IO (Either HostIOCategory value)
captureHostIO action =
  first classifyHostIOError <$> tryIOError action

classifyHostIOError :: IOError -> HostIOCategory
classifyHostIOError hostError
  | isDoesNotExistError hostError = HostNotFound
  | isPermissionError hostError = HostPermissionDenied
  | isAlreadyExistsError hostError = HostAlreadyExists
  | isFullError hostError = HostResourceExhausted
  | ioeGetErrorType hostError == Interrupted = HostInterrupted
  | isIllegalOperation hostError = HostUnsupported
  | ioeGetErrorType hostError == UnsupportedOperation = HostUnsupported
  | otherwise = HostOther

hostIOCategoryToken :: HostIOCategory -> Text
hostIOCategoryToken category =
  case category of
    HostNotFound -> "not-found"
    HostPermissionDenied -> "permission-denied"
    HostAlreadyExists -> "already-exists"
    HostInvalidData -> "invalid-data"
    HostResourceExhausted -> "resource-exhausted"
    HostInterrupted -> "interrupted"
    HostUnsupported -> "unsupported"
    HostOther -> "other"

hostIOFailureMessage :: HostIOCategory -> Text
hostIOFailureMessage category =
  case category of
    HostNotFound -> "resource not found"
    HostPermissionDenied -> "permission denied"
    HostAlreadyExists -> "resource already exists"
    HostInvalidData -> "input is not valid UTF-8"
    HostResourceExhausted -> "resource exhausted"
    HostInterrupted -> "operation interrupted"
    HostUnsupported -> "operation unsupported"
    HostOther -> "host I/O failed"
