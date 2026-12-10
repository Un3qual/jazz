-- | Read and decode complete UTF-8 input inside one I/O boundary. Missing files,
-- failed reads and successfully read empty input remain distinct.
module Jazz.Compiler.SourceRead
  ( SourceRead (..),
    readSourceFile,
    readSourceHandle,
  )
where

import Control.Exception (IOException, displayException, evaluate, try)
import qualified Data.ByteString as ByteString
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import System.IO (Handle)
import System.IO.Error (isDoesNotExistError)

data SourceRead
  = SourceMissing
  | SourceLoaded Text
  | SourceReadFailed Text

readSourceFile :: FilePath -> IO SourceRead
readSourceFile = readSourceBytes . ByteString.readFile

readSourceHandle :: Handle -> IO SourceRead
readSourceHandle = readSourceBytes . ByteString.hGetContents

readSourceBytes :: IO ByteString.ByteString -> IO SourceRead
readSourceBytes readBytes = do
  result <- try readBytes
  case result of
    Left exception
      | isDoesNotExistError exception -> pure SourceMissing
      | otherwise -> pure (SourceReadFailed (Text.pack (displayException (exception :: IOException))))
    Right bytes -> case Encoding.decodeUtf8' bytes of
      Left failure -> pure (SourceReadFailed (Text.pack (displayException failure)))
      Right contents -> SourceLoaded contents <$ evaluate contents
