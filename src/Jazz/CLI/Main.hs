{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | Thin CLI layer that translates arguments, env, and file lookups into the
-- driver entrypoints used by tests and the executable.
module Jazz.CLI.Main
  ( CliExecutionMode (..),
    CliInput (..),
    CliOptions,
    CliOutput (..),
    CliPreludeSelection (..),
    RuntimeProfileWriter,
    RuntimeStatisticsFormat (..),
    cliExecutionMode,
    cliInput,
    cliImplementations,
    cliPreludeSelection,
    cliWarningFlags,
    cliWarningsConfigPath,
    parseCliOptions,
    runCliWith,
    runCliWithHost,
    runCliWithHostAndProfileWriter,
    writeCliOutput,
    main,
  )
where

import Control.Applicative ((<|>))
import Control.Exception
  ( IOException,
    bracketOnError,
    displayException,
    try,
  )
import Control.Monad (void)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LazyByteString
import Data.Either (isRight)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf, stripPrefix)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Jazz.Compiler.BundledPrelude
  ( Implementation (..),
    LibraryImplementations (..),
    bundledPreludeSourceFor,
    defaultLibraryImplementations,
    parseImplementation,
    selectBundledLibrarySource,
  )
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    DiagnosticOrigin (..),
    mkErrorDiagnostic,
  )
import Jazz.Compiler.Diagnostics.Catalog
  ( ErrorCode (..),
  )
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Diagnostics.Warnings
  ( WarningSettings,
    resolveWarningSettings,
  )
import Jazz.Compiler.Driver
  ( CompileResult (..),
    CompilerOptions (..),
    PreludeSource (..),
    RunExecution (..),
    RunResult,
    compileErrors,
    compileModuleGraph,
    compileSource,
    runDiagnostics,
    runExecution,
    runModuleGraph,
    runRuntimeObservation,
    runSource,
  )
import Jazz.Compiler.Invariant (invariantFailure)
import Jazz.Compiler.Modules.Identity (ModulePath, SourceFile, mkSourceFile, standaloneSourceFile)
import Jazz.Compiler.Modules.Resolver
  ( ModuleResolutionConfig (..),
    parseModulePathText,
  )
import Jazz.Compiler.Runtime (renderRuntimeValue)
import Jazz.Compiler.Runtime.Host
  ( RuntimeHost (..),
    disabledRuntimeHost,
    productionRuntimeHost,
  )
import Jazz.Compiler.Runtime.Observation
  ( RuntimeObservationReport (..),
    RuntimeObservationRequest (..),
  )
import Jazz.Compiler.Runtime.Observation.ProfileEncoding
  ( encodeRuntimeSemanticProfile,
  )
import Jazz.Compiler.Runtime.Observation.Render
  ( encodeRuntimeObservationJson,
    renderRuntimeObservationHuman,
  )
import Jazz.Compiler.SourceRead (SourceRead (..), readSourceFile, readSourceHandle)
import System.Directory
  ( removeFile,
    renameFile,
  )
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath
  ( takeDirectory,
    takeFileName,
  )
import System.IO
  ( Handle,
    hClose,
    hFlush,
    openBinaryTempFile,
    stderr,
    stdin,
    stdout,
  )

data RuntimeStatisticsFormat
  = RuntimeStatisticsHuman
  | RuntimeStatisticsJson
  deriving (Eq, Show)

type RuntimeProfileWriter =
  FilePath -> LazyByteString.ByteString -> IO (Either Diagnostic ())

data CliInput
  = CliStdin
  | CliSourceFile FilePath
  | CliModuleGraph ModulePath [FilePath]
  deriving (Eq, Show)

data CliPreludeSelection
  = CliDefaultPrelude
  | CliExplicitPrelude FilePath
  | CliPreludeDisabled
  deriving (Eq, Show)

data CliExecutionMode
  = CliCompile
  | CliRun (Maybe RuntimeStatisticsFormat) (Maybe FilePath)
  deriving (Eq, Show)

-- | Parsed CLI configuration after argument validation.
data CliOptions = CliOptions
  { cliWarningFlags :: [Text],
    cliWarningsConfigPath :: Maybe FilePath,
    cliInput :: CliInput,
    cliPreludeSelection :: CliPreludeSelection,
    cliImplementations :: LibraryImplementations,
    cliExecutionMode :: CliExecutionMode
  }
  deriving (Eq, Show)

data RawCliOptions = RawCliOptions
  { rawCliWarningFlags :: [Text],
    rawCliWarningsConfigPath :: Maybe FilePath,
    rawCliRunMode :: Bool,
    rawCliPreludePath :: Maybe FilePath,
    rawCliDisablePrelude :: Bool,
    rawCliImplementations :: LibraryImplementations,
    rawCliRuntimeStatisticsFormat :: Maybe RuntimeStatisticsFormat,
    rawCliRuntimeProfilePath :: Maybe FilePath,
    rawCliEntryModule :: Maybe ModulePath,
    rawCliModuleRoots :: [FilePath],
    rawCliSourcePath :: Maybe FilePath
  }
  deriving (Eq, Show)

-- | Captured CLI side effects, used both by tests and by `main`.
data CliOutput = CliOutput
  { cliExitCode :: Int,
    cliStdout :: Text,
    cliStderr :: Text
  }
  deriving (Eq, Show)

helpUsageText :: Text
helpUsageText =
  Text.unlines
    [ "Usage: jazz [--run] [options] [source.jz]",
      "       jazz [--run] --entry-module Module::Path [--module-root DIR...] [options]",
      "",
      "Modes:",
      "  compile                         Parse/analyze source; success prints no stdout.",
      "  --run                           Execute source and print the final runtime value.",
      "  --runtime-stats[=human|json]    Report deterministic Jazz runtime statistics.",
      "  --runtime-profile=PATH          Write a deterministic Speedscope profile.",
      "  --list-implementation=haskell|jazz  Select bundled Prelude/List map and filter.",
      "  --stdlib-implementation=haskell|jazz  Select list/text/Boolean/hex helpers.",
      "",
      "Source:",
      "  source.jz                       Read one source file instead of stdin.",
      "  --entry-module Module::Path      Load a module graph entrypoint.",
      "  --module-root DIR                Add a module graph search root.",
      "",
      "Prelude and warnings:",
      "  --prelude PATH                   Use an explicit Prelude source.",
      "  --no-prelude                     Disable the bundled Prelude.",
      "  --warnings-config PATH           Read warning settings from PATH.",
      "  -W<category>                     Enable a warning category.",
      "  -Werror=<category>               Promote a warning category to an error.",
      "",
      "Help:",
      "  --help, -h                       Show this help text."
    ]

-- | Distinguishes required config paths from the optional default probe so
-- missing files can produce the right CLI behavior.
data WarningConfigSelection
  = ExplicitWarningConfig FilePath
  | DefaultWarningConfigProbe FilePath

isHelpArg :: String -> Bool
isHelpArg arg =
  arg == "--help" || arg == "-h"

cliArgumentDiagnostic :: Text -> Diagnostic
cliArgumentDiagnostic = mkErrorDiagnostic E5002 ToolingOrigin

-- Parse input, execution, prelude, and warning options.
parseCliOptions :: [String] -> Either Diagnostic CliOptions
parseCliOptions args = do
  rawOptions <- go defaultRawCliOptions args
  validateRawCliOptions rawOptions
  where
    go options [] = Right options
    go _ (flag : values)
      | Just message <- requiredValueMessage flag,
        missingValue values =
          Left (cliArgumentDiagnostic message)
    go options ("--warnings-config" : path : rest) =
      go options {rawCliWarningsConfigPath = Just path} rest
    go options ("--prelude" : path : rest) =
      go options {rawCliPreludePath = Just path} rest
    go options ("--no-prelude" : rest) =
      go options {rawCliDisablePrelude = True} rest
    go options ("--run" : rest) =
      go options {rawCliRunMode = True} rest
    go options ("--list-implementation" : value : rest) = do
      implementation <- either (Left . cliArgumentDiagnostic) Right (parseImplementation "list" (Text.pack value))
      go
        options {rawCliImplementations = (rawCliImplementations options) {listImplementation = implementation}}
        rest
    go options ("--stdlib-implementation" : value : rest) = do
      implementation <- either (Left . cliArgumentDiagnostic) Right (parseImplementation "stdlib" (Text.pack value))
      go
        options {rawCliImplementations = (rawCliImplementations options) {stdlibImplementation = implementation}}
        rest
    go options ("--runtime-stats" : rest) =
      setRuntimeStatisticsFormat RuntimeStatisticsHuman options
        >>= (`go` rest)
    go options ("--runtime-profile" : profilePath : rest) =
      setRuntimeProfilePath (Text.pack profilePath) options
        >>= (`go` rest)
    go options ("--entry-module" : modulePathText : rest) = do
      modulePath <- parseModulePathText (Text.pack modulePathText)
      go options {rawCliEntryModule = Just modulePath} rest
    go options ("--module-root" : moduleRoot : rest) =
      go options {rawCliModuleRoots = moduleRoot : rawCliModuleRoots options} rest
    go options (arg : rest)
      | isHelpArg arg =
          go options rest
      | Just value <- stripPrefix "--list-implementation=" arg =
          go options ("--list-implementation" : value : rest)
      | Just value <- stripPrefix "--stdlib-implementation=" arg =
          go options ("--stdlib-implementation" : value : rest)
      | Just formatName <- Text.stripPrefix "--runtime-stats=" (Text.pack arg) =
          parseRuntimeStatisticsFormat formatName
            >>= \format ->
              setRuntimeStatisticsFormat format options
                >>= (`go` rest)
      | Just profilePath <- Text.stripPrefix "--runtime-profile=" (Text.pack arg) =
          setRuntimeProfilePath profilePath options
            >>= (`go` rest)
      | "-W" `isPrefixOf` arg =
          go options {rawCliWarningFlags = Text.pack arg : rawCliWarningFlags options} rest
      | arg == "-" && isJust (rawCliSourcePath options) =
          Left (cliArgumentDiagnostic "multiple source files are not supported")
      | arg == "-" =
          go options {rawCliSourcePath = Just arg} rest
      | "-" `isPrefixOf` arg =
          Left (cliArgumentDiagnostic ("unknown argument: " <> Text.pack arg))
      | isJust (rawCliSourcePath options) =
          Left (cliArgumentDiagnostic "multiple source files are not supported")
      | otherwise =
          go options {rawCliSourcePath = Just arg} rest

    missingValue [] = True
    missingValue (value : _) = value /= "-" && "-" `isPrefixOf` value
    requiredValueMessage flag = case flag of
      "--warnings-config" -> Just "missing path after --warnings-config"
      "--prelude" -> Just "missing path after --prelude"
      "--list-implementation" -> Just "--list-implementation requires haskell or jazz"
      "--stdlib-implementation" -> Just "--stdlib-implementation requires haskell or jazz"
      "--runtime-profile" -> Just "missing path in --runtime-profile=PATH"
      "--entry-module" -> Just "missing module path after --entry-module"
      "--module-root" -> Just "missing path after --module-root"
      _ -> Nothing

defaultRawCliOptions :: RawCliOptions
defaultRawCliOptions =
  RawCliOptions
    { rawCliWarningFlags = [],
      rawCliWarningsConfigPath = Nothing,
      rawCliRunMode = False,
      rawCliPreludePath = Nothing,
      rawCliDisablePrelude = False,
      rawCliImplementations = defaultLibraryImplementations,
      rawCliRuntimeStatisticsFormat = Nothing,
      rawCliRuntimeProfilePath = Nothing,
      rawCliEntryModule = Nothing,
      rawCliModuleRoots = [],
      rawCliSourcePath = Nothing
    }

validateRawCliOptions :: RawCliOptions -> Either Diagnostic CliOptions
validateRawCliOptions options
  | rawCliDisablePrelude options && isJust (rawCliPreludePath options) =
      Left (cliArgumentDiagnostic "cannot combine --prelude with --no-prelude")
  | isJust (rawCliSourcePath options) && isJust (rawCliEntryModule options) =
      Left (cliArgumentDiagnostic "cannot combine source file with --entry-module")
  | not (rawCliRunMode options) && runtimeObservationRequested options =
      Left (cliArgumentDiagnostic "runtime observation requires --run")
  | not (null (rawCliModuleRoots options)) && isNothing (rawCliEntryModule options) =
      Left (cliArgumentDiagnostic "cannot use --module-root without --entry-module")
  | otherwise =
      Right
        CliOptions
          { cliWarningFlags = reverse (rawCliWarningFlags options),
            cliWarningsConfigPath = rawCliWarningsConfigPath options,
            cliInput = validatedInput options,
            cliPreludeSelection = validatedPreludeSelection options,
            cliImplementations = rawCliImplementations options,
            cliExecutionMode = validatedExecutionMode options
          }

runtimeObservationRequested :: RawCliOptions -> Bool
runtimeObservationRequested options =
  isJust (rawCliRuntimeStatisticsFormat options)
    || isJust (rawCliRuntimeProfilePath options)

parseRuntimeStatisticsFormat :: Text -> Either Diagnostic RuntimeStatisticsFormat
parseRuntimeStatisticsFormat formatName =
  case formatName of
    "human" -> Right RuntimeStatisticsHuman
    "json" -> Right RuntimeStatisticsJson
    _ ->
      Left
        ( cliArgumentDiagnostic
            ( "unknown runtime statistics format '"
                <> formatName
                <> "'; expected human or json"
            )
        )

setRuntimeStatisticsFormat :: RuntimeStatisticsFormat -> RawCliOptions -> Either Diagnostic RawCliOptions
setRuntimeStatisticsFormat format options =
  case rawCliRuntimeStatisticsFormat options of
    Nothing -> Right options {rawCliRuntimeStatisticsFormat = Just format}
    Just existingFormat
      | existingFormat == format -> Right options
      | otherwise ->
          Left (cliArgumentDiagnostic "conflicting runtime statistics formats")

setRuntimeProfilePath :: Text -> RawCliOptions -> Either Diagnostic RawCliOptions
setRuntimeProfilePath profilePath options
  | Text.null profilePath =
      Left (cliArgumentDiagnostic "empty runtime profile path")
  | otherwise =
      case rawCliRuntimeProfilePath options of
        Nothing ->
          Right options {rawCliRuntimeProfilePath = Just (Text.unpack profilePath)}
        Just existingPath
          | existingPath == Text.unpack profilePath -> Right options
          | otherwise ->
              Left (cliArgumentDiagnostic "conflicting runtime profile paths")

validatedInput :: RawCliOptions -> CliInput
validatedInput options =
  case rawCliEntryModule options of
    Just entryModule ->
      CliModuleGraph
        entryModule
        ( case reverse (rawCliModuleRoots options) of
            [] -> ["."]
            configuredRoots -> configuredRoots
        )
    Nothing ->
      case rawCliSourcePath options of
        Nothing -> CliStdin
        Just "-" -> CliStdin
        Just sourcePath -> CliSourceFile sourcePath

validatedPreludeSelection :: RawCliOptions -> CliPreludeSelection
validatedPreludeSelection options
  | rawCliDisablePrelude options = CliPreludeDisabled
  | otherwise =
      maybe CliDefaultPrelude CliExplicitPrelude (rawCliPreludePath options)

validatedExecutionMode :: RawCliOptions -> CliExecutionMode
validatedExecutionMode options
  | rawCliRunMode options =
      CliRun (rawCliRuntimeStatisticsFormat options) (rawCliRuntimeProfilePath options)
  | otherwise = CliCompile

-- | End-to-end CLI entrypoint with injectable env/config/source lookups so the
-- behavior stays testable without shelling out.
runCliWith ::
  [String] ->
  (String -> IO (Maybe String)) ->
  (FilePath -> IO SourceRead) ->
  IO SourceRead ->
  IO CliOutput
runCliWith = runCliWithHost disabledRuntimeHost

runCliWithHost ::
  RuntimeHost ->
  [String] ->
  (String -> IO (Maybe String)) ->
  (FilePath -> IO SourceRead) ->
  IO SourceRead ->
  IO CliOutput
runCliWithHost = runCliWithHostAndProfileWriter writeRuntimeProfileAtomically

runCliWithHostAndProfileWriter ::
  RuntimeProfileWriter ->
  RuntimeHost ->
  [String] ->
  (String -> IO (Maybe String)) ->
  (FilePath -> IO SourceRead) ->
  IO SourceRead ->
  IO CliOutput
runCliWithHostAndProfileWriter profileWriter host args envLookup fileLookup loadSource = do
  stderrLineState <- newIORef Nothing
  output <-
    runCliWithHostAndProfileWriterCore
      profileWriter
      (trackRuntimeHostStderr stderrLineState host)
      args
      envLookup
      fileLookup
      loadSource
  lineState <- readIORef stderrLineState
  pure
    ( if lineState == Just False && not (Text.null (cliStderr output))
        then output {cliStderr = "\n" <> cliStderr output}
        else output
    )

runCliWithHostAndProfileWriterCore ::
  RuntimeProfileWriter ->
  RuntimeHost ->
  [String] ->
  (String -> IO (Maybe String)) ->
  (FilePath -> IO SourceRead) ->
  IO SourceRead ->
  IO CliOutput
runCliWithHostAndProfileWriterCore profileWriter host args envLookup fileLookup loadSource
  | any isHelpArg args =
      pure
        CliOutput
          { cliExitCode = 0,
            cliStdout = helpUsageText,
            cliStderr = ""
          }
  | otherwise =
      either argumentFailure id <$> runExceptT execute
  where
    argumentFailure diagnostic =
      CliOutput
        { cliExitCode = 2,
          cliStdout = "",
          cliStderr = renderDiagnostic diagnostic <> "\n"
        }

    execute = do
      options <- except (parseCliOptions args)
      settings <- ExceptT (resolveSettings options envLookup fileLookup)
      preludeSource <- ExceptT (resolvePreludeSource options envLookup fileLookup)
      let compilerOptions = CompilerOptions settings preludeSource (cliRuntimeObservationRequest options)
          libraryLookup path = selectBundledLibrarySource (cliImplementations options) <$> fileLookup path
          compileOrRun compile run =
            lift $
              if cliExecutionRuns (cliExecutionMode options)
                then run >>= renderRunResult profileWriter options
                else renderCompileResult <$> compile
      case cliInput options of
        CliModuleGraph entryModulePath configuredRoots ->
          let config = cliModuleConfig configuredRoots
           in compileOrRun
                (compileModuleGraph compilerOptions config entryModulePath libraryLookup)
                ( runModuleGraph
                    compilerOptions
                    host
                    config
                    entryModulePath
                    libraryLookup
                )
        input -> do
          (sourceFile, source) <- ExceptT (loadCliSource input fileLookup loadSource)
          compileOrRun
            (compileSource sourceFile compilerOptions source)
            (runSource sourceFile compilerOptions host source)

trackRuntimeHostStderr :: IORef (Maybe Bool) -> RuntimeHost -> RuntimeHost
trackRuntimeHostStderr lineState host =
  host
    { runtimeHostWriteStderr = \contents -> do
        result <- runtimeHostWriteStderr host contents
        case result of
          Right ()
            | not (Text.null contents) ->
                writeIORef lineState (Just (Text.isSuffixOf "\n" contents))
          _ -> pure ()
        pure result
    }

main :: IO ()
main = do
  args <- getArgs
  output <- runCliWithHost productionRuntimeHost args lookupEnv readSourceFile (readSourceHandle stdin)
  code <- writeCliOutput stdout stderr output
  exitWith (toExitCode code)

-- | Output is a separate tooling boundary. Catch only I/O failures; asynchronous
-- cancellation and compiler defects keep their original exception categories.
writeCliOutput :: Handle -> Handle -> CliOutput -> IO Int
writeCliOutput outputHandle errorHandle output = do
  stdoutResult <- try (writeUtf8 outputHandle (cliStdout output))
  stderrResult <- try (writeUtf8 errorHandle (cliStderr output))
  case stdoutResult >> stderrResult of
    Right () -> pure (cliExitCode output)
    Left failure -> do
      let diagnostic =
            mkErrorDiagnostic
              E5006
              ToolingOrigin
              ("CLI output could not be written: " <> Text.pack (displayException (failure :: IOException)))
      _ <- try (writeUtf8 errorHandle (renderDiagnostic diagnostic <> "\n")) :: IO (Either IOException ())
      pure 2
  where
    writeUtf8 handle contents = do
      ByteString.hPut handle (TextEncoding.encodeUtf8 contents)
      hFlush handle

-- | Resolve warning settings using the published precedence order between CLI,
-- env vars, and config files.
resolveSettings ::
  CliOptions ->
  (String -> IO (Maybe String)) ->
  (FilePath -> IO SourceRead) ->
  IO (Either Diagnostic WarningSettings)
resolveSettings options envLookup configLookup = do
  envWarningFlags <- fmap Text.pack <$> envLookup "JAZZ_WARNING_FLAGS"
  envErrorFlags <- fmap Text.pack <$> envLookup "JAZZ_WARNING_ERROR_FLAGS"
  envConfigPath <- envLookup "JAZZ_WARNING_CONFIG"
  let selectedConfigPath =
        maybe
          (DefaultWarningConfigProbe ".jazz-warnings")
          ExplicitWarningConfig
          (cliWarningsConfigPath options <|> envConfigPath)
  configContentsResult <- loadWarningConfig selectedConfigPath configLookup
  pure (configContentsResult >>= resolveWarningSettings (cliWarningFlags options) envWarningFlags envErrorFlags)

loadWarningConfig ::
  WarningConfigSelection ->
  (FilePath -> IO SourceRead) ->
  IO (Either Diagnostic (Maybe Text))
loadWarningConfig configSelection configLookup =
  case configSelection of
    ExplicitWarningConfig configPath ->
      fmap Just <$> loadRequiredFile configLookup E5003 ToolingOrigin "warning config" configPath
    DefaultWarningConfigProbe configPath -> do
      result <- configLookup configPath
      pure $ case result of
        SourceMissing -> Right Nothing
        SourceLoaded contents -> Right (Just contents)
        SourceReadFailed reason -> Left (fileReadDiagnostic E5003 ToolingOrigin "warning config" configPath reason)

loadCliSource ::
  CliInput ->
  (FilePath -> IO SourceRead) ->
  IO SourceRead ->
  IO (Either Diagnostic (SourceFile, Text))
loadCliSource input fileLookup loadStdin =
  case input of
    CliStdin -> loadStandardInput
    CliSourceFile sourcePath ->
      fmap (mkSourceFile sourcePath,) <$> loadRequiredFile fileLookup E5004 ToolingOrigin "source" sourcePath
    CliModuleGraph _ _ -> invariantFailure "module graph passed to standalone CLI source loader"
  where
    loadStandardInput =
      ((standaloneSourceFile,) <$>)
        <$> loadRequiredSource E5004 ToolingOrigin "source" "<stdin>" loadStdin

-- | Resolve the prelude source according to CLI/env flags, defaulting to the
-- bundled prelude when neither an explicit path nor `--no-prelude` is given.
resolvePreludeSource ::
  CliOptions ->
  (String -> IO (Maybe String)) ->
  (FilePath -> IO SourceRead) ->
  IO (Either Diagnostic PreludeSource)
resolvePreludeSource options envLookup fileLookup = do
  envPreludePath <- envLookup "JAZZ_PRELUDE"
  let implementations = cliImplementations options
      selectedFlag
        | listImplementation implementations == JazzImplementation = Just "--list-implementation"
        | stdlibImplementation implementations == JazzImplementation = Just "--stdlib-implementation"
        | otherwise = Nothing
  case selectedFlag of
    Just flag
      | cliPreludeSelection options /= CliDefaultPrelude || isJust envPreludePath ->
          pure (Left (cliArgumentDiagnostic (flag <> "=jazz requires the bundled Prelude")))
    _ -> case cliPreludeSelection options of
      CliPreludeDisabled -> pure (Right PreludeAbsent)
      CliExplicitPrelude cliPath -> loadRequiredPrelude cliPath
      CliDefaultPrelude ->
        case envPreludePath of
          Just envPath -> loadRequiredPrelude envPath
          Nothing -> pure (Right (PreludeBundled (bundledPreludeSourceFor implementations)))
  where
    loadRequiredPrelude :: FilePath -> IO (Either Diagnostic PreludeSource)
    loadRequiredPrelude preludePath =
      fmap (PreludeExplicit (mkSourceFile preludePath))
        <$> loadRequiredFile fileLookup E0003 CompilationOrigin "prelude" preludePath

loadRequiredFile ::
  (FilePath -> IO SourceRead) ->
  ErrorCode ->
  DiagnosticOrigin ->
  Text ->
  FilePath ->
  IO (Either Diagnostic Text)
loadRequiredFile fileLookup code origin description path =
  loadRequiredSource code origin description path (fileLookup path)

loadRequiredSource :: ErrorCode -> DiagnosticOrigin -> Text -> FilePath -> IO SourceRead -> IO (Either Diagnostic Text)
loadRequiredSource code origin description path readSource = do
  result <- readSource
  pure $ case result of
    SourceLoaded contents -> Right contents
    SourceMissing -> Left (fileReadDiagnostic code origin description path "file does not exist")
    SourceReadFailed reason -> Left (fileReadDiagnostic code origin description path reason)

fileReadDiagnostic :: ErrorCode -> DiagnosticOrigin -> Text -> FilePath -> Text -> Diagnostic
fileReadDiagnostic code origin description path reason =
  mkErrorDiagnostic
    code
    origin
    (description <> " file could not be read at '" <> Text.pack path <> "': " <> reason)

renderCompileResult :: CompileResult -> CliOutput
renderCompileResult result =
  CliOutput
    { cliExitCode = if null (compileErrors result) then 0 else 1,
      cliStdout = "",
      cliStderr = renderLines (map renderDiagnostic (compileDiagnostics result))
    }

renderRunResult :: RuntimeProfileWriter -> CliOptions -> RunResult -> IO CliOutput
renderRunResult profileWriter options result = do
  profileWriteResult <- writeRequestedRuntimeProfile profileWriter options result
  let resultDiagnosticLines = map renderDiagnostic (runDiagnostics result)
      profileErrorLines =
        case profileWriteResult of
          Left diagnostic -> [renderDiagnostic diagnostic]
          Right () -> []
      diagnosticOutput =
        renderLines
          (resultDiagnosticLines ++ profileErrorLines)
      statisticsOutput =
        case (cliRuntimeStatisticsFormat options, runRuntimeObservation result) of
          (Just statisticsFormat, Just report) ->
            renderRuntimeStatistics statisticsFormat report
          _ -> ""
      (executionCode, stdoutOutput) = case runExecution result of
        RunNotExecuted -> (1, "")
        RunRuntimeFailed -> (1, "")
        RunExited status -> (fromInteger status, "")
        RunCompleted value -> (0, maybe "" ((<> "\n") . renderRuntimeValue) value)
      exitCode = if isRight profileWriteResult then executionCode else 1
  pure
    CliOutput
      { cliExitCode = exitCode,
        cliStdout = stdoutOutput,
        cliStderr = diagnosticOutput <> statisticsOutput
      }

writeRequestedRuntimeProfile :: RuntimeProfileWriter -> CliOptions -> RunResult -> IO (Either Diagnostic ())
writeRequestedRuntimeProfile profileWriter options result =
  case (cliRuntimeProfilePath options, runRuntimeObservation result) of
    (Just profilePath, Just report) ->
      case runtimeObservationProfile report of
        Just profile ->
          profileWriter profilePath (encodeRuntimeSemanticProfile profile)
        Nothing ->
          pure
            ( Left
                ( mkErrorDiagnostic
                    E5005
                    ToolingOrigin
                    "runtime profile was requested but the runtime did not produce one"
                )
            )
    _ -> pure (Right ())

renderRuntimeStatistics :: RuntimeStatisticsFormat -> RuntimeObservationReport -> Text
renderRuntimeStatistics statisticsFormat report =
  case statisticsFormat of
    RuntimeStatisticsHuman -> renderRuntimeObservationHuman report
    RuntimeStatisticsJson ->
      TextEncoding.decodeUtf8
        (LazyByteString.toStrict (encodeRuntimeObservationJson report))
        <> "\n"

cliRuntimeObservationRequest :: CliOptions -> RuntimeObservationRequest
cliRuntimeObservationRequest options =
  case (isJust (cliRuntimeStatisticsFormat options), isJust (cliRuntimeProfilePath options)) of
    (False, False) -> RuntimeObservationDisabled
    (True, False) -> RuntimeObservationStatistics
    (False, True) -> RuntimeObservationProfile
    (True, True) -> RuntimeObservationStatisticsAndProfile

cliExecutionRuns :: CliExecutionMode -> Bool
cliExecutionRuns executionMode = case executionMode of
  CliCompile -> False
  CliRun {} -> True

cliRuntimeStatisticsFormat :: CliOptions -> Maybe RuntimeStatisticsFormat
cliRuntimeStatisticsFormat options = case cliExecutionMode options of
  CliCompile -> Nothing
  CliRun statistics _ -> statistics

cliRuntimeProfilePath :: CliOptions -> Maybe FilePath
cliRuntimeProfilePath options = case cliExecutionMode options of
  CliCompile -> Nothing
  CliRun _ path -> path

writeRuntimeProfileAtomically :: RuntimeProfileWriter
writeRuntimeProfileAtomically destinationPath profileBytes = do
  writeResult <- try writeProfile :: IO (Either IOException ())
  pure $
    case writeResult of
      Right () -> Right ()
      Left writeError ->
        Left
          ( mkErrorDiagnostic
              E5005
              ToolingOrigin
              ( "runtime profile could not be written at '"
                  <> Text.pack destinationPath
                  <> "': "
                  <> Text.pack (displayException writeError)
              )
          )
  where
    writeProfile = do
      let destinationDirectory = takeDirectory destinationPath
          temporaryTemplate = takeFileName destinationPath <> ".tmp"
      bracketOnError
        (openBinaryTempFile destinationDirectory temporaryTemplate)
        cleanupTemporary
        ( \(temporaryPath, temporaryHandle) -> do
            LazyByteString.hPut temporaryHandle profileBytes
            hFlush temporaryHandle
            hClose temporaryHandle
            renameFile temporaryPath destinationPath
        )
    cleanupTemporary (temporaryPath, temporaryHandle) = do
      ignoreIOException (hClose temporaryHandle)
      ignoreIOException (removeFile temporaryPath)

ignoreIOException :: IO () -> IO ()
ignoreIOException action = void (try action :: IO (Either IOException ()))

-- | Translate CLI module-root options into the resolver configuration used by
-- compile/run module-graph entrypoints.
cliModuleConfig :: [FilePath] -> ModuleResolutionConfig
cliModuleConfig roots =
  ModuleResolutionConfig
    { moduleRoots = roots,
      moduleExtension = ".jz"
    }

renderLines :: [Text] -> Text
renderLines = Text.unlines

toExitCode :: Int -> ExitCode
toExitCode code =
  if code == 0
    then ExitSuccess
    else ExitFailure code
