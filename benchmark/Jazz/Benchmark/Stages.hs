{-# LANGUAGE OverloadedStrings #-}

module Jazz.Benchmark.Stages
  ( BenchmarkCommand (benchmarkCommandSelectedCases, benchmarkCommandSelectedScaleCases, benchmarkCommandImplementations),
    benchmarkIngredientsWithFinalizer,
    parseBenchmarkCommand,
    runBenchmarkMain,
    runBenchmarkMainWithEnvironmentCapture,
    runBenchmarkMainWithArguments,
  )
where

import Control.Monad (forM_, void, when, (<=<))
import Data.List (find)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import Jazz.Benchmark.Metadata
  ( BenchmarkArtifactPaths (..),
    BenchmarkEnvironment,
    BenchmarkEnvironmentCapture (..),
    benchmarkArtifactPaths,
    benchmarkBuildModeForProfiling,
    benchmarkRunIdentity,
    benchmarkTimeModeFromName,
    captureBenchmarkEnvironment,
    createBenchmarkArtifactDirectory,
    validateEnvironmentLabel,
    writeBenchmarkEnvironment,
  )
import Jazz.Benchmark.RootAccess (rootAccessBenchmarks)
import Jazz.Benchmark.ScaleCases
  ( CompilerScaleCase,
    alternativesSource,
    compilerScaleCaseBenchmarks,
    compilerScaleCaseIdentifier,
    compilerScaleCases,
    selectCompilerScaleCases,
  )
import Jazz.Benchmark.StageInputs
  ( prepareBenchmark,
    prepareCompilerScaleBenchmark,
    runPreparedBenchmark,
    selectProgramCases,
  )
import Jazz.Compiler.BundledPrelude
  ( LibraryImplementations (..),
    defaultLibraryImplementations,
    implementationName,
    parseImplementation,
  )
import Jazz.Compiler.Diagnostics (diagnosticCode)
import Jazz.Compiler.Diagnostics.Catalog (diagnosticCodeText)
import Jazz.Compiler.Diagnostics.Render (renderDiagnostic)
import Jazz.Compiler.Driver (CompilerOptions (compilerPrelude), PreludeSource (PreludeAbsent), compileDiagnostics, compileSource, defaultCompilerOptions)
import Jazz.Compiler.Modules.Identity (standaloneSourceFile)
import Jazz.Compiler.Profiling
  ( BenchmarkGroup (..),
    benchmarkGroupName,
    compilerProfilingEnabled,
  )
import Jazz.ProgramCorpus.Manifest
  ( loadProgramCorpus,
    renderProgramCorpusViolation,
  )
import Jazz.ProgramCorpus.Types
  ( ProgramCase (..),
    ProgramCorpus (..),
    WorkloadClass (FastWorkload),
  )
import System.Environment (getArgs, withArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import Test.Tasty.Bench
  ( Benchmark,
    TimeMode,
    bench,
    benchIngredients,
    bgroup,
    defaultMain,
    env,
    nfIO,
  )
import Test.Tasty.Ingredients (Ingredient (..), tryIngredients)
import Test.Tasty.Options (lookupOption, showDefaultValue)
import Test.Tasty.Runners (installSignalHandlers, parseOptions)

data BenchmarkCommand = BenchmarkCommand
  { benchmarkCommandSmoke :: Bool,
    benchmarkCommandEnvironmentLabel :: Maybe Text,
    benchmarkCommandResultRoot :: Maybe FilePath,
    benchmarkCommandSelectedCases :: [Text],
    benchmarkCommandSelectedScaleCases :: [Text],
    benchmarkCommandImplementations :: LibraryImplementations,
    benchmarkCommandForwardedArguments :: [String]
  }

runBenchmarkMain :: IO ()
runBenchmarkMain = getArgs >>= runBenchmarkMainWithArguments

runBenchmarkMainWithArguments :: [String] -> IO ()
runBenchmarkMainWithArguments =
  runBenchmarkMainWithEnvironmentCapture captureBenchmarkEnvironment

runBenchmarkMainWithEnvironmentCapture ::
  (BenchmarkEnvironmentCapture -> IO BenchmarkEnvironment) ->
  [String] ->
  IO ()
runBenchmarkMainWithEnvironmentCapture captureEnvironment arguments = do
  benchmarkCommand <- fromEitherText (parseBenchmarkCommand arguments)
  corpus <- loadCorpus
  case benchmarkCommandSelectedScaleCases benchmarkCommand of
    [] -> runCorpusBenchmarks captureEnvironment benchmarkCommand corpus
    selectedIdentifiers -> do
      selectedCases <-
        fromEitherText (selectCompilerScaleCases selectedIdentifiers compilerScaleCases)
      packageRoot <- corpusPackageRoot corpus
      runCompilerScaleBenchmarks
        captureEnvironment
        benchmarkCommand
        (programCorpusSchemaVersion corpus)
        packageRoot
        selectedCases

runCorpusBenchmarks ::
  (BenchmarkEnvironmentCapture -> IO BenchmarkEnvironment) ->
  BenchmarkCommand ->
  ProgramCorpus ->
  IO ()
runCorpusBenchmarks captureEnvironment benchmarkCommand corpus = do
  selectedCases <-
    fromEitherText
      (selectProgramCases (benchmarkCommandSelectedCases benchmarkCommand) (programCorpusCases corpus))
  if benchmarkCommandSmoke benchmarkCommand
    then runSmoke (benchmarkCommandImplementations benchmarkCommand) selectedCases
    else case benchmarkCommandEnvironmentLabel benchmarkCommand of
      Nothing ->
        withArgs
          (benchmarkCommandForwardedArguments benchmarkCommand)
          (defaultMain (benchmarkTree (benchmarkCommandImplementations benchmarkCommand) selectedCases))
      Just environmentLabel -> do
        packageRoot <- selectedProgramCasePackageRoot selectedCases
        runRecordedBenchmarks
          captureEnvironment
          benchmarkCommand
          environmentLabel
          (programCorpusSchemaVersion corpus)
          packageRoot
          (map programCaseIdentifier selectedCases)
          (benchmarkTree (benchmarkCommandImplementations benchmarkCommand) selectedCases)

runCompilerScaleBenchmarks ::
  (BenchmarkEnvironmentCapture -> IO BenchmarkEnvironment) ->
  BenchmarkCommand ->
  Int ->
  FilePath ->
  [CompilerScaleCase] ->
  IO ()
runCompilerScaleBenchmarks captureEnvironment benchmarkCommand corpusSchemaVersion packageRoot programCases =
  case benchmarkCommandEnvironmentLabel benchmarkCommand of
    Nothing ->
      withArgs
        (benchmarkCommandForwardedArguments benchmarkCommand)
        (defaultMain (compilerScaleBenchmarkTree (benchmarkCommandImplementations benchmarkCommand) programCases))
    Just environmentLabel ->
      runRecordedBenchmarks
        captureEnvironment
        benchmarkCommand
        environmentLabel
        corpusSchemaVersion
        packageRoot
        (map compilerScaleCaseIdentifier programCases)
        (compilerScaleBenchmarkTree (benchmarkCommandImplementations benchmarkCommand) programCases)

loadCorpus :: IO ProgramCorpus
loadCorpus = do
  corpusResult <- loadProgramCorpus
  case corpusResult of
    Left violations ->
      ioError
        ( userError
            ( Text.unpack
                (Text.unlines (map renderProgramCorpusViolation violations))
            )
        )
    Right corpus -> pure corpus

benchmarkTree :: LibraryImplementations -> [ProgramCase] -> [Benchmark]
benchmarkTree implementation programCases =
  [ bgroup
      "jazz"
      [ bgroup
          (Text.unpack (benchmarkGroupName benchmarkGroup))
          [ env
              (prepareBenchmark implementation benchmarkGroup programCase)
              ( \preparedBenchmark ->
                  bench
                    (Text.unpack (programCaseIdentifier programCase))
                    (nfIO (runPreparedBenchmark preparedBenchmark))
              )
          | programCase <- programCases,
            benchmarkGroup `elem` programCaseBenchmarks programCase
          ]
      | benchmarkGroup <- [minBound .. maxBound]
      ],
    rootAccessBenchmarks,
    matchEditBenchmarks
  ]

-- Time checking and rendering after a single edit. Keep invalid inputs out
-- of the executable scale corpus, whose cases must all run successfully.
matchEditBenchmarks :: Benchmark
matchEditBenchmarks =
  bgroup
    "match-edit"
    [ bgroup
        (show count)
        [ env (pure (Text.replace arm replacement source)) $ \input ->
            bench label (nfIO (check expected input))
        | (label, replacement, expected) <-
            [ ("complete", arm, []),
              ("missing", "", ["E2018"]),
              ("duplicate", arm <> arm, ["E2019"]),
              ("guarded", "| C1 if True -> 1.", ["E2018"])
            ]
        ]
    | count <- [128, 512, 1024],
      let source = alternativesSource count
    ]
  where
    arm = "| C1 -> 1."
    options = defaultCompilerOptions {compilerPrelude = PreludeAbsent}
    check expected input = do
      reports <- compileDiagnostics <$> compileSource standaloneSourceFile options input
      let actual = map (diagnosticCodeText . diagnosticCode) reports
      when (actual /= expected) (fail ("unexpected match diagnostics " <> show actual))
      pure (map renderDiagnostic reports)

compilerScaleBenchmarkTree :: LibraryImplementations -> [CompilerScaleCase] -> [Benchmark]
compilerScaleBenchmarkTree implementation programCases =
  [ bgroup
      "compiler-scale"
      [ bgroup
          (Text.unpack (benchmarkGroupName benchmarkGroup))
          [ env
              (prepareCompilerScaleBenchmark implementation benchmarkGroup programCase)
              ( \preparedBenchmark ->
                  bench
                    (Text.unpack (compilerScaleCaseIdentifier programCase))
                    (nfIO (runPreparedBenchmark preparedBenchmark))
              )
          | programCase <- programCases,
            benchmarkGroup `elem` compilerScaleCaseBenchmarks programCase
          ]
      | benchmarkGroup <- [minBound .. maxBound]
      ]
  ]

runSmoke :: LibraryImplementations -> [ProgramCase] -> IO ()
runSmoke implementation programCases =
  forM_ ([minBound .. maxBound] :: [BenchmarkGroup]) $ \benchmarkGroup ->
    case find (isFastParticipant benchmarkGroup) programCases of
      Nothing ->
        ioError
          ( userError
              ( "no fast corpus case participates in benchmark group: "
                  <> Text.unpack (benchmarkGroupName benchmarkGroup)
              )
          )
      Just programCase -> do
        TextIO.putStrLn
          ( "SMOKE "
              <> benchmarkGroupName benchmarkGroup
              <> "/"
              <> programCaseIdentifier programCase
          )
        prepareBenchmark implementation benchmarkGroup programCase >>= runPreparedBenchmark

isFastParticipant :: BenchmarkGroup -> ProgramCase -> Bool
isFastParticipant benchmarkGroup programCase =
  programCaseWorkload programCase == FastWorkload
    && benchmarkGroup `elem` programCaseBenchmarks programCase

runRecordedBenchmarks ::
  (BenchmarkEnvironmentCapture -> IO BenchmarkEnvironment) ->
  BenchmarkCommand ->
  Text ->
  Int ->
  FilePath ->
  [Text] ->
  [Benchmark] ->
  IO ()
runRecordedBenchmarks captureEnvironment benchmarkCommand environmentLabel corpusSchemaVersion packageRoot selectedCaseIdentifiers benchmarks = do
  (runIdentifier, runTimestamp) <- benchmarkRunIdentity
  let implementations = benchmarkCommandImplementations benchmarkCommand
      arguments = benchmarkCommandForwardedArguments benchmarkCommand
      testTree = bgroup "All" benchmarks
      resultRoot =
        case benchmarkCommandResultRoot benchmarkCommand of
          Nothing -> packageRoot </> "benchmark-results"
          Just configuredRoot -> configuredRoot
  artifactPaths <-
    fromEitherText (benchmarkArtifactPaths resultRoot environmentLabel runIdentifier)
  let tastyArguments = arguments <> ["--csv=" <> benchmarkArtifactResultsCsv artifactPaths]
  installSignalHandlers
  options <- withArgs tastyArguments (parseOptions benchIngredients testTree)
  -- Use the same parsed option for metadata and measurement.
  timeMode <-
    maybe (ioError (userError "could not record the effective benchmark time mode")) pure $
      showDefaultValue (lookupOption options :: TimeMode) >>= benchmarkTimeModeFromName . Text.pack
  environment <-
    captureEnvironment
      BenchmarkEnvironmentCapture
        { capturePackageRoot = packageRoot,
          captureRunIdentifier = runIdentifier,
          captureEnvironmentLabel = environmentLabel,
          captureCorpusSchemaVersion = corpusSchemaVersion,
          captureSelectedCases = selectedCaseIdentifiers,
          captureBuildMode = benchmarkBuildModeForProfiling compilerProfilingEnabled,
          captureBenchmarkArguments =
            [ "--list-implementation=" <> Text.unpack (implementationName (listImplementation implementations)),
              "--stdlib-implementation=" <> Text.unpack (implementationName (stdlibImplementation implementations))
            ]
              <> arguments,
          captureTimeMode = timeMode,
          captureRunTimestamp = runTimestamp
        }
  createBenchmarkArtifactDirectory artifactPaths
  let ingredients = benchmarkIngredientsWithFinalizer (finalizeRecordedBenchmarks artifactPaths environment)
  withArgs tastyArguments $
    case tryIngredients ingredients options testTree of
      Nothing -> ioError (userError "no benchmark ingredient agreed to run")
      Just run -> do
        successful <- run
        if successful then exitSuccess else exitFailure

selectedProgramCasePackageRoot :: [ProgramCase] -> IO FilePath
selectedProgramCasePackageRoot programCases =
  case programCases of
    [] -> ioError (userError "no corpus cases were selected for the recorded benchmark")
    programCase : _ -> pure (programCasePackageRoot programCase)

corpusPackageRoot :: ProgramCorpus -> IO FilePath
corpusPackageRoot corpus =
  case programCorpusCases corpus of
    [] -> ioError (userError "compiler scale benchmarks require a non-empty corpus")
    programCase : _ -> pure (programCasePackageRoot programCase)

finalizeRecordedBenchmarks :: BenchmarkArtifactPaths -> BenchmarkEnvironment -> IO ()
finalizeRecordedBenchmarks artifactPaths environment = do
  writeBenchmarkEnvironment artifactPaths environment
  TextIO.putStrLn ("RECORDED " <> Text.pack (benchmarkArtifactDirectory artifactPaths))

benchmarkIngredientsWithFinalizer :: IO () -> [Ingredient]
benchmarkIngredientsWithFinalizer finalize = map addFinalizer benchIngredients
  where
    addFinalizer ingredient =
      case ingredient of
        TestReporter options reporter ->
          TestReporter options $ \optionSet testTree ->
            case reporter optionSet testTree of
              Nothing -> Nothing
              Just reportStatusMap ->
                Just $ \statusMap -> do
                  reportTime <- reportStatusMap statusMap
                  pure $ \time -> do
                    successful <- reportTime time
                    when successful finalize
                    pure successful
        TestManager _ _ -> ingredient

parseBenchmarkCommand :: [String] -> Either Text BenchmarkCommand
parseBenchmarkCommand = finalize <=< go emptyBenchmarkCommand
  where
    go benchmarkCommand arguments =
      let implementations = benchmarkCommandImplementations benchmarkCommand
       in case arguments of
            [] -> Right benchmarkCommand
            ["--environment-label"] -> Left "--environment-label requires a value"
            ["--result-root"] -> Left "--result-root requires a value"
            ["--jazz-case"] -> Left "--jazz-case requires a value"
            ["--jazz-scale-case"] -> Left "--jazz-scale-case requires a value"
            ["--list-implementation"] -> Left "--list-implementation requires haskell or jazz"
            ["--stdlib-implementation"] -> Left "--stdlib-implementation requires haskell or jazz"
            "--jazz-smoke" : remaining ->
              go (benchmarkCommand {benchmarkCommandSmoke = True}) remaining
            "--environment-label" : value : remaining ->
              setEnvironmentLabel benchmarkCommand (Text.pack value) >>= \updated -> go updated remaining
            "--result-root" : value : remaining ->
              setResultRoot benchmarkCommand value >>= \updated -> go updated remaining
            "--jazz-case" : value : remaining ->
              addSelectedCase benchmarkCommand (Text.pack value) >>= \updated -> go updated remaining
            "--jazz-scale-case" : value : remaining ->
              addSelectedScaleCase benchmarkCommand (Text.pack value) >>= \updated -> go updated remaining
            "--list-implementation" : value : remaining -> do
              implementation <- parseImplementation "list" (Text.pack value)
              go
                ( benchmarkCommand
                    { benchmarkCommandImplementations =
                        implementations
                          { listImplementation = implementation
                          }
                    }
                )
                remaining
            "--stdlib-implementation" : value : remaining -> do
              implementation <- parseImplementation "stdlib" (Text.pack value)
              go
                ( benchmarkCommand
                    { benchmarkCommandImplementations =
                        implementations
                          { stdlibImplementation = implementation
                          }
                    }
                )
                remaining
            argument : remaining
              | Just value <- Text.stripPrefix "--environment-label=" (Text.pack argument) ->
                  setEnvironmentLabel benchmarkCommand value >>= \updated -> go updated remaining
              | Just value <- Text.stripPrefix "--result-root=" (Text.pack argument) ->
                  setResultRoot benchmarkCommand (Text.unpack value) >>= \updated -> go updated remaining
              | Just value <- Text.stripPrefix "--jazz-case=" (Text.pack argument) ->
                  addSelectedCase benchmarkCommand value >>= \updated -> go updated remaining
              | Just value <- Text.stripPrefix "--jazz-scale-case=" (Text.pack argument) ->
                  addSelectedScaleCase benchmarkCommand value >>= \updated -> go updated remaining
              | Just value <- Text.stripPrefix "--list-implementation=" (Text.pack argument) -> do
                  implementation <- parseImplementation "list" value
                  go
                    ( benchmarkCommand
                        { benchmarkCommandImplementations =
                            implementations
                              { listImplementation = implementation
                              }
                        }
                    )
                    remaining
              | Just value <- Text.stripPrefix "--stdlib-implementation=" (Text.pack argument) -> do
                  implementation <- parseImplementation "stdlib" value
                  go
                    ( benchmarkCommand
                        { benchmarkCommandImplementations =
                            implementations
                              { stdlibImplementation = implementation
                              }
                        }
                    )
                    remaining
              | argument == "--csv" || "--csv=" `Text.isPrefixOf` Text.pack argument ->
                  Left "use --environment-label to write an owned results.csv and environment.json pair"
              | otherwise ->
                  go
                    ( benchmarkCommand
                        { benchmarkCommandForwardedArguments =
                            benchmarkCommandForwardedArguments benchmarkCommand <> [argument]
                        }
                    )
                    remaining
    finalize benchmarkCommand = do
      case benchmarkCommandEnvironmentLabel benchmarkCommand of
        Nothing -> pure ()
        Just label -> void (validateEnvironmentLabel label)
      case (benchmarkCommandEnvironmentLabel benchmarkCommand, benchmarkCommandResultRoot benchmarkCommand) of
        (Nothing, Just _) -> Left "--result-root requires --environment-label"
        _ -> pure ()
      if benchmarkCommandSmoke benchmarkCommand && isJust (benchmarkCommandEnvironmentLabel benchmarkCommand)
        then Left "--jazz-smoke cannot write durable benchmark results"
        else pure ()
      if not (null (benchmarkCommandSelectedCases benchmarkCommand))
        && not (null (benchmarkCommandSelectedScaleCases benchmarkCommand))
        then Left "--jazz-case and --jazz-scale-case cannot be combined"
        else pure ()
      if benchmarkCommandSmoke benchmarkCommand
        && not (null (benchmarkCommandSelectedScaleCases benchmarkCommand))
        then Left "--jazz-smoke cannot select compiler scale cases"
        else Right benchmarkCommand

emptyBenchmarkCommand :: BenchmarkCommand
emptyBenchmarkCommand =
  BenchmarkCommand
    { benchmarkCommandSmoke = False,
      benchmarkCommandEnvironmentLabel = Nothing,
      benchmarkCommandResultRoot = Nothing,
      benchmarkCommandSelectedCases = [],
      benchmarkCommandSelectedScaleCases = [],
      benchmarkCommandImplementations = defaultLibraryImplementations,
      benchmarkCommandForwardedArguments = []
    }

setEnvironmentLabel :: BenchmarkCommand -> Text -> Either Text BenchmarkCommand
setEnvironmentLabel benchmarkCommand label =
  case benchmarkCommandEnvironmentLabel benchmarkCommand of
    Just _ -> Left "--environment-label may be provided only once"
    Nothing -> do
      validLabel <- validateEnvironmentLabel label
      Right (benchmarkCommand {benchmarkCommandEnvironmentLabel = Just validLabel})

setResultRoot :: BenchmarkCommand -> FilePath -> Either Text BenchmarkCommand
setResultRoot benchmarkCommand resultRoot
  | null resultRoot = Left "--result-root must not be empty"
  | isJust (benchmarkCommandResultRoot benchmarkCommand) = Left "--result-root may be provided only once"
  | otherwise = Right (benchmarkCommand {benchmarkCommandResultRoot = Just resultRoot})

addSelectedCase :: BenchmarkCommand -> Text -> Either Text BenchmarkCommand
addSelectedCase benchmarkCommand identifier
  | Text.null identifier = Left "--jazz-case must not be empty"
  | identifier `elem` benchmarkCommandSelectedCases benchmarkCommand =
      Left ("duplicate --jazz-case: " <> identifier)
  | otherwise =
      Right
        ( benchmarkCommand
            { benchmarkCommandSelectedCases =
                benchmarkCommandSelectedCases benchmarkCommand <> [identifier]
            }
        )

addSelectedScaleCase :: BenchmarkCommand -> Text -> Either Text BenchmarkCommand
addSelectedScaleCase benchmarkCommand identifier
  | Text.null identifier = Left "--jazz-scale-case must not be empty"
  | identifier `elem` benchmarkCommandSelectedScaleCases benchmarkCommand =
      Left ("duplicate --jazz-scale-case: " <> identifier)
  | otherwise =
      Right
        ( benchmarkCommand
            { benchmarkCommandSelectedScaleCases =
                benchmarkCommandSelectedScaleCases benchmarkCommand <> [identifier]
            }
        )

fromEitherText :: Either Text value -> IO value
fromEitherText value =
  case value of
    Left message -> ioError (userError (Text.unpack message))
    Right result -> pure result
