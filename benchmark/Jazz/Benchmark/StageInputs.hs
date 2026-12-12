{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

module Jazz.Benchmark.StageInputs
  ( PreparedBenchmark,
    prepareBenchmark,
    prepareCompilerScaleBenchmark,
    runCompilerScaleCase,
    runPreparedBenchmark,
    selectProgramCases,
  )
where

import Control.DeepSeq (NFData (rnf))
import Control.Exception (evaluate)
import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Jazz.Benchmark.Force
  ( forceProgramCaseResult,
  )
import Jazz.Benchmark.ScaleCases
  ( CompilerScaleCase,
    compilerScaleCaseEntryModulePath,
    compilerScaleCaseEntrySource,
    compilerScaleCaseExpectedOutput,
    compilerScaleCaseIdentifier,
    compilerScaleCaseResolutionConfig,
    compilerScaleCaseSource,
  )
import Jazz.Compiler.BundledPrelude (LibraryImplementations, bundledPreludeSourceFor, selectBundledLibrarySource)
import Jazz.Compiler.Diagnostics (Diagnostic, isErrorDiagnostic)
import Jazz.Compiler.Diagnostics.Render (renderDiagnostic)
import Jazz.Compiler.Diagnostics.Warnings (defaultWarningSettings)
import Jazz.Compiler.Driver (PreludeSource (PreludeBundled), buildModuleProgram)
import Jazz.Compiler.Modules.Compiler (BuildResult (..), CompiledProgram)
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Modules.Runtime
  ( ExecutableProgram,
    compiledExecutable,
    interpretExecutableProgram,
  )
import Jazz.Compiler.Parser (parseSourceUnitTokens)
import Jazz.Compiler.Parser.Lexer (tokenize)
import Jazz.Compiler.Profiling
  ( BenchmarkGroup (..),
    CompilerStage (..),
    withCompilerStage,
  )
import Jazz.Compiler.Runtime (RuntimeValue, renderRuntimeValue)
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.Runtime.Observation (RuntimeObservationRequest (..), runtimeObservationOutcome)
import Jazz.Compiler.Runtime.Outcome (RuntimeOutcome (..))
import Jazz.Compiler.SourceRead (SourceRead (..))
import Jazz.Compiler.SourceSpan (mkSourcePath)
import Jazz.Compiler.SourceUnit (prepareStandaloneUnit, sourceUnitBody)
import Jazz.ProgramCorpus.Runner
  ( ProgramCaseResult (..),
    loadProgramCaseEntrySource,
    prepareProgramCase,
    runProgramCase,
  )
import Jazz.ProgramCorpus.Types
  ( ProgramCase (..),
    ProgramTermination (..),
  )

-- | A prepared input travels with its matching runner and forcing dictionary.
-- Keeping the input separate prevents setup from executing the timed action.
data PreparedBenchmark = forall input. (NFData input) => PreparedBenchmark input (input -> IO ())

instance NFData PreparedBenchmark where
  rnf (PreparedBenchmark input run) = rnf input `seq` run `seq` ()

data ExpectedProgramBehavior = ExpectedProgramBehavior Text ProgramTermination Text
  deriving stock (Generic)
  deriving anyclass (NFData)

data ExpectedCompilerScaleOutput = ExpectedCompilerScaleOutput Text Text
  deriving stock (Generic)
  deriving anyclass (NFData)

prepareBenchmark :: LibraryImplementations -> BenchmarkGroup -> ProgramCase -> IO PreparedBenchmark
prepareBenchmark implementation benchmarkGroup programCase =
  case benchmarkGroup of
    SourcePreparationBenchmark -> do
      source <-
        withCompilerStage SourceLoadingStage $ do
          sourceResult <- loadProgramCaseEntrySource programCase
          case sourceResult of
            Left diagnostic -> failBenchmarkDiagnostic diagnostic
            Right loadedSource -> do
              _ <- evaluate (Text.length loadedSource)
              pure loadedSource
      prepareFully (PreparedBenchmark source runSourcePreparation)
    CompilationBenchmark ->
      prepareFully (PreparedBenchmark programCase (runCompiledProgram . prepareProgramCase implementation))
    RuntimeBenchmark -> do
      compiled <- prepareProgramCase implementation programCase >>= requireCompiledProgram
      executable <- evaluate (compiledExecutable compiled)
      prepareFully
        (PreparedBenchmark (expectedProgramBehavior programCase, executable) (runRuntime requireExpectedRuntimeResult))
    WholeProgramBenchmark -> prepareFully (PreparedBenchmark programCase (runWholeProgram implementation))

prepareCompilerScaleBenchmark :: LibraryImplementations -> BenchmarkGroup -> CompilerScaleCase -> IO PreparedBenchmark
prepareCompilerScaleBenchmark implementation benchmarkGroup programCase =
  case benchmarkGroup of
    SourcePreparationBenchmark -> do
      source <-
        case compilerScaleCaseEntrySource programCase of
          Nothing ->
            ioError
              ( userError
                  ( "compiler scale case is missing its entry source: "
                      <> Text.unpack (compilerScaleCaseIdentifier programCase)
                  )
              )
          Just value -> evaluate (Text.length value) >> pure value
      prepareFully (PreparedBenchmark source runSourcePreparation)
    CompilationBenchmark ->
      prepareFully (PreparedBenchmark programCase (runCompiledProgram . buildCompilerScaleProgram implementation))
    WholeProgramBenchmark -> prepareFully (PreparedBenchmark programCase (runCompilerScaleWholeProgram implementation))
    RuntimeBenchmark -> do
      compiled <- buildCompilerScaleProgram implementation programCase >>= requireCompiledProgram
      executable <- evaluate (compiledExecutable compiled)
      prepareFully
        ( PreparedBenchmark
            (expectedCompilerScaleOutput programCase, executable)
            (runRuntime requireExpectedCompilerScaleRuntimeResult)
        )

runPreparedBenchmark :: PreparedBenchmark -> IO ()
runPreparedBenchmark (PreparedBenchmark input run) = run input

runCompiledProgram :: IO BuildResult -> IO ()
runCompiledProgram compile = do
  result <- compile
  evaluate (rnf result)
  _ <- requireCompiledProgram result
  pure ()

runRuntime :: (expected -> RuntimeOutcome (Maybe RuntimeValue) -> IO ()) -> (expected, ExecutableProgram) -> IO ()
runRuntime requireExpected (expected, executable) = do
  result <- interpretExecutableProgram RuntimeObservationDisabled disabledRuntimeHost executable
  requireExpected expected (runtimeObservationOutcome result)

runWholeProgram :: LibraryImplementations -> ProgramCase -> IO ()
runWholeProgram implementation programCase = do
  result <- runProgramCase implementation RuntimeObservationDisabled programCase
  evaluate (forceProgramCaseResult result)
  requireExpectedProgramResult programCase result

runCompilerScaleWholeProgram :: LibraryImplementations -> CompilerScaleCase -> IO ()
runCompilerScaleWholeProgram implementation programCase = do
  actualOutput <- runCompilerScaleCase implementation programCase
  if actualOutput == compilerScaleCaseExpectedOutput programCase
    then pure ()
    else
      ioError
        ( userError
            ( "compiler scale benchmark did not preserve expected output: "
                <> Text.unpack (compilerScaleCaseIdentifier programCase)
            )
        )

runSourcePreparation :: Text -> IO ()
runSourcePreparation source = do
  tokens <-
    withCompilerStage LexingStage $ do
      let path = mkSourcePath (SourceIdentity.sourceFilePath SourceIdentity.standaloneSourceFile)
      tokenResult <- evaluate (tokenize (Just path) source)
      case tokenResult of
        Left diagnostic -> failBenchmarkDiagnostic diagnostic
        Right values -> evaluate (rnf values) >> pure values
  surfaceProgram <-
    withCompilerStage ParsingStage $ do
      parseResult <- evaluate (parseSourceUnitTokens tokens)
      case parseResult of
        Left diagnostic -> failBenchmarkDiagnostic diagnostic
        Right value -> evaluate (rnf value) >> pure value
  withCompilerStage SourcePreparationStage $ do
    let preparedResult = do
          unit <- prepareStandaloneUnit surfaceProgram
          pure (sourceUnitBody unit)
    case preparedResult of
      Left diagnostic -> failBenchmarkDiagnostic diagnostic
      Right prepared -> evaluate (rnf prepared)

buildCompilerScaleProgram :: LibraryImplementations -> CompilerScaleCase -> IO BuildResult
buildCompilerScaleProgram implementation programCase =
  buildModuleProgram
    defaultWarningSettings
    (PreludeBundled (bundledPreludeSourceFor implementation))
    (compilerScaleCaseResolutionConfig programCase)
    (compilerScaleCaseEntryModulePath programCase)
    (pure . selectBundledLibrarySource implementation . maybe SourceMissing SourceLoaded . compilerScaleCaseSource programCase)

requireCompiledProgram :: BuildResult -> IO CompiledProgram
requireCompiledProgram (BuildSucceeded compiled) = pure compiled
requireCompiledProgram (BuildRejected diagnostics) =
  case find isErrorDiagnostic diagnostics of
    Just diagnostic -> failBenchmarkDiagnostic diagnostic
    Nothing -> fail "rejected benchmark has no error diagnostic"

runCompilerScaleCase :: LibraryImplementations -> CompilerScaleCase -> IO Text
runCompilerScaleCase implementation programCase = do
  compiled <- buildCompilerScaleProgram implementation programCase >>= requireCompiledProgram
  executable <- evaluate (compiledExecutable compiled)
  result <- interpretExecutableProgram RuntimeObservationDisabled disabledRuntimeHost executable
  case runtimeObservationOutcome result of
    RuntimeOutcomeFailed diagnostic -> failBenchmarkDiagnostic diagnostic
    RuntimeOutcomeExited status -> fail ("unexpected benchmark exit: " <> show status)
    RuntimeOutcomeCompleted runtimeProgram ->
      prepareFully (maybe "" renderRuntimeValue (runtimeProgram))

prepareFully :: (NFData prepared) => prepared -> IO prepared
prepareFully prepared = evaluate (rnf prepared) >> pure prepared

expectedProgramBehavior :: ProgramCase -> ExpectedProgramBehavior
expectedProgramBehavior programCase =
  ExpectedProgramBehavior
    (programCaseIdentifier programCase)
    (programCaseExpectedTermination programCase)
    (programCaseExpectedStdout programCase)

expectedCompilerScaleOutput :: CompilerScaleCase -> ExpectedCompilerScaleOutput
expectedCompilerScaleOutput programCase =
  ExpectedCompilerScaleOutput
    (compilerScaleCaseIdentifier programCase)
    (compilerScaleCaseExpectedOutput programCase)

requireExpectedRuntimeResult :: ExpectedProgramBehavior -> RuntimeOutcome (Maybe RuntimeValue) -> IO ()
requireExpectedRuntimeResult (ExpectedProgramBehavior identifier expectedTermination expectedStdout) runtimeResult =
  case runtimeResult of
    RuntimeOutcomeExited status -> fail ("unexpected benchmark exit: " <> show status)
    RuntimeOutcomeFailed _ -> check RuntimeFailedProgram ""
    RuntimeOutcomeCompleted runtimeProgram ->
      check SuccessfulProgram (maybe "" ((<> "\n") . renderRuntimeValue) (runtimeProgram))
  where
    check = requireExpectedBehavior identifier expectedTermination expectedStdout

requireExpectedCompilerScaleRuntimeResult :: ExpectedCompilerScaleOutput -> RuntimeOutcome (Maybe RuntimeValue) -> IO ()
requireExpectedCompilerScaleRuntimeResult (ExpectedCompilerScaleOutput identifier expectedOutput) runtimeResult =
  case runtimeResult of
    RuntimeOutcomeFailed diagnostic -> failBenchmarkDiagnostic diagnostic
    RuntimeOutcomeExited status -> fail ("unexpected benchmark exit: " <> show status)
    RuntimeOutcomeCompleted runtimeProgram ->
      let actualOutput = maybe "" renderRuntimeValue (runtimeProgram)
       in if actualOutput == expectedOutput
            then pure ()
            else
              ioError
                ( userError
                    ( "compiler scale runtime benchmark did not preserve expected output: "
                        <> Text.unpack identifier
                    )
                )

requireExpectedProgramResult :: ProgramCase -> ProgramCaseResult -> IO ()
requireExpectedProgramResult programCase result =
  requireExpectedBehavior
    (programCaseIdentifier programCase)
    (programCaseExpectedTermination programCase)
    (programCaseExpectedStdout programCase)
    (programCaseResultTermination result)
    (programCaseResultStdout result)

requireExpectedBehavior :: Text -> ProgramTermination -> Text -> ProgramTermination -> Text -> IO ()
requireExpectedBehavior identifier expectedTermination expectedStdout actualTermination actualStdout
  | actualTermination == expectedTermination,
    actualStdout == expectedStdout =
      pure ()
  | otherwise =
      ioError
        ( userError
            ( "benchmark case did not preserve expected behavior: "
                <> Text.unpack identifier
            )
        )

failBenchmarkDiagnostic :: Diagnostic -> IO value
failBenchmarkDiagnostic diagnostic =
  ioError (userError (Text.unpack (renderDiagnostic diagnostic)))

selectProgramCases :: [Text] -> [ProgramCase] -> Either Text [ProgramCase]
selectProgramCases requestedIdentifiers programCases
  | null requestedIdentifiers = Right programCases
  | not (null missingIdentifiers) =
      Left ("unknown corpus case(s): " <> Text.intercalate ", " missingIdentifiers)
  | otherwise =
      Right
        ( filter
            ((`elem` requestedIdentifiers) . programCaseIdentifier)
            programCases
        )
  where
    knownIdentifiers = map programCaseIdentifier programCases
    missingIdentifiers = filter (`notElem` knownIdentifiers) requestedIdentifiers
