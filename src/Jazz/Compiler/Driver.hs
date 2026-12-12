{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Compiler driver that coordinates parsing, prelude artifacts, module
-- resolution, analysis/type checking, warning promotion, and runtime execution.
module Jazz.Compiler.Driver
  ( CompilerOptions (..),
    defaultCompilerOptions,
    CompileResult (..),
    compileErrors,
    compileWarnings,
    PreludeSource (..),
    compileSource,
    compileModuleGraph,
    buildModuleProgram,
    buildSourceProgram,
    RunExecution (..),
    RunResult,
    runDiagnostics,
    runExecution,
    runRuntimeObservation,
    runOutput,
    runRuntimeValue,
    runExitStatus,
    runCompileErrors,
    runRuntimeErrors,
    runWarnings,
    runSource,
    runModuleGraph,
  )
where

import Data.Text (Text)
import Jazz.Compiler.BundledPrelude
  ( bundledPreludeSource,
  )
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    isErrorDiagnostic,
    isRuntimeDiagnostic,
    isWarningDiagnostic,
  )
import Jazz.Compiler.Diagnostics.Warnings
  ( WarningSettings,
    defaultWarningSettings,
  )
import Jazz.Compiler.Modules.Compiler
  ( BuildResult (..),
    buildDiagnostics,
    buildModuleProgram,
    buildSourceProgram,
    diagnoseModuleProgram,
    diagnoseSourceProgram,
  )
import Jazz.Compiler.Modules.Identity (ModulePath, SourceFile)
import Jazz.Compiler.Modules.Resolver (ModuleResolutionConfig)
import Jazz.Compiler.Modules.Runtime
  ( interpretCompiledProgram,
  )
import Jazz.Compiler.Prelude (PreludeSource (..))
import Jazz.Compiler.Runtime
  ( RuntimeValue,
    renderRuntimeValue,
  )
import Jazz.Compiler.Runtime.Host
  ( RuntimeHost,
  )
import Jazz.Compiler.Runtime.Observation
  ( RuntimeObservationReport,
    RuntimeObservationRequest (..),
    RuntimeObservationResult (..),
    RuntimeOutcome (..),
  )
import Jazz.Compiler.SourceRead (SourceRead (..))

-- | Result of a compile-only invocation. Severity views are derived from the
-- one ordered diagnostic stream below.
newtype CompileResult = CompileResult
  { compileDiagnostics :: [Diagnostic]
  }
  deriving stock (Eq, Show)

compileWarnings :: CompileResult -> [Diagnostic]
compileWarnings = filter isWarningDiagnostic . compileDiagnostics

compileErrors :: CompileResult -> [Diagnostic]
compileErrors = filter isErrorDiagnostic . compileDiagnostics

-- | Whether evaluation ran and how it terminated. Normal completion retains
-- the optional terminal value so valueless completion remains distinct from a
-- run that never started or failed at runtime.
data RunExecution
  = RunNotExecuted
  | RunRuntimeFailed
  | RunExited Integer
  | RunCompleted (Maybe RuntimeValue)
  deriving (Show)

-- | Result of a run invocation. Compile diagnostics precede runtime
-- diagnostics because evaluation only begins after compilation succeeds.
-- Construction stays private so the compatibility projections cannot
-- contradict the execution state.
data RunResult = RunResult [Diagnostic] RunExecution (Maybe RuntimeObservationReport)
  deriving (Show)

runDiagnostics :: RunResult -> [Diagnostic]
runDiagnostics (RunResult diagnostics _ _) = diagnostics

runExecution :: RunResult -> RunExecution
runExecution (RunResult _ execution _) = execution

runRuntimeObservation :: RunResult -> Maybe RuntimeObservationReport
runRuntimeObservation (RunResult _ _ observation) = observation

runOutput :: RunResult -> Maybe Text
runOutput = fmap renderRuntimeValue . runRuntimeValue

runRuntimeValue :: RunResult -> Maybe RuntimeValue
runRuntimeValue result =
  case runExecution result of
    RunCompleted runtimeValue -> runtimeValue
    RunNotExecuted -> Nothing
    RunRuntimeFailed -> Nothing
    RunExited _ -> Nothing

runExitStatus :: RunResult -> Maybe Integer
runExitStatus result =
  case runExecution result of
    RunExited status -> Just status
    RunNotExecuted -> Nothing
    RunRuntimeFailed -> Nothing
    RunCompleted _ -> Nothing

runWarnings :: RunResult -> [Diagnostic]
runWarnings = filter isWarningDiagnostic . runDiagnostics

runCompileErrors :: RunResult -> [Diagnostic]
runCompileErrors =
  filter (\diagnostic -> isErrorDiagnostic diagnostic && not (isRuntimeDiagnostic diagnostic))
    . runDiagnostics

runRuntimeErrors :: RunResult -> [Diagnostic]
runRuntimeErrors =
  filter (\diagnostic -> isErrorDiagnostic diagnostic && isRuntimeDiagnostic diagnostic)
    . runDiagnostics

-- | Invocation choices shared by source and module entry points.
data CompilerOptions = CompilerOptions
  { compilerWarnings :: WarningSettings,
    compilerPrelude :: PreludeSource,
    compilerObservation :: RuntimeObservationRequest
  }

defaultCompilerOptions :: CompilerOptions
defaultCompilerOptions =
  CompilerOptions
    defaultWarningSettings
    (PreludeBundled bundledPreludeSource)
    RuntimeObservationDisabled

compileSource :: SourceFile -> CompilerOptions -> Text -> IO CompileResult
compileSource file options source =
  CompileResult
    <$> diagnoseSourceProgram
      file
      (compilerWarnings options)
      (compilerPrelude options)
      source

compileModuleGraph ::
  CompilerOptions ->
  ModuleResolutionConfig ->
  ModulePath ->
  (FilePath -> IO SourceRead) ->
  IO CompileResult
compileModuleGraph options resolutionConfig entryModulePath sourceLookup =
  CompileResult
    <$> diagnoseModuleProgram
      (compilerWarnings options)
      (compilerPrelude options)
      resolutionConfig
      entryModulePath
      sourceLookup

runSource :: SourceFile -> CompilerOptions -> RuntimeHost -> Text -> IO RunResult
runSource file options host source =
  buildSourceProgram file (compilerWarnings options) (compilerPrelude options) source
    >>= executeBuild (compilerObservation options) host

runModuleGraph ::
  CompilerOptions ->
  RuntimeHost ->
  ModuleResolutionConfig ->
  ModulePath ->
  (FilePath -> IO SourceRead) ->
  IO RunResult
runModuleGraph options host resolutionConfig entryModulePath sourceLookup = do
  buildResult <-
    buildModuleProgram
      (compilerWarnings options)
      (compilerPrelude options)
      resolutionConfig
      entryModulePath
      sourceLookup
  executeBuild (compilerObservation options) host buildResult

executeBuild ::
  RuntimeObservationRequest ->
  RuntimeHost ->
  BuildResult ->
  IO RunResult
executeBuild observationRequest host buildResult =
  case buildResult of
    BuildRejected _ -> pure (notExecuted reports)
    BuildSucceeded compiled -> do
      runtimeResult <- interpretCompiledProgram observationRequest host compiled
      pure (runtimeObservationRunResult reports runtimeResult)
  where
    reports = buildDiagnostics buildResult
    notExecuted diagnostics = RunResult diagnostics RunNotExecuted Nothing

runtimeObservationRunResult ::
  [Diagnostic] ->
  RuntimeObservationResult (Maybe RuntimeValue) ->
  RunResult
runtimeObservationRunResult compilePhaseDiagnostics runtimeResult =
  case runtimeObservationOutcome runtimeResult of
    RuntimeOutcomeFailed runtimeError -> finish [runtimeError] RunRuntimeFailed
    RuntimeOutcomeExited status -> finish [] (RunExited status)
    RuntimeOutcomeCompleted value -> finish [] (RunCompleted value)
  where
    finish runtimeErrors execution =
      RunResult (compilePhaseDiagnostics <> runtimeErrors) execution (runtimeObservationReport runtimeResult)
