{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Stable compiler-stage names shared by benchmarks and profiling tools.
module Jazz.Compiler.Profiling
  ( BenchmarkGroup (..),
    CompilerStage (..),
    CompilerStageBoundary (..),
    benchmarkGroupName,
    compilerProfilingEnabled,
    compilerStageMarkerName,
    compilerStageName,
    withCompilerStage,
    withCompilerStageResult,
    withCompilerStageMarkers,
  )
where

import Control.DeepSeq (NFData)
import Control.Exception (bracket_)
import Data.Text (Text)
import GHC.Generics (Generic)
#ifdef JAZZ_GHC_PROFILING
import qualified Data.Text as Text
import Debug.Trace (traceMarkerIO)
#endif

data BenchmarkGroup
  = SourcePreparationBenchmark
  | CompilationBenchmark
  | RuntimeBenchmark
  | WholeProgramBenchmark
  deriving stock (Generic, Bounded, Enum, Eq, Ord, Show)
  deriving anyclass (NFData)

data CompilerStage
  = SourceLoadingStage
  | LexingStage
  | ParsingStage
  | SourcePreparationStage
  | ModuleResolutionStage
  | ModuleCompilationStage
  | TypeInferenceStage
  | ValidationStage
  | ConstraintSolvingStage
  | CapabilitySolvingStage
  | EvaluationStage
  | HostOperationStage
  | DiagnosticRenderingStage
  deriving (Bounded, Enum, Eq, Ord, Show)

data CompilerStageBoundary
  = CompilerStageBegin
  | CompilerStageEnd
  deriving (Eq, Ord, Show)

compilerProfilingEnabled :: Bool
#ifdef JAZZ_GHC_PROFILING
compilerProfilingEnabled = True
#else
compilerProfilingEnabled = False
#endif

benchmarkGroupName :: BenchmarkGroup -> Text
benchmarkGroupName group =
  case group of
    SourcePreparationBenchmark -> "source-preparation"
    CompilationBenchmark -> "compilation"
    RuntimeBenchmark -> "runtime"
    WholeProgramBenchmark -> "whole-program"

compilerStageName :: CompilerStage -> Text
compilerStageName compilerStage =
  case compilerStage of
    SourceLoadingStage -> "source-loading"
    LexingStage -> "lexing"
    ParsingStage -> "parsing"
    SourcePreparationStage -> "source-preparation"
    ModuleResolutionStage -> "module-resolution"
    ModuleCompilationStage -> "module-compilation"
    TypeInferenceStage -> "type-inference"
    ValidationStage -> "validation"
    ConstraintSolvingStage -> "constraint-solving"
    CapabilitySolvingStage -> "capability-solving"
    EvaluationStage -> "evaluation"
    HostOperationStage -> "host-operation"
    DiagnosticRenderingStage -> "diagnostic-rendering"

compilerStageMarkerName :: CompilerStageBoundary -> CompilerStage -> Text
compilerStageMarkerName boundary compilerStage =
  "jazz-stage:"
    <> compilerStageName compilerStage
    <> ":"
    <> case boundary of
      CompilerStageBegin -> "begin"
      CompilerStageEnd -> "end"

-- | Bracket a fully evaluated compiler phase action with eventlog markers.
-- Callers own the phase-specific forcing needed before the action returns.
withCompilerStage :: CompilerStage -> IO value -> IO value
#ifdef JAZZ_GHC_PROFILING
withCompilerStage = withCompilerStageMarkers (traceMarkerIO . Text.unpack)
#else
withCompilerStage _ action = action
#endif

-- | Force the phase-specific result before its end marker in profiling builds.
-- Ordinary builds run the original action without the profiling-only forcing
-- cost, preserving the default compiler path.
withCompilerStageResult :: CompilerStage -> (value -> IO ()) -> IO value -> IO value
#ifdef JAZZ_GHC_PROFILING
withCompilerStageResult compilerStage forceResult action =
  withCompilerStage compilerStage $ do
    result <- action
    forceResult result
    pure result
#else
withCompilerStageResult _ _ action = action
#endif

-- | Injectable form used to verify paired markers without reading a binary
-- eventlog in the ordinary test suite.
withCompilerStageMarkers :: (Text -> IO ()) -> CompilerStage -> IO value -> IO value
withCompilerStageMarkers writeMarker compilerStage =
  bracket_
    (writeMarker (compilerStageMarkerName CompilerStageBegin compilerStage))
    (writeMarker (compilerStageMarkerName CompilerStageEnd compilerStage))
