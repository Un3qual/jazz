{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Jazz.ProgramCorpus.Runner
  ( ProgramCaseResult (..),
    loadProgramCaseEntrySource,
    prepareProgramCase,
    programCaseBudgetViolations,
    programCaseResolutionConfig,
    runProgramCase,
    runProgramCaseObserved,
  )
where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Word (Word64)
import Jazz.Compiler.BundledPrelude (LibraryImplementations, bundledPreludeSourceFor, defaultLibraryImplementations, selectBundledLibrarySource)
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    DiagnosticOrigin (ToolingOrigin),
    mkErrorDiagnostic,
  )
import Jazz.Compiler.Diagnostics.Catalog (ErrorCode (E5004))
import Jazz.Compiler.Diagnostics.Warnings (defaultWarningSettings)
import Jazz.Compiler.Driver
  ( CompilerOptions (..),
    PreludeSource (PreludeBundled),
    RunResult,
    buildModuleProgram,
    defaultCompilerOptions,
    runCompileErrors,
    runModuleGraph,
    runOutput,
    runRuntimeErrors,
    runRuntimeObservation,
    runWarnings,
  )
import Jazz.Compiler.Modules.Compiler (BuildResult)
import Jazz.Compiler.Modules.Resolver (ModuleResolutionConfig (..))
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.Runtime.Observation
  ( RuntimeObservationReport (..),
    RuntimeObservationRequest,
    RuntimeStatistics (..),
  )
import Jazz.Compiler.SourceRead (SourceRead (..), readSourceFile)
import Jazz.ProgramCorpus.Types
  ( ProgramBudgetMetric (..),
    ProgramBudgetViolation (..),
    ProgramBudgets (..),
    ProgramCase (..),
    ProgramTermination (..),
  )
import System.FilePath ((</>))

data ProgramCaseResult = ProgramCaseResult
  { programCaseResultTermination :: ProgramTermination,
    programCaseResultStdout :: Text,
    programCaseResultDiagnostics :: [Diagnostic],
    programCaseResultWarnings :: [Diagnostic],
    programCaseResultObservation :: Maybe RuntimeObservationReport
  }
  deriving (Eq, Show)

runProgramCase :: LibraryImplementations -> RuntimeObservationRequest -> ProgramCase -> IO ProgramCaseResult
runProgramCase implementation observationRequest programCase = do
  runResult <-
    runModuleGraph
      defaultCompilerOptions
        { compilerPrelude = PreludeBundled (bundledPreludeSourceFor implementation),
          compilerObservation = observationRequest
        }
      disabledRuntimeHost
      (programCaseResolutionConfig programCase)
      (programCaseEntryModulePath programCase)
      (fmap (selectBundledLibrarySource implementation) . readSourceFile)
  pure (caseResult runResult)

runProgramCaseObserved :: RuntimeObservationRequest -> ProgramCase -> IO ProgramCaseResult
runProgramCaseObserved observationRequest =
  runProgramCase defaultLibraryImplementations observationRequest

programCaseBudgetViolations :: ProgramCase -> RuntimeObservationReport -> [ProgramBudgetViolation]
programCaseBudgetViolations programCase report =
  [ budgetViolation metric limit actual
  | (metric, limit) <- programBudgetLimits (programCaseBudgets programCase),
    let actual = runtimeMetricValue metric (runtimeObservationStatistics report),
    actual > limit
  ]
  where
    budgetViolation metric limit actual =
      ProgramBudgetViolation
        { programBudgetViolationCase = programCaseIdentifier programCase,
          programBudgetViolationMetric = metric,
          programBudgetViolationLimit = limit,
          programBudgetViolationActual = actual,
          programBudgetViolationPercentageIncrease = percentageIncrease limit actual
        }

loadProgramCaseEntrySource :: ProgramCase -> IO (Either Diagnostic Text)
loadProgramCaseEntrySource programCase = do
  let sourcePath = programCaseEntrySource programCase
  readResult <- readSourceFile sourcePath
  pure $ case readResult of
    SourceLoaded source -> Right source
    SourceMissing -> Left (failure "file does not exist")
    SourceReadFailed reason -> Left (failure reason)
  where
    failure reason =
      mkErrorDiagnostic
        E5004
        ToolingOrigin
        ( "could not read corpus entry source for case '"
            <> programCaseIdentifier programCase
            <> "' at '"
            <> Text.pack (programCaseEntrySource programCase)
            <> "': "
            <> reason
        )

prepareProgramCase :: LibraryImplementations -> ProgramCase -> IO BuildResult
prepareProgramCase implementation programCase =
  buildModuleProgram
    defaultWarningSettings
    (PreludeBundled (bundledPreludeSourceFor implementation))
    (programCaseResolutionConfig programCase)
    (programCaseEntryModulePath programCase)
    (fmap (selectBundledLibrarySource implementation) . readSourceFile)

programCaseResolutionConfig :: ProgramCase -> ModuleResolutionConfig
programCaseResolutionConfig programCase =
  ModuleResolutionConfig
    { moduleRoots =
        [ programCaseModuleRoot programCase,
          programCasePackageRoot programCase </> "jazz" </> "stdlib"
        ],
      moduleExtension = ".jz"
    }

caseResult :: RunResult -> ProgramCaseResult
caseResult result
  | not (null (runCompileErrors result)) =
      ProgramCaseResult
        { programCaseResultTermination = CompileFailedProgram,
          programCaseResultStdout = "",
          programCaseResultDiagnostics = runCompileErrors result,
          programCaseResultWarnings = runWarnings result,
          programCaseResultObservation = runRuntimeObservation result
        }
  | not (null (runRuntimeErrors result)) =
      ProgramCaseResult
        { programCaseResultTermination = RuntimeFailedProgram,
          programCaseResultStdout = "",
          programCaseResultDiagnostics = runRuntimeErrors result,
          programCaseResultWarnings = runWarnings result,
          programCaseResultObservation = runRuntimeObservation result
        }
  | otherwise =
      ProgramCaseResult
        { programCaseResultTermination = SuccessfulProgram,
          programCaseResultStdout = maybe "" (<> "\n") (runOutput result),
          programCaseResultDiagnostics = [],
          programCaseResultWarnings = runWarnings result,
          programCaseResultObservation = runRuntimeObservation result
        }

programBudgetLimits :: ProgramBudgets -> [(ProgramBudgetMetric, Word64)]
programBudgetLimits budgets =
  [ (EvaluatorTransitionsBudget, programBudgetSteps budgets),
    (ApplicationsBudget, programBudgetApplications budgets),
    (MaximumContinuationDepthBudget, programBudgetMaxContinuationDepth budgets)
  ]
    <> Map.toAscList
      ( foldr
          Map.delete
          (programBudgetOptionalLimits budgets)
          [EvaluatorTransitionsBudget, ApplicationsBudget, MaximumContinuationDepthBudget]
      )

runtimeMetricValue :: ProgramBudgetMetric -> RuntimeStatistics -> Word64
runtimeMetricValue metric statistics =
  case metric of
    EvaluatorTransitionsBudget -> runtimeEvaluatorTransitions statistics
    ApplicationsBudget -> runtimeApplications statistics
    MaximumContinuationDepthBudget -> runtimeMaximumContinuationDepth statistics
    ForcedValuesBudget -> runtimeForcedValues statistics
    ClosureApplicationsBudget -> runtimeClosureApplications statistics
    BuiltinApplicationsBudget -> runtimeBuiltinApplications statistics
    ConstructorApplicationsBudget -> runtimeConstructorApplications statistics
    MethodApplicationsBudget -> runtimeMethodApplications statistics
    ClosuresCreatedBudget -> runtimeClosuresCreated statistics
    BindingsCapturedBudget -> runtimeBindingsCaptured statistics
    MaximumCaptureWidthBudget -> runtimeMaximumCaptureWidth statistics
    ListCellsConstructedBudget -> runtimeListCellsConstructed statistics
    TuplesConstructedBudget -> runtimeTuplesConstructed statistics
    SaturatedAdtValuesConstructedBudget -> runtimeSaturatedAdtValuesConstructed statistics
    PatternAttemptsBudget -> runtimePatternAttempts statistics
    PatternMatchesBudget -> runtimePatternMatches statistics
    PatternBindingsBudget -> runtimePatternBindings statistics
    BuiltinCallsBudget -> runtimeBuiltinCalls statistics
    HostOperationsBudget -> runtimeHostOperations statistics
    DeferredCacheHitsBudget -> runtimeDeferredCacheHits statistics
    DeferredCacheMissesBudget -> runtimeDeferredCacheMisses statistics
    DeferredCacheRecursiveEvaluationsBudget -> runtimeDeferredCacheRecursiveEvaluations statistics

percentageIncrease :: Word64 -> Word64 -> Maybe Rational
percentageIncrease limit actual
  | limit == 0 = Nothing
  | otherwise =
      Just
        ( fromIntegral (actual - limit)
            * 100
            / fromIntegral limit
        )
