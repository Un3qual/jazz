module Jazz.Benchmark.Force
  ( module Jazz.Compiler.Force,
    forceProgramCaseResult,
  )
where

import Control.DeepSeq (rnf)
import Jazz.Compiler.Force
import Jazz.ProgramCorpus.Runner (ProgramCaseResult (..))

forceProgramCaseResult :: ProgramCaseResult -> ()
forceProgramCaseResult result =
  programCaseResultTermination result `seq`
    programCaseResultStdout result `seq`
      forceListWith rnf (programCaseResultDiagnostics result) `seq`
        forceListWith rnf (programCaseResultWarnings result) `seq`
          programCaseResultObservation result `seq`
            ()
