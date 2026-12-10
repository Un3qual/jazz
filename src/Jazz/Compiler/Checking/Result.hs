{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

-- | The verdict of required semantic checks, with an accepted artifact.
--
-- This module is deliberately a leaf-level owner for the result record so
-- consumers that only inspect checking results do not depend on the checking
-- orchestration module.
module Jazz.Compiler.Checking.Result
  ( CheckResult (..),
    checkDiagnostics,
  )
where

import Control.DeepSeq (NFData)
import GHC.Generics (Generic)
import Jazz.Compiler.Diagnostics (Diagnostic)

-- | Rejection has no artifact; both results own finished diagnostics.
data CheckResult artifact
  = CheckRejected [Diagnostic]
  | CheckComplete [Diagnostic] artifact
  deriving stock (Eq, Functor, Generic, Show)
  deriving anyclass (NFData)

checkDiagnostics :: CheckResult artifact -> [Diagnostic]
checkDiagnostics (CheckRejected diagnostics) = diagnostics
checkDiagnostics (CheckComplete diagnostics _) = diagnostics
