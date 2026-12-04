-- | Collected non-type facts and their read-only completion.
module Jazz.Compiler.Validation
  ( ValidationFacts (..),
    emptyValidationFacts,
    recordPatternCoverageSite,
    firstValidationError,
  )
where

import Control.Applicative ((<|>))
import Data.IntMap.Strict (IntMap)
import Data.Maybe (listToMaybe)
import Jazz.Compiler.Diagnostics (Diagnostic, mkTypeErrorDiagnostic, setDiagnosticPrimarySpan)
import Jazz.Compiler.Diagnostics.Cause (TypeErrorCause (PatternCoverageError))
import Jazz.Compiler.Identity (NodeId)
import Jazz.Compiler.TypeInference.TypeOps (applySubstitution)
import Jazz.Compiler.TypeInference.Types (ExpressionType)
import Jazz.Compiler.Validation.PatternCoverage (PatternCoverageSite (..), analyzePatternCoverage)
import Jazz.Compiler.Validation.Purity (MarkedUseCheck, firstMarkedUseError)

data ValidationFacts = ValidationFacts
  { validationMarkedUses :: [MarkedUseCheck],
    validationCoverageSitesRev :: [PatternCoverageSite]
  }

emptyValidationFacts :: ValidationFacts
emptyValidationFacts = ValidationFacts [] []

recordPatternCoverageSite :: PatternCoverageSite -> ValidationFacts -> ValidationFacts
recordPatternCoverageSite site facts =
  facts {validationCoverageSitesRev = site : validationCoverageSitesRev facts}

firstValidationError :: Maybe NodeId -> IntMap ExpressionType -> ValidationFacts -> Maybe Diagnostic
firstValidationError hiddenRoot substitution facts =
  {-# SCC "jazz-stage:validation" #-}
  firstMarkedUseError hiddenRoot substitution (validationMarkedUses facts) <|> firstCoverageError
  where
    firstCoverageError =
      listToMaybe
        [ setDiagnosticPrimarySpan at (mkTypeErrorDiagnostic (PatternCoverageError failure))
        | site <- validationCoverageSitesRev facts,
          (at, failure) <-
            analyzePatternCoverage
              (patternCoverageSiteConstructorInventory site)
              (applySubstitution substitution (patternCoverageSiteScrutineeType site))
              (patternCoverageSiteSpan site)
              (patternCoverageSiteArms site)
        ]
