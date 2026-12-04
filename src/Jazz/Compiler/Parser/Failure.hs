-- | Syntax failures. Declaration validity and operator diagnostics are owned
-- by surface elaboration and module resolution.
module Jazz.Compiler.Parser.Failure
  ( ParserEncountered (..),
    ParserFailure (..),
    ParserFailureReason (..),
    parserFailure,
    parserFailureAt,
    parserFailureDiagnostic,
  )
where

import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    DiagnosticLabelRole (Here),
    SourceSpan,
    mkSyntaxError,
    setDiagnosticPrimaryLabel,
  )
import Jazz.Compiler.Diagnostics.Syntax (ParserEncountered (..), ParserFailureReason (..), SyntaxErrorCause (ParsedSyntax))

data ParserFailure = ParserFailure
  { parserFailureSpan :: Maybe SourceSpan,
    parserFailureReason :: ParserFailureReason
  }
  deriving (Eq, Show)

parserFailure :: ParserFailureReason -> ParserFailure
parserFailure = ParserFailure Nothing

parserFailureAt :: SourceSpan -> ParserFailureReason -> ParserFailure
parserFailureAt at = ParserFailure (Just at)

parserFailureDiagnostic :: ParserFailure -> Diagnostic
parserFailureDiagnostic failure =
  maybe id (\at -> setDiagnosticPrimaryLabel at Here) (parserFailureSpan failure) $
    mkSyntaxError (ParsedSyntax (parserFailureReason failure))
