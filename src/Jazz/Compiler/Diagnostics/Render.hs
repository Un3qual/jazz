{-# LANGUAGE OverloadedStrings #-}

-- | Stable human-readable rendering for canonical diagnostics. Compiler
-- phases construct presentation-neutral reports; CLI and test boundaries turn
-- them into text here.
module Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
    renderSourceSpan,
  )
where

import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    DiagnosticContext (..),
    DiagnosticLabel,
    SourceSpan (..),
    diagnosticCode,
    diagnosticContexts,
    diagnosticHelp,
    diagnosticNotes,
    diagnosticPrimaryLabel,
    diagnosticSecondaryLabels,
    diagnosticSeverity,
    diagnosticSummary,
    diagnosticWarningCategory,
    labelMessage,
    labelSpan,
  )
import Jazz.Compiler.Diagnostics.Catalog
  ( DiagnosticSeverity (..),
    diagnosticCodeText,
    warningToken,
  )
import Jazz.Compiler.SourceSpan (sourcePathFilePath)

renderDiagnostic :: Diagnostic -> Text
renderDiagnostic diagnostic =
  {-# SCC "jazz-stage:diagnostic-rendering" #-}
  renderSeverity (diagnosticSeverity diagnostic)
    <> ": "
    <> diagnosticCodeText (diagnosticCode diagnostic)
    <> renderWarningToken diagnostic
    <> renderPrimaryLocation (diagnosticPrimaryLabel diagnostic)
    <> ": "
    <> diagnosticSummary diagnostic
    <> renderDetails diagnostic

renderSourceSpan :: SourceSpan -> Text
renderSourceSpan spanValue =
  renderSourcePath spanValue
    <> Text.pack (show (spanLine spanValue))
    <> ":"
    <> Text.pack (show (spanColumn spanValue))
  where
    renderSourcePath sourceSpan =
      maybe "" ((<> ":") . Text.pack . sourcePathFilePath) (spanSourcePath sourceSpan)

renderSeverity :: DiagnosticSeverity -> Text
renderSeverity severity =
  case severity of
    SeverityWarning -> "warning"
    SeverityError -> "error"

renderWarningToken :: Diagnostic -> Text
renderWarningToken diagnostic =
  case diagnosticWarningCategory diagnostic of
    Nothing -> ""
    Just category -> " [" <> warningToken category <> "]"

renderPrimaryLocation :: Maybe DiagnosticLabel -> Text
renderPrimaryLocation maybeLabel =
  case maybeLabel of
    Nothing -> ""
    Just diagnosticLabel -> " " <> renderSourceSpan (labelSpan diagnosticLabel)

renderDetails :: Diagnostic -> Text
renderDetails diagnostic =
  case details of
    [] -> ""
    _ -> " (" <> Text.intercalate "; " details <> ")"
  where
    details =
      renderPrimaryMessage (diagnosticPrimaryLabel diagnostic)
        <> map renderSecondaryLabel (diagnosticSecondaryLabels diagnostic)
        <> map renderContext (diagnosticContexts diagnostic)
        <> map ("note: " <>) (diagnosticNotes diagnostic)
        <> maybe [] (\helpText -> ["help: " <> helpText]) (diagnosticHelp diagnostic)

renderPrimaryMessage :: Maybe DiagnosticLabel -> [Text]
renderPrimaryMessage maybeLabel =
  case maybeLabel of
    Just diagnosticLabel
      | not (Text.null (labelMessage diagnosticLabel)) -> [labelMessage diagnosticLabel]
    _ -> []

renderSecondaryLabel :: DiagnosticLabel -> Text
renderSecondaryLabel diagnosticLabel =
  let message = labelMessage diagnosticLabel
   in (if Text.null message then "related" else message)
        <> " "
        <> renderSourceSpan (labelSpan diagnosticLabel)

renderContext :: DiagnosticContext -> Text
renderContext context = case context of
  CheckingBinding binding -> "while checking binding '" <> binding <> "'"
  CheckingMethod method -> "while checking method '" <> method <> "'"
  SatisfyingConstraint constraint -> "while satisfying constraint '" <> constraint <> "'"
