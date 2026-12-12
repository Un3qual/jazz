{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Presentation-neutral diagnostics shared by compiler, runtime, and tooling
-- layers. Raw construction stays private so native errors and configurable
-- warnings cannot be assembled in contradictory states.
module Jazz.Compiler.Diagnostics
  ( Diagnostic,
    DiagnosticLabel,
    DiagnosticLabelRole (..),
    DiagnosticContext (..),
    appendDiagnosticContexts,
    diagnosticContexts,
    diagnosticTypeError,
    mkTypeErrorDiagnostic,
    typeErrorAt,
    mkModuleError,
    mkSyntaxError,
    runtimeDiagnostic,
    runtimeInvariant,
    contextualizeParseError,
    DeclarationErrorCause (..),
    DeclarationRole (..),
    diagnosticDeclarationError,
    mkDeclarationDiagnostic,
    DiagnosticOrigin (..),
    SourceSpan (..),
    pointSpan,
    rangeSpan,
    sourceSpanSortKey,
    sourceSpanStart,
    spanThrough,
    appendDiagnosticNote,
    appendDiagnosticSecondaryLabel,
    diagnosticCode,
    diagnosticHelp,
    diagnosticNotes,
    diagnosticOrigin,
    diagnosticPrimaryLabel,
    diagnosticPrimarySpan,
    diagnosticSecondaryLabels,
    diagnosticSeverity,
    diagnosticSubject,
    diagnosticSummary,
    diagnosticWarningCategory,
    isErrorDiagnostic,
    isRuntimeDiagnostic,
    isWarningDiagnostic,
    labelMessage,
    labelSpan,
    mkErrorDiagnostic,
    promoteDiagnostic,
    qualifyDiagnosticSpans,
    qualifySourceSpan,
    setDiagnosticSecondaryLabels,
    setDiagnosticPrimaryLabel,
    setDiagnosticPrimarySpan,
    setDiagnosticSubject,
    sortWarnings,
  )
where

import Control.DeepSeq (NFData)
import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn)
import Data.Text (Text)
import GHC.Generics (Generic)
import Jazz.Compiler.Diagnostics.Catalog
  ( DiagnosticCode,
    DiagnosticSeverity (..),
    ErrorCode,
    WarningCategory (..),
    errorCode,
    warningCode,
  )
import qualified Jazz.Compiler.Diagnostics.Catalog as Catalog
import Jazz.Compiler.Diagnostics.Cause
  ( DeclarationErrorCause (..),
    DeclarationRole (..),
    DiagnosticType,
    TypeErrorCause (..),
    declarationErrorCode,
    renderDeclarationErrorCause,
    renderTypeErrorCause,
    typeErrorCode,
    typeErrorHelp,
    typeErrorSubject,
  )
import Jazz.Compiler.Diagnostics.Modules (ModuleErrorCause, ParseContext, moduleErrorCode, parseContextCode, renderModuleError, renderParseContext)
import Jazz.Compiler.Diagnostics.Runtime (RuntimeErrorCause (RuntimeInvariant), renderRuntimeError, runtimeErrorCode)
import Jazz.Compiler.Diagnostics.Syntax (SyntaxErrorCause, renderSyntaxError, syntaxErrorCode)
import Jazz.Compiler.SourceSpan
  ( SourcePath,
    SourceSpan (..),
    pointSpan,
    qualifySourceSpan,
    rangeSpan,
    sourceSpanSortKey,
    sourceSpanStart,
    spanThrough,
  )

-- | Broad ownership needed by result filtering without coupling the common
-- report to phase-specific compiler types.
data DiagnosticOrigin
  = CompilationOrigin
  | RuntimeOrigin
  | ToolingOrigin
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- | A source span plus an explanatory role whose wording belongs to diagnostics.
-- Presentation punctuation remains the renderer's responsibility.
data DiagnosticLabel = DiagnosticLabel
  { labelSpan :: SourceSpan,
    labelRole :: DiagnosticLabelRole
  }
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- Named roles keep explanatory label wording out of phase producers. Custom
-- labels support callers supplying opaque text, including raw diagnostic fixtures.
data DiagnosticLabelRole
  = Unlabelled
  | Here
  | DeclaredSignature
  | RecursiveBinding
  | MethodDeclaration
  | MarkedCalleeDeclaration
  | UnmarkedDeclaration
  | Previous
  | WarningSite
  | BindingDeclaration
  | PreviousDeclaration
  | PreviousSignature
  | PreviousImport
  | PreviousExport
  | PreviousOperatorDeclaration
  | OtherNonAssociativeOperator
  | FirstPatternBinding
  | OperatorImport
  | ClosingImportCycle
  | ImportsModule Text
  | CustomLabel Text
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

labelMessage :: DiagnosticLabel -> Text
labelMessage label = case labelRole label of
  Unlabelled -> ""
  Here -> "here"
  DeclaredSignature -> "declared signature"
  RecursiveBinding -> "recursive binding"
  MethodDeclaration -> "method declaration"
  MarkedCalleeDeclaration -> "marked callee declared here"
  UnmarkedDeclaration -> "unmarked declaration"
  Previous -> "previous"
  WarningSite -> "warning emitted here"
  BindingDeclaration -> "binding declared here"
  PreviousDeclaration -> "previous declaration"
  PreviousSignature -> "previous signature"
  PreviousImport -> "previous import"
  PreviousExport -> "previous export"
  PreviousOperatorDeclaration -> "previous operator declaration"
  OtherNonAssociativeOperator -> "other non-associative operator"
  FirstPatternBinding -> "first binding of this name"
  OperatorImport -> "operator imported here"
  ClosingImportCycle -> "this import closes the cycle"
  ImportsModule name -> "imports " <> name
  CustomLabel text -> text

-- | Enclosing operations, ordered from the innermost operation outwards.
data DiagnosticContext
  = CheckingBinding Text
  | CheckingMethod Text
  | SatisfyingConstraint Text
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

data DiagnosticMessage
  = PlainMessage Text
  | DeclarationErrorMessage DeclarationErrorCause
  | TypeErrorMessage (TypeErrorCause DiagnosticType)
  | ModuleErrorMessage ModuleErrorCause
  | SyntaxErrorMessage SyntaxErrorCause
  | RuntimeErrorMessage RuntimeErrorCause
  | ParseErrorMessage ParseContext DiagnosticMessage
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

data Diagnostic = Diagnostic
  { storedSeverity :: DiagnosticSeverity,
    storedCode :: DiagnosticCode,
    storedOrigin :: DiagnosticOrigin,
    diagnosticMessage :: DiagnosticMessage,
    storedContexts :: [DiagnosticContext],
    diagnosticPrimaryLabel :: Maybe DiagnosticLabel,
    diagnosticSecondaryLabels :: [DiagnosticLabel],
    diagnosticSubject :: Maybe Text,
    diagnosticNotes :: [Text],
    diagnosticHelp :: Maybe Text
  }
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- Construction, parse contextualization and warning promotion set the classification.
diagnosticSeverity :: Diagnostic -> DiagnosticSeverity
diagnosticSeverity = storedSeverity

diagnosticCode :: Diagnostic -> DiagnosticCode
diagnosticCode = storedCode

diagnosticOrigin :: Diagnostic -> DiagnosticOrigin
diagnosticOrigin = storedOrigin

diagnosticContexts :: Diagnostic -> [DiagnosticContext]
diagnosticContexts = storedContexts

mkDiagnostic :: DiagnosticSeverity -> DiagnosticCode -> DiagnosticOrigin -> DiagnosticMessage -> Diagnostic
mkDiagnostic severity code origin message =
  Diagnostic
    { storedSeverity = severity,
      storedCode = code,
      storedOrigin = origin,
      diagnosticMessage = message,
      storedContexts = [],
      diagnosticPrimaryLabel = Nothing,
      diagnosticSecondaryLabels = [],
      diagnosticSubject = Nothing,
      diagnosticNotes = [],
      diagnosticHelp = Nothing
    }

mkErrorDiagnostic :: ErrorCode -> DiagnosticOrigin -> Text -> Diagnostic
mkErrorDiagnostic code origin = mkDiagnostic SeverityError (errorCode code) origin . PlainMessage

typeErrorAt :: SourceSpan -> TypeErrorCause DiagnosticType -> Diagnostic
typeErrorAt at = setDiagnosticPrimarySpan at . mkTypeErrorDiagnostic

-- | Keep the cause structured until a consumer asks for its summary.
mkTypeErrorDiagnostic :: TypeErrorCause DiagnosticType -> Diagnostic
mkTypeErrorDiagnostic cause =
  (mkDiagnostic SeverityError (errorCode (typeErrorCode cause)) CompilationOrigin (TypeErrorMessage cause))
    { diagnosticSubject = typeErrorSubject cause,
      diagnosticHelp = typeErrorHelp cause
    }

mkDeclarationDiagnostic :: DeclarationErrorCause -> Diagnostic
mkDeclarationDiagnostic cause =
  mkDiagnostic severity code CompilationOrigin (DeclarationErrorMessage cause)
  where
    (severity, code) = case cause of
      UnusedDeclaration {} -> (SeverityWarning, warningCode UnusedBinding)
      OuterScopeShadowing {} -> (SeverityWarning, warningCode ShadowingOuterScope)
      _ -> (SeverityError, errorCode (declarationErrorCode cause))

diagnosticDeclarationError :: Diagnostic -> Maybe DeclarationErrorCause
diagnosticDeclarationError diagnostic = case underlyingMessage (diagnosticMessage diagnostic) of
  DeclarationErrorMessage cause -> Just cause
  _ -> Nothing

diagnosticTypeError :: Diagnostic -> Maybe (TypeErrorCause DiagnosticType)
diagnosticTypeError diagnostic = case underlyingMessage (diagnosticMessage diagnostic) of
  TypeErrorMessage cause -> Just cause
  _ -> Nothing

diagnosticSummary :: Diagnostic -> Text
diagnosticSummary = renderMessage . diagnosticMessage
  where
    renderMessage message = case message of
      PlainMessage summary -> summary
      TypeErrorMessage cause -> renderTypeErrorCause cause
      DeclarationErrorMessage cause -> renderDeclarationErrorCause cause
      ModuleErrorMessage cause -> renderModuleError cause
      SyntaxErrorMessage cause -> renderSyntaxError cause
      RuntimeErrorMessage cause -> renderRuntimeError cause
      ParseErrorMessage context nested -> renderParseContext context <> renderMessage nested

appendDiagnosticContexts :: [DiagnosticContext] -> Diagnostic -> Diagnostic
appendDiagnosticContexts [] diagnostic = diagnostic
appendDiagnosticContexts contexts diagnostic =
  diagnostic {storedContexts = nubOrd (diagnosticContexts diagnostic <> contexts)}

diagnosticWarningCategory :: Diagnostic -> Maybe WarningCategory
diagnosticWarningCategory = Catalog.diagnosticCodeWarningCategory . diagnosticCode

promoteDiagnostic :: Diagnostic -> Diagnostic
promoteDiagnostic diagnostic =
  case diagnosticWarningCategory diagnostic of
    Nothing -> diagnostic
    Just _ -> diagnostic {storedSeverity = SeverityError}

isWarningDiagnostic :: Diagnostic -> Bool
isWarningDiagnostic diagnostic = diagnosticSeverity diagnostic == SeverityWarning

isErrorDiagnostic :: Diagnostic -> Bool
isErrorDiagnostic diagnostic = diagnosticSeverity diagnostic == SeverityError

isRuntimeDiagnostic :: Diagnostic -> Bool
isRuntimeDiagnostic diagnostic = diagnosticOrigin diagnostic == RuntimeOrigin

setDiagnosticPrimaryLabel :: SourceSpan -> DiagnosticLabelRole -> Diagnostic -> Diagnostic
setDiagnosticPrimaryLabel spanValue message diagnostic =
  diagnostic {diagnosticPrimaryLabel = Just (DiagnosticLabel spanValue message)}

appendDiagnosticSecondaryLabel :: SourceSpan -> DiagnosticLabelRole -> Diagnostic -> Diagnostic
appendDiagnosticSecondaryLabel spanValue message diagnostic =
  diagnostic
    { diagnosticSecondaryLabels =
        diagnosticSecondaryLabels diagnostic <> [DiagnosticLabel spanValue message]
    }

setDiagnosticSecondaryLabels :: [(SourceSpan, DiagnosticLabelRole)] -> Diagnostic -> Diagnostic
setDiagnosticSecondaryLabels labels diagnostic =
  diagnostic {diagnosticSecondaryLabels = map (uncurry DiagnosticLabel) labels}

-- | Set a location when the primary message already supplies its explanation.
setDiagnosticPrimarySpan :: SourceSpan -> Diagnostic -> Diagnostic
setDiagnosticPrimarySpan spanValue = setDiagnosticPrimaryLabel spanValue Unlabelled

diagnosticPrimarySpan :: Diagnostic -> Maybe SourceSpan
diagnosticPrimarySpan = fmap labelSpan . diagnosticPrimaryLabel

setDiagnosticSubject :: Text -> Diagnostic -> Diagnostic
setDiagnosticSubject subject diagnostic =
  diagnostic {diagnosticSubject = Just subject}

appendDiagnosticNote :: Text -> Diagnostic -> Diagnostic
appendDiagnosticNote note diagnostic =
  diagnostic {diagnosticNotes = diagnosticNotes diagnostic <> [note]}

qualifyDiagnosticSpans :: SourcePath -> Diagnostic -> Diagnostic
qualifyDiagnosticSpans sourcePath diagnostic =
  diagnostic
    { diagnosticPrimaryLabel = qualifyLabel <$> diagnosticPrimaryLabel diagnostic,
      diagnosticSecondaryLabels = map qualifyLabel (diagnosticSecondaryLabels diagnostic)
    }
  where
    qualifyLabel diagnosticLabel =
      diagnosticLabel
        { labelSpan = qualifySourceSpan sourcePath (labelSpan diagnosticLabel)
        }

sortWarnings :: [Diagnostic] -> [Diagnostic]
sortWarnings =
  sortOn
    ( \diagnostic ->
        ( sourceSpanSortKey <$> diagnosticPrimarySpan diagnostic,
          diagnosticWarningCategory diagnostic,
          diagnosticSubject diagnostic
        )
    )

mkModuleError :: ModuleErrorCause -> Diagnostic
mkModuleError cause =
  mkDiagnostic SeverityError (errorCode (moduleErrorCode cause)) CompilationOrigin (ModuleErrorMessage cause)

contextualizeParseError :: ParseContext -> Diagnostic -> Diagnostic
contextualizeParseError context diagnostic =
  diagnostic
    { storedCode = errorCode (parseContextCode context),
      diagnosticMessage = ParseErrorMessage context (diagnosticMessage diagnostic)
    }

mkSyntaxError :: SyntaxErrorCause -> Diagnostic
mkSyntaxError cause =
  mkDiagnostic SeverityError (errorCode (syntaxErrorCode cause)) CompilationOrigin (SyntaxErrorMessage cause)

runtimeDiagnostic :: RuntimeErrorCause -> Diagnostic
runtimeDiagnostic cause =
  mkDiagnostic SeverityError (errorCode (runtimeErrorCode cause)) RuntimeOrigin (RuntimeErrorMessage cause)

runtimeInvariant :: Text -> Diagnostic
runtimeInvariant = runtimeDiagnostic . RuntimeInvariant

underlyingMessage :: DiagnosticMessage -> DiagnosticMessage
underlyingMessage (ParseErrorMessage _ message) = underlyingMessage message
underlyingMessage message = message
