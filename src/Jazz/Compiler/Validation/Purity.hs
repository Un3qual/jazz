{-# LANGUAGE DataKinds #-}

-- | Pure marked-reference policy; inference supplies the actual type head.
module Jazz.Compiler.Validation.Purity
  ( UnmarkedDeclaration,
    MarkedUseCheck,
    unmarkedDeclaration,
    isMarkedUse,
    markedUseCheck,
    firstMarkedUseError,
  )
where

import Control.DeepSeq (force)
import Data.IntMap.Strict (IntMap)
import Data.Maybe (isNothing, listToMaybe)
import Data.Text (Text)
import Jazz.Compiler.Diagnostics
  ( DeclarationErrorCause (MarkedCallableReference),
    DeclarationRole,
    Diagnostic,
    DiagnosticLabelRole (MarkedCalleeDeclaration, UnmarkedDeclaration),
    SourceSpan,
    appendDiagnosticSecondaryLabel,
    mkDeclarationDiagnostic,
    setDiagnosticPrimarySpan,
    setDiagnosticSubject,
  )
import Jazz.Compiler.EffectMarker (EffectMarker (Marked))
import Jazz.Compiler.Identity
  ( DeclarationKind (ParameterDeclaration),
    DeclarationSite (..),
    NodeId,
    SelectedOccurrence (..),
    selectedName,
  )
import Jazz.Compiler.Modules.Identity (SourceUnitOwner)
import Jazz.Compiler.Name (ResolvedName, identifierEffectMarker, renderResolvedNameIn)
import Jazz.Compiler.TypeInference.TypeOps (applyHeadSubstitution)
import Jazz.Compiler.TypeInference.Types (ExpressionType)
import Jazz.Compiler.TypeRepresentation (InferenceVariable, SemanticType (..))

type UnmarkedDeclaration = (DeclarationRole, Text, SourceSpan)

-- Nothing denotes a known function; Just retains only an unsolved variable.
type MarkedUseCheck = (Maybe InferenceVariable, Maybe DeclarationSite, Diagnostic)

unmarkedDeclaration :: SourceUnitOwner -> DeclarationRole -> SourceSpan -> ResolvedName -> UnmarkedDeclaration
unmarkedDeclaration owner role at name = force (role, renderResolvedNameIn owner name, at)

isMarkedUse :: SelectedOccurrence -> Bool
isMarkedUse occurrence =
  isNothing (selectedOperatorSpelling occurrence)
    && identifierEffectMarker (selectedName occurrence) == Marked

-- The caller has checked the cheap spelling/context guards before resolving a head.
markedUseCheck ::
  SourceUnitOwner ->
  UnmarkedDeclaration ->
  SourceSpan ->
  SelectedOccurrence ->
  ExpressionType ->
  Maybe MarkedUseCheck
markedUseCheck owner (role, subject, enclosing) at occurrence target = do
  variable <- case target of
    SemanticFunction {} -> Just Nothing
    SemanticVariable pending -> Just (Just pending)
    _ -> Nothing
  let diagnostic =
        setDiagnosticSubject subject $
          setDiagnosticPrimarySpan at $
            appendDiagnosticSecondaryLabel enclosing UnmarkedDeclaration $
              mkDeclarationDiagnostic
                (MarkedCallableReference role subject (renderResolvedNameIn owner (selectedName occurrence)))
      request = force (variable, selectedDeclarationSite occurrence, diagnostic)
  request `seq` pure request

firstMarkedUseError :: Maybe NodeId -> IntMap ExpressionType -> [MarkedUseCheck] -> Maybe Diagnostic
firstMarkedUseError hiddenRoot substitution uses =
  listToMaybe
    [ case previous of
        Just site
          | declarationKind site /= ParameterDeclaration,
            Just (declarationScope site) /= hiddenRoot ->
              appendDiagnosticSecondaryLabel (declarationSpan site) MarkedCalleeDeclaration diagnostic
        _ -> diagnostic
    | (variable, previous, diagnostic) <- uses,
      case variable of
        Nothing -> True
        Just pending -> case applyHeadSubstitution substitution (SemanticVariable pending) of
          SemanticFunction {} -> True
          _ -> False
    ]
