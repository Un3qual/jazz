{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Fixities and selected sugar construction used by the normalizing resolver.
module Jazz.Compiler.Modules.Resolver.Syntax
  ( Fixities,
    OperatorOrigin (..),
    VisibleOperator (..),
    initialFixities,
    publishOperator,
    requireOperator,
    checkFixity,
    validateBinder,
    validateDeclarationName,
    validatePlacement,
    validateClass,
    checkDuplicateMethods,
    associateChain,
    capture,
    abstract,
    invalid,
  )
where

import Control.Monad (foldM, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Writer.Strict (censor)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import Jazz.Compiler.AST
import Jazz.Compiler.BuiltinCatalog (builtinType)
import Jazz.Compiler.Diagnostics
import Jazz.Compiler.Diagnostics.Cause (DuplicateKind (..))
import Jazz.Compiler.Diagnostics.Declarations
import Jazz.Compiler.Diagnostics.Syntax (SyntaxErrorCause (..))
import qualified Jazz.Compiler.Diagnostics.Syntax as DiagnosticSyntax
import Jazz.Compiler.Identity
  ( BinderId (..),
    Declaration (..),
    ResolvedBinder (..),
    ResolvedReference (LexicalReference),
  )
import Jazz.Compiler.LexicalScope (withoutCaptureBinders, withoutStrictReferences)
import Jazz.Compiler.Modules.Resolver.NameScope
import Jazz.Compiler.Name
import Jazz.Compiler.Operator

data OperatorOrigin
  = BuiltinOperator
  | PreludeOperator
  | LocalOperator SourceSpan
  | ImportedOperatorOrigin SourceSpan

data VisibleOperator = VisibleOperator OperatorInfo OperatorOrigin

type Fixities = Map QualifiedIdentifier VisibleOperator

operatorKey :: SurfaceName -> QualifiedIdentifier
operatorKey = nameKey

initialFixities :: [OperatorInfo] -> Either Diagnostic Fixities
initialFixities ambient = foldM addPrelude builtins ambient
  where
    key = (\symbol -> QualifiedName (mkOperatorIdentifier symbol) () []) . operatorSymbol
    builtins = Map.fromList [(key info, VisibleOperator info BuiltinOperator) | info <- builtinOperatorInfos]
    addPrelude fixities info = publishOperator PreludeOperator (key info) info fixities

originSpan :: OperatorOrigin -> Maybe SourceSpan
originSpan (LocalOperator at) = Just at
originSpan (ImportedOperatorOrigin at) = Just at
originSpan _ = Nothing

publishOperator :: OperatorOrigin -> QualifiedIdentifier -> OperatorInfo -> Fixities -> Either Diagnostic Fixities
publishOperator origin name info fixities = case Map.lookup name fixities of
  Nothing -> publish
  Just (VisibleOperator _ PreludeOperator) -> publish
  Just (VisibleOperator _ earlier) ->
    Left $
      maybe id (\at -> appendDiagnosticSecondaryLabel at PreviousOperatorDeclaration) (originSpan earlier) $
        invalidDiagnostic
          (fromMaybe (pointSpan 1 1) (originSpan origin))
          (DuplicateOperatorDeclaration (identifierText name))
  where
    publish = pure (Map.insert name (VisibleOperator info origin) fixities)

requireOperator :: Fixities -> Bool -> SurfaceName -> Either Diagnostic VisibleOperator
requireOperator fixities locallyBound symbol = case Map.lookup (operatorKey symbol) fixities of
  Just (VisibleOperator _ PreludeOperator) | locallyBound -> undeclared
  Just selected -> pure selected
  Nothing -> undeclared
  where
    undeclared = invalid (nameLocation symbol) (UndeclaredOperatorUse (identifierText symbol))

-- Resolved operands are associated directly; no unselected chain is built.
data OperatorFrame = OperatorFrame (Expr 'Resolved) SurfaceName OperatorInfo (Expr 'Resolved)

associateChain ::
  SourceSpan ->
  (Expr 'Parsed -> Resolution (Expr 'Resolved)) ->
  (SurfaceName -> Resolution (OperatorInfo, Expr 'Resolved)) ->
  Expr 'Parsed ->
  NonEmpty (SurfaceName, Expr 'Parsed) ->
  Resolution (Expr 'Resolved)
associateChain root resolveOperand resolveOperator first pairs = do
  initial <- resolveOperandExtent first
  (current, pending) <- foldM push (initial, []) pairs
  finish current pending
  where
    push (current, pending) (symbol, operand) = do
      (info, operator) <- resolveOperator symbol
      (left, remaining) <- reduce symbol info current pending
      right <- resolveOperandExtent operand
      pure (right, OperatorFrame left symbol info operator : remaining)
    reduce symbol info current pending@(OperatorFrame left previous top operator : rest)
      | operatorPrecedence top == operatorPrecedence info,
        operatorAssociativity top == AssocNonAssoc || operatorAssociativity info == AssocNonAssoc =
          checkResolution $
            Left $
              appendDiagnosticSecondaryLabel (nameLocation previous) OtherNonAssociativeOperator $
                invalidDiagnostic (nameLocation symbol) NonAssociativeOperatorChain
      | operatorPrecedence top > operatorPrecedence info
          || (operatorPrecedence top == operatorPrecedence info && operatorAssociativity top /= AssocRight) = do
          combined <- binary Nothing operator left current
          reduce symbol info combined rest
      | otherwise = pure (current, pending)
    reduce _ _ current [] = pure (current, [])
    finish current [] = pure (ungroup current)
    finish current (OperatorFrame left _ _ operator : rest) = do
      combined <- binary (if null rest then Just root else Nothing) operator left current
      finish combined rest
    binary chosen operator left right = do
      let at = spanThrough (expressionNode left) (expressionNode right)
      let node = fromMaybe at chosen
      pure (EApply node (EApply node operator (ungroup left)) (ungroup right))
    -- A grouped operand contributes its consumed extent to the enclosing application.
    -- Only association sees this wrapper; the emitted operand keeps its own span.
    resolveOperandExtent source = case source of
      EGrouped at _ ->
        EGrouped (maybe id qualifySourceSpan (spanSourcePath root) at) <$> resolveOperand source
      _ -> resolveOperand source
    ungroup (EGrouped _ operand) = operand
    ungroup operand = operand

-- The supplied expression remains an eager argument evaluated exactly once.
capture ::
  NameResolution ->
  SourceSpan ->
  (Int -> GeneratedNameKind) ->
  Expr 'Resolved ->
  (Expr 'Resolved -> Resolution (Expr 'Resolved)) ->
  Resolution (Expr 'Resolved)
capture context node kind supplied body = do
  closure <- abstract context node kind body
  pure (EApply node closure supplied)

abstract ::
  NameResolution ->
  SourceSpan ->
  (Int -> GeneratedNameKind) ->
  (Expr 'Resolved -> Resolution (Expr 'Resolved)) ->
  Resolution (Expr 'Resolved)
abstract context node kind body = do
  key@(NodeId identity) <- lift freshIdentity
  let owner = nameResolutionSourceOwner context
      binder = BinderId (owner, key)
      name = GeneratedName (kind identity)
      declaration = Declaration (LexicalReference binder) name
      parameter = ResolvedBinder declaration Nothing
      reference = SelectedOccurrence declaration Nothing Nothing
  result <-
    censor
      (withoutStrictReferences . withoutCaptureBinders (Set.singleton binder))
      (body (EVar node reference))
  let resolvedRow = MatchRow node (PVariable node parameter :| []) Nothing result
  pure (EFunction node (binder :| []) mempty (resolvedRow :| []))

validateDeclarationName :: Identifier -> SourceSpan -> Either Diagnostic ()
validateDeclarationName name at =
  when (text `elem` ["True", "False"] || isJust (builtinType text)) $
    invalid at (ReservedBuiltinName text)
  where
    text = identifierText name

validatePlacement :: Bool -> Statement -> Either Diagnostic ()
validatePlacement topLevel statement = case statement of
  (SNominal at (NominalData {})) -> top at DiagnosticSyntax.DataDeclaration
  (SNominal at (NominalClass {})) -> top at DiagnosticSyntax.ClassDeclaration
  (SNominal at (NominalImplementation {})) -> top at DiagnosticSyntax.ImplementationDeclaration
  SOperator at _ _ -> top at DiagnosticSyntax.OperatorDeclaration
  SLet at name _ _ | isOperatorIdentifier name -> top at DiagnosticSyntax.OperatorBinding
  SSignature at name _ | isOperatorIdentifier name -> top at DiagnosticSyntax.OperatorSignature
  _ -> pure ()
  where
    top at description = unless topLevel (invalid at (DeclarationRequiresModuleScope description))

checkDuplicateMethods :: DuplicateKind -> [Method 'Parsed] -> Either Diagnostic ()
checkDuplicateMethods description methods =
  checkDuplicateNames description [(identifierText name, at) | Method at name _ <- methods]

checkFixity :: SourceSpan -> SurfaceName -> SurfaceFixity -> Either Diagnostic OperatorInfo
checkFixity at symbol fixity = do
  unless (isValidUserOperatorSymbol text) (invalid at (InvalidOperatorSymbol text))
  let (info, numericAt, association, range) = case fixity of
        SurfaceTier (value, valueAt) assoc ->
          (declaredOperatorInfoForTier text value, valueAt, assoc, InvalidOperatorTier)
        SurfacePrecedence (value, valueAt) assoc ->
          (declaredOperatorInfoForPrecedence text value, valueAt, assoc, InvalidOperatorPrecedence)
  case info of
    Nothing -> invalid numericAt range
    Just selected -> pure selected {operatorAssociativity = fromMaybe (operatorAssociativity selected) association}
  where
    text = identifierText symbol

invalid :: SourceSpan -> SyntaxErrorCause -> Either Diagnostic a
invalid at = Left . invalidDiagnostic at

invalidDiagnostic :: SourceSpan -> SyntaxErrorCause -> Diagnostic
invalidDiagnostic at = setDiagnosticPrimarySpan at . mkSyntaxError

validateBinder :: Fixities -> Identifier -> SourceSpan -> Either Diagnostic ()
validateBinder fixities name at = do
  validateDeclarationName name at
  validateOperatorBinder fixities name at

validateOperatorBinder :: Fixities -> Identifier -> SourceSpan -> Either Diagnostic ()
validateOperatorBinder fixities name at
  | isOperatorIdentifier name = case Map.lookup (QualifiedName name () []) fixities of
      Nothing -> undeclared
      Just (VisibleOperator _ PreludeOperator) -> undeclared
      Just (VisibleOperator _ (LocalOperator _)) -> pure ()
      Just (VisibleOperator _ BuiltinOperator) ->
        invalid at (BuiltinOperatorBinding (identifierText name))
      Just (VisibleOperator _ origin) ->
        Left $
          maybe id (\importAt -> appendDiagnosticSecondaryLabel importAt OperatorImport) (originSpan origin) $
            invalidDiagnostic at (ImportedOperatorBinding (identifierText name))
  | otherwise = pure ()
  where
    undeclared = invalid at (OperatorBindingBeforeDeclaration (identifierText name))

validateClass :: [ClassMethodSignature 'Parsed] -> [Method 'Parsed] -> Either Diagnostic ()
validateClass signatures defaults = do
  let names = Set.fromList [name | ClassMethodSignature _ name _ <- signatures]
  checkDuplicateMethods DuplicateClassDefault defaults
  mapM_ (checkDefault names) defaults
  where
    checkDefault :: Set.Set Identifier -> Method 'Parsed -> Either Diagnostic ()
    checkDefault names (Method at name _) =
      unless (Set.member name names) $
        invalid at (ClassDefaultWithoutSignature (identifierText name))
