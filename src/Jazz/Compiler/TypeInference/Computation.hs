{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TupleSections #-}

-- | Checking effects, committed relations and located failure construction.
module Jazz.Compiler.TypeInference.Computation
  ( Check,
    Requirement (..),
    Requirements,
    requirementConstraints,
    TypedExpr,
    ExpectedType (..),
    runCheck,
    step,
    get,
    gets,
    put,
    context,
    withContext,
    stepEvidence,
    modifyEvidence,
    modifyValidation,
    withUnmarkedDeclaration,
    recordMarkedUse,
    emit,
    capture,
    checked,
    checkedVariable,
    checkedBinding,
    typeError,
    typeErrorWithOwner,
    mapCheckDiagnostic,
    withDiagnosticSpan,
    withDiagnosticContext,
    mkAmbiguousConstraintError,
    mkInferenceTypeError,
    checkRelation,
    defaultIntegerLiterals,
    mkInvalidExplicitTypeApplicationArgumentError,
    mkInvalidImplTargetError,
    mkInvalidCapabilityDeclarationError,
    mkInvalidSignatureTypeError,
    mkMissingExplicitConstraintImplFactError,
    mkMissingImplMethodBodyError,
    mkUndeclaredSignatureConstraintError,
    mkUnknownConstructorPayloadTypeError,
    mkInvalidConstructorPayloadTypeError,
    floatLiteralDiagnostic,
  )
where

import Control.DeepSeq (deepseq, rnf)
import Control.Monad (forM_)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), mapExceptT, runExceptT, throwE, withExceptT)
import Control.Monad.Trans.Reader (ReaderT, asks, local, runReaderT)
import qualified Control.Monad.Trans.State.Strict as State
import Control.Monad.Trans.Writer.Strict (WriterT (..), mapWriterT, tell)
import Data.Bifunctor (first)
import qualified Data.Map.Strict as Map
import Data.Sequence (Seq)
import Data.Text (Text)
import Jazz.Compiler.AST
  ( Expr,
    FrontendPhase (Resolved),
    Literal (LFloat),
    expressionNode,
  )
import Jazz.Compiler.CheckedSyntax
import Jazz.Compiler.Diagnostics
  ( DeclarationRole,
    Diagnostic,
    DiagnosticContext,
    SourceSpan,
    appendDiagnosticContexts,
    diagnosticPrimarySpan,
    mkTypeErrorDiagnostic,
    setDiagnosticPrimarySpan,
  )
import Jazz.Compiler.Diagnostics.Cause (DiagnosticType, SignaturePayloadFailure, SignatureTypeFailure, TypeErrorCause (..))
import Jazz.Compiler.EffectMarker (EffectMarker (Marked))
import Jazz.Compiler.Identity
import Jazz.Compiler.Modules.Identity (SourceUnitOwner)
import Jazz.Compiler.Name (ResolvedName, identifierEffectMarker, renderResolvedNameIn)
import Jazz.Compiler.SemanticDeclarations (SchemeConstraint (..), nominalName)
import Jazz.Compiler.TypeInference.Evidence (EvidenceHoleId)
import Jazz.Compiler.TypeInference.Solver
  ( defaultableIntegerLiterals,
    diagnosticType,
    resolveTypeHead,
    unifyTypes,
  )
import Jazz.Compiler.TypeInference.State
  ( CheckContext (contextOwner, contextUnmarkedDeclaration),
    CheckState (..),
    EvidenceState,
    SolverState,
  )
import Jazz.Compiler.TypeInference.Types (ExpressionType, TypeSchemeConstraint)
import Jazz.Compiler.TypeRepresentation (InferenceVariable, NumericType (NumericInt64), SemanticType (..))
import Jazz.Compiler.Validation (ValidationFacts (validationMarkedUses))
import qualified Jazz.Compiler.Validation.Purity as Purity

-- Dictionary requests retain the occurrence hole and diagnostic provenance.
data Requirement
  = DictionaryRequirement EvidenceHoleId SourceSpan CapabilityId ExpressionType
  | RecursiveRequirement EvidenceHoleId SourceSpan BinderId

type Requirements = Seq Requirement

requirementConstraints :: Map.Map BinderId [TypeSchemeConstraint] -> Requirement -> [TypeSchemeConstraint]
requirementConstraints _ (DictionaryRequirement _ _ capability target) = [TypeSchemeConstraint capability target]
requirementConstraints recursive (RecursiveRequirement _ _ binder) = Map.findWithDefault [] binder recursive

-- Collect contexts only on failure. Unwinding conses the outermost label
-- last, so runCheck reverses and deduplicates once at the boundary.
type Check =
  ExceptT (Diagnostic, [DiagnosticContext]) (WriterT Requirements (ReaderT CheckContext (State.State CheckState)))

type TypedExpr = (ExpressionType, CheckedExpr)

checked :: Expr 'Resolved -> CheckedForm -> CheckedExpr
checked source = CheckedExpr (expressionNode source)

checkedVariable :: SourceSpan -> SelectedOccurrence -> [EvidenceHoleId] -> CheckedExpr
checkedVariable node occurrence evidence =
  CheckedExpr node (CheckedReference (selectedReference occurrence) evidence)

checkedBinding :: ResolvedBinder -> [Int] -> CheckedExpr -> CheckedBinding
checkedBinding binder incoming body =
  incoming `deepseq`
    CheckedBinding (binderIdentity binder) (declarationName (binderDeclaration binder)) incoming body

runCheck :: CheckContext -> CheckState -> Check a -> Either Diagnostic (a, Requirements, CheckState)
runCheck inputs initial action =
  let ((result, wanted), final) = State.runState (runReaderT (runWriterT (runExceptT action)) inputs) initial
   in case result of
        Left (diagnostic, contexts) ->
          let failure = appendDiagnosticContexts (reverse contexts) diagnostic
           in rnf failure `seq` Left failure
        Right value -> Right (value, wanted, final)

step :: (SolverState -> (a, SolverState)) -> Check a
step update = lift $ lift $ lift $ State.state $ \state ->
  let (value, solver) = update (checkSolver state)
   in (value, state {checkSolver = solver})
{-# INLINE step #-}

get :: Check SolverState
get = gets id
{-# INLINE get #-}

gets :: (SolverState -> a) -> Check a
gets query = lift $ lift $ lift (State.gets (query . checkSolver))
{-# INLINE gets #-}

put :: SolverState -> Check ()
put state = step (const ((), state))
{-# INLINE put #-}

context :: (CheckContext -> a) -> Check a
context = lift . lift . asks
{-# INLINE context #-}

withContext :: (CheckContext -> CheckContext) -> Check a -> Check a
withContext update = mapExceptT (mapWriterT (local update))
{-# INLINE withContext #-}

stepEvidence :: (EvidenceState -> (a, EvidenceState)) -> Check a
stepEvidence update = lift $ lift $ lift $ State.state $ \state ->
  let (value, output) = update (checkEvidence state)
   in (value, state {checkEvidence = output})
{-# INLINE stepEvidence #-}

modifyEvidence :: (EvidenceState -> EvidenceState) -> Check ()
modifyEvidence update = stepEvidence (\output -> ((), update output))
{-# INLINE modifyEvidence #-}

emit :: Requirements -> Check ()
emit = lift . tell
{-# INLINE emit #-}

capture :: Check a -> Check (a, Requirements)
capture action = ExceptT $ WriterT $ do
  (result, wanted) <- runWriterT (runExceptT action)
  pure ((,wanted) <$> result, mempty)
{-# INLINE capture #-}

data ExpectedType = ExpectedType
  { expectedTarget :: ExpressionType,
    expectedMismatch :: ExpressionType -> ExpressionType -> TypeErrorCause ExpressionType
  }

-- Owners complete numeric restrictions after equations and before generalization.
defaultIntegerLiterals :: Int -> (InferenceVariable -> Bool) -> Check ()
defaultIntegerLiterals boundary protected = do
  initial <- get
  forM_ (defaultableIntegerLiterals boundary protected initial) $ \(variable, at) ->
    withDiagnosticSpan at $
      checkRelation Nothing (SemanticVariable variable) (SemanticNumeric NumericInt64)

typeError :: Diagnostic -> Check a
typeError diagnostic = throwE (diagnostic, [])

typeErrorWithOwner :: (SourceUnitOwner -> Diagnostic) -> Check a
typeErrorWithOwner build = context contextOwner >>= typeError . build

mapCheckDiagnostic :: (Diagnostic -> Diagnostic) -> Check a -> Check a
mapCheckDiagnostic update = withExceptT (first update)
{-# INLINE mapCheckDiagnostic #-}

withDiagnosticSpan :: SourceSpan -> Check a -> Check a
withDiagnosticSpan at = mapCheckDiagnostic (ensurePrimarySpan at)
{-# INLINE withDiagnosticSpan #-}

withDiagnosticContext :: DiagnosticContext -> SourceSpan -> Check a -> Check a
withDiagnosticContext label at =
  withExceptT $ \(diagnostic, contexts) -> (ensurePrimarySpan at diagnostic, label : contexts)
{-# INLINE withDiagnosticContext #-}

ensurePrimarySpan :: SourceSpan -> Diagnostic -> Diagnostic
ensurePrimarySpan spanValue diagnostic =
  case diagnosticPrimarySpan diagnostic of
    Just _ -> diagnostic
    Nothing -> setDiagnosticPrimarySpan spanValue diagnostic

mkInferenceTypeError :: SourceUnitOwner -> TypeErrorCause ExpressionType -> Diagnostic
mkInferenceTypeError owner =
  mkTypeErrorDiagnostic . fmap (first (renderResolvedNameIn owner . nominalName))

-- Commit a relation once; diagnostic projection and the reason are failure-only.
checkRelation :: Maybe (TypeErrorCause ExpressionType) -> ExpressionType -> ExpressionType -> Check ()
checkRelation reason left right = do
  state <- get
  case unifyTypes left right state of
    Right unified -> put unified
    Left failure ->
      typeErrorWithOwner $ \owner ->
        mkInferenceTypeError
          owner
          (UnificationError (fmap (fmap (diagnosticType state)) reason) failure)
{-# INLINE checkRelation #-}

floatLiteralDiagnostic :: Literal -> Maybe Diagnostic
floatLiteralDiagnostic literal = case literal of
  LFloat _ (Just limit) target ->
    Just (mkTypeErrorDiagnostic (FractionalLiteralOverflow target limit))
  _ -> Nothing

mkMissingImplMethodBodyError ::
  SourceUnitOwner ->
  CapabilityMethodKey ->
  Diagnostic
mkMissingImplMethodBodyError owner =
  mkTypeErrorDiagnostic . MissingImplMethodBody . renderCapabilityMethodKeyIn owner

mkUndeclaredSignatureConstraintError ::
  SourceUnitOwner ->
  Text ->
  Text ->
  ExpressionType ->
  SourceSpan ->
  Diagnostic
mkUndeclaredSignatureConstraintError owner bindingName constraintName argumentType signatureSpan =
  setDiagnosticPrimarySpan signatureSpan $
    mkInferenceTypeError
      owner
      (UndeclaredSignatureConstraint bindingName constraintName argumentType)

mkUnknownConstructorPayloadTypeError :: SourceUnitOwner -> ResolvedName -> Diagnostic
mkUnknownConstructorPayloadTypeError owner =
  mkTypeErrorDiagnostic . UnknownConstructorPayloadType . renderResolvedNameIn owner

mkInvalidConstructorPayloadTypeError :: SourceUnitOwner -> SignatureTypeFailure -> Diagnostic
mkInvalidConstructorPayloadTypeError owner = mkTypeErrorDiagnostic . InvalidConstructorPayloadType owner

mkMissingExplicitConstraintImplFactError :: SourceUnitOwner -> CapabilityId -> ExpressionType -> Diagnostic
mkMissingExplicitConstraintImplFactError owner capability target =
  mkInferenceTypeError
    owner
    (MissingExplicitConstraintImpl (renderCapabilityIdIn owner capability) target)

mkAmbiguousConstraintError :: SourceUnitOwner -> CapabilityId -> ExpressionType -> Diagnostic
mkAmbiguousConstraintError owner name argumentType =
  mkInferenceTypeError
    owner
    (AmbiguousClassConstraint (renderCapabilityIdIn owner name) argumentType)

mkInvalidSignatureTypeError ::
  SourceUnitOwner ->
  Text ->
  SourceSpan ->
  SignaturePayloadFailure ->
  Diagnostic
mkInvalidSignatureTypeError owner symbol at failure =
  setDiagnosticPrimarySpan at (mkTypeErrorDiagnostic (InvalidSignature symbol owner failure))

mkInvalidExplicitTypeApplicationArgumentError ::
  SourceUnitOwner -> SourceSpan -> SignatureTypeFailure -> Diagnostic
mkInvalidExplicitTypeApplicationArgumentError owner at failure =
  setDiagnosticPrimarySpan at (mkTypeErrorDiagnostic (InvalidExplicitTypeArgument owner failure))

mkInvalidImplTargetError :: SourceUnitOwner -> SourceSpan -> SignatureTypeFailure -> Diagnostic
mkInvalidImplTargetError owner at failure =
  setDiagnosticPrimarySpan at (mkTypeErrorDiagnostic (InvalidImplTarget owner failure))

mkInvalidCapabilityDeclarationError :: SourceSpan -> TypeErrorCause DiagnosticType -> Diagnostic
mkInvalidCapabilityDeclarationError at = setDiagnosticPrimarySpan at . mkTypeErrorDiagnostic

-- Collection uses the existing walk; validation policy does not own Check effects.
modifyValidation :: (ValidationFacts -> ValidationFacts) -> Check ()
modifyValidation update = lift $ lift $ lift $ State.modify $ \state ->
  state {checkValidation = update (checkValidation state)}
{-# INLINE modifyValidation #-}

withUnmarkedDeclaration :: DeclarationRole -> SourceSpan -> ResolvedName -> Check a -> Check a
withUnmarkedDeclaration role node name action
  | identifierEffectMarker name == Marked = action
  | otherwise = do
      inputs <- context id
      case contextUnmarkedDeclaration inputs of
        Just _ -> action
        Nothing ->
          let enclosing = Purity.unmarkedDeclaration (contextOwner inputs) role node name
           in enclosing `seq`
                withContext (\current -> current {contextUnmarkedDeclaration = Just enclosing}) action

recordMarkedUse :: SourceSpan -> SelectedOccurrence -> ExpressionType -> Check ()
recordMarkedUse node occurrence target
  | not (Purity.isMarkedUse occurrence) = pure ()
  | otherwise = do
      inputs <- context id
      case contextUnmarkedDeclaration inputs of
        Nothing -> pure ()
        Just declaration -> do
          state <- get
          case Purity.markedUseCheck
            (contextOwner inputs)
            declaration
            node
            occurrence
            (resolveTypeHead state target) of
            Nothing -> pure ()
            Just request ->
              request `seq`
                modifyValidation (\facts -> facts {validationMarkedUses = request : validationMarkedUses facts})
