{-# LANGUAGE DataKinds #-}

module Jazz.Compiler.TypeInference.Pattern
  ( PatternBindings,
    PatternProduct,
    inferPatterns,
    extendTypeEnvWithPatternBindings,
  )
where

import Control.Monad (zipWithM)
import Control.Monad.Trans.Class (lift)
import qualified Control.Monad.Trans.State.Strict as PatternState
import Data.Bifunctor (bimap, first)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Tuple (swap)
import Jazz.Compiler.AST
  ( FrontendPhase (Resolved),
    Pattern (..),
    patternNode,
  )
import Jazz.Compiler.CheckedSyntax
import Jazz.Compiler.Diagnostics (mkTypeErrorDiagnostic)
import Jazz.Compiler.Diagnostics.Cause (TypeErrorCause (..))
import Jazz.Compiler.Identity
  ( BinderId,
    Declaration (..),
    ResolvedBinder (..),
    binderIdentity,
  )
import Jazz.Compiler.Invariant (invariantFailure)
import Jazz.Compiler.Literal (patternLiteralValue)
import Jazz.Compiler.MatchPattern (MatchPattern (..))
import Jazz.Compiler.Name (renderName, renderResolvedNameIn)
import Jazz.Compiler.SemanticDeclarations
  ( SemanticBinding (..),
    monomorphicScheme,
  )
import Jazz.Compiler.TypeInference.Computation
import Jazz.Compiler.TypeInference.Schemes (instantiateConstructorBinding)
import Jazz.Compiler.TypeInference.Solver
  ( freshTypeVar,
    freshTypeVars,
    literalExpressionType,
    resolveType,
    resolveTypeHead,
  )
import Jazz.Compiler.TypeInference.State
  ( CheckContext (contextOwner),
  )
import Jazz.Compiler.TypeInference.Types
  ( ExpressionType,
    TypeEnv,
    insertResolvedTypeBinding,
  )
import Jazz.Compiler.TypeRepresentation
  ( SemanticType (..),
  )
import Jazz.Compiler.Validation.PatternCoverage.Pattern
  ( CoverageConstructor (..),
    CoveragePattern (..),
    NominalConstructor (..),
    coverageList,
    coverageLiteral,
  )

type PatternBindings = Map BinderId (ResolvedBinder, ExpressionType)

type PatternProduct = (CheckedPattern, CoveragePattern)

extendTypeEnvWithPatternBindings :: PatternBindings -> TypeEnv -> TypeEnv
extendTypeEnvWithPatternBindings bindings env =
  Map.foldl'
    ( \extended (binder, target) ->
        insertResolvedTypeBinding
          binder
          (SchemeTypeBinding (monomorphicScheme target))
          extended
    )
    env
    bindings

checkedPatternShape ::
  ([CheckedPattern] -> CheckedPattern) ->
  ([CoveragePattern] -> CoveragePattern) ->
  [PatternProduct] ->
  PatternProduct
checkedPatternShape syntax coverage = bimap syntax coverage . unzip

type PatternCheck = PatternState.StateT PatternBindings Check

inferPatterns :: TypeEnv -> [ExpressionType] -> [Pattern 'Resolved] -> Check (PatternBindings, [PatternProduct])
inferPatterns env arguments patterns =
  swap <$> PatternState.runStateT (zipWithM (inferPatternType env) arguments patterns) Map.empty

inferPatternType :: TypeEnv -> ExpressionType -> Pattern 'Resolved -> PatternCheck PatternProduct
inferPatternType env target pattern =
  PatternState.mapStateT
    (withDiagnosticSpan (patternNode pattern))
    (inferPatternShape env target pattern)

inferPatternShape :: TypeEnv -> ExpressionType -> Pattern 'Resolved -> PatternCheck PatternProduct
inferPatternShape env scrutineeType pattern = case pattern of
  PVariable _ binder -> do
    bindPattern scrutineeType binder
    pure (Bind (binderIdentity binder), CoverageWildcard)
  PWildcard _ -> pure (Ignore, CoverageWildcard)
  PLiteral _ literal -> lift $ do
    literalType <- step (literalExpressionType spanValue (patternLiteralValue literal))
    checkRelation (Just (PatternTypeMismatch literalType scrutineeType)) scrutineeType literalType
    pure (MatchLiteral literal, coverageLiteral literal)
  PConstructor _ selected patterns ->
    let name = declarationName selected
     in shaped
          (MatchConstructor name)
          (CoverageConstructor (CoverageData (NominalConstructor name True)))
          $ do
            arguments <- lift (constructorPatternArguments env scrutineeType selected (length patterns))
            zipWithM (inferPatternType env) arguments patterns
  PList _ patterns -> shaped MatchList coverageList $ do
    element <- lift (listPatternElement scrutineeType)
    traverse (inferPatternType env element) patterns
  PConsList _ headPattern tailPattern -> do
    element <- lift (listPatternElement scrutineeType)
    (headTree, headCoverage) <- inferPatternType env element headPattern
    (tailTree, tailCoverage) <- inferPatternType env (SemanticList element) tailPattern
    pure (MatchCons headTree tailTree, CoverageConstructor CoverageListCons [headCoverage, tailCoverage])
  PTuple _ patterns ->
    shaped
      MatchTuple
      (CoverageConstructor (if null patterns then CoverageUnit else CoverageTuple (length patterns)))
      $ do
        arguments <- lift (tuplePatternElements scrutineeType (length patterns))
        zipWithM (inferPatternType env) arguments patterns
  PAs _ binder nested -> do
    tree <- inferPatternType env scrutineeType nested
    bindPattern scrutineeType binder
    pure (first (BindAs (binderIdentity binder)) tree)
  POr _ [] -> lift (typeError (mkTypeErrorDiagnostic EmptyOrPattern))
  POr _ alternatives ->
    shaped Alternatives CoverageOr (traverse (inferPatternType env scrutineeType) alternatives)
  where
    spanValue = patternNode pattern
    shaped syntax coverage = fmap (checkedPatternShape syntax coverage)

-- Each resolved binder has one slot for the whole row. Alternative occurrences
-- constrain that slot; they never build another binding environment to merge.
bindPattern :: ExpressionType -> ResolvedBinder -> PatternCheck ()
bindPattern target binder = do
  let identity = binderIdentity binder
      name = declarationName (binderDeclaration binder)
  previous <- PatternState.gets (Map.lookup identity)
  case previous of
    Nothing -> do
      state <- lift get
      PatternState.modify' (Map.insert identity (binder, resolveType state target))
    Just (_, priorType) ->
      lift (checkRelation (Just (OrPatternBinderTypeMismatch (renderName name) priorType target)) priorType target)

constructorPatternArguments ::
  TypeEnv -> ExpressionType -> Declaration -> Int -> Check [ExpressionType]
constructorPatternArguments env scrutineeType declaration arity = do
  owner <- context contextOwner
  let nameText = renderResolvedNameIn owner (declarationName declaration)
  case Map.lookup (declarationReference declaration) env of
    Just (ConstructorTypeBinding definition) -> do
      (arguments, result) <- step (instantiateConstructorBinding definition)
      if length arguments /= arity
        then typeError (mkTypeErrorDiagnostic (ConstructorPatternArityMismatch nameText (length arguments) arity))
        else do
          checkRelation (Just (PatternTypeMismatch result scrutineeType)) scrutineeType result
          pure arguments
    _ -> invariantFailure "resolved constructor missing from type environment"

listPatternElement :: ExpressionType -> Check ExpressionType
listPatternElement scrutineeType = do
  state <- get
  case resolveTypeHead state scrutineeType of
    SemanticList element -> pure element
    _ -> do
      element <- step freshTypeVar
      checkRelation (Just (ListPatternTypeMismatch scrutineeType)) scrutineeType (SemanticList element)
      pure element

tuplePatternElements :: ExpressionType -> Int -> Check [ExpressionType]
tuplePatternElements scrutineeType arity = do
  state <- get
  case resolveTypeHead state scrutineeType of
    SemanticTuple elements
      | length elements == arity -> pure elements
      | otherwise -> typeError (mkTypeErrorDiagnostic (TuplePatternArityMismatch arity (length elements)))
    resolved -> do
      elements <- step (freshTypeVars arity)
      checkRelation (Just (TuplePatternTypeMismatch resolved)) scrutineeType (SemanticTuple elements)
      pure elements
