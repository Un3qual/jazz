{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | First-order type unification and solver-state constraints.
module Jazz.Compiler.TypeInference.Solver
  ( applySubstitution,
    dereferenceType,
    diagnosticType,
    freshTypeVar,
    freshTypeVars,
    freshTypeVariable,
    freshTypeVariableOfKind,
    freshSchemeVariable,
    literalExpressionType,
    integerLiteralRangeFor,
    defaultableIntegerLiterals,
    recordIntegerLiteral,
    resolveType,
    resolveTypeHead,
    resolvedVariableFreeVariables,
    unifyTypes,
    variableIsOuter,
    variableKind,
  )
where

import Control.DeepSeq (deepseq)
import Control.Monad (foldM, replicateM, when)
import qualified Control.Monad.Trans.State.Strict as State
import qualified Data.Foldable as Foldable
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.Void (Void)
import Jazz.Compiler.BuiltinCatalog
  ( numericTypeIntegerBounds,
  )
import Jazz.Compiler.Diagnostics (SourceSpan)
import Jazz.Compiler.Diagnostics.Cause (UnificationFailure (..))
import Jazz.Compiler.Literal (Literal (..))
import Jazz.Compiler.SemanticDeclarations
  ( IntegerLiteralRange (..),
    SchemeBinder (..),
    nominalKind,
  )
import Jazz.Compiler.TypeInference.State (SolverState (..))
import Jazz.Compiler.TypeInference.TypeOps (applyHeadSubstitution, applySubstitution)
import Jazz.Compiler.TypeInference.Types
  ( ExpressionType,
  )
import Jazz.Compiler.TypeRepresentation
  ( InferenceVariable,
    Kind (..),
    NumericType (..),
    SemanticType (..),
    substituteSemanticVariables,
  )

-- Allocation order supplies initial levels for free. Store only lowering caused
-- by unification; component boundaries are saved allocation cursors.
variableLevel :: SolverState -> InferenceVariable -> Int
variableLevel state variable =
  IntMap.findWithDefault
    (fromEnum variable)
    (fromEnum variable)
    (solverVariableLevels state)

variableIsOuter :: Int -> SolverState -> InferenceVariable -> Bool
variableIsOuter boundary state variable = variableLevel state variable < boundary

freshTypeVar :: SolverState -> (ExpressionType, SolverState)
freshTypeVar state =
  let (_, expressionType, nextState) = freshTypeVariable state
   in (expressionType, nextState)

freshTypeVars :: Int -> SolverState -> ([ExpressionType], SolverState)
freshTypeVars count = State.runState (replicateM count (State.state freshTypeVar))

freshTypeVariable :: SolverState -> (InferenceVariable, ExpressionType, SolverState)
freshTypeVariable = freshTypeVariableOfKind TypeKind

freshSchemeVariable :: SchemeBinder variable -> SolverState -> (InferenceVariable, SolverState)
freshSchemeVariable binder state =
  let (variable, _, allocated) = freshTypeVariableOfKind (schemeBinderKind binder) state
   in (variable, allocated)

freshTypeVariableOfKind :: Kind Void -> SolverState -> (InferenceVariable, ExpressionType, SolverState)
freshTypeVariableOfKind kind state =
  let !nextVar = solverNextTypeVar state
   in ( nextVar,
        SemanticVariable nextVar,
        state
          { solverNextTypeVar = nextVar + 1,
            solverVariableKinds = case kind of
              TypeKind -> solverVariableKinds state
              _ -> IntMap.insert (fromEnum nextVar) kind (solverVariableKinds state)
          }
      )

-- Value types dominate inference, so only higher kinds need entries.
variableKind :: SolverState -> InferenceVariable -> Kind Void
variableKind state variable = IntMap.findWithDefault TypeKind (fromEnum variable) (solverVariableKinds state)

-- Declaration elaboration checks application arguments. Substitutions must
-- preserve their kinds, so only the residual kind of the head is needed here.
resolvedTypeKind :: SolverState -> ExpressionType -> Maybe (Kind Void)
resolvedTypeKind state expression = case expression of
  SemanticVariable variable -> Just (variableKind state variable)
  SemanticNamedConstructor nominal -> Just (nominalKind nominal)
  SemanticListConstructor -> Just (FunctionKind TypeKind TypeKind)
  SemanticApplication constructor _ -> case resolvedTypeKind state constructor of
    Just (FunctionKind _ result) -> Just result
    _ -> Nothing
  _ -> Just TypeKind

freshIntegerLiteralType :: SourceSpan -> Integer -> SolverState -> (ExpressionType, SolverState)
freshIntegerLiteralType at value state =
  let (variable, literalType, allocated) = freshTypeVariable state
   in (literalType, recordIntegerLiteral at variable value allocated)

literalExpressionType :: SourceSpan -> Literal -> SolverState -> (ExpressionType, SolverState)
literalExpressionType at literal state =
  case literal of
    LInt value -> freshIntegerLiteralType at value state
    LFloat _ _ targetType -> (SemanticNumeric targetType, state)
    LBool _ -> (SemanticBool, state)
    LChar _ -> (SemanticChar, state)
    LText _ -> (SemanticText, state)

integerLiteralRangeFor :: SolverState -> InferenceVariable -> Maybe IntegerLiteralRange
integerLiteralRangeFor state variable = IntMap.lookup (fromEnum variable) (solverLiteralRanges state)

-- Only unsolved numeric representatives survive in this table. Allocation IDs
-- narrow the candidates; levels and the caller's protected result choose ownership.
defaultableIntegerLiterals :: Int -> (InferenceVariable -> Bool) -> SolverState -> [(InferenceVariable, SourceSpan)]
defaultableIntegerLiterals boundary protected state =
  [ (variable, defaultLiteralSpan literalRange)
  | (index, literalRange) <- IntMap.toAscList (snd (IntMap.split (boundary - 1) (solverLiteralRanges state))),
    let variable = toEnum index,
    not (variableIsOuter boundary state variable || protected variable),
    IntSet.notMember index (solverRigidTypeVars state)
  ]

defaultLiteralSpan :: IntegerLiteralRange -> SourceSpan
defaultLiteralSpan (IntegerLiteralRange lower lowerAt upper upperAt)
  | lower < toInteger (minBound :: Int64) = lowerAt
  | upper > toInteger (maxBound :: Int64) = upperAt
  | otherwise = lowerAt

resolveType :: SolverState -> ExpressionType -> ExpressionType
resolveType state = applySubstitution (solverSubstitution state)

-- Resolve variable/application heads while leaving arguments and fields untouched.
resolveTypeHead :: SolverState -> ExpressionType -> ExpressionType
resolveTypeHead state = applyHeadSubstitution (solverSubstitution state)

-- | Follow solved links directly into a summary, without rebuilding types.
resolvedVariableFreeVariables :: SolverState -> InferenceVariable -> IntSet.IntSet
resolvedVariableFreeVariables state variable =
  maybe
    (IntSet.singleton (fromEnum variable))
    (foldMap (resolvedVariableFreeVariables state))
    (IntMap.lookup (fromEnum variable) (solverSubstitution state))

unifyTypes :: ExpressionType -> ExpressionType -> SolverState -> Either (UnificationFailure ExpressionType) SolverState
unifyTypes leftType rightType state =
  {-# SCC "jazz-stage:constraint-solving" #-}
  let (resolvedLeft, stateAfterLeft) = dereferenceType state leftType
      (resolvedRight, stateAfterDereference) = dereferenceType stateAfterLeft rightType
   in case (resolvedLeft, resolvedRight) of
        (SemanticNumeric leftNumericType, SemanticNumeric rightNumericType)
          | leftNumericType == rightNumericType -> Right stateAfterDereference
        (SemanticBool, SemanticBool) -> Right stateAfterDereference
        (SemanticChar, SemanticChar) -> Right stateAfterDereference
        (SemanticText, SemanticText) -> Right stateAfterDereference
        (SemanticNamedConstructor leftName, SemanticNamedConstructor rightName)
          | leftName == rightName -> Right stateAfterDereference
        (SemanticListConstructor, SemanticListConstructor) -> Right stateAfterDereference
        (SemanticApplication leftHead leftArgument, SemanticApplication rightHead rightArgument) ->
          do
            afterHead <- unifyTypes leftHead rightHead stateAfterDereference
            unifyTypes leftArgument rightArgument afterHead
        (SemanticTuple leftElementTypes, SemanticTuple rightElementTypes) ->
          if length leftElementTypes == length rightElementTypes
            then
              foldM
                (\current (left, right) -> unifyTypes left right current)
                stateAfterDereference
                (zip leftElementTypes rightElementTypes)
            else mismatch stateAfterDereference resolvedLeft resolvedRight
        ( SemanticFunction leftInputType leftOutputType,
          SemanticFunction rightInputType rightOutputType
          ) -> do
            stateAfterInput <- unifyTypes leftInputType rightInputType stateAfterDereference
            unifyTypes leftOutputType rightOutputType stateAfterInput
        (SemanticVariable leftVar, SemanticVariable rightVar)
          | leftVar == rightVar ->
              Right stateAfterDereference
          | IntSet.member (fromEnum leftVar) rigidVariables,
            IntSet.member (fromEnum rightVar) rigidVariables ->
              rigidFailure resolvedLeft resolvedRight
          | IntSet.member (fromEnum leftVar) rigidVariables ->
              bindFlexibleTypeVar rightVar resolvedLeft stateAfterDereference
          | IntSet.member (fromEnum rightVar) rigidVariables ->
              bindFlexibleTypeVar leftVar resolvedRight stateAfterDereference
          | variableLevel stateAfterDereference leftVar <= variableLevel stateAfterDereference rightVar ->
              bindFlexibleTypeVar rightVar resolvedLeft stateAfterDereference
        (SemanticVariable leftVar, _)
          | IntSet.member (fromEnum leftVar) rigidVariables -> rigidFailure resolvedLeft resolvedRight
          | otherwise -> bindFlexibleTypeVar leftVar resolvedRight stateAfterDereference
        (_, SemanticVariable rightVar)
          | IntSet.member (fromEnum rightVar) rigidVariables -> rigidFailure resolvedRight resolvedLeft
          | otherwise -> bindFlexibleTypeVar rightVar resolvedLeft stateAfterDereference
        _ -> mismatch stateAfterDereference resolvedLeft resolvedRight
  where
    rigidVariables = solverRigidTypeVars state
    rigidFailure variable replacement =
      Left (UniversalTypeSpecialization variable (resolveType state replacement))
    mismatch current left right = Left (IncompatibleTypes (resolveType current left) (resolveType current right))

-- Unification needs only the outer constructor at each recursive step. Follow
-- variable chains here and retain their shorter equivalent in the solver;
-- compound children are visited exactly where their pair is unified.
dereferenceType :: SolverState -> ExpressionType -> (ExpressionType, SolverState)
dereferenceType state expressionType =
  case expressionType of
    SemanticVariable typeVar ->
      case IntMap.lookup (fromEnum typeVar) (solverSubstitution state) of
        Nothing -> (expressionType, state)
        Just replacementType@(SemanticVariable replacementVar) ->
          let (resolvedType, resolvedState) = dereferenceType state replacementType
              compressedState =
                case resolvedType of
                  SemanticVariable resolvedVar
                    | resolvedVar == replacementVar -> resolvedState
                  _ ->
                    resolvedState
                      { solverSubstitution =
                          IntMap.insert (fromEnum typeVar) resolvedType (solverSubstitution resolvedState)
                      }
           in (resolvedType, compressedState)
        Just replacementType ->
          (replacementType, state)
    _ -> (expressionType, state)

-- The sole caller has dereferenced both sides and rejected equal/rigid sources.
bindFlexibleTypeVar ::
  InferenceVariable -> ExpressionType -> SolverState -> Either (UnificationFailure ExpressionType) SolverState
bindFlexibleTypeVar variable replacement state = do
  -- Failed cycle/range checks publish no tentative level updates.
  lowered <- Foldable.foldlM checkVariable state resolved
  constrained <- case IntMap.lookup (fromEnum variable) (solverLiteralRanges lowered) of
    Nothing -> Right lowered
    Just literalRange -> case resolved of
      SemanticVariable target
        | IntSet.notMember (fromEnum target) (solverRigidTypeVars lowered) ->
            Right (addLiteralRange target literalRange lowered)
      SemanticNumeric target
        | integerLiteralRangeFitsNumericType literalRange target -> Right lowered
      _ ->
        let (lower, upper) = integerLiteralRangeBounds literalRange
         in Left (LiteralTypeViolation lower upper resolved)
  when (resolvedTypeKind state resolved /= Just (variableKind state variable)) $
    Left (IncompatibleTypeKinds (SemanticVariable variable) resolved)
  pure
    constrained
      { solverSubstitution = IntMap.insert (fromEnum variable) resolved (solverSubstitution constrained),
        solverLiteralRanges = IntMap.delete (fromEnum variable) (solverLiteralRanges constrained)
      }
  where
    resolved = resolveType state replacement
    level = variableLevel state variable
    checkVariable current target
      | target == variable = Left (InfiniteType (SemanticVariable variable) resolved)
      | variableLevel current target <= level = Right current
      | otherwise =
          Right
            current
              { solverVariableLevels = IntMap.insert (fromEnum target) level (solverVariableLevels current)
              }

recordIntegerLiteral :: SourceSpan -> InferenceVariable -> Integer -> SolverState -> SolverState
recordIntegerLiteral at variable value =
  at `deepseq` addLiteralRange variable (IntegerLiteralRange value at value at)

addLiteralRange :: InferenceVariable -> IntegerLiteralRange -> SolverState -> SolverState
addLiteralRange variable literalRange solver =
  solver
    { solverLiteralRanges =
        IntMap.insertWith combineIntegerLiteralRanges (fromEnum variable) literalRange (solverLiteralRanges solver)
    }

integerLiteralRangeFitsNumericType :: IntegerLiteralRange -> NumericType -> Bool
integerLiteralRangeFitsNumericType literalRange numericType =
  case numericTypeIntegerBounds numericType of
    Just (lowerBound, upperBound) ->
      let (literalMin, literalMax) = integerLiteralRangeBounds literalRange
       in literalMin >= lowerBound && literalMax <= upperBound
    Nothing -> False

combineIntegerLiteralRanges :: IntegerLiteralRange -> IntegerLiteralRange -> IntegerLiteralRange
combineIntegerLiteralRanges
  (IntegerLiteralRange newMin newMinAt newMax newMaxAt)
  (IntegerLiteralRange oldMin oldMinAt oldMax oldMaxAt) =
    let (lower, lowerAt) = if newMin < oldMin then (newMin, newMinAt) else (oldMin, oldMinAt)
        (upper, upperAt) = if newMax > oldMax then (newMax, newMaxAt) else (oldMax, oldMaxAt)
     in IntegerLiteralRange lower lowerAt upper upperAt

integerLiteralRangeBounds :: IntegerLiteralRange -> (Integer, Integer)
integerLiteralRangeBounds (IntegerLiteralRange lower _ upper _) = (lower, upper)

-- Reporting projects unresolved ordinary literals to their fixed default,
-- without solving them or changing the types used by inference.
diagnosticType :: SolverState -> ExpressionType -> ExpressionType
diagnosticType state = substituteSemanticVariables literal . resolveType state
  where
    literal variable
      | IntSet.notMember (fromEnum variable) (solverRigidTypeVars state),
        IntMap.member (fromEnum variable) (solverLiteralRanges state) =
          SemanticNumeric NumericInt64
      | otherwise = SemanticVariable variable
