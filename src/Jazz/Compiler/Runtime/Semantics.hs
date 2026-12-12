-- | Prepared pattern matching and the few runtime value-shape operations.
module Jazz.Compiler.Runtime.Semantics
  ( preparedLiteralValue,
    matchesLiteral,
    matchCaseArm,
    isFunctionValue,
    runtimeBoolean,
  )
where

import qualified Data.IntMap.Strict as IntMap
import Jazz.Compiler.Diagnostics (Diagnostic)
import Jazz.Compiler.Diagnostics.Runtime (BooleanContext, RuntimeErrorCause (InvalidBooleanValue))
import Jazz.Compiler.Literal (LiteralAtom (..), PatternLiteral)
import Jazz.Compiler.MatchPattern (MatchPattern (..))
import Jazz.Compiler.Runtime.Executable (ArmCode (..), Code, PatternCode, PreparedLiteral (..))
import Jazz.Compiler.Runtime.Rendering (renderRuntimeType, runtimeDiagnostic)
import Jazz.Compiler.Runtime.Types

preparedLiteralValue :: PreparedLiteral -> RuntimeValue
preparedLiteralValue literal = case literal of
  IntegerConstant value -> VInt value
  FloatConstant value -> VFloat value
  BooleanConstant value -> VBool value
  CharacterConstant value -> VChar value
  TextConstant value -> VText value

matchesLiteral :: RuntimeValue -> PatternLiteral -> Bool
matchesLiteral value literal = case (value, literal) of
  (VInt actual, Right (IntegerAtom expected)) -> actual == expected
  (VBool actual, Left expected) -> actual == expected
  (VChar actual, Right (CharacterAtom expected)) -> actual == expected
  (VText actual, Right (TextAtom expected)) -> actual == expected
  _ -> False

matchCaseArm :: RuntimeValue -> ArmCode -> Maybe (ExecutionEnv, Maybe Code, Code)
matchCaseArm value (ArmCode patternValue guard body) = do
  bindings <- matchPattern [] value patternValue
  pure (IntMap.fromList bindings, guard, body)

-- Structural matching uses heap worklists. An alternative commits as soon as
-- its own pattern succeeds; a later field or false guard never retries it.
data PatternTask = MatchOne RuntimeValue (PatternCode) | MatchFields [RuntimeValue] [PatternCode]

data PatternChoice = PatternChoice [(Int, RuntimeEntry)] RuntimeValue [PatternCode] [PatternTask]

matchPattern ::
  [(Int, RuntimeEntry)] ->
  RuntimeValue ->
  PatternCode ->
  Maybe [(Int, RuntimeEntry)]
matchPattern initial value patternValue = matchTasks initial [MatchOne value patternValue] []

matchTasks ::
  [(Int, RuntimeEntry)] ->
  [PatternTask] ->
  [PatternChoice] ->
  Maybe [(Int, RuntimeEntry)]
matchTasks bindings tasks choices = case tasks of
  [] -> case choices of
    [] -> Just bindings
    PatternChoice _ _ _ continuation : outer -> matchTasks bindings continuation outer
  MatchFields [] [] : rest -> matchTasks bindings rest choices
  MatchFields (value : values) (patternValue : patterns) : rest ->
    matchTasks bindings (MatchOne value patternValue : MatchFields values patterns : rest) choices
  MatchFields _ _ : _ -> rejectChoice choices
  MatchOne value patternValue : rest -> case patternValue of
    Ignore -> next bindings rest
    Bind reference -> next ((reference, ValueEntry value) : bindings) rest
    MatchLiteral literal | matchesLiteral value literal -> next bindings rest
    MatchConstructor name patterns
      | VData shape arguments <- value,
        runtimeConstructorName shape == name ->
          next bindings (MatchFields arguments patterns : rest)
    MatchList patterns | VList elements <- value -> next bindings (MatchFields elements patterns : rest)
    MatchCons item tailPattern
      | VList (element : elements) <- value ->
          next bindings (MatchOne element item : MatchOne (VList elements) tailPattern : rest)
    MatchTuple patterns | VTuple elements <- value -> next bindings (MatchFields elements patterns : rest)
    BindAs reference nested -> next ((reference, ValueEntry value) : bindings) (MatchOne value nested : rest)
    Alternatives (alternative : remaining) ->
      matchTasks bindings [MatchOne value alternative] (PatternChoice bindings value remaining rest : choices)
    _ -> rejectChoice choices
  where
    next found work = matchTasks found work choices

rejectChoice :: [PatternChoice] -> Maybe [(Int, RuntimeEntry)]
rejectChoice choices = case choices of
  [] -> Nothing
  PatternChoice bindings value (alternative : remaining) continuation : outer ->
    matchTasks bindings [MatchOne value alternative] (PatternChoice bindings value remaining continuation : outer)
  _ : outer -> rejectChoice outer

isFunctionValue :: RuntimeValue -> Bool
isFunctionValue value =
  case value of
    VAnnotated _ innerValue -> isFunctionValue innerValue
    VClosure {} -> True
    VBuiltin {} -> True
    VConstructorApplication {} -> True
    _ -> False

runtimeBoolean :: BooleanContext -> RuntimeValue -> Either Diagnostic Bool
runtimeBoolean context runtimeValue =
  case runtimeValue of
    VBool condition -> Right condition
    other ->
      Left . runtimeDiagnostic . InvalidBooleanValue context $! renderRuntimeType other
