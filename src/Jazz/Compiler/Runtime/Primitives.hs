{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE TupleSections #-}

-- | Pure kernel operations. Function application belongs to the execution machine.
module Jazz.Compiler.Runtime.Primitives
  ( evalBuiltin,
  )
where

import Data.Char
  ( GeneralCategory (DecimalNumber),
    chr,
    generalCategory,
    isAlpha,
    isAlphaNum,
    isHexDigit,
    isLower,
    isSpace,
    isUpper,
    ord,
    toLower,
    toUpper,
  )
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Word (Word64)
import Jazz.Compiler.BuiltinCatalog
  ( BuiltinSymbol (..),
    ScalarType (..),
    numericTypeIntegerBounds,
  )
import Jazz.Compiler.Diagnostics (Diagnostic)
import Jazz.Compiler.Diagnostics.Runtime (NumericOperation (ArithmeticOperation), RuntimeErrorCause (..))
import Jazz.Compiler.Runtime.Numeric
  ( evalNumericConversion,
    exceedsFloatTarget,
    integerValueWithinBounds,
    roundFloatTarget,
  )
import Jazz.Compiler.Runtime.Observation (RuntimeConstructionKind (..))
import Jazz.Compiler.Runtime.Rendering (renderRuntimeType, renderRuntimeValue, runtimeDiagnostic)
import Jazz.Compiler.Runtime.Types (RuntimeValue (..))
import Jazz.Compiler.TypeRepresentation (NumericType (..))

-- Allocating kernels report construction where it occurs. Disabled observation
-- does not count or traverse a result value.
evalBuiltin ::
  Bool ->
  BuiltinSymbol ->
  [RuntimeValue] ->
  Either Diagnostic (RuntimeValue, [(RuntimeConstructionKind, Word64)])
evalBuiltin observe builtin arguments = case (builtin, arguments) of
  (BuiltinListPrependRaw, [value, VList elements]) -> constructed (VList (value : elements)) [(ListCellConstruction, 1)]
  (BuiltinListReverseRaw, [VList elements])
    | observe ->
        let (count, reversed) = foldl' (\(!size, found) value -> (size + 1, value : found)) (0, []) elements
         in constructed (VList reversed) [(ListCellConstruction, count)]
    | otherwise -> constructed (VList (reverse elements)) []
  (BuiltinCharFromUInt32Raw, [VInt scalar])
    | scalar >= 0 && scalar <= 0x10FFFF && not (scalar >= 0xD800 && scalar <= 0xDFFF) ->
        constructed (VList [VChar (chr (fromInteger scalar))]) [(ListCellConstruction, 1)]
    | otherwise -> constructed (VList []) []
  (BuiltinTextUnconsRaw, [VText value]) -> case Text.uncons value of
    Nothing -> constructed (VList []) []
    Just (char, rest) ->
      constructed
        (VList [VTuple [VChar char, VText rest]])
        [(ListCellConstruction, 1), (TupleConstruction, 1)]
  _ -> (,[]) <$> evalScalarBuiltin builtin arguments
  where
    constructed value events = Right (value, if observe then events else [])

evalScalarBuiltin :: BuiltinSymbol -> [RuntimeValue] -> Either Diagnostic RuntimeValue
evalScalarBuiltin builtinFunction arguments =
  case (builtinFunction, arguments) of
    (BuiltinConvert source target, [value]) -> evalNumericConversion builtinFunction source target value
    (BuiltinAdd target, [left, right]) -> arithmetic target (+) (+) left right
    (BuiltinSubtract target, [left, right]) -> arithmetic target (-) (-) left right
    (BuiltinMultiply target, [left, right]) -> arithmetic target (*) (*) left right
    (BuiltinDivide target, [left, right]) -> arithmetic target div (/) left right
    (BuiltinEquals scalar, [left, right]) -> compareValues builtinFunction scalar (== EQ) left right
    (BuiltinLessThan width, [left, right]) -> compareValues builtinFunction (ScalarNumeric width) (== LT) left right
    (BuiltinGreaterThan width, [left, right]) -> compareValues builtinFunction (ScalarNumeric width) (== GT) left right
    (BuiltinHd, [value]) -> evalListHead value
    (BuiltinTl, [value]) -> evalListTail value
    (BuiltinCharToUInt32, [VChar value]) -> Right (VInt (fromIntegral (ord value)))
    (BuiltinCharIsAlpha, [VChar value]) -> Right (VBool (isAlpha value))
    (BuiltinCharIsAlphaNum, [VChar value]) -> Right (VBool (isAlphaNum value))
    (BuiltinCharIsDigit, [VChar value]) ->
      Right (VBool (generalCategory value == DecimalNumber))
    (BuiltinCharIsSpace, [VChar value]) -> Right (VBool (isSpace value))
    (BuiltinCharIsHexDigit, [VChar value]) -> Right (VBool (isHexDigit value))
    (BuiltinCharIsLower, [VChar value]) -> Right (VBool (isLower value))
    (BuiltinCharIsUpper, [VChar value]) -> Right (VBool (isUpper value))
    (BuiltinCharToLower, [VChar value]) -> Right (VChar (toLower value))
    (BuiltinCharToUpper, [VChar value]) -> Right (VChar (toUpper value))
    (BuiltinTextLength, [VText textValue]) ->
      Right (VInt (fromIntegral (Text.length textValue)))
    (BuiltinTextAppend, [VText left, VText right]) ->
      Right (VText (left <> right))
    (BuiltinTextAppendChar, [VText textValue, VChar charValue]) ->
      Right (VText (Text.snoc textValue charValue))
    (BuiltinTextFromChars, [value]) -> textFromList BuiltinTextFromChars runtimeChar Text.pack value
    (BuiltinTextConcat, [value]) -> textFromList BuiltinTextConcat runtimeText Text.concat value
    (BuiltinRenderValue, [value]) ->
      Right (VText (renderRuntimeValue value))
    _ -> invalidBuiltinArguments builtinFunction arguments
  where
    arithmetic = evalArithmetic builtinFunction

invalidBuiltinArguments :: BuiltinSymbol -> [RuntimeValue] -> Either Diagnostic a
invalidBuiltinArguments builtin arguments =
  let types = map renderRuntimeType arguments
   in foldr seq () types `seq` Left (runtimeDiagnostic (InvalidPrimitiveArguments builtin types))

runtimeChar :: RuntimeValue -> Maybe Char
runtimeChar runtimeValue =
  case runtimeValue of
    VChar value -> Just value
    _ -> Nothing

runtimeText :: RuntimeValue -> Maybe Text
runtimeText runtimeValue =
  case runtimeValue of
    VText value -> Just value
    _ -> Nothing

-- Widths belong to selected operations, never to operand values.
evalArithmetic ::
  BuiltinSymbol ->
  NumericType ->
  (Integer -> Integer -> Integer) ->
  (Double -> Double -> Double) ->
  RuntimeValue ->
  RuntimeValue ->
  Either Diagnostic RuntimeValue
evalArithmetic primitive target integerOperation floatOperation left right = case (left, right) of
  (VInt x, VInt y)
    | Just bounds@(lower, upper) <- numericTypeIntegerBounds target ->
        if dividing && y == 0
          then divisionByZero
          else
            let result = integerOperation x y
             in if integerValueWithinBounds result bounds
                  then Right (VInt result)
                  else
                    Left
                      (runtimeDiagnostic (IntegerRangeFailure ArithmeticOperation primitive target result lower upper))
  (VFloat x, VFloat y)
    | Nothing <- numericTypeIntegerBounds target ->
        if dividing && y == 0 then divisionByZero else evalFloatArithmetic primitive target (floatOperation x y)
  _ -> invalidBuiltinArguments primitive [left, right]
  where
    dividing = case primitive of
      BuiltinDivide _ -> True
      _ -> False
    divisionByZero = Left (runtimeDiagnostic DivisionByZero)

compareValues ::
  BuiltinSymbol ->
  ScalarType ->
  ( Ordering ->
    Bool
  ) ->
  RuntimeValue ->
  RuntimeValue ->
  Either Diagnostic RuntimeValue
compareValues primitive scalar predicate left right = case (scalar, left, right) of
  (ScalarNumeric width, VInt x, VInt y) | Just _ <- numericTypeIntegerBounds width -> result (compare x y)
  (ScalarNumeric width, VFloat x, VFloat y) | Nothing <- numericTypeIntegerBounds width -> result (compare x y)
  (ScalarBool, VBool x, VBool y) -> result (compare x y)
  (ScalarChar, VChar x, VChar y) -> result (compare x y)
  (ScalarText, VText x, VText y) -> result (compare x y)
  _ -> invalidBuiltinArguments primitive [left, right]
  where
    result = Right . VBool . predicate

evalFloatArithmetic :: BuiltinSymbol -> NumericType -> Double -> Either Diagnostic RuntimeValue
evalFloatArithmetic primitive target result
  | isNaN result || isInfinite result =
      Left
        (runtimeDiagnostic (NonFiniteArithmetic primitive))
  | exceedsFloatTarget target result =
      Left (runtimeDiagnostic (FloatRepresentationFailure ArithmeticOperation primitive target))
  | otherwise = Right (VFloat (roundFloatTarget target result))

evalListHead :: RuntimeValue -> Either Diagnostic RuntimeValue
evalListHead value = case value of
  VList [] -> Left (runtimeDiagnostic EmptyListHead)
  VList (element : _) -> Right element
  _ -> invalidBuiltinArguments BuiltinHd [value]

evalListTail :: RuntimeValue -> Either Diagnostic RuntimeValue
evalListTail value = case value of
  VList [] -> Left (runtimeDiagnostic EmptyListTail)
  VList (_ : rest) -> Right (VList rest)
  _ -> invalidBuiltinArguments BuiltinTl [value]

{-# INLINE textFromList #-}
textFromList ::
  BuiltinSymbol ->
  (RuntimeValue -> Maybe element) ->
  ([element] -> Text) ->
  RuntimeValue ->
  Either Diagnostic RuntimeValue
textFromList builtin extract assemble input = case input of
  VList elements
    | Just parts <- traverse extract elements -> Right (VText (assemble parts))
  _ -> invalidBuiltinArguments builtin [input]
