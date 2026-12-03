-- | Exact numeric conversion, finite target rounding, and literal metadata.
module Jazz.Compiler.Runtime.Numeric
  ( evalNumericConversion,
    roundFloatTarget,
    exceedsFloatTarget,
    integerValueWithinBounds,
  )
where

import Jazz.Compiler.BuiltinCatalog
  ( BuiltinSymbol (..),
    numericTypeFloatMax,
    numericTypeIntegerBounds,
  )
import Jazz.Compiler.Diagnostics (Diagnostic)
import Jazz.Compiler.Diagnostics.Runtime (NumericOperation (ConversionOperation), RuntimeErrorCause (..))
import Jazz.Compiler.Literal (floatIntegralValue, roundFloatTarget)
import Jazz.Compiler.Runtime.Rendering
  ( renderRuntimeType,
    runtimeDiagnostic,
  )
import Jazz.Compiler.Runtime.Types
  ( RuntimeValue (VFloat, VInt),
  )
import Jazz.Compiler.TypeRepresentation (NumericType (..))

evalNumericConversion ::
  BuiltinSymbol ->
  NumericType ->
  NumericType ->
  RuntimeValue ->
  Either Diagnostic RuntimeValue
evalNumericConversion builtinFunction sourceType targetType value =
  case value of
    VInt integerValue
      | Just _ <- numericTypeIntegerBounds sourceType ->
          convertIntegerToNumericTarget builtinFunction targetType integerValue
    VFloat floatValue
      | Nothing <- numericTypeIntegerBounds sourceType ->
          convertFloatToNumericTarget builtinFunction targetType floatValue
    other ->
      Left . runtimeDiagnostic . InvalidNumericValue builtinFunction $! renderRuntimeType other

convertIntegerToNumericTarget ::
  BuiltinSymbol ->
  NumericType ->
  Integer ->
  Either Diagnostic RuntimeValue
convertIntegerToNumericTarget builtinFunction targetType integerValue =
  case numericTypeIntegerBounds targetType of
    Just bounds@(lower, upper) ->
      if integerValueWithinBounds integerValue bounds
        then Right (VInt integerValue)
        else
          Left
            ( runtimeDiagnostic
                (IntegerRangeFailure ConversionOperation builtinFunction targetType integerValue lower upper)
            )
    Nothing ->
      convertIntegerToFloatTarget builtinFunction targetType integerValue

convertFloatToNumericTarget ::
  BuiltinSymbol ->
  NumericType ->
  Double ->
  Either Diagnostic RuntimeValue
convertFloatToNumericTarget builtinFunction targetType floatValue
  | isNaN floatValue || isInfinite floatValue =
      Left
        (runtimeDiagnostic (NonFiniteConversion builtinFunction))
  | otherwise =
      case numericTypeIntegerBounds targetType of
        Just bounds ->
          convertFloatToIntegerTarget builtinFunction targetType floatValue bounds
        Nothing ->
          convertFiniteFloatToFloatTarget builtinFunction targetType floatValue

convertFloatToIntegerTarget ::
  BuiltinSymbol ->
  NumericType ->
  Double ->
  (Integer, Integer) ->
  Either Diagnostic RuntimeValue
convertFloatToIntegerTarget builtinFunction targetType floatValue bounds@(lower, upper) =
  case floatIntegralValue floatValue of
    Just value
      | integerValueWithinBounds value bounds ->
          Right (VInt value)
    _ ->
      Left
        (runtimeDiagnostic (FloatIntegralRangeFailure builtinFunction targetType floatValue lower upper))

convertIntegerToFloatTarget ::
  BuiltinSymbol ->
  NumericType ->
  Integer ->
  Either Diagnostic RuntimeValue
convertIntegerToFloatTarget builtinFunction targetType integerValue
  | integerExceedsFloatTarget targetType integerValue
      || isInfinite floatValue
      || exceedsFloatTarget targetType floatValue =
      Left (numericConversionFloatOverflowDiagnostic builtinFunction targetType)
  | otherwise =
      Right (VFloat (roundFloatTarget targetType floatValue))
  where
    floatValue = fromInteger integerValue :: Double

integerExceedsFloatTarget :: NumericType -> Integer -> Bool
integerExceedsFloatTarget targetType integerValue =
  case numericTypeFloatMax targetType of
    Just maxMagnitude ->
      abs integerValue > (floor maxMagnitude :: Integer)
    Nothing -> False

convertFiniteFloatToFloatTarget ::
  BuiltinSymbol ->
  NumericType ->
  Double ->
  Either Diagnostic RuntimeValue
convertFiniteFloatToFloatTarget builtinFunction targetType floatValue =
  if exceedsFloatTarget targetType floatValue
    then Left (numericConversionFloatOverflowDiagnostic builtinFunction targetType)
    else
      Right
        ( VFloat
            (roundFloatTarget targetType floatValue)
        )

exceedsFloatTarget :: NumericType -> Double -> Bool
exceedsFloatTarget targetType value =
  case numericTypeFloatMax targetType of
    Just maxMagnitude -> abs value > maxMagnitude
    Nothing -> False

integerValueWithinBounds :: Integer -> (Integer, Integer) -> Bool
integerValueWithinBounds value (lowerBound, upperBound) =
  value >= lowerBound && value <= upperBound

numericConversionFloatOverflowDiagnostic :: BuiltinSymbol -> NumericType -> Diagnostic
numericConversionFloatOverflowDiagnostic builtin target =
  runtimeDiagnostic (FloatRepresentationFailure ConversionOperation builtin target)
