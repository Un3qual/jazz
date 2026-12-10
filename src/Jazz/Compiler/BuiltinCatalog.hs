{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Canonical builtin inventory and name-resolution policy shared across
-- analyzer, type inference, and runtime.
module Jazz.Compiler.BuiltinCatalog
  ( BuiltinSymbol (..),
    ScalarType (..),
    PrimitiveSignature (..),
    builtinSignature,
    allBuiltinSymbols,
    builtinSymbolArity,
    builtinSymbolName,
    builtinSymbolKernelName,
    numericTypeFloatMax,
    numericTypeFromName,
    builtinType,
    numericTypeIntegerBounds,
    renderNumericTypeName,
    lookupKernelBuiltinSymbol,
  )
where

import Control.DeepSeq (NFData)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import GHC.Generics (Generic)
import Jazz.Compiler.TypeRepresentation (NumericType (..), SemanticType (..))

-- | Stable builtin symbol set shared by all compiler/runtime phases.
data BuiltinSymbol
  = BuiltinAdd NumericType
  | BuiltinSubtract NumericType
  | BuiltinMultiply NumericType
  | BuiltinDivide NumericType
  | BuiltinEquals ScalarType
  | BuiltinLessThan NumericType
  | BuiltinGreaterThan NumericType
  | BuiltinMap
  | BuiltinFilter
  | BuiltinHd
  | BuiltinTl
  | BuiltinConvert NumericType NumericType
  | BuiltinListPrependRaw
  | BuiltinListReverseRaw
  | BuiltinCharToUInt32
  | BuiltinCharFromUInt32Raw
  | BuiltinCharIsAlpha
  | BuiltinCharIsAlphaNum
  | BuiltinCharIsDigit
  | BuiltinCharIsSpace
  | BuiltinCharIsHexDigit
  | BuiltinCharIsLower
  | BuiltinCharIsUpper
  | BuiltinCharToLower
  | BuiltinCharToUpper
  | BuiltinTextLength
  | BuiltinTextUnconsRaw
  | BuiltinTextAppend
  | BuiltinTextAppendChar
  | BuiltinTextFromChars
  | BuiltinTextConcat
  | BuiltinRenderValue
  | BuiltinReadTextRaw
  | BuiltinWriteTextRaw
  | BuiltinReadStdinRaw
  | BuiltinWriteStdoutRaw
  | BuiltinWriteStderrRaw
  | BuiltinArguments
  | BuiltinExit
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

data ScalarType = ScalarNumeric NumericType | ScalarBool | ScalarChar | ScalarText
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- | Concrete primitive families plus the ordinary polymorphic collection/IO kernels.
allBuiltinSymbols :: [BuiltinSymbol]
allBuiltinSymbols =
  [ operation target
  | operation <-
      [ BuiltinAdd,
        BuiltinSubtract,
        BuiltinMultiply,
        BuiltinDivide,
        BuiltinLessThan,
        BuiltinGreaterThan
      ],
    target <- numericTypes
  ]
    <> map BuiltinEquals (map ScalarNumeric numericTypes <> [ScalarBool, ScalarChar, ScalarText])
    <> [BuiltinConvert source target | source <- numericTypes, target <- numericTypes]
    <> [BuiltinMap, BuiltinFilter, BuiltinHd, BuiltinTl, BuiltinListPrependRaw, BuiltinListReverseRaw, BuiltinCharToUInt32, BuiltinCharFromUInt32Raw, BuiltinCharIsAlpha, BuiltinCharIsAlphaNum, BuiltinCharIsDigit, BuiltinCharIsSpace, BuiltinCharIsHexDigit, BuiltinCharIsLower, BuiltinCharIsUpper, BuiltinCharToLower, BuiltinCharToUpper, BuiltinTextLength, BuiltinTextUnconsRaw, BuiltinTextAppend, BuiltinTextAppendChar, BuiltinTextFromChars, BuiltinTextConcat, BuiltinRenderValue, BuiltinReadTextRaw, BuiltinWriteTextRaw, BuiltinReadStdinRaw, BuiltinWriteStdoutRaw, BuiltinWriteStderrRaw, BuiltinArguments, BuiltinExit]
  where
    numericTypes = [minBound .. maxBound]

-- | Render the name of a compiler-owned builtin.
builtinSymbolName :: BuiltinSymbol -> Text
builtinSymbolName builtinSymbol =
  case builtinSymbol of
    BuiltinAdd target -> "add" <> renderNumericTypeName target
    BuiltinSubtract target -> "subtract" <> renderNumericTypeName target
    BuiltinMultiply target -> "multiply" <> renderNumericTypeName target
    BuiltinDivide target -> "divide" <> renderNumericTypeName target
    BuiltinEquals target ->
      "equals" <> case target of
        ScalarNumeric numeric -> renderNumericTypeName numeric
        ScalarBool -> "Bool"
        ScalarChar -> "Char"
        ScalarText -> "Text"
    BuiltinLessThan target -> "lessThan" <> renderNumericTypeName target
    BuiltinGreaterThan target -> "greaterThan" <> renderNumericTypeName target
    BuiltinMap -> "map"
    BuiltinFilter -> "filter"
    BuiltinHd -> "hd"
    BuiltinTl -> "tl"
    BuiltinConvert source target -> "convert" <> renderNumericTypeName source <> "To" <> renderNumericTypeName target
    BuiltinListPrependRaw -> "listPrependRaw"
    BuiltinListReverseRaw -> "listReverseRaw"
    BuiltinCharToUInt32 -> "charToUInt32"
    BuiltinCharFromUInt32Raw -> "charFromUInt32Raw"
    BuiltinCharIsAlpha -> "charIsAlpha"
    BuiltinCharIsAlphaNum -> "charIsAlphaNum"
    BuiltinCharIsDigit -> "charIsDigit"
    BuiltinCharIsSpace -> "charIsSpace"
    BuiltinCharIsHexDigit -> "charIsHexDigit"
    BuiltinCharIsLower -> "charIsLower"
    BuiltinCharIsUpper -> "charIsUpper"
    BuiltinCharToLower -> "charToLower"
    BuiltinCharToUpper -> "charToUpper"
    BuiltinTextLength -> "textLength"
    BuiltinTextUnconsRaw -> "textUnconsRaw"
    BuiltinTextAppend -> "textAppend"
    BuiltinTextAppendChar -> "textAppendChar"
    BuiltinTextFromChars -> "textFromChars"
    BuiltinTextConcat -> "textConcat"
    BuiltinRenderValue -> "renderValue"
    BuiltinReadTextRaw -> "readTextRaw!"
    BuiltinWriteTextRaw -> "writeTextRaw!"
    BuiltinReadStdinRaw -> "readStdinRaw!"
    BuiltinWriteStdoutRaw -> "writeStdoutRaw!"
    BuiltinWriteStderrRaw -> "writeStderrRaw!"
    BuiltinArguments -> "arguments!"
    BuiltinExit -> "exit!"

-- | Kernel bridge spelling reserved for prelude bindings to compiler builtins.
builtinSymbolKernelName :: BuiltinSymbol -> Text
builtinSymbolKernelName builtinSymbol =
  "__kernel_" <> builtinSymbolName builtinSymbol

-- | One primitive contract shared by inference and runtime saturation.
data PrimitiveSignature name variable = PrimitiveSignature
  { primitiveArguments :: [SemanticType name variable],
    primitiveResult :: SemanticType name variable
  }

builtinSymbolArity :: BuiltinSymbol -> Int
builtinSymbolArity symbol = length (primitiveArguments (builtinSignature symbol))

builtinSignature :: BuiltinSymbol -> PrimitiveSignature name Int
builtinSignature symbol = case symbol of
  BuiltinAdd target -> numeric target (SemanticNumeric target)
  BuiltinSubtract target -> numeric target (SemanticNumeric target)
  BuiltinMultiply target -> numeric target (SemanticNumeric target)
  BuiltinDivide target -> numeric target (SemanticNumeric target)
  BuiltinLessThan target -> numeric target SemanticBool
  BuiltinGreaterThan target -> numeric target SemanticBool
  BuiltinEquals target -> binary (scalarType target) SemanticBool
  BuiltinMap -> signature [SemanticFunction a b, SemanticList a] (SemanticList b)
  BuiltinFilter -> signature [SemanticFunction a SemanticBool, SemanticList a] (SemanticList a)
  BuiltinHd -> unary (SemanticList a) a
  BuiltinTl -> unary (SemanticList a) (SemanticList a)
  BuiltinConvert source target -> unary (SemanticNumeric source) (SemanticNumeric target)
  BuiltinListPrependRaw -> signature [a, SemanticList a] (SemanticList a)
  BuiltinListReverseRaw -> unary (SemanticList a) (SemanticList a)
  BuiltinCharToUInt32 -> unary SemanticChar (SemanticNumeric NumericUInt32)
  BuiltinCharFromUInt32Raw -> unary (SemanticNumeric NumericUInt32) (SemanticList SemanticChar)
  BuiltinCharIsAlpha -> unary SemanticChar SemanticBool
  BuiltinCharIsAlphaNum -> unary SemanticChar SemanticBool
  BuiltinCharIsDigit -> unary SemanticChar SemanticBool
  BuiltinCharIsSpace -> unary SemanticChar SemanticBool
  BuiltinCharIsHexDigit -> unary SemanticChar SemanticBool
  BuiltinCharIsLower -> unary SemanticChar SemanticBool
  BuiltinCharIsUpper -> unary SemanticChar SemanticBool
  BuiltinCharToLower -> unary SemanticChar SemanticChar
  BuiltinCharToUpper -> unary SemanticChar SemanticChar
  BuiltinTextLength -> unary SemanticText (SemanticNumeric NumericInt64)
  BuiltinTextUnconsRaw -> unary SemanticText (SemanticList (SemanticTuple [SemanticChar, SemanticText]))
  BuiltinTextAppend -> binary SemanticText SemanticText
  BuiltinTextAppendChar -> signature [SemanticText, SemanticChar] SemanticText
  BuiltinTextFromChars -> unary (SemanticList SemanticChar) SemanticText
  BuiltinTextConcat -> unary (SemanticList SemanticText) SemanticText
  BuiltinRenderValue -> unary a SemanticText
  BuiltinReadTextRaw -> unary SemanticText hostIOOutcome
  BuiltinWriteTextRaw -> binary SemanticText hostIOOutcome
  BuiltinReadStdinRaw -> unary unit hostIOOutcome
  BuiltinWriteStdoutRaw -> unary SemanticText hostIOOutcome
  BuiltinWriteStderrRaw -> unary SemanticText hostIOOutcome
  BuiltinArguments -> unary unit (SemanticList SemanticText)
  BuiltinExit -> unary (SemanticNumeric NumericInt64) unit
  where
    a = SemanticVariable 0
    b = SemanticVariable 1
    unit = SemanticTuple []
    hostIOOutcome = SemanticTuple [SemanticBool, SemanticText, SemanticText, SemanticText]
    signature = PrimitiveSignature
    unary argument = signature [argument]
    binary argument = signature [argument, argument]
    numeric target = binary (SemanticNumeric target)
    scalarType target = case target of
      ScalarNumeric numericType -> SemanticNumeric numericType
      ScalarBool -> SemanticBool
      ScalarChar -> SemanticChar
      ScalarText -> SemanticText

numericTypeFloatMax :: NumericType -> Maybe Double
numericTypeFloatMax numericType =
  case numericType of
    NumericFloat16 -> Just 65504.0
    NumericFloat32 -> Just 3.4028234663852886e38
    NumericFloat64 -> Just 1.7976931348623157e308
    _ -> Nothing

numericTypeIntegerBounds :: NumericType -> Maybe (Integer, Integer)
numericTypeIntegerBounds numericType =
  case numericType of
    NumericInt8 -> Just (signedLower 8, signedUpper 8)
    NumericInt16 -> Just (signedLower 16, signedUpper 16)
    NumericInt32 -> Just (signedLower 32, signedUpper 32)
    NumericInt64 -> Just (signedLower 64, signedUpper 64)
    NumericUInt8 -> Just (0, unsignedUpper 8)
    NumericUInt16 -> Just (0, unsignedUpper 16)
    NumericUInt32 -> Just (0, unsignedUpper 32)
    NumericUInt64 -> Just (0, unsignedUpper 64)
    NumericFloat16 -> Nothing
    NumericFloat32 -> Nothing
    NumericFloat64 -> Nothing
  where
    signedLower :: Int -> Integer
    signedLower bits = negate (2 ^ (bits - 1))

    signedUpper :: Int -> Integer
    signedUpper bits = (2 ^ (bits - 1)) - 1

    unsignedUpper :: Int -> Integer
    unsignedUpper bits = (2 ^ bits) - 1

numericTypeFromName :: Text -> Maybe NumericType
numericTypeFromName typeName = Map.lookup typeName numericNames

numericNames :: Map Text NumericType
numericNames = Map.fromList [(renderNumericTypeName target, target) | target <- [minBound .. maxBound]]

renderNumericTypeName :: NumericType -> Text
renderNumericTypeName numericType =
  case numericType of
    NumericInt8 -> "Int8"
    NumericInt16 -> "Int16"
    NumericInt32 -> "Int32"
    NumericInt64 -> "Int64"
    NumericUInt8 -> "UInt8"
    NumericUInt16 -> "UInt16"
    NumericUInt32 -> "UInt32"
    NumericUInt64 -> "UInt64"
    NumericFloat16 -> "Float16"
    NumericFloat32 -> "Float32"
    NumericFloat64 -> "Float64"

-- | Resolve a compiler-owned kernel builtin spelling.
lookupKernelBuiltinSymbol :: Text -> Maybe BuiltinSymbol
lookupKernelBuiltinSymbol name = Map.lookup name kernelBuiltins

kernelBuiltins :: Map Text BuiltinSymbol
kernelBuiltins = Map.fromList [(builtinSymbolKernelName symbol, symbol) | symbol <- allBuiltinSymbols]

builtinType :: Text -> Maybe (SemanticType name variable)
builtinType text = case text of
  "Int" -> Just (SemanticNumeric NumericInt64)
  "Float" -> Just (SemanticNumeric NumericFloat64)
  "List" -> Just SemanticListConstructor
  "Bool" -> Just SemanticBool
  "Char" -> Just SemanticChar
  "Text" -> Just SemanticText
  _ -> SemanticNumeric <$> numericTypeFromName text
