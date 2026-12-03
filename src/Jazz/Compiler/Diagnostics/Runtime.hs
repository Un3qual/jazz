{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Runtime failures retain scalar facts and type names, never live runtime
-- values, closures, cells, or host resources.
module Jazz.Compiler.Diagnostics.Runtime
  ( RuntimeErrorCause (..),
    NumericOperation (..),
    BooleanContext (..),
    runtimeErrorCode,
    renderRuntimeError,
  )
where

import Control.DeepSeq (NFData)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Jazz.Compiler.BuiltinCatalog (BuiltinSymbol, builtinSymbolName, renderNumericTypeName)
import Jazz.Compiler.Diagnostics.Catalog (ErrorCode (..))
import Jazz.Compiler.TypeRepresentation (NumericType)

data NumericOperation = ArithmeticOperation | ConversionOperation
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

data RuntimeErrorCause
  = RuntimeInvariant Text
  | InvalidPrimitiveArguments BuiltinSymbol [Text]
  | InvalidNumericValue BuiltinSymbol Text
  | NonFunctionApplication Text
  | InvalidBooleanValue BooleanContext Text
  | DivisionByZero
  | EmptyListHead
  | EmptyListTail
  | IntegerRangeFailure NumericOperation BuiltinSymbol NumericType Integer Integer Integer
  | FloatRepresentationFailure NumericOperation BuiltinSymbol NumericType
  | NonFiniteArithmetic BuiltinSymbol
  | NonFiniteConversion BuiltinSymbol
  | FloatIntegralRangeFailure BuiltinSymbol NumericType Double Integer Integer
  | RecursiveBindingWithoutValue
  | RecursiveDictionaryWithoutValue
  | AbandonedRuntimeCell
  | UnmatchedPatternCase
  | HostExitFailure Text
  | InvalidExitStatus Integer
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

runtimeErrorCode :: RuntimeErrorCause -> ErrorCode
runtimeErrorCode cause = case cause of
  DivisionByZero -> E3001
  EmptyListHead -> E3009
  EmptyListTail -> E3010
  IntegerRangeFailure operation _ _ _ _ _ -> numericCode operation
  FloatRepresentationFailure operation _ _ -> numericCode operation
  NonFiniteArithmetic {} -> E3025
  NonFiniteConversion {} -> E3024
  FloatIntegralRangeFailure {} -> E3024
  RecursiveBindingWithoutValue -> E3021
  RecursiveDictionaryWithoutValue -> E3021
  UnmatchedPatternCase -> E3022
  HostExitFailure {} -> E3031
  InvalidExitStatus {} -> E3030
  _ -> E3020
  where
    numericCode ArithmeticOperation = E3025
    numericCode ConversionOperation = E3024

renderRuntimeError :: RuntimeErrorCause -> Text
renderRuntimeError cause = case cause of
  RuntimeInvariant detail -> invariant detail
  InvalidPrimitiveArguments builtin types ->
    invariant
      ( primitive builtin
          <> " received invalid arguments: "
          <> Text.intercalate ", " types
      )
  InvalidNumericValue builtin actual -> invariant (conversion builtin <> " expects a numeric value, found " <> actual)
  NonFunctionApplication actual -> invariant ("runtime cannot apply non-function value of type " <> actual)
  InvalidBooleanValue context actual ->
    invariant
      ( "runtime "
          <> booleanContextLabel context
          <> " must be Bool, found "
          <> actual
      )
  DivisionByZero -> "runtime primitive 'divide' failed: division by zero"
  EmptyListHead -> "runtime primitive 'hd' failed: empty list"
  EmptyListTail -> "runtime primitive 'tl' failed: empty list"
  IntegerRangeFailure operation builtin target value lower upper ->
    operationName operation builtin
      <> " failed: integer value "
      <> tshow value
      <> " outside "
      <> renderNumericTypeName target
      <> " range "
      <> range lower upper
  FloatRepresentationFailure operation builtin target ->
    operationName operation builtin
      <> " failed: value cannot be represented as finite "
      <> renderNumericTypeName target
  NonFiniteArithmetic builtin -> primitive builtin <> " failed: non-finite Float result"
  NonFiniteConversion builtin -> conversion builtin <> " cannot convert non-finite Float value"
  FloatIntegralRangeFailure builtin target value lower upper ->
    conversion builtin
      <> " failed: Float value "
      <> tshow value
      <> " must be integral and inside "
      <> renderNumericTypeName target
      <> " range "
      <> range lower upper
  RecursiveBindingWithoutValue -> "runtime recursive binding has no concrete value"
  RecursiveDictionaryWithoutValue -> "runtime recursive dictionary binding has no concrete value"
  AbandonedRuntimeCell -> "runtime cell was abandoned by interrupted execution"
  UnmatchedPatternCase -> "pattern case matched no arms"
  HostExitFailure reason -> "runtime host operation 'exit!' failed: " <> reason
  InvalidExitStatus status -> "runtime primitive 'exit!' expects a status in range 0..255, found " <> tshow status
  where
    invariant = ("internal runtime error: " <>)
    primitive builtin = "runtime primitive '" <> builtinSymbolName builtin <> "'"
    conversion builtin = "runtime numeric conversion '" <> builtinSymbolName builtin <> "'"
    operationName ArithmeticOperation = primitive
    operationName ConversionOperation = conversion
    range lower upper = tshow lower <> ".." <> tshow upper

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

data BooleanContext = BranchCondition | CaseGuard | FilterPredicate
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

booleanContextLabel :: BooleanContext -> Text
booleanContextLabel BranchCondition = "branch condition"
booleanContextLabel CaseGuard = "case guard"
booleanContextLabel FilterPredicate = "filter predicate"
