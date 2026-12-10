{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Literal values and compact validation facts shared across compiler phases.
-- Floating widths are fixed during parsing; no suffix means Float64.
module Jazz.Compiler.Literal
  ( Literal (LInt, LFloat, LBool, LChar, LText, LAtom),
    LiteralAtom (..),
    PatternLiteral,
    patternLiteralValue,
    mkFloatLiteral,
    roundFloatTarget,
    floatIntegralValue,
  )
where

import Control.DeepSeq (NFData)
import Data.Text (Text)
import GHC.Generics (Generic)
import Jazz.Compiler.BuiltinCatalog (numericTypeFloatMax)
import Jazz.Compiler.TypeRepresentation (NumericType (..))

data LiteralAtom
  = IntegerAtom Integer
  | CharacterAtom Char
  | TextAtom Text
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- Accepted patterns share expression atoms; Bool has a finite coverage domain.
type PatternLiteral = Either Bool LiteralAtom

patternLiteralValue :: PatternLiteral -> Literal
patternLiteralValue = either LBool LAtom

data Literal
  = LAtom LiteralAtom
  | FloatLiteral Double (Maybe Double) NumericType
  | LBool Bool
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

pattern LInt :: Integer -> Literal
pattern LInt value = LAtom (IntegerAtom value)

pattern LChar :: Char -> Literal
pattern LChar value = LAtom (CharacterAtom value)

pattern LText :: Text -> Literal
pattern LText value = LAtom (TextAtom value)

-- Float construction must compute its validation fact through mkFloatLiteral.
pattern LFloat :: Double -> Maybe Double -> NumericType -> Literal
pattern LFloat value overflow target <- FloatLiteral value overflow target

{-# COMPLETE LInt, LFloat, LBool, LChar, LText #-}

{-# COMPLETE LAtom, LFloat, LBool #-}

-- Checking consumes the fact and releases exact provenance; earlier syntax stays lazy.
mkFloatLiteral :: Double -> Rational -> NumericType -> Literal
mkFloatLiteral value exact target =
  FloatLiteral value overflow target
  where
    overflow = case numericTypeFloatMax target of
      Just limit
        | isNaN value || isInfinite value || abs value > limit || abs exact > toRational limit ->
            Just limit
      _ -> Nothing

-- | Floating values have one representation after width-specific rounding.
roundFloatTarget :: NumericType -> Double -> Double
roundFloatTarget targetType value
  | isNaN value || isInfinite value = value
  | otherwise = case targetType of
      NumericFloat16 -> roundFloat16 value
      NumericFloat32 -> realToFrac (realToFrac value :: Float)
      _ -> value

roundFloat16 :: Double -> Double
roundFloat16 value
  | value == 0 = value
  | magnitude < (halfMinSubnormal / 2.0) = withSign 0
  | magnitude < halfMinNormal =
      withSign (fromInteger (round (magnitude / halfMinSubnormal) :: Integer) * halfMinSubnormal)
  | otherwise =
      let exponentValue = floor (logBase 2 magnitude) :: Int
          unit = 2.0 ** fromIntegral (exponentValue - 10)
          roundedMagnitude = fromInteger (round (magnitude / unit) :: Integer) * unit
       in withSign (min float16MaxFinite roundedMagnitude)
  where
    magnitude = abs value
    float16MaxFinite = 65504.0 :: Double
    halfMinNormal = 2.0 ** (-14.0 :: Double)
    halfMinSubnormal = 2.0 ** (-24.0 :: Double)
    withSign roundedMagnitude =
      if value < 0
        then negate roundedMagnitude
        else roundedMagnitude

-- | Recover an integer only when it exactly equals the represented finite value.
floatIntegralValue :: Double -> Maybe Integer
floatIntegralValue value
  | isNaN value || isInfinite value = Nothing
  | fromInteger integer == value = Just integer
  | otherwise = Nothing
  where
    integer = round value
