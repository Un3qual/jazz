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
import Jazz.Compiler.BuiltinCatalog (float16MaxFinite, numericTypeFloatMax)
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
mkFloatLiteral :: Rational -> NumericType -> Literal
mkFloatLiteral exact target = FloatLiteral value overflow target
  where
    -- Check the authored number before rounding. Demand the stored value
    -- on success so the checked literal releases its exact input.
    overflow = case numericTypeFloatMax target of
      Just limit | abs exact > toRational limit -> Just limit
      _ -> value `seq` Nothing
    value = case target of
      NumericFloat16 -> roundFloat16 exact
      NumericFloat32 -> realToFrac (fromRational exact :: Float)
      _ -> fromRational exact

-- | Narrow an already represented floating value.
roundFloatTarget :: NumericType -> Double -> Double
roundFloatTarget targetType value
  | value == 0 || isNaN value || isInfinite value = value
  | otherwise = case targetType of
      NumericFloat16 -> roundFloat16 value
      NumericFloat32 -> realToFrac (realToFrac value :: Float)
      _ -> value

-- The exponent only selects the binary16 spacing. Round the original input
-- to that grid so a decimal just above a midpoint cannot become a tie.
-- Subnormals have fixed spacing 2^-24, normals have 11 significant bits.
roundFloat16 :: (RealFrac a) => a -> Double
roundFloat16 value
  | value < 0 = negate rounded
  | otherwise = rounded
  where
    magnitude = abs value
    scale = max (-24) (exponent (realToFrac magnitude :: Double) - 11)
    unit = encodeFloat 1 scale :: Double
    rounded
      | magnitude >= realToFrac float16MaxFinite = float16MaxFinite
      | otherwise = encodeFloat (round (magnitude / realToFrac unit)) scale

-- | Recover an integer only when it exactly equals the represented finite value.
floatIntegralValue :: Double -> Maybe Integer
floatIntegralValue value
  | isNaN value || isInfinite value = Nothing
  | fromInteger integer == value = Just integer
  | otherwise = Nothing
  where
    integer = round value
