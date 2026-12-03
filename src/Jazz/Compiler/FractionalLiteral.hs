{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Source-exact metadata for decimal fractional literals.
module Jazz.Compiler.FractionalLiteral
  ( FractionalLiteralSource,
    fractionalLiteralToRational,
    mkFractionalLiteralSource,
  )
where

import Control.DeepSeq (NFData)
import Data.Ratio
  ( (%),
  )
import GHC.Generics (Generic)

-- | Preserve enough decimal source structure to validate literal conversions
-- before binary floating-point rounding can hide boundary cases.
data FractionalLiteralSource = FractionalLiteralSource Integer Integer Integer
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

mkFractionalLiteralSource :: Integer -> Integer -> Int -> FractionalLiteralSource
mkFractionalLiteralSource wholePart fractionalPart fractionalDigitCount =
  FractionalLiteralSource wholePart signedFractionalPart (10 ^ fractionalDigitCount)
  where
    signedFractionalPart
      | wholePart < 0 = negate (abs fractionalPart)
      | otherwise = abs fractionalPart

fractionalLiteralToRational :: FractionalLiteralSource -> Rational
fractionalLiteralToRational (FractionalLiteralSource wholePart fractionalPart fractionalScale) =
  ((wholePart * fractionalScale) + fractionalPart) % fractionalScale
