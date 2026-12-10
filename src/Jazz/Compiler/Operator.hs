{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Shared operator spellings and semantic fixity metadata.
module Jazz.Compiler.Operator
  ( Associativity (..),
    OperatorInfo (..),
    builtinOperatorFunction,
    builtinOperatorInfos,
    declaredOperatorInfoForPrecedence,
    declaredOperatorInfoForTier,
    isBuiltinOperatorSymbol,
    isValidUserOperatorSymbol,
  )
where

import Control.DeepSeq (NFData)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Jazz.Compiler.OperatorSpelling (isOperatorChar, isReservedOperatorSymbol)

-- | Associativity used by the post-parse chain reducer.
data Associativity
  = AssocLeft
  | AssocRight
  | AssocNonAssoc
  deriving (Eq, Show, Generic, NFData)

-- | Fixity information shared by builtin, authored, and imported operators.
data OperatorInfo = OperatorInfo
  { operatorSymbol :: Text,
    operatorPrecedence :: Int,
    operatorAssociativity :: Associativity
  }
  deriving (Eq, Show, Generic, NFData)

-- Precedence follows the public reference. The pipe has fixity only.
builtinOperators :: [(OperatorInfo, Maybe Text)]
builtinOperators =
  [ left "*" 5 "multiply",
    left "/" 5 "divide",
    left "+" 4 "add",
    left "-" 4 "subtract",
    (OperatorInfo "|" 3 AssocLeft, Nothing),
    left "==" 2 "equals",
    left "!=" 2 "differs",
    left "<" 2 "lessThan",
    left "<=" 2 "lessThanOrEqual",
    left ">=" 2 "greaterThanOrEqual",
    left ">" 2 "greaterThan",
    (OperatorInfo "$" 1 AssocRight, Just "apply")
  ]
  where
    left symbol precedence function = (OperatorInfo symbol precedence AssocLeft, Just function)

builtinOperatorInfos :: [OperatorInfo]
builtinOperatorInfos = map fst builtinOperators

builtinOperatorFunctions :: [(Text, Text)]
builtinOperatorFunctions =
  [(operatorSymbol info, function) | (info, Just function) <- builtinOperators]

-- | Function names denoted by the standard executable operator spellings.
builtinOperatorFunction :: Text -> Maybe Text
builtinOperatorFunction symbol = lookup symbol builtinOperatorFunctions

isBuiltinOperatorSymbol :: Text -> Bool
isBuiltinOperatorSymbol symbol = any ((== symbol) . operatorSymbol) builtinOperatorInfos

-- | Declaration tiers run from tightest (1) to loosest (5).
declaredOperatorInfoForTier :: Text -> Integer -> Maybe OperatorInfo
declaredOperatorInfoForTier symbol tier =
  case tier of
    1 -> Just (OperatorInfo symbol 5 AssocLeft)
    2 -> Just (OperatorInfo symbol 4 AssocLeft)
    3 -> Just (OperatorInfo symbol 3 AssocLeft)
    4 -> Just (OperatorInfo symbol 2 AssocLeft)
    5 -> Just (OperatorInfo symbol 1 AssocRight)
    _ -> Nothing

-- | Custom precedence declarations use the reducer's precedence scale
-- directly. Larger numbers bind tighter and custom associativity defaults left.
declaredOperatorInfoForPrecedence :: Text -> Integer -> Maybe OperatorInfo
declaredOperatorInfoForPrecedence symbol precedence
  | precedence >= 1 && precedence <= 99 =
      Just (OperatorInfo symbol (fromInteger precedence) AssocLeft)
  | otherwise =
      Nothing

isValidUserOperatorSymbol :: Text -> Bool
isValidUserOperatorSymbol symbol =
  not (Text.null symbol)
    && Text.all isOperatorChar symbol
    && not (isBuiltinOperatorSymbol symbol)
    && not (isReservedOperatorSymbol symbol)
