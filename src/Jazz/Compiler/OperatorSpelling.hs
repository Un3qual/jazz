{-# LANGUAGE OverloadedStrings #-}

-- | Lexical spelling rules for symbolic tokens.
module Jazz.Compiler.OperatorSpelling (isOperatorChar, isReservedOperatorSymbol) where

import Data.Text (Text)

-- | Characters in a maximal operator token.
isOperatorChar :: Char -> Bool
isOperatorChar char =
  char `elem` ("!$%&*+-/<=>?^|~" :: String)

isReservedOperatorSymbol :: Text -> Bool
isReservedOperatorSymbol symbol =
  symbol `elem` reservedOperatorSymbols

reservedOperatorSymbols :: [Text]
reservedOperatorSymbols =
  [ "=",
    "->",
    "=>",
    "//",
    "/*",
    "*/",
    "--"
  ]
