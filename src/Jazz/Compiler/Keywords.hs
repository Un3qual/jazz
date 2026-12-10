{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Reserved syntax words shared by tokenization and command-line module paths.
module Jazz.Compiler.Keywords (Keyword (..), keywordSpelling, lookupKeyword) where

import Control.DeepSeq (NFData)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import GHC.Generics (Generic)

data Keyword
  = KeywordModule
  | KeywordImport
  | KeywordAs
  | KeywordData
  | KeywordValue
  | KeywordType
  | KeywordConstructor
  | KeywordClass
  | KeywordImpl
  | KeywordOperator
  | KeywordIf
  | KeywordThen
  | KeywordElse
  | KeywordCase
  | KeywordOf
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

lookupKeyword :: Text -> Maybe Keyword
lookupKeyword text = Map.lookup text keywords

keywords :: Map.Map Text Keyword
keywords = Map.fromList [(keywordSpelling keyword, keyword) | keyword <- [minBound .. maxBound]]

keywordSpelling :: Keyword -> Text
keywordSpelling keyword = case keyword of
  KeywordModule -> "module"
  KeywordImport -> "import"
  KeywordAs -> "as"
  KeywordData -> "data"
  KeywordValue -> "value"
  KeywordType -> "type"
  KeywordConstructor -> "constructor"
  KeywordClass -> "class"
  KeywordImpl -> "impl"
  KeywordOperator -> "operator"
  KeywordIf -> "if"
  KeywordThen -> "then"
  KeywordElse -> "else"
  KeywordCase -> "case"
  KeywordOf -> "of"
