{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}

-- | Compiler identifiers and their source-spelling operations.
module Jazz.Compiler.Identifier
  ( Identifier,
    QualifiedIdentifier,
    QualifiedName (..),
    nameKey,
    IdentifierLike (..),
    isIdentifierContinuationCharacter,
    isIdentifierStartCharacter,
    mkIdentifier,
    mkOperatorIdentifier,
    isOperatorIdentifier,
  )
where

import Control.DeepSeq (NFData)
import Control.Monad (void)
import Data.Char (isAlpha, isAlphaNum)
import Data.String (IsString (..))
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Jazz.Compiler.EffectMarker (EffectMarker)
import qualified Jazz.Compiler.EffectMarker as EffectMarker

-- | Authored identifiers keep their lexical kind; operator symbols are unmarked.
data Identifier = Identifier Text | OperatorIdentifier Text
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- | A selected name keeps qualification separate from its member spelling.
data QualifiedName location = QualifiedName
  { nameMember :: Identifier,
    nameLocation :: location,
    namePrefix :: [(Identifier, location)]
  }
  deriving stock (Eq, Functor, Generic, Ord, Show)
  deriving anyclass (NFData)

type QualifiedIdentifier = QualifiedName ()

nameKey :: QualifiedName location -> QualifiedIdentifier
nameKey = void

instance IsString (QualifiedName ()) where
  fromString member = QualifiedName (fromString member) () []

instance IdentifierLike (QualifiedName location) where
  identifierText (QualifiedName member _ []) = identifierText member
  identifierText name =
    Text.intercalate
      (Text.pack "::")
      (map (identifierText . fst) (namePrefix name) <> [identifierText (nameMember name)])
  identifierEffectMarker = identifierEffectMarker . nameMember

class IdentifierLike name where
  identifierText :: name -> Text
  identifierEffectMarker :: name -> EffectMarker

instance IdentifierLike Identifier where
  identifierText (Identifier name) = name
  identifierText (OperatorIdentifier symbol) = symbol
  identifierEffectMarker identifier
    | isOperatorIdentifier identifier = EffectMarker.Unmarked
    | otherwise = EffectMarker.nameEffectMarker (identifierText identifier)

mkIdentifier :: Text -> Identifier
mkIdentifier text = case Text.uncons text of
  Just (first, _) | not (isIdentifierStartCharacter first) -> OperatorIdentifier text
  _ -> Identifier text

mkOperatorIdentifier :: Text -> Identifier
mkOperatorIdentifier = OperatorIdentifier

isOperatorIdentifier :: Identifier -> Bool
isOperatorIdentifier OperatorIdentifier {} = True
isOperatorIdentifier _ = False

isIdentifierStartCharacter :: Char -> Bool
isIdentifierStartCharacter character = isAlpha character || character == '_'

isIdentifierContinuationCharacter :: Char -> Bool
isIdentifierContinuationCharacter character =
  isAlphaNum character || character == '_' || character == '\'' || character == '!'

instance IsString Identifier where
  fromString = mkIdentifier . Text.pack
