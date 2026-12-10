{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Internal failures at successful interface publication boundaries.
module Jazz.Compiler.SemanticFacts (SemanticFactInvariantFailure (..)) where

import Control.DeepSeq (NFData)
import GHC.Generics (Generic)
import Jazz.Compiler.Identity (ResolvedReference)
import Jazz.Compiler.Name (ResolvedName)

data SemanticFactInvariantFailure
  = UnclosedExportScheme ResolvedReference
  | MissingExportScheme ResolvedReference
  | MissingExportDeclaration ResolvedName
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)
