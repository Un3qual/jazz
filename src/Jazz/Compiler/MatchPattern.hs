{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE DerivingStrategies #-}

-- Checking fixes the match structure. Lowering assigns its binders addresses.
module Jazz.Compiler.MatchPattern (MatchPattern (..)) where

import Control.DeepSeq (NFData)
import GHC.Generics (Generic)
import Jazz.Compiler.Literal (PatternLiteral)
import Jazz.Compiler.Name (ResolvedName)

data MatchPattern binder
  = Ignore
  | Bind binder
  | MatchLiteral PatternLiteral
  | MatchConstructor ResolvedName [MatchPattern binder]
  | MatchList [MatchPattern binder]
  | MatchCons (MatchPattern binder) (MatchPattern binder)
  | MatchTuple [MatchPattern binder]
  | BindAs binder (MatchPattern binder)
  | Alternatives [MatchPattern binder]
  deriving stock (Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData)
