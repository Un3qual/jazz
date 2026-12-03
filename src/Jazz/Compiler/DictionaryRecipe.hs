{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Dictionary construction shared across checked, template and executable code.
-- References and supplied parameters remain specific to their owning stage.
module Jazz.Compiler.DictionaryRecipe
  ( DictionaryRecipe (..),
    traverseDictionaryRecipe,
  )
where

import Control.DeepSeq (NFData)
import GHC.Generics (Generic)

data DictionaryRecipe implementation parameter detail
  = DictionaryParameter parameter detail
  | DictionaryImplementation implementation [DictionaryRecipe implementation parameter detail]
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

-- Parameter substitution may supply a complete proof, including a projection.
traverseDictionaryRecipe ::
  (Applicative f) =>
  (implementation -> f reference) ->
  (parameter -> detail -> f (DictionaryRecipe reference argument context)) ->
  DictionaryRecipe implementation parameter detail ->
  f (DictionaryRecipe reference argument context)
traverseDictionaryRecipe reference parameter = go
  where
    go (DictionaryParameter value detail) = parameter value detail
    go (DictionaryImplementation implementation arguments) =
      DictionaryImplementation <$> reference implementation <*> traverse go arguments
{-# INLINEABLE traverseDictionaryRecipe #-}
