{-# LANGUAGE OverloadedStrings #-}

-- | Interim effect markers derived from identifier spelling. The full effect
-- system is planned separately; an unmarked name does not establish purity.
module Jazz.Compiler.EffectMarker
  ( EffectMarker (..),
    nameEffectMarker,
  )
where

import Data.Text (Text)
import qualified Data.Text as Text

-- | Effect marker inferred from a binding or callee name.
data EffectMarker
  = Unmarked
  | Marked
  deriving (Eq)

-- | Collapse the current naming convention into a stable enum so downstream
-- phases do not need to know how the marker is spelled.
nameEffectMarker :: Text -> EffectMarker
nameEffectMarker name =
  if Text.isSuffixOf "!" name
    then Marked
    else Unmarked
