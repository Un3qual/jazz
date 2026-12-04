{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | One-based source positions with an optional exclusive endpoint and source.
module Jazz.Compiler.SourceSpan
  ( SourcePath,
    mkSourcePath,
    sourcePathFilePath,
    SourceSpan (..),
    pointSpan,
    rangeSpan,
    qualifySourceSpan,
    sourceSpanStart,
    sourceSpanSortKey,
    spanThrough,
  )
where

import Control.DeepSeq (NFData (rnf), force)
import Data.String (IsString (..))
import GHC.Generics (Generic)

-- | Prepare a shared file name on first demand. The private constructor keeps
-- its payload fully evaluated, so NFData need not walk it for every span.
newtype SourcePath = SourcePath FilePath
  deriving newtype (Eq, Ord, Show)

instance NFData SourcePath where
  rnf (SourcePath path) = path `seq` ()

instance IsString SourcePath where
  fromString = mkSourcePath

mkSourcePath :: FilePath -> SourcePath
mkSourcePath path = SourcePath (force path)

sourcePathFilePath :: SourcePath -> FilePath
sourcePathFilePath (SourcePath path) = path

data SourceSpan = SourceSpan
  { spanLine :: Int,
    spanColumn :: Int,
    sourceSpanEnd :: Maybe (Int, Int),
    spanSourcePath :: Maybe SourcePath
  }
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

pointSpan :: Int -> Int -> SourceSpan
pointSpan line column = SourceSpan line column Nothing Nothing

rangeSpan :: Int -> Int -> Int -> Int -> SourceSpan
rangeSpan line column endLine endColumn = SourceSpan line column (Just (endLine, endColumn)) Nothing

sourceSpanStart :: SourceSpan -> SourceSpan
sourceSpanStart at = at {sourceSpanEnd = Nothing}

-- | Location order does not depend on representation or presence of an extent.
sourceSpanSortKey :: SourceSpan -> (Maybe SourcePath, Int, Int, Maybe (Int, Int))
sourceSpanSortKey at = (spanSourcePath at, spanLine at, spanColumn at, sourceSpanEnd at)

-- | A point endpoint has no known extent, so it cannot extend a range.
spanThrough :: SourceSpan -> SourceSpan -> SourceSpan
spanThrough start end = case sourceSpanEnd end of
  Nothing -> start
  extent -> start {sourceSpanEnd = extent}

qualifySourceSpan :: SourcePath -> SourceSpan -> SourceSpan
qualifySourceSpan sourcePath at = at {spanSourcePath = Just sourcePath}
