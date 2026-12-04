{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Checked coverage patterns and diagnostic witnesses.
module Jazz.Compiler.Validation.PatternCoverage.Pattern
  ( CoverageArm (..),
    PatternCoverageFailure (..),
    CoverageConstructor (..),
    CoveragePattern (..),
    NominalConstructor (..),
    LiteralAtom (..),
    coverageLiteral,
    coverageList,
    coverageInvariant,
    hiddenCoverageConstructors,
    renderCoveragePattern,
  )
where

import Control.DeepSeq (NFData)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Jazz.Compiler.Invariant (invariantFailure)
import Jazz.Compiler.Literal (LiteralAtom (..), PatternLiteral)
import Jazz.Compiler.Name
  ( Name (..),
    NameNamespace (ConstructorNamespace),
    ResolvedName,
    ResolvedUserName (..),
    identifierText,
    renderName,
  )
import Jazz.Compiler.SourceSpan (SourceSpan)

-- Bodies and inference environments are deliberately absent from coverage input.
data CoverageArm = CoverageArm
  { coverageArmPattern :: CoveragePattern,
    coverageArmGuarded :: Bool,
    coverageArmSpan :: SourceSpan
  }

data CoveragePattern
  = CoverageWildcard
  | CoverageConstructor CoverageConstructor [CoveragePattern]
  | CoverageOr [CoveragePattern]
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

data CoverageConstructor
  = CoverageBool Bool
  | CoverageUnit
  | CoverageListNil
  | CoverageListCons
  | CoverageTuple Int
  | CoverageData NominalConstructor
  | CoverageLiteral LiteralAtom
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- Diagnostic nameability is lazy and does not affect nominal identity or order.
data NominalConstructor = NominalConstructor ResolvedName Bool
  deriving stock (Generic, Show)
  deriving anyclass (NFData)

instance Eq NominalConstructor where
  NominalConstructor left _ == NominalConstructor right _ = left == right

instance Ord NominalConstructor where
  compare (NominalConstructor left _) (NominalConstructor right _) = compare left right

-- Checking constructs these views with its accepted children, without a rewalk.
coverageLiteral :: PatternLiteral -> CoveragePattern
coverageLiteral literal = CoverageConstructor (either CoverageBool CoverageLiteral literal) []

coverageList :: [CoveragePattern] -> CoveragePattern
coverageList =
  foldr
    (\first rest -> CoverageConstructor CoverageListCons [first, rest])
    (CoverageConstructor CoverageListNil [])

coverageInvariant :: Text -> value
coverageInvariant reason = invariantFailure (Text.unpack ("internal pattern coverage invariant: " <> reason))

renderCoveragePattern :: CoveragePattern -> Text
renderCoveragePattern patternValue = Text.concat (renderPatternChunks patternValue [])

-- Carry the final chunk tail through nesting instead of copying rendered children.
renderPatternChunks :: CoveragePattern -> [Text] -> [Text]
renderPatternChunks patternValue rest =
  case patternValue of
    CoverageWildcard -> "_" : rest
    CoverageOr alternatives -> renderSeparatedPatterns " | " renderPatternChunks alternatives rest
    CoverageConstructor constructor fields -> case constructor of
      CoverageBool value -> (if value then "True" else "False") : rest
      CoverageUnit -> "()" : rest
      CoverageListNil -> "[]" : rest
      CoverageListCons ->
        case fields of
          [headPattern, tailPattern] ->
            "[" : renderPatternAtomChunks headPattern (" | " : renderPatternAtomChunks tailPattern ("]" : rest))
          _ -> "_" : rest
      CoverageTuple _ -> "(" : renderSeparatedPatterns ", " renderPatternAtomChunks fields (")" : rest)
      CoverageData (NominalConstructor name canBeNamed)
        | canBeNamed ->
            renderCoverageConstructorName name
              : foldr (\field tailChunks -> " " : renderPatternAtomChunks field tailChunks) rest fields
        | otherwise -> "_" : rest
      CoverageLiteral literal -> renderLiteral literal : rest

renderSeparatedPatterns ::
  Text -> (CoveragePattern -> [Text] -> [Text]) -> [CoveragePattern] -> [Text] -> [Text]
renderSeparatedPatterns separator render patterns rest = case patterns of
  [] -> rest
  first : others ->
    render first (foldr (\patternValue tailChunks -> separator : render patternValue tailChunks) rest others)

renderCoverageConstructorName :: ResolvedName -> Text
renderCoverageConstructorName name =
  case name of
    UserName (ResolvedUserName _ ConstructorNamespace member) -> identifierText member
    _ -> renderName name

hiddenCoverageConstructors :: CoveragePattern -> [ResolvedName]
hiddenCoverageConstructors = Set.toAscList . collect
  where
    collect (CoverageConstructor constructor fields) =
      ( case constructor of
          CoverageData (NominalConstructor name False) -> Set.singleton name
          _ -> Set.empty
      )
        <> foldMap collect fields
    collect (CoverageOr patterns) = foldMap collect patterns
    collect _ = Set.empty

renderPatternAtomChunks :: CoveragePattern -> [Text] -> [Text]
renderPatternAtomChunks patternValue rest =
  case patternValue of
    CoverageConstructor (CoverageData _) (_ : _) -> grouped
    CoverageOr {} -> grouped
    _ -> renderPatternChunks patternValue rest
  where
    grouped = "(" : renderPatternChunks patternValue (")" : rest)

renderLiteral :: LiteralAtom -> Text
renderLiteral literal = case literal of
  IntegerAtom value -> Text.pack (show value)
  CharacterAtom value -> Text.pack (show value)
  TextAtom value -> Text.pack (show value)

data PatternCoverageFailure
  = NonExhaustivePattern CoveragePattern
  | UnreachablePatternArm Int
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)
