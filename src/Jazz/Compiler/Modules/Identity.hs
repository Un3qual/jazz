{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Nominal identities shared by module discovery and name resolution.
module Jazz.Compiler.Modules.Identity
  ( SourceUnitOwner (..),
    sourceUnitOwnerPath,
    ModulePath,
    SourceFile,
    ModuleQualifier,
    ModuleIdentity (..),
    mkModulePath,
    mkModuleQualifier,
    mkSourceFile,
    sourceFilePath,
    moduleIdentity,
    moduleQualifierIdentifier,
    preludeModulePath,
    standaloneModulePath,
    standaloneSourceFile,
    parseModulePath,
    ModulePathFailure (..),
    modulePathSegments,
    modulePathTextSegments,
    renderModulePath,
    modulePathRelativeFile,
  )
where

import Control.DeepSeq (NFData (rnf), force)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Jazz.Compiler.Identifier
  ( Identifier,
    IdentifierLike (identifierText),
    isIdentifierContinuationCharacter,
    isIdentifierStartCharacter,
    mkIdentifier,
  )
import Jazz.Compiler.Keywords (lookupKeyword)
import System.FilePath (joinPath)

-- Prepare the shared segments on first demand; every construction route below
-- maintains that invariant, so repeated forcing need not walk the path again.
newtype ModulePath = ModulePath (NonEmpty Identifier)
  deriving stock (Eq, Ord, Show)

instance NFData ModulePath where
  rnf (ModulePath segments) = segments `seq` ()

-- | Distinguish the ambient prelude from an ordinary module with the same path.
data SourceUnitOwner
  = StandaloneSourceUnit ModulePath
  | NamedSourceUnit ModulePath
  | PreludeSourceUnit ModulePath
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

sourceUnitOwnerPath :: SourceUnitOwner -> ModulePath
sourceUnitOwnerPath (StandaloneSourceUnit path) = path
sourceUnitOwnerPath (NamedSourceUnit path) = path
sourceUnitOwnerPath (PreludeSourceUnit path) = path

newtype SourceFile = SourceFile FilePath
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

newtype ModuleQualifier = ModuleQualifier Identifier
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

data ModuleIdentity = ModuleIdentity
  { moduleIdentityPath :: ModulePath,
    moduleIdentitySource :: SourceFile
  }
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

mkModulePath :: NonEmpty Identifier -> ModulePath
mkModulePath segments = ModulePath (force segments)

mkModuleQualifier :: Identifier -> ModuleQualifier
mkModuleQualifier = ModuleQualifier

moduleQualifierIdentifier :: ModuleQualifier -> Identifier
moduleQualifierIdentifier (ModuleQualifier identifier) = identifier

-- | The single nominal path shared by bundled, explicit, and absent prelude
-- artifacts and by standalone/module inference and runtime ownership.
preludeModulePath :: ModulePath
preludeModulePath = mkModulePath (NonEmpty.singleton (mkIdentifier "Prelude"))

-- | Nominal owner for declarations compiled from a source without a module
-- header. This is a real non-empty identity, not a sentinel encoding.
standaloneModulePath :: ModulePath
standaloneModulePath = mkModulePath (NonEmpty.singleton (mkIdentifier "Standalone"))

mkSourceFile :: FilePath -> SourceFile
mkSourceFile = SourceFile

sourceFilePath :: SourceFile -> FilePath
sourceFilePath (SourceFile path) = path

moduleIdentity :: ModulePath -> SourceFile -> ModuleIdentity
moduleIdentity = ModuleIdentity

data ModulePathFailure
  = EmptyModulePath
  | EmptyModulePathSegment Text
  | InvalidModulePathSegment Text
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

parseModulePath :: Text -> Either ModulePathFailure ModulePath
parseModulePath raw
  | Text.null raw = Left EmptyModulePath
  | any Text.null segments = Left (EmptyModulePathSegment raw)
  | not (all isValidSegment segments) = Left (InvalidModulePathSegment raw)
  | Just names <- NonEmpty.nonEmpty segments = Right (mkModulePath (fmap mkIdentifier names))
  | otherwise = Left EmptyModulePath
  where
    segments = Text.splitOn "::" raw
    isValidSegment segment = case Text.uncons segment of
      Nothing -> False
      Just (firstChar, restChars) ->
        isIdentifierStartCharacter firstChar
          && Text.all isIdentifierContinuationCharacter restChars
          && isNothing (lookupKeyword segment)

modulePathSegments :: ModulePath -> NonEmpty Identifier
modulePathSegments (ModulePath segments) = segments

modulePathTextSegments :: ModulePath -> NonEmpty Text
modulePathTextSegments = fmap identifierText . modulePathSegments

renderModulePath :: ModulePath -> Text
renderModulePath = Text.intercalate "::" . NonEmpty.toList . modulePathTextSegments

modulePathRelativeFile :: String -> ModulePath -> FilePath
modulePathRelativeFile extension =
  (<> extension)
    . joinPath
    . map (Text.unpack . identifierText)
    . NonEmpty.toList
    . modulePathSegments

-- | Synthetic identity for an in-memory source artifact.
standaloneSourceFile :: SourceFile
standaloneSourceFile = mkSourceFile "<standalone>"
