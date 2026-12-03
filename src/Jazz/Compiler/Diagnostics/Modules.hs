{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Immutable module failures and their presentation policy. Path/name spelling
-- is projected at the boundary; inventories and resolution environments expire.
module Jazz.Compiler.Diagnostics.Modules
  ( ModuleErrorCause (..),
    PublicExportFailure (..),
    ParseContext (..),
    SelectionContext (..),
    moduleErrorCode,
    renderModuleError,
    parseContextCode,
    renderParseContext,
  )
where

import Control.DeepSeq (NFData)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Jazz.Compiler.Diagnostics.Catalog (ErrorCode (..))
import Jazz.Compiler.Modules.Exports (ExportSelectionError (..), ModuleExportSelector, locatedModuleExportName, renderModuleExportSelector)
import Jazz.Compiler.Modules.Identity (ModulePathFailure (..))
import Jazz.Compiler.Name (NameNamespace (..))

data PublicExportFailure
  = UnknownExportAlias Text
  | InvalidExportSelection ExportSelectionError
  | ConflictingPublicExport Text
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

data ModuleErrorCause
  = InvalidEntryModulePath ModulePathFailure
  | MissingModuleHeader Text
  | ModuleHeaderMismatch FilePath [Text] [Text]
  | ImportsWithoutLoader
  | InvalidOperatorSelection SelectionContext
  | InvalidOperatorExportNamespace
  | MissingImportSymbol FilePath Text Text Text (Set Text)
  | ImportNameCollision FilePath Text NameNamespace Text Text Text
  | ImportAliasCollision FilePath Text Text Text Text
  | MissingQualifiedImportSymbol Text Text Text Text (Set Text)
  | UnknownImportAlias Text Text Text
  | HiddenImportSymbol Text (Maybe Text) Text Text
  | PublicExportError FilePath Text ModuleExportSelector (Set Text) PublicExportFailure
  | UnresolvedImport Text (Maybe Text) [FilePath]
  | AmbiguousImport Text (Maybe Text) [FilePath]
  | ModuleSourceReadFailure FilePath Text
  | ModuleImportCycle [Text]
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

moduleErrorCode :: ModuleErrorCause -> ErrorCode
moduleErrorCode cause = case cause of
  InvalidEntryModulePath {} -> E4016
  MissingModuleHeader {} -> E4005
  ModuleHeaderMismatch {} -> E4006
  ImportsWithoutLoader -> E4016
  InvalidOperatorSelection ImportSelection -> E1011
  InvalidOperatorSelection ExportSelection -> E4015
  InvalidOperatorExportNamespace -> E4015
  MissingImportSymbol {} -> E4007
  ImportNameCollision {} -> E4008
  ImportAliasCollision {} -> E4009
  MissingQualifiedImportSymbol {} -> E4014
  UnknownImportAlias {} -> E4013
  HiddenImportSymbol _ Nothing _ _ -> E4011
  HiddenImportSymbol _ (Just _) _ _ -> E4012
  PublicExportError {} -> E4015
  UnresolvedImport {} -> E4001
  AmbiguousImport {} -> E4002
  ModuleSourceReadFailure {} -> E4001
  ModuleImportCycle {} -> E4003

renderModuleError :: ModuleErrorCause -> Text
renderModuleError cause = case cause of
  InvalidEntryModulePath EmptyModulePath -> "entry module path cannot be empty"
  InvalidEntryModulePath (EmptyModulePathSegment raw) -> "invalid entry module path '" <> raw <> "': empty path segment"
  InvalidEntryModulePath (InvalidModulePathSegment raw) ->
    "invalid entry module path '"
      <> raw
      <> "': segments must be identifiers"
  MissingModuleHeader name -> "missing module declaration for '" <> name <> "'"
  ModuleHeaderMismatch file expected actual ->
    "module declaration mismatch at '"
      <> Text.pack file
      <> "': expected '"
      <> Text.intercalate "::" expected
      <> "', found '"
      <> Text.intercalate "::" actual
      <> "'"
  ImportsWithoutLoader -> "imports require a module loader"
  InvalidOperatorSelection _ -> "only custom operators can be selected for import or export"
  InvalidOperatorExportNamespace -> "operators belong to the value export namespace"
  MissingImportSymbol file importer imported name available ->
    "import symbol '"
      <> name
      <> "' is not exported by module '"
      <> imported
      <> "' imported by '"
      <> importer
      <> "' in '"
      <> Text.pack file
      <> "'; available exports: "
      <> renderAvailable available
  ImportNameCollision file importer namespace name previous next ->
    "import "
      <> (if namespace == TypeNamespace then "type collision for" else "binding collision for symbol")
      <> " '"
      <> name
      <> "' in module '"
      <> importer
      <> "' at '"
      <> Text.pack file
      <> "'; already imported from '"
      <> previous
      <> "', cannot re-import from '"
      <> next
      <> "'"
  ImportAliasCollision file importer name previous next ->
    "import alias collision for '"
      <> name
      <> "' in module '"
      <> importer
      <> "' at '"
      <> Text.pack file
      <> "'; already aliased to module '"
      <> previous
      <> "', cannot alias module '"
      <> next
      <> "'"
  MissingQualifiedImportSymbol name imported alias importer available ->
    "qualified import symbol '"
      <> name
      <> "' is not exported by module '"
      <> imported
      <> "' imported as '"
      <> alias
      <> "' by '"
      <> importer
      <> "'; available exports: "
      <> Text.intercalate ", " (Set.toAscList available)
  UnknownImportAlias alias importer member ->
    "qualified import alias '"
      <> alias
      <> "' is not declared in module '"
      <> importer
      <> "' while resolving '"
      <> alias
      <> "::"
      <> member
      <> "'"
  HiddenImportSymbol name alias imported importer ->
    "import symbol '"
      <> name
      <> "' is not visible "
      <> maybe "from explicit import" (\label -> "unqualified from alias import '" <> label <> "'") alias
      <> " of module '"
      <> imported
      <> "' by '"
      <> importer
      <> "'"
  PublicExportError file owner selector available failure ->
    ( case failure of
        UnknownExportAlias alias -> "unknown import alias '" <> alias <> "' in"
        InvalidExportSelection (MissingExport _) ->
          "module export "
            <> renderModuleExportSelector selector
            <> " is not declared by"
        InvalidExportSelection (MissingTypeConstructor typeName name) ->
          "module export constructor '"
            <> locatedModuleExportName name
            <> "' is not declared by type '"
            <> typeName
            <> "' in"
        ConflictingPublicExport name -> "conflicting module export '" <> name <> "' in"
    )
      <> " module '"
      <> owner
      <> "' in '"
      <> Text.pack file
      <> "'; available declarations: "
      <> renderAvailable available
  UnresolvedImport name importer paths ->
    "unresolved import '"
      <> name
      <> "'"
      <> importerContext importer
      <> "; looked in "
      <> renderPaths paths
  AmbiguousImport name importer paths ->
    "ambiguous import '"
      <> name
      <> "'"
      <> importerContext importer
      <> "; matched "
      <> renderPaths paths
  ModuleSourceReadFailure file reason -> "could not read module source '" <> Text.pack file <> "': " <> reason
  ModuleImportCycle paths -> "module import cycle detected: " <> Text.intercalate " -> " paths
  where
    importerContext = maybe "" (\name -> " imported by '" <> name <> "'")
    renderPaths = Text.intercalate ", " . map Text.pack

renderAvailable :: Set Text -> Text
renderAvailable names
  | Set.null names = "<none>"
  | otherwise = Text.intercalate ", " (Set.toAscList names)

data ParseContext = StandaloneParse | PreludeParse | ModuleParse FilePath
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

parseContextCode :: ParseContext -> ErrorCode
parseContextCode StandaloneParse = E0001
parseContextCode PreludeParse = E0002
parseContextCode ModuleParse {} = E4004

renderParseContext :: ParseContext -> Text
renderParseContext StandaloneParse = "parse error: "
renderParseContext PreludeParse = "prelude parse error: "
renderParseContext (ModuleParse file) = "module parse error at '" <> Text.pack file <> "': "

data SelectionContext = ImportSelection | ExportSelection
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)
