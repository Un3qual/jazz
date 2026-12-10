-- | Public export selection and operator fixity transport from prepared module views.
module Jazz.Compiler.Modules.Resolver.Exports
  ( resolvePublicExports,
  )
where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Functor.Identity (Identity (..))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    DiagnosticLabelRole (PreviousExport),
    SourceSpan,
    appendDiagnosticSecondaryLabel,
    mkModuleError,
    setDiagnosticPrimarySpan,
    setDiagnosticSubject,
  )
import Jazz.Compiler.Diagnostics.Modules (ModuleErrorCause (PublicExportError), PublicExportFailure (..))
import Jazz.Compiler.Modules.Exports
  ( ExportSelectionError (MissingExport, MissingTypeConstructor),
    ExportTable,
    LocatedModuleExportName (locatedModuleExportSpan),
    ModuleExport (..),
    ModuleExportSelector (..),
    ModuleTypeConstructorSelector (SelectedTypeConstructors),
    collisionNamespaces,
    declarationExportNames,
    exportInventoryEntries,
    exportTargets,
    locatedModuleExportName,
    mergeExportGroup,
    moduleExportSelectorName,
    moduleExportSelectorSpan,
    restrictExportTable,
    selectModuleExportSelector,
    traverseExportTargetsWithKey,
    unionExportTablesWithTargets,
    unqualifiedModuleExportSelector,
  )
import Jazz.Compiler.Modules.Identity
  ( ModulePath,
    SourceUnitOwner,
    renderModulePath,
    sourceUnitOwnerPath,
  )
import Jazz.Compiler.Modules.ImportScope
  ( ImportedModule (importedModuleEntries),
    ValidatedImportScope (importScopeAliases),
    unqualifiedImportViews,
  )
import Jazz.Compiler.Modules.Interface (ModuleEntry, moduleEntryName)
import Jazz.Compiler.Name
  ( NameNamespace (..),
    isOperatorIdentifier,
    mkIdentifier,
  )

-- Shared views are computed once for the source-ordered export selection pass.
data PublicExportContext = PublicExportContext
  { publicExportSourcePath :: FilePath,
    publicExportModulePath :: ModulePath,
    publicExportLocalView :: ExportTable ModuleEntry,
    publicExportImportedViews :: Map ModuleExport (NonEmpty (ExportTable ModuleEntry)),
    publicExportImportScope :: ValidatedImportScope
  }

type PublicExportSelection = ExportTable (ModuleEntry, SourceSpan)

resolvePublicExports ::
  FilePath ->
  SourceUnitOwner ->
  Maybe [ModuleExportSelector] ->
  ExportTable ModuleEntry ->
  ValidatedImportScope ->
  Either Diagnostic (ExportTable ModuleEntry)
resolvePublicExports
  sourcePath
  owner
  maybeExplicitExports
  localEntries
  scope =
    case maybeExplicitExports of
      Nothing ->
        Right defaultExports
      -- Project strictly so temporary locations cannot survive behind target thunks.
      Just declarations ->
        runIdentity . traverseExportTargetsWithKey (\_ -> Identity . fst)
          <$> foldM (selectPublicExport context) mempty declarations
    where
      context = preparePublicExportContext sourcePath owner localEntries scope
      defaultExports =
        restrictExportTable
          ( Set.filter
              (not . isOperatorIdentifier . mkIdentifier . moduleExportName)
              (exportInventoryEntries localEntries)
          )
          (publicExportLocalView context)

preparePublicExportContext ::
  FilePath ->
  SourceUnitOwner ->
  ExportTable ModuleEntry ->
  ValidatedImportScope ->
  PublicExportContext
preparePublicExportContext sourcePath owner localEntries scope =
  PublicExportContext
    { publicExportSourcePath = sourcePath,
      publicExportModulePath = sourceUnitOwnerPath owner,
      publicExportLocalView = localEntries,
      publicExportImportedViews = importedViews,
      publicExportImportScope = scope
    }
  where
    importedViews =
      Map.fromListWith
        (<>)
        [ (entry, exports :| [])
        | exports <- unqualifiedImportViews scope,
          entry <- Map.keys (exportTargets exports)
        ]

-- Group selection uses the inventory owning that type/class. Local declarations
-- take precedence per namespace; imported views have already passed collision checks.
selectPublicExport ::
  PublicExportContext ->
  PublicExportSelection ->
  ModuleExportSelector ->
  Either Diagnostic PublicExportSelection
selectPublicExport context accumulated authored = do
  views <- case alias of
    Just name -> case selectedAlias of
      Just imported -> pure [(selector, importedModuleEntries imported)]
      Nothing -> Left (failure (UnknownExportAlias name) at)
    Nothing ->
      pure
        [ (part, view)
        | (entry, part) <- parts,
          Just view <- [visibleView entry]
        ]
  if null views
    then Left (failure (InvalidExportSelection (MissingExport authored)) at)
    else foldM select accumulated views
  where
    (alias, selector) = unqualifiedModuleExportSelector authored
    at = moduleExportSelectorSpan authored
    parts = case selector of
      ModuleExportSelector Nothing located ->
        [ (ModuleExport namespace (locatedModuleExportName located), ModuleExportSelector (Just namespace) located)
        | namespace <- [ValueNamespace, ConstructorNamespace, TypeNamespace, CapabilityNamespace]
        ]
      ModuleExportSelector (Just namespace) located ->
        [(ModuleExport namespace (locatedModuleExportName located), selector)]
      ModuleTypeExportSelector located _ -> [(ModuleExport TypeNamespace (locatedModuleExportName located), selector)]
    locals = publicExportLocalView context
    imports = publicExportImportedViews context
    visibleView entry
      | Map.member entry (exportTargets locals) = Just locals
      | otherwise = mergeExportGroup entry <$> Map.lookup entry imports
    selectedAlias = alias >>= flip Map.lookup (importScopeAliases (publicExportImportScope context))
    available = case selectedAlias of
      Just imported -> declarationExportNames (importedModuleEntries imported)
      Nothing -> Set.fromList (map moduleExportName (Map.keys (exportTargets locals) <> Map.keys imports))
    failure = publicExportFailure context authored available
    entryOrigin = selectedEntryOrigin authored
    selectionError problem = case problem of
      MissingExport _ -> failure (InvalidExportSelection (MissingExport authored)) at
      MissingTypeConstructor _ name ->
        setDiagnosticSubject
          (locatedModuleExportName name)
          (failure (InvalidExportSelection problem) (locatedModuleExportSpan name))
    select published (part, inventory) = do
      selected <- first selectionError (selectModuleExportSelector part inventory)
      targets <- foldM admit (exportTargets published) (Map.toAscList (exportTargets selected))
      pure (unionExportTablesWithTargets targets published selected)
    admit targets (key, target) =
      case [ origin
           | namespace <- collisionNamespaces (moduleExportNamespace key),
             Just (previous, origin) <- [Map.lookup (key {moduleExportNamespace = namespace}) targets],
             moduleEntryName previous /= moduleEntryName target
           ] of
        -- A related location must not retain its earlier constructor selector.
        origin : _ ->
          let (entrySpan, subject) = entryOrigin key
           in origin `seq`
                Left $
                  appendDiagnosticSecondaryLabel origin PreviousExport $
                    setDiagnosticSubject subject (failure (ConflictingPublicExport (moduleExportName key)) entrySpan)
        [] -> pure (Map.insertWith (const id) key (target, fst (entryOrigin key)) targets)

selectedEntryOrigin :: ModuleExportSelector -> ModuleExport -> (SourceSpan, Text)
selectedEntryOrigin selector = origin
  where
    origins = case selector of
      ModuleTypeExportSelector _ (SelectedTypeConstructors constructors) ->
        Map.fromListWith
          (\_ earlier -> earlier)
          [ (locatedModuleExportName name, (locatedModuleExportSpan name, locatedModuleExportName name))
          | name <- toList constructors
          ]
      _ -> Map.empty
    origin entry
      | moduleExportNamespace entry == ConstructorNamespace,
        Just selected <- Map.lookup (moduleExportName entry) origins =
          selected
      | otherwise = (moduleExportSelectorSpan selector, moduleExportSelectorName selector)

publicExportFailure ::
  PublicExportContext -> ModuleExportSelector -> Set Text -> PublicExportFailure -> SourceSpan -> Diagnostic
publicExportFailure context authored available failure at =
  setDiagnosticSubject (moduleExportSelectorName authored) $
    setDiagnosticPrimarySpan at $
      mkModuleError
        ( PublicExportError
            (publicExportSourcePath context)
            (renderModulePath (publicExportModulePath context))
            authored
            available
            failure
        )
