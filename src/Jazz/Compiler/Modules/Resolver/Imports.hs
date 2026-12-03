{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Import visibility validation and declaration views.
module Jazz.Compiler.Modules.Resolver.Imports (validateImportBindings, ValidatedImportScope, emptyImportScope) where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Lazy as LazyMap
import Data.Map.Strict
  ( Map,
  )
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, listToMaybe)
import qualified Data.Sequence as Seq
import Data.Set
  ( Set,
  )
import Data.Text
  ( Text,
  )
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    DiagnosticLabelRole (PreviousImport),
    SourceSpan,
    appendDiagnosticSecondaryLabel,
    mkModuleError,
    setDiagnosticPrimarySpan,
    setDiagnosticSubject,
  )
import Jazz.Compiler.Diagnostics.Modules (ModuleErrorCause (..))
import Jazz.Compiler.Invariant (requireInvariant)
import Jazz.Compiler.Modules.Exports
  ( ExportTable,
    LocatedModuleExportName (locatedModuleExportSpan),
    ModuleExport (..),
    collisionNamespaces,
    declarationExportNames,
    exportTargets,
    locatedModuleExportName,
    restrictExportTable,
    selectExportKeys,
  )
import Jazz.Compiler.Modules.Identity
  ( ModulePath,
    moduleQualifierIdentifier,
    renderModulePath,
  )
import Jazz.Compiler.Modules.ImportScope
import qualified Jazz.Compiler.Modules.Resolved as Resolved
import Jazz.Compiler.Name
  ( NameNamespace (..),
    QualifiedName (..),
    identifierText,
    mkIdentifier,
    mkOperatorIdentifier,
  )

importQualifierText :: Resolved.ModuleImport -> Maybe Text
importQualifierText = fmap (identifierText . moduleQualifierIdentifier) . Resolved.importAlias

-- | Build import visibility after parsing the body, once dependency exports
-- are available. Alias, selection and collision errors retain declaration order.
validateImportBindings ::
  FilePath ->
  ModulePath ->
  [Resolved.ModuleImport] ->
  Map ModulePath Resolved.ModuleNames ->
  Either Diagnostic ValidatedImportScope
validateImportBindings sourcePath importerPath imports facts =
  finish <$> foldM (validateImport (ImportValidationContext sourcePath importerPath facts)) emptyImportScope imports
  where
    finish scope = scope {importScopeViews = LazyMap.map reverse (importScopeViews scope)}

data ImportValidationContext = ImportValidationContext
  { validationSourcePath :: FilePath,
    validationImporterPath :: ModulePath,
    validationDependencies :: Map ModulePath Resolved.ModuleNames
  }

validateImport ::
  ImportValidationContext ->
  ValidatedImportScope ->
  Resolved.ModuleImport ->
  Either Diagnostic ValidatedImportScope
validateImport context current declaration = do
  validateImportAlias context (importScopeAliases current) declaration
  let dependency =
        requireInvariant
          "validated import has no resolved dependency"
          (Map.lookup (Resolved.importedModule declaration) (validationDependencies context))
      inventory = dependency
  selected <- validateImportSelection context declaration inventory
  let alias = importQualifierText declaration
      imported = ImportedModule (importOrigin declaration) selected
      newOperators =
        [ ( Resolved.moduleImportSpan declaration,
            QualifiedName
              (mkOperatorIdentifier symbol)
              ()
              [(mkIdentifier qualifier, ()) | qualifier <- maybe [] pure alias],
            info
          )
        | (ModuleExport ValueNamespace symbol, binding) <- Map.toAscList (exportTargets selected),
          isJust alias || Map.notMember symbol (importedNames ValueNamespace current),
          Just info <- [Resolved.moduleEntryOperator binding]
        ]
  collected <- case alias of
    Just _ -> pure current
    Nothing -> collectImportNames context declaration (exportTargets selected) current
  let hiddenEntries =
        [key | key <- Map.keys (exportTargets inventory), isJust alias || Map.notMember key (exportTargets selected)]
      addHidden hidden key =
        Map.insertWith
          (const id)
          (moduleExportNamespace key, moduleExportName key)
          (importOrigin declaration, alias)
          hidden
  pure
    collected
      { importScopeAliases =
          maybe
            (importScopeAliases collected)
            (\name -> Map.insert name imported (importScopeAliases collected))
            alias,
        importScopeHiddenNames = foldl' addHidden (importScopeHiddenNames collected) hiddenEntries,
        importScopeOperators = importScopeOperators collected <> Seq.fromList newOperators,
        importScopeViews =
          Map.insertWith
            (<>)
            (Resolved.importedModule declaration)
            [ImportView (isJust alias) selected]
            (importScopeViews collected)
      }

importOrigin :: Resolved.ModuleImport -> BindingOrigin
importOrigin importDecl =
  BindingOrigin (Resolved.importedModule importDecl) (Resolved.moduleImportSpan importDecl)

validateImportAlias ::
  ImportValidationContext ->
  Map Text ImportedModule ->
  Resolved.ModuleImport ->
  Either Diagnostic ()
validateImportAlias context aliases declaration
  | Just alias <- importQualifierText declaration,
    Just previous <- Map.lookup alias aliases =
      Left
        ( mkImportCollisionError
            ImportAliasCollision
            (validationSourcePath context)
            (validationImporterPath context)
            alias
            (importedModuleOrigin previous)
            declaration
        )
  | otherwise = pure ()

validateImportSelection ::
  ImportValidationContext ->
  Resolved.ModuleImport ->
  ExportTable Resolved.ModuleEntry ->
  Either Diagnostic (ExportTable Resolved.ModuleEntry)
validateImportSelection context declaration inventory =
  case Resolved.importExposure declaration of
    Resolved.DeclaredImportAll _ -> pure inventory
    Resolved.DeclaredImportOnly names ->
      first missing $
        (`restrictExportTable` inventory)
          <$> selectExportKeys Nothing (NonEmpty.toList names) inventory
  where
    missing selector =
      mkMissingImportSymbolError
        (validationSourcePath context)
        (validationImporterPath context)
        (locatedModuleExportName selector)
        (locatedModuleExportSpan selector)
        declaration
        (declarationExportNames inventory)

-- Materialize suggestions so a diagnostic cannot retain dependency entries.
mkMissingImportSymbolError ::
  FilePath ->
  ModulePath ->
  Text ->
  SourceSpan ->
  Resolved.ModuleImport ->
  Set Text ->
  Diagnostic
mkMissingImportSymbolError sourcePath importerPath symbolName at importDecl exportedSymbols =
  exportedSymbols `seq`
    setDiagnosticSubject symbolName $
      setDiagnosticPrimarySpan at $
        mkModuleError
          ( MissingImportSymbol
              sourcePath
              (renderModulePath importerPath)
              (renderModulePath (Resolved.importedModule importDecl))
              symbolName
              exportedSymbols
          )

{-# INLINE mkImportCollisionError #-}
mkImportCollisionError ::
  (FilePath -> Text -> Text -> Text -> Text -> ModuleErrorCause) ->
  FilePath ->
  ModulePath ->
  Text ->
  BindingOrigin ->
  Resolved.ModuleImport ->
  Diagnostic
mkImportCollisionError collision sourcePath importerPath name previous importDecl =
  setDiagnosticSubject name $
    appendDiagnosticSecondaryLabel (bindingOriginSpan previous) PreviousImport $
      setDiagnosticPrimarySpan (Resolved.moduleImportSpan importDecl) $
        mkModuleError
          ( collision
              sourcePath
              (renderModulePath importerPath)
              name
              (renderModulePath (bindingOriginModulePath previous))
              (renderModulePath (Resolved.importedModule importDecl))
          )

-- Values and constructors share expression spelling; original identity admits
-- repeated imports through diamonds without admitting distinct declarations.
collectImportNames ::
  ImportValidationContext ->
  Resolved.ModuleImport ->
  Map ModuleExport Resolved.ModuleEntry ->
  ValidatedImportScope ->
  Either Diagnostic ValidatedImportScope
collectImportNames context declaration bindings scope = do
  names <- foldM add (importScopeNames scope) (Map.toAscList bindings)
  pure scope {importScopeNames = names}
  where
    origin = importOrigin declaration
    add names (ModuleExport namespace name, entry) =
      case listToMaybe
        [ previous
        | space <- collisionNamespaces namespace,
          Just previous <- [Map.lookup name (Map.findWithDefault Map.empty space names)]
        ] of
        Just previous
          | importedBindingTarget previous == Resolved.moduleEntryName entry -> pure names
          | otherwise ->
              Left
                ( mkImportCollisionError
                    (\file importer -> ImportNameCollision file importer namespace)
                    (validationSourcePath context)
                    (validationImporterPath context)
                    name
                    (importedBindingOrigin previous)
                    declaration
                )
        Nothing ->
          pure (Map.insertWith Map.union namespace (Map.singleton name (ImportedBinding entry origin)) names)
