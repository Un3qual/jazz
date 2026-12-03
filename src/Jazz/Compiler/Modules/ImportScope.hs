{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Validated import bindings, source spellings and diagnostic provenance.
-- Only import validation constructs populated scopes.
module Jazz.Compiler.Modules.ImportScope
  ( BindingOrigin (..),
    ValidatedImportScope (..),
    ImportedBinding (..),
    ImportedModule (..),
    ImportView (..),
    importedNames,
    importedBindingTarget,
    bindingMethods,
    emptyImportScope,
    unqualifiedImportViews,
    dependencyImportInterface,
  )
where

import Control.DeepSeq (NFData)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Sequence (Seq)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Void (Void)
import GHC.Generics (Generic)
import Jazz.Compiler.Diagnostics (SourceSpan)
import Jazz.Compiler.Identity (CapabilityId (..), CapabilityMethodKey, Declaration (..), ResolvedReference (..))
import Jazz.Compiler.Modules.Exports
  ( ExportTable,
    ModuleExport (..),
    exportTargets,
  )
import Jazz.Compiler.Modules.Identity (ModulePath)
import Jazz.Compiler.Modules.Interface
  ( ModuleEntry (..),
    ModuleInterface,
    interfaceEnvironment,
    moduleEntryName,
    moduleEntryReference,
  )
import Jazz.Compiler.Name
  ( NameNamespace (..),
    QualifiedIdentifier,
    ResolvedName,
  )
import Jazz.Compiler.Operator (OperatorInfo)
import Jazz.Compiler.SemanticDeclarations (DeclarationEnvironment (..))

-- | Origin metadata for imported bindings/aliases used in collision
-- diagnostics.
data BindingOrigin = BindingOrigin
  { bindingOriginModulePath :: ModulePath,
    bindingOriginSpan :: SourceSpan
  }
  deriving stock (Generic)
  deriving anyclass (NFData)

-- An import adds provenance around the original shared public entry.
data ImportedBinding = ImportedBinding
  { importedBindingEntry :: ModuleEntry,
    importedBindingOrigin :: BindingOrigin
  }
  deriving stock (Generic)
  deriving anyclass (NFData)

importedBindingTarget :: ImportedBinding -> ResolvedName
importedBindingTarget = moduleEntryName . importedBindingEntry

data ImportedModule = ImportedModule
  { importedModuleOrigin :: BindingOrigin,
    importedModuleEntries :: ExportTable ModuleEntry
  }
  deriving stock (Generic)
  deriving anyclass (NFData)

-- The dependency view needs selected entries and whether they require an alias.
data ImportView = ImportView Bool (ExportTable ModuleEntry)
  deriving stock (Generic)
  deriving anyclass (NFData)

-- | Successful import validation is the owner of imported visibility. Resolution
-- consumes these namespace-aware targets instead of selecting exports again.
data ValidatedImportScope = ValidatedImportScope
  { importScopeAliases :: Map Text ImportedModule,
    importScopeNames :: Map NameNamespace (Map Text ImportedBinding),
    importScopeHiddenNames :: Map (NameNamespace, Text) (BindingOrigin, Maybe Text),
    importScopeOperators :: Seq (SourceSpan, QualifiedIdentifier, OperatorInfo),
    importScopeViews :: Map ModulePath [ImportView]
  }
  deriving stock (Generic)
  deriving anyclass (NFData)

emptyImportScope :: ValidatedImportScope
emptyImportScope = ValidatedImportScope Map.empty Map.empty Map.empty mempty Map.empty

importedNames :: NameNamespace -> ValidatedImportScope -> Map Text ImportedBinding
importedNames namespace = Map.findWithDefault Map.empty namespace . importScopeNames

unqualifiedImportViews :: ValidatedImportScope -> [ExportTable ModuleEntry]
unqualifiedImportViews scope =
  [entries | views <- Map.elems (importScopeViews scope), ImportView False entries <- views]

dependencyImportInterface :: ValidatedImportScope -> ModulePath -> ModuleInterface -> DeclarationEnvironment Void
dependencyImportInterface scope path interface =
  environment
    { declarationValues = Map.restrictKeys (declarationValues environment) references,
      declarationDataTypes = Map.restrictKeys (declarationDataTypes environment) types
    }
  where
    environment = interfaceEnvironment interface
    views = [selected | ImportView _ selected <- Map.findWithDefault [] path (importScopeViews scope)]
    entries = concatMap (Map.toList . exportTargets) views
    references = Set.fromList [reference | (_, entry) <- entries, Just reference <- [moduleEntryReference entry]]
    types =
      Set.fromList
        [moduleEntryName entry | (public, entry) <- entries, moduleExportNamespace public == TypeNamespace]

-- Qualified lookup indexes accepted class/member selections structurally.
bindingMethods :: ExportTable ModuleEntry -> Map CapabilityMethodKey Declaration
bindingMethods bindings =
  Map.fromList
    [ ((capability, method), key)
    | ModuleTerm key _ <- Map.elems entries,
      CapabilityMethodReference capability@(CapabilityId target) method <- [declarationReference key],
      target `Set.member` classes
    ]
  where
    entries = exportTargets bindings
    classes =
      Set.fromList
        [moduleEntryName entry | (ModuleExport CapabilityNamespace _, entry) <- Map.toList entries]
