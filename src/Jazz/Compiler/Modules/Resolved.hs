-- | Public resolved graph access. Construction stays inside normalizing resolution.
module Jazz.Compiler.Modules.Resolved
  ( ResolvedModule,
    ResolvedPrelude (..),
    ModuleNames,
    ModuleEntry (..),
    moduleEntryName,
    moduleEntryReference,
    moduleEntryOperator,
    moduleOperators,
    DeclaredImportExposure (..),
    ModuleImport (..),
    importAlias,
    resolvedModuleIdentity,
    resolvedModuleRoot,
    resolvedModuleOwner,
    resolvedModuleScope,
    resolvedModuleDeclarations,
    resolvedModuleNames,
    resolvedModuleExportedBindings,
    resolvedModuleNamesContext,
    resolvedModuleImportScope,
    resolvedModulePath,
    preludeNames,
  )
where

import Jazz.Compiler.AST (DeclaredImportExposure (..), ModuleImport (..), importAlias)
import Jazz.Compiler.Modules.Interface
  ( ModuleEntry (..),
    ModuleNames,
    moduleEntryName,
    moduleEntryOperator,
    moduleEntryReference,
    moduleOperators,
  )
import Jazz.Compiler.Modules.Resolved.Internal
