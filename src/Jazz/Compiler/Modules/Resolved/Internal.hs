-- | Single-module resolution products; successful builds retain only public facts and code.
module Jazz.Compiler.Modules.Resolved.Internal where

import Control.DeepSeq (NFData (..))
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Jazz.Compiler.AST
import Jazz.Compiler.Identity (BinderId (..), Declaration (..), ResolvedReference (LexicalReference))
import Jazz.Compiler.LexicalScope (reachableScopeBindingIds)
import Jazz.Compiler.Modules.Exports (exportTargets)
import Jazz.Compiler.Modules.Identity (ModuleIdentity, ModulePath, SourceUnitOwner (NamedSourceUnit), moduleIdentityPath)
import Jazz.Compiler.Modules.ImportScope (ValidatedImportScope)
import Jazz.Compiler.Modules.Interface (ModuleEntry (ModuleTerm), ModuleNames)
import Jazz.Compiler.Modules.Resolver.NameScope (NameResolution (..))

data ResolvedModule = ResolvedModule
  { storedResolvedModuleIdentity :: ModuleIdentity,
    storedResolvedModuleRoot :: NodeId,
    storedResolvedModuleScope :: ResolvedScope,
    storedResolvedModuleDeclarations :: [ResolvedNominal],
    storedModuleNames :: ModuleNames,
    resolvedModuleNamesContext :: NameResolution,
    -- Shared by local warnings and Prelude consumers only when requested.
    resolvedModuleReachableUses :: Set BinderId
  }

-- Force owned inputs, leaving borrowed lookups and derived warning reachability lazy.
instance NFData ResolvedModule where
  rnf value =
    rnf
      ( storedResolvedModuleIdentity value,
        storedResolvedModuleRoot value,
        storedResolvedModuleScope value,
        storedResolvedModuleDeclarations value,
        storedModuleNames value,
        resolvedModuleOwner value,
        resolvedModuleImportScope value,
        nameResolutionSpan (resolvedModuleNamesContext value)
      )

resolvedModuleOwner :: ResolvedModule -> SourceUnitOwner
resolvedModuleOwner = nameResolutionSourceOwner . resolvedModuleNamesContext

resolvedModuleImportScope :: ResolvedModule -> ValidatedImportScope
resolvedModuleImportScope = nameResolutionImportScope . resolvedModuleNamesContext

resolvedModuleIdentity :: ResolvedModule -> ModuleIdentity
resolvedModuleIdentity = storedResolvedModuleIdentity

resolvedModuleRoot :: ResolvedModule -> NodeId
resolvedModuleRoot = storedResolvedModuleRoot

resolvedModuleScope :: ResolvedModule -> ResolvedScope
resolvedModuleScope = storedResolvedModuleScope

resolvedModuleDeclarations :: ResolvedModule -> [ResolvedNominal]
resolvedModuleDeclarations = storedResolvedModuleDeclarations

resolvedModuleNames :: ResolvedModule -> ModuleNames
resolvedModuleNames = storedModuleNames

-- Anonymous standalone declarations have no external users.
exportedBindings :: SourceUnitOwner -> ModuleNames -> Set BinderId
exportedBindings owner exports = case owner of
  NamedSourceUnit _ ->
    Set.fromList
      [ binder
      | ModuleTerm declaration _ <- Map.elems (exportTargets exports),
        LexicalReference binder@(BinderId (binderOwner, _)) <- [declarationReference declaration],
        binderOwner == owner
      ]
  _ -> Set.empty

resolvedModulePath :: ResolvedModule -> ModulePath
resolvedModulePath = moduleIdentityPath . resolvedModuleIdentity

moduleFromScope ::
  ModuleIdentity ->
  NameResolution ->
  NodeId ->
  ResolvedScope ->
  [ResolvedNominal] ->
  ModuleNames ->
  ResolvedModule
moduleFromScope identity names root scope declarations exports =
  ResolvedModule identity root scope declarations exports names (reachableScopeBindingIds roots scope)
  where
    roots = exportedBindings (nameResolutionSourceOwner names) exports

data ResolvedPrelude
  = NoResolvedPrelude
  | ResolvedPrelude Bool ResolvedModule

preludeNames :: ResolvedPrelude -> ModuleNames
preludeNames NoResolvedPrelude = mempty
preludeNames (ResolvedPrelude _ resolved) = resolvedModuleNames resolved
