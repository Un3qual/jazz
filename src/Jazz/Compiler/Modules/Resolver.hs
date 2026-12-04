{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE LambdaCase #-}

-- | Single-unit resolution and source lookup validation. Dependency traversal
-- and module checking belong to Modules.Compiler.
module Jazz.Compiler.Modules.Resolver
  ( ModuleResolutionConfig (..),
    ResolutionContext,
    parseModulePathText,
    resolvePublicExports,
    resolveUnit,
    resolveStandaloneModule,
    resolveModule,
    loadModuleSource,
    mkCycleError,
  )
where

import Control.DeepSeq (NFData, deepseq)
import Control.Monad (foldM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except
  ( runExceptT,
    throwE,
  )
import Data.Bifunctor (first)
import Data.Containers.ListUtils (nubOrd)
import Data.Map.Strict (Map)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import GHC.Generics (Generic)
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    DiagnosticLabelRole (ClosingImportCycle, ImportsModule),
    SourceSpan,
    mkModuleError,
    setDiagnosticPrimaryLabel,
    setDiagnosticSecondaryLabels,
  )
import Jazz.Compiler.Diagnostics.Modules (ModuleErrorCause (..))
import Jazz.Compiler.Modules.Identity
  ( ModuleIdentity (moduleIdentityPath, moduleIdentitySource),
    ModulePath,
    SourceUnitOwner (..),
    modulePathRelativeFile,
    parseModulePath,
    renderModulePath,
    sourceFilePath,
  )
import Jazz.Compiler.Modules.ImportScope
  ( ValidatedImportScope (importScopeOperators),
    emptyImportScope,
  )
import qualified Jazz.Compiler.Modules.Resolved as Resolved
import Jazz.Compiler.Modules.Resolved.Internal (moduleFromScope)
import Jazz.Compiler.Modules.Resolver.Exports
  ( resolvePublicExports,
  )
import Jazz.Compiler.Modules.Resolver.Imports
  ( validateImportBindings,
  )
import Jazz.Compiler.Modules.Resolver.Names
  ( ResolutionContext (..),
    resolveSourceUnitBody,
  )
import Jazz.Compiler.SourceRead (SourceRead (..))
import Jazz.Compiler.SourceUnit
  ( SourceHeader (sourceHeaderExports),
    SourceUnit
      ( sourceUnitHeader,
        sourceUnitIdentity,
        sourceUnitImports
      ),
  )
import System.FilePath (normalise, (</>))

-- | File-system lookup policy for module loading.
parseModulePathText :: Text -> Either Diagnostic ModulePath
parseModulePathText = first (mkModuleError . InvalidEntryModulePath) . parseModulePath

data ModuleResolutionConfig = ModuleResolutionConfig
  { moduleRoots :: [FilePath],
    moduleExtension :: String
  }
  deriving stock (Generic, Eq, Show)
  deriving anyclass (NFData)

-- Standalone resolution remains a single-module operation.
resolveStandaloneModule :: Resolved.ModuleNames -> SourceUnit -> Either Diagnostic Resolved.ResolvedModule
resolveStandaloneModule ambient unit =
  resolveUnit context unit
  where
    context =
      ResolutionContext owner ambient emptyImportScope
    modulePath = moduleIdentityPath (sourceUnitIdentity unit)
    owner = case sourceUnitHeader unit of
      Just _ -> NamedSourceUnit modulePath
      Nothing -> StandaloneSourceUnit modulePath

-- Resolve one identified unit against its ambient scope and direct dependencies.
resolveModule ::
  Resolved.ModuleNames ->
  Map ModulePath Resolved.ModuleNames ->
  SourceUnit ->
  Either Diagnostic Resolved.ResolvedModule
resolveModule ambient dependencies unit = do
  importScope <- validateImportBindings sourcePath modulePath (sourceUnitImports unit) dependencies
  let context =
        ResolutionContext
          owner
          ambient
          importScope
  resolveUnit context unit
  where
    identity = sourceUnitIdentity unit
    sourcePath = sourceFilePath (moduleIdentitySource identity)
    modulePath = moduleIdentityPath identity
    owner = NamedSourceUnit modulePath

loadModuleSource ::
  (Monad m) =>
  ModuleResolutionConfig ->
  (FilePath -> m SourceRead) ->
  [ModulePath] ->
  ModulePath ->
  m (Either Diagnostic (FilePath, Text))
loadModuleSource config loadSource callStack modulePath = do
  let relativePath = modulePathRelativeFile (moduleExtension config) modulePath
      candidatePaths =
        nubOrd
          (map (normalise . (</> relativePath)) (moduleRoots config))
  result <- runExceptT (foldM inspect NoCandidate candidatePaths)
  pure $
    result >>= \case
      NoCandidate -> Left (mkModuleError (UnresolvedImport name importer candidatePaths))
      UniqueCandidate path contents -> Right (path, contents)
      AmbiguousCandidates paths -> Left (mkModuleError (AmbiguousImport name importer (reverse paths)))
  where
    name = renderModulePath modulePath
    importer = renderModulePath <$> listToMaybe callStack
    inspect candidates path = do
      result <- lift (loadSource path)
      case result of
        SourceMissing -> pure candidates
        SourceReadFailed reason ->
          throwE (mkModuleError (ModuleSourceReadFailure path reason))
        SourceLoaded contents -> pure $ case candidates of
          NoCandidate -> UniqueCandidate path contents
          UniqueCandidate firstPath _ -> AmbiguousCandidates [path, firstPath]
          AmbiguousCandidates paths -> AmbiguousCandidates (path : paths)

-- Once ambiguous, retain only paths; later read failures still take precedence.
data SourceCandidates
  = NoCandidate
  | UniqueCandidate FilePath Text
  | AmbiguousCandidates [FilePath]

-- Resolution consumes parsed source directly and certifies a normalized module.
resolveUnit ::
  ResolutionContext ->
  SourceUnit ->
  Either Diagnostic Resolved.ResolvedModule
resolveUnit context unit = do
  (node, body, declarations, local, names) <- resolveSourceUnitBody context (importScopeOperators scope) unit
  exports <-
    resolvePublicExports
      sourcePath
      owner
      (sourceUnitHeader unit >>= sourceHeaderExports)
      local
      scope
  let facts = exports
  -- Close selected declaration identities without walking imported semantic payloads.
  exports `deepseq` pure (moduleFromScope (sourceUnitIdentity unit) names node body declarations facts)
  where
    owner = resolutionSourceOwner context
    scope = resolutionImportScope context
    sourcePath = sourceFilePath (moduleIdentitySource (sourceUnitIdentity unit))

mkCycleError :: ModulePath -> [(ModulePath, Maybe SourceSpan)] -> Maybe SourceSpan -> Diagnostic
mkCycleError repeatedModulePath callStack closingAt =
  maybe id (\spanValue -> setDiagnosticPrimaryLabel spanValue ClosingImportCycle) closingAt $
    setDiagnosticSecondaryLabels
      [ (at, ImportsModule (renderModulePath modulePath))
      | (modulePath, Just at) <- cyclePrefix
      ]
      (mkModuleError (ModuleImportCycle (map renderModulePath cycleTrace)))
  where
    cyclePrefix = takeWhile ((/= repeatedModulePath) . fst) callStack
    cycleTrace = repeatedModulePath : reverse (map fst cyclePrefix) <> [repeatedModulePath]
