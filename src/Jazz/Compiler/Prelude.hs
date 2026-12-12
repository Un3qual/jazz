{-# LANGUAGE DataKinds #-}

-- | Explicit prelude preparation boundary shared by standalone and module flows.
module Jazz.Compiler.Prelude
  ( PreludeSource (..),
    preparePrelude,
  )
where

import Data.Text (Text)
import Jazz.Compiler.BundledPrelude (bundledPreludeIdentity, bundledPreludeSource)
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
  )
import Jazz.Compiler.Modules.Identity
  ( ModuleIdentity,
    SourceFile,
    SourceUnitOwner (..),
    moduleIdentity,
    preludeModulePath,
  )
import Jazz.Compiler.Modules.ImportScope (emptyImportScope)
import Jazz.Compiler.Modules.Resolved
  ( ResolvedPrelude (..),
  )
import Jazz.Compiler.Modules.Resolver (resolveUnit)
import Jazz.Compiler.Modules.Resolver.Names (ResolutionContext (..))
import Jazz.Compiler.SourceUnit

-- | Selected raw prelude source, before parsing/lowering or name resolution.
-- Prepared preludes retain an independently resolved module.
data PreludeSource
  = PreludeAbsent
  | PreludeBundled Text
  | PreludeExplicit SourceFile Text
  deriving (Eq, Show)

preparePrelude :: PreludeSource -> Either Diagnostic ResolvedPrelude
preparePrelude preludeSource = case preludeSource of
  PreludeAbsent -> Right NoResolvedPrelude
  PreludeBundled source
    | source == bundledPreludeSource -> defaultBundledPrelude
    | otherwise -> preparePreludeModule bundledPreludeIdentity True source
  PreludeExplicit file source -> preparePreludeModule (moduleIdentity preludeModulePath file) False source

-- Only resolution is independent of this build's uses, warnings and addresses.
defaultBundledPrelude :: Either Diagnostic ResolvedPrelude
defaultBundledPrelude = preparePreludeModule bundledPreludeIdentity True bundledPreludeSource

preparePreludeModule :: ModuleIdentity -> Bool -> Text -> Either Diagnostic ResolvedPrelude
preparePreludeModule identity bundled source = do
  unit <- prepareSource (PreludeInput identity) source
  let context =
        ResolutionContext
          (PreludeSourceUnit preludeModulePath)
          mempty
          emptyImportScope
  ResolvedPrelude bundled <$> resolveUnit context unit
