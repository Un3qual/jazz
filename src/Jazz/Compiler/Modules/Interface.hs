{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Public visibility names paired with sealed semantic indexes.
module Jazz.Compiler.Modules.Interface
  ( CompileInputs (..),
    ModuleEntry (..),
    ModuleNames,
    moduleEntryName,
    moduleEntryReference,
    moduleEntryOperator,
    moduleOperators,
    ModuleInterface,
    interfaceNames,
    interfaceEnvironment,
    interfaceCapabilities,
    emptyCompileInputs,
    emptyModuleInterface,
    publishModuleInterface,
  )
where

import Control.DeepSeq (NFData, deepseq)
import Data.Foldable (foldrM)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Void (Void)
import GHC.Generics (Generic)
import Jazz.Compiler.Diagnostics.Warnings (WarningSettings)
import Jazz.Compiler.Identity (BinderId, CapabilityId (..), Declaration (..), ResolvedReference)
import Jazz.Compiler.Modules.Exports (ExportTable, ModuleExport (..), exportTargets)
import Jazz.Compiler.Name (NameNamespace (TypeNamespace), ResolvedName)
import Jazz.Compiler.Operator (OperatorInfo)
import Jazz.Compiler.SemanticDeclarations
  ( DeclarationEnvironment (..),
    DeclarationFacts,
    ModuleEnvironment,
    ScopeCapabilityFacts (..),
    SemanticBinding,
  )
import Jazz.Compiler.SemanticFacts (SemanticFactInvariantFailure (..))

-- Names never contain unfinished or completed semantic payloads.
data ModuleEntry
  = ModuleTerm Declaration (Maybe OperatorInfo)
  | ModuleNominal ResolvedName
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

type ModuleNames = ExportTable ModuleEntry

moduleEntryName :: ModuleEntry -> ResolvedName
moduleEntryName (ModuleTerm key _) = declarationName key
moduleEntryName (ModuleNominal name) = name

moduleEntryReference :: ModuleEntry -> Maybe ResolvedReference
moduleEntryReference (ModuleTerm key _) = Just (declarationReference key)
moduleEntryReference _ = Nothing

moduleEntryOperator :: ModuleEntry -> Maybe OperatorInfo
moduleEntryOperator (ModuleTerm _ operator) = operator
moduleEntryOperator _ = Nothing

moduleOperators :: ModuleNames -> Map ResolvedName OperatorInfo
moduleOperators names =
  Map.fromList
    [ (declarationName key, operator)
    | ModuleTerm key (Just operator) <- Map.elems (exportTargets names)
    ]

-- Only publication constructs this association of names with closed semantics.
data ModuleInterface = ModuleInterface ModuleNames ModuleEnvironment
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

interfaceNames :: ModuleInterface -> ModuleNames
interfaceNames (ModuleInterface names _) = names

interfaceEnvironment :: ModuleInterface -> ModuleEnvironment
interfaceEnvironment (ModuleInterface _ environment) = environment

interfaceCapabilities :: ModuleInterface -> ScopeCapabilityFacts
interfaceCapabilities = declarationCapabilities . interfaceEnvironment

publishModuleInterface ::
  ModuleNames ->
  DeclarationFacts ->
  ScopeCapabilityFacts ->
  (Declaration -> Either SemanticFactInvariantFailure (SemanticBinding Void)) ->
  Either SemanticFactInvariantFailure ModuleInterface
publishModuleInterface names declarations inherited closeValue = do
  (values, types) <- foldrM collect ([], []) (Map.toList (exportTargets names))
  let selected = DeclarationEnvironment (Map.fromList values) (Map.fromList types) capabilities
  -- Detach closed payloads now. Only importers need the lookup tables.
  (names, values, types, owned) `deepseq`
    scopeImplementationIndex capabilities `seq`
      pure (ModuleInterface names selected)
  where
    capabilities = declarationCapabilities declarations
    owned =
      ( scopeClassFacts capabilities `Map.difference` scopeClassFacts inherited,
        scopeImplementations capabilities `Map.difference` scopeImplementations inherited,
        scopeSuperclassRoutes capabilities `Map.difference` scopeSuperclassRoutes inherited
      )
    collect (_, ModuleTerm key _) (values, types) = do
      binding <- closeValue key
      pure ((declarationReference key, binding) : values, types)
    collect (public, ModuleNominal name) (values, types)
      | moduleExportNamespace public == TypeNamespace = do
          nominal <-
            maybe
              (Left (MissingExportDeclaration name))
              Right
              (Map.lookup name (declarationDataTypes declarations))
          pure (values, (name, nominal) : types)
      | Map.member (CapabilityId name) (scopeClassFacts capabilities) = pure (values, types)
      | otherwise = Left (MissingExportDeclaration name)

emptyModuleInterface :: ModuleInterface
emptyModuleInterface = ModuleInterface mempty mempty

data CompileInputs = CompileInputs
  { compileInputWarningSettings :: WarningSettings,
    -- Nothing defers root unused warnings until graph consumers are known.
    compileInputExternalUses :: Maybe (Set BinderId)
  }

emptyCompileInputs :: WarningSettings -> CompileInputs
emptyCompileInputs settings = CompileInputs settings (Just Set.empty)
