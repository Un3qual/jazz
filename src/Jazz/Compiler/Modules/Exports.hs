{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Shared export membership, declaration targets and visibility groups.
module Jazz.Compiler.Modules.Exports
  ( LocatedModuleExportName (..),
    locatedModuleExportName,
    qualifyLocatedModuleExportName,
    ModuleTypeConstructorSelector (..),
    ModuleExportSelector (..),
    moduleExportSelectorName,
    moduleExportSelectorNamespace,
    moduleExportSelectorSpan,
    moduleExportSelectorKey,
    moduleExportSelectorIdentifier,
    unqualifiedModuleExportSelector,
    qualifyModuleExportSelectorSpans,
    ModuleExport (..),
    ExportTable,
    adjustExportTarget,
    insertExportTarget,
    traverseExportTargetsWithKey,
    unionExportTablesWithTargets,
    exportTable,
    exportTargets,
    withClassMethods,
    withTypeConstructors,
    exportInventoryEntries,
    exportedTypeConstructors,
    exportNamesInNamespace,
    namesInNamespace,
    declarationExportNames,
    renderModuleExportSelector,
    selectExportKeys,
    selectModuleExportSelector,
    mergeExportGroup,
    ExportSelectionError (..),
    collisionNamespaces,
    inventoryHasExport,
    restrictExportTable,
  )
where

import Control.DeepSeq (NFData (..))
import Data.Foldable (fold)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Jazz.Compiler.Name
  ( NameNamespace (..),
    QualifiedIdentifier,
    QualifiedName (..),
    identifierText,
    isOperatorIdentifier,
  )
import Jazz.Compiler.SourceSpan (SourcePath, SourceSpan, qualifySourceSpan)

data LocatedModuleExportName = LocatedModuleExportName
  { locatedModuleExportIdentifier :: QualifiedIdentifier,
    locatedModuleExportSpan :: SourceSpan
  }
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

qualifyLocatedModuleExportName :: SourcePath -> LocatedModuleExportName -> LocatedModuleExportName
qualifyLocatedModuleExportName path name =
  name {locatedModuleExportSpan = qualifySourceSpan path (locatedModuleExportSpan name)}

data ModuleTypeConstructorSelector
  = AbstractType
  | AllTypeConstructors SourceSpan
  | SelectedTypeConstructors (NonEmpty LocatedModuleExportName)
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

data ModuleExportSelector
  = ModuleExportSelector (Maybe NameNamespace) LocatedModuleExportName
  | ModuleTypeExportSelector LocatedModuleExportName ModuleTypeConstructorSelector
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

moduleExportSelectorName :: ModuleExportSelector -> Text
moduleExportSelectorName = locatedModuleExportName . moduleExportSelectorLocatedName

moduleExportSelectorLocatedName :: ModuleExportSelector -> LocatedModuleExportName
moduleExportSelectorLocatedName (ModuleExportSelector _ name) = name
moduleExportSelectorLocatedName (ModuleTypeExportSelector name _) = name

moduleExportSelectorNamespace :: ModuleExportSelector -> Maybe NameNamespace
moduleExportSelectorNamespace selector =
  case selector of
    ModuleExportSelector namespace _ -> namespace
    ModuleTypeExportSelector {} -> Just TypeNamespace

moduleExportSelectorSpan :: ModuleExportSelector -> SourceSpan
moduleExportSelectorSpan = locatedModuleExportSpan . moduleExportSelectorLocatedName

locatedModuleExportName :: LocatedModuleExportName -> Text
locatedModuleExportName = identifierText . locatedModuleExportIdentifier

-- Exact syntax keys omit locations but retain constructor selection. Nothing
-- selects all constructors; an empty list is an abstract type selection.
moduleExportSelectorKey ::
  ModuleExportSelector -> (Maybe NameNamespace, QualifiedIdentifier, Maybe [QualifiedIdentifier])
moduleExportSelectorKey selector =
  (moduleExportSelectorNamespace selector, moduleExportSelectorIdentifier selector, constructors)
  where
    constructors = case selector of
      ModuleTypeExportSelector _ (AllTypeConstructors _) -> Nothing
      ModuleTypeExportSelector _ (SelectedTypeConstructors names) ->
        Just (map locatedModuleExportIdentifier (NonEmpty.toList names))
      _ -> Just []

moduleExportSelectorIdentifier :: ModuleExportSelector -> QualifiedIdentifier
moduleExportSelectorIdentifier = locatedModuleExportIdentifier . moduleExportSelectorLocatedName

unqualifiedModuleExportSelector :: ModuleExportSelector -> (Maybe Text, ModuleExportSelector)
unqualifiedModuleExportSelector selector =
  (identifierText . fst <$> listToMaybe (namePrefix (moduleExportSelectorIdentifier selector)), unqualify selector)
  where
    unqualify (ModuleExportSelector namespace name) = ModuleExportSelector namespace (member name)
    unqualify (ModuleTypeExportSelector name constructors) = ModuleTypeExportSelector (member name) constructors
    member name =
      name
        { locatedModuleExportIdentifier =
            (locatedModuleExportIdentifier name) {namePrefix = []}
        }

qualifyModuleExportSelectorSpans :: SourcePath -> ModuleExportSelector -> ModuleExportSelector
qualifyModuleExportSelectorSpans sourcePath selector =
  case selector of
    ModuleExportSelector namespace name -> ModuleExportSelector namespace (qualifyLocatedName name)
    ModuleTypeExportSelector typeName constructorSelector ->
      ModuleTypeExportSelector
        (qualifyLocatedName typeName)
        (qualifyConstructorSelectorSpans constructorSelector)
  where
    qualifyConstructorSelectorSpans constructorSelector =
      case constructorSelector of
        AbstractType -> AbstractType
        AllTypeConstructors allSpan ->
          AllTypeConstructors (qualifySourceSpan sourcePath allSpan)
        SelectedTypeConstructors constructors ->
          SelectedTypeConstructors (fmap qualifyLocatedName constructors)

    qualifyLocatedName = qualifyLocatedModuleExportName sourcePath

data ModuleExport = ModuleExport
  { moduleExportNamespace :: NameNamespace,
    moduleExportName :: Text
  }
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- Prepared and resolved tables carry original declarations with each public name,
-- including through facades. Visibility groups remain independent of payload demand.
data ExportTable target = ExportTable
  { inventoryEntries :: Map ModuleExport target,
    inventoryTypeConstructors :: Map Text (Set Text),
    inventoryClassMethods :: Map Text (Set Text)
  }
  deriving stock (Eq, Functor, Show)

insertExportTarget :: ModuleExport -> target -> ExportTable target -> ExportTable target
insertExportTarget key target table =
  table {inventoryEntries = Map.insert key target (inventoryEntries table)}

-- Update one prepared public declaration without rebuilding the other targets.
adjustExportTarget :: ModuleExport -> (target -> target) -> ExportTable target -> ExportTable target
adjustExportTarget key update table =
  table {inventoryEntries = Map.adjust update key (inventoryEntries table)}

traverseExportTargetsWithKey ::
  (Applicative f) => (ModuleExport -> a -> f b) -> ExportTable a -> f (ExportTable b)
traverseExportTargetsWithKey project (ExportTable entries constructors methods) =
  (\targets -> ExportTable targets constructors methods) <$> Map.traverseWithKey project entries

instance (NFData target) => NFData (ExportTable target) where
  rnf (ExportTable entries typeConstructors classMethods) =
    rnf entries `seq` rnf typeConstructors `seq` rnf classMethods

-- | Merge visibility groups around entries already combined by the caller.
-- Conflicting identities must be resolved in source order before combining views.
unionExportTablesWithTargets ::
  Map ModuleExport target -> ExportTable left -> ExportTable right -> ExportTable target
-- Deferred group unions must capture only metadata, not the views' targets.
unionExportTablesWithTargets
  targets
  (ExportTable _ leftConstructors leftMethods)
  (ExportTable _ rightConstructors rightMethods) =
    ExportTable
      { inventoryEntries = targets,
        inventoryTypeConstructors = Map.unionWith Set.union leftConstructors rightConstructors,
        inventoryClassMethods = Map.unionWith Set.union leftMethods rightMethods
      }

instance Semigroup (ExportTable target) where
  left <> right =
    unionExportTablesWithTargets (Map.union (inventoryEntries left) (inventoryEntries right)) left right

instance Monoid (ExportTable target) where
  mempty = ExportTable Map.empty Map.empty Map.empty

exportTable :: Map ModuleExport target -> ExportTable target
exportTable entries = ExportTable entries Map.empty Map.empty

exportTargets :: ExportTable target -> Map ModuleExport target
exportTargets = inventoryEntries

withClassMethods :: Map Text (Set Text) -> ExportTable target -> ExportTable target
withClassMethods methods inventory = inventory {inventoryClassMethods = methods}

withTypeConstructors :: Map Text (Set Text) -> ExportTable target -> ExportTable target
withTypeConstructors constructors inventory =
  inventory {inventoryTypeConstructors = Map.filter (not . Set.null) constructors}

exportInventoryEntries :: ExportTable target -> Set ModuleExport
exportInventoryEntries = Map.keysSet . inventoryEntries

exportedTypeConstructors :: Text -> ExportTable target -> Set Text
exportedTypeConstructors typeName =
  Map.findWithDefault Set.empty typeName . inventoryTypeConstructors

exportNamesInNamespace :: NameNamespace -> ExportTable target -> Set Text
exportNamesInNamespace namespace =
  namesInNamespace namespace . exportInventoryEntries

namesInNamespace :: NameNamespace -> Set ModuleExport -> Set Text
namesInNamespace namespace =
  Set.mapMonotonic moduleExportName
    . Set.filter ((== namespace) . moduleExportNamespace)

declarationExportNames :: ExportTable target -> Set Text
declarationExportNames = Set.map moduleExportName . exportInventoryEntries

nameKeys :: Maybe NameNamespace -> LocatedModuleExportName -> [ModuleExport]
nameKeys selectedNamespace located =
  let name = locatedModuleExportName located
   in name `seq`
        [ ModuleExport namespace name
        | namespace <-
            maybe
              [ValueNamespace, ConstructorNamespace, TypeNamespace, CapabilityNamespace]
              pure
              selectedNamespace
        ]
{-# INLINE nameKeys #-}

renderModuleExportSelector :: ModuleExportSelector -> Text
renderModuleExportSelector selector =
  case selector of
    ModuleExportSelector Nothing name -> "'" <> renderLocatedName name <> "'"
    ModuleExportSelector (Just namespace) name ->
      moduleExportNamespaceKeyword namespace <> " '" <> renderLocatedName name <> "'"
    ModuleTypeExportSelector typeName constructorSelector ->
      "type '" <> locatedModuleExportName typeName <> renderConstructorSelector constructorSelector <> "'"
  where
    renderConstructorSelector constructorSelector =
      case constructorSelector of
        AbstractType -> ""
        AllTypeConstructors _ -> "(..)"
        SelectedTypeConstructors constructors ->
          "("
            <> Text.intercalate ", " (map locatedModuleExportName (NonEmpty.toList constructors))
            <> ")"

renderLocatedName :: LocatedModuleExportName -> Text
renderLocatedName name
  | isOperatorIdentifier (nameMember (locatedModuleExportIdentifier name)) = "(" <> text <> ")"
  | otherwise = text
  where
    text = locatedModuleExportName name

moduleExportNamespaceKeyword :: NameNamespace -> Text
moduleExportNamespaceKeyword namespace =
  case namespace of
    ValueNamespace -> "value"
    ConstructorNamespace -> "constructor"
    TypeNamespace -> "type"
    CapabilityNamespace -> "class"

data ExportSelectionError
  = MissingExport ModuleExportSelector
  | MissingTypeConstructor Text LocatedModuleExportName
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- | Certify requested spellings in source order without materializing a table
-- per name. Callers retain the distinct import and explicit type-group policies.
selectExportKeys ::
  Maybe NameNamespace ->
  [LocatedModuleExportName] ->
  ExportTable target ->
  Either LocatedModuleExportName (Set ModuleExport)
selectExportKeys namespace names inventory =
  case find (not . any available . nameKeys namespace) names of
    Just missing -> Left missing
    Nothing -> pure (Set.fromList (concatMap (filter available . nameKeys namespace) names))
  where
    available = (`inventoryHasExport` inventory)

-- Check membership before applying the explicit group-selection policy.
selectModuleExportSelector ::
  ModuleExportSelector -> ExportTable target -> Either ExportSelectionError (ExportTable target)
selectModuleExportSelector selector inventory
  | null requested = Left (MissingExport selector)
  | otherwise = case selector of
      ModuleExportSelector {} -> pure (restrictExportTable (Set.fromList requested) inventory)
      ModuleTypeExportSelector selected constructorSelector -> do
        let typeName = locatedModuleExportName selected
            available = exportedTypeConstructors typeName inventory
        constructors <- case constructorSelector of
          AbstractType -> pure Set.empty
          AllTypeConstructors _ -> pure available
          SelectedTypeConstructors names -> do
            case find ((`Set.notMember` available) . locatedModuleExportName) names of
              Just name -> Left (MissingTypeConstructor typeName name)
              Nothing -> pure ()
            pure (Set.fromList (map locatedModuleExportName (NonEmpty.toList names)))
        pure $
          withTypeConstructors (Map.singleton typeName constructors) $
            exportTable $
              Map.restrictKeys
                (exportTargets inventory)
                ( Set.insert
                    (ModuleExport TypeNamespace typeName)
                    (Set.mapMonotonic (ModuleExport ConstructorNamespace) constructors)
                )
  where
    requested =
      filter (`inventoryHasExport` inventory) $
        nameKeys (moduleExportSelectorNamespace selector) (moduleExportSelectorLocatedName selector)

-- Every view in the bucket contains the selected key. Preserve target order
-- while combining only its own constructor or method group.
mergeExportGroup :: ModuleExport -> NonEmpty (ExportTable target) -> ExportTable target
mergeExportGroup _ (view :| []) = view
mergeExportGroup key@(ModuleExport namespace name) views@(firstView :| _) = case namespace of
  TypeNamespace -> merge ConstructorNamespace (group inventoryTypeConstructors) Map.empty
  CapabilityNamespace -> merge ValueNamespace Map.empty (group inventoryClassMethods)
  _ -> firstView
  where
    group field =
      Map.unionsWith
        Set.union
        [Map.restrictKeys (field view) (Set.singleton name) | view <- NonEmpty.toList views]
    merge memberNamespace constructors methods =
      let members = Map.findWithDefault Set.empty name (constructors <> methods)
          keys = Set.insert key (Set.mapMonotonic (ModuleExport memberNamespace) members)
          targets = Map.unions [Map.restrictKeys (exportTargets view) keys | view <- NonEmpty.toList views]
       in ExportTable targets constructors methods

-- Expression names share a collision domain; type and class names are separate.
collisionNamespaces :: NameNamespace -> [NameNamespace]
collisionNamespaces ValueNamespace = [ValueNamespace, ConstructorNamespace]
collisionNamespaces ConstructorNamespace = [ValueNamespace, ConstructorNamespace]
collisionNamespaces namespace = [namespace]

-- | Select existing targets, including methods of selected classes.
restrictExportTable :: Set ModuleExport -> ExportTable target -> ExportTable target
restrictExportTable requested inventory =
  retainExportEntries
    (Map.restrictKeys (inventoryEntries inventory) (requested <> selectedClassMethods requested inventory))
    inventory

selectedClassMethods :: Set ModuleExport -> ExportTable target -> Set ModuleExport
selectedClassMethods requested inventory =
  Set.mapMonotonic (ModuleExport ValueNamespace) $
    fold (Map.restrictKeys (inventoryClassMethods inventory) (namesInNamespace CapabilityNamespace requested))

retainExportEntries :: Map ModuleExport target -> ExportTable target -> ExportTable target
retainExportEntries entries inventory =
  ExportTable
    { inventoryEntries = entries,
      inventoryClassMethods =
        Map.map
          (Set.intersection (namesInNamespace ValueNamespace selected))
          (Map.restrictKeys (inventoryClassMethods inventory) (namesInNamespace CapabilityNamespace selected)),
      inventoryTypeConstructors =
        Map.mapMaybe
          retainConstructors
          (Map.restrictKeys (inventoryTypeConstructors inventory) (namesInNamespace TypeNamespace selected))
    }
  where
    selected = Map.keysSet entries
    selectedConstructors = namesInNamespace ConstructorNamespace selected
    retainConstructors constructors =
      case Set.intersection selectedConstructors constructors of
        kept | Set.null kept -> Nothing
        kept -> Just kept

inventoryHasExport :: ModuleExport -> ExportTable target -> Bool
inventoryHasExport export = Map.member export . inventoryEntries
