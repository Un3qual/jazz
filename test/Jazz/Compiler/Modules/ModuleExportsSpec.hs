{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (bracket, evaluate)
import Data.Foldable (fold)
import Data.Functor (void)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Lazy as LazyMap
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Foreign.StablePtr (StablePtr, deRefStablePtr, freeStablePtr, newStablePtr)
import Jazz.Compiler.AST (Expr, FrontendPhase (Resolved), ResolvedScope (scopeResult), expressionNode)
import Jazz.Compiler.Identifier (QualifiedName (..))
import Jazz.Compiler.Identity (BinderId (..), CapabilityId (..), Declaration (..), NodeId (..), ResolvedReference (LexicalReference))
import Jazz.Compiler.Modules.Exports
  ( ExportTable,
    LocatedModuleExportName (..),
    ModuleExport (..),
    ModuleExportSelector (..),
    ModuleTypeConstructorSelector (..),
    adjustExportTarget,
    declarationExportNames,
    exportInventoryEntries,
    exportTable,
    exportTargets,
    exportedTypeConstructors,
    insertExportTarget,
    renderModuleExportSelector,
    restrictExportTable,
    selectExportKeys,
    selectModuleExportSelector,
    withTypeConstructors,
  )
import Jazz.Compiler.Modules.Identity (SourceUnitOwner (..), mkSourceFile, standaloneModulePath)
import Jazz.Compiler.Modules.ImportScope (emptyImportScope)
import Jazz.Compiler.Modules.Interface
  ( ModuleEntry (..),
    ModuleInterface,
    ModuleNames,
    interfaceCapabilities,
    interfaceEnvironment,
    interfaceNames,
    moduleEntryName,
    moduleEntryReference,
    publishModuleInterface,
  )
import Jazz.Compiler.Modules.Resolved (resolvedModuleNames)
import Jazz.Compiler.Modules.Resolver (resolveStandaloneModule)
import Jazz.Compiler.Modules.Resolver.NameScope (NameResolution, resolveName, withLocalDeclarations)
import Jazz.Compiler.Modules.Resolver.Names (ResolutionContext (..), resolveSourceUnitBody)
import Jazz.Compiler.Name (NameNamespace (..), mkIdentifier, resolvedLocalName)
import Jazz.Compiler.NominalFixtures (nominalFixtures, nominalSnapshot)
import Jazz.Compiler.SemanticDeclarations
  ( ClassDefinition (..),
    ClassMethodType (..),
    DeclarationEnvironment (..),
    NominalType,
    ScopeCapabilityFacts (..),
    SemanticBinding (SchemeTypeBinding),
    SemanticScheme (..),
    constructorDeclaration,
    linkNominalGroup,
    monomorphicScheme,
    nominalConstructors,
    nominalName,
  )
import Jazz.Compiler.SemanticFacts (SemanticFactInvariantFailure (..))
import Jazz.Compiler.SourceSpan (SourcePath, pointSpan, sourcePathFilePath, spanSourcePath)
import Jazz.Compiler.SourceUnit (SourceInput (StandaloneInput), prepareSource, sourceUnitSpan)
import Jazz.Compiler.TypeRepresentation
  ( Kind (..),
    NumericType (..),
    SemanticType (..),
  )
import Jazz.TestCore (fixtureNames, inventoryFixture, publishClosedFixture)
import Jazz.TestHarness (NamedTest, assertEqual, runTestSuite)
import System.CPUTime (getCPUTime)
import System.Mem (performGC)
import System.Mem.Weak (Weak, deRefWeak, mkWeakPtr)

main :: IO ()
main = runTestSuite "ModuleExports" tests

tests :: [NamedTest]
tests =
  [ ("preserves same-text exports across namespaces", testPreservesNamespaces),
    ("lists every declaration namespace as module export names", testDeclarationExportNames),
    ("selects every same-text namespace entry", testSelectsSameTextEntries),
    ("selects exact module export namespaces", testSelectsExactModuleExportNamespaces),
    ("keeps same-text entries for bare module export selectors", testBareModuleExportSelectorKeepsSameTextEntries),
    ("renders grouped type export selectors", testRendersGroupedTypeExportSelectors),
    ("retains constructor ownership for grouped type selectors", testGroupedTypeSelectorOwnership),
    ("distinguishes standalone constructor selectors from owned selectors", testStandaloneConstructorSelectorOwnership),
    ("separate type and constructor selectors do not create a constructor group", testSeparateSelectorsKeepTypeAbstract),
    ("drops constructor ownership when filtering its constructor or type", testFilteredConstructorOwnership),
    ("combines conflicting constructor owners without bias", testConflictingConstructorOwnership),
    ("point updates leave unrelated targets untouched", testPointUpdateLaziness),
    ("selected public facts release source-resolution metadata", testPublicFactsRetention),
    ("name lookup retains membership without declaration targets", testNameContextRetention),
    ("resolved literals release unused lookup inputs", testLiteralLookupRetention),
    ("derives compiled interface exports by namespace", testInterfaceInventory),
    ("publication retains reachable private types through cycles", testPublicationRetainsReachablePrivateTypes),
    ("selecting an imported type releases unrelated nominal support", testSelectedTypeRetention),
    ("resolved selection preserves targets without inventing requested entries", testResolvedSelectionTargets),
    ("publication rejects unavailable entries without restoring class methods", testPublicationChecksAvailability)
  ]

sampleInventory :: ExportTable ()
sampleInventory =
  inventoryFixture
    [ ModuleExport ValueNamespace "answer",
      ModuleExport ConstructorNamespace "Box",
      ModuleExport TypeNamespace "Box",
      ModuleExport TypeNamespace "HiddenType",
      ModuleExport CapabilityNamespace "Equatable"
    ]

testDeclarationExportNames :: IO ()
testDeclarationExportNames =
  assertEqual
    "declaration export names include types"
    (Set.fromList ["answer", "Box", "HiddenType", "Equatable"])
    (declarationExportNames sampleInventory)

testPreservesNamespaces :: IO ()
testPreservesNamespaces =
  assertEqual
    "same-text entries"
    ( Set.fromList
        [ ModuleExport ConstructorNamespace "Box",
          ModuleExport TypeNamespace "Box"
        ]
    )
    ( Set.filter
        ((== "Box") . moduleExportName)
        (exportInventoryEntries sampleInventory)
    )

testSelectsSameTextEntries :: IO ()
testSelectsSameTextEntries =
  assertEqual
    "selected entries"
    ( Set.fromList
        [ ModuleExport ConstructorNamespace "Box",
          ModuleExport TypeNamespace "Box"
        ]
    )
    (exportInventoryEntries (selectedImportNames ["Box"] sampleInventory))

testSelectsExactModuleExportNamespaces :: IO ()
testSelectsExactModuleExportNamespaces =
  assertEqual
    "exact typed exports"
    ( Set.fromList
        [ ModuleExport ValueNamespace "Shared",
          ModuleExport TypeNamespace "Shared",
          ModuleExport CapabilityNamespace "Shared"
        ]
    )
    ( exportInventoryEntries
        ( selectedExports
            [ ModuleExportSelector (Just ValueNamespace) (LocatedModuleExportName "Shared" (pointSpan 1 1)),
              ModuleExportSelector (Just TypeNamespace) (LocatedModuleExportName "Shared" (pointSpan 1 1)),
              ModuleExportSelector (Just CapabilityNamespace) (LocatedModuleExportName "Shared" (pointSpan 1 1))
            ]
            sharedInventory
        )
    )
  where
    sharedInventory =
      inventoryFixture
        [ ModuleExport ValueNamespace "Shared",
          ModuleExport ConstructorNamespace "Shared",
          ModuleExport TypeNamespace "Shared",
          ModuleExport CapabilityNamespace "Shared"
        ]

testBareModuleExportSelectorKeepsSameTextEntries :: IO ()
testBareModuleExportSelectorKeepsSameTextEntries =
  assertEqual
    "bare module export selector"
    ( Set.fromList
        [ ModuleExport ConstructorNamespace "Box",
          ModuleExport TypeNamespace "Box"
        ]
    )
    ( exportInventoryEntries
        ( selectedExports
            [ModuleExportSelector Nothing (LocatedModuleExportName "Box" (pointSpan 1 1))]
            sampleInventory
        )
    )

testRendersGroupedTypeExportSelectors :: IO ()
testRendersGroupedTypeExportSelectors = do
  assertEqual
    "abstract type selector rendering"
    "type 'Box'"
    (renderModuleExportSelector (ModuleTypeExportSelector (LocatedModuleExportName "Box" (pointSpan 1 1)) AbstractType))
  assertEqual
    "all constructors selector rendering"
    "type 'Box(..)'"
    (renderModuleExportSelector (ModuleTypeExportSelector (LocatedModuleExportName "Box" (pointSpan 1 1)) (AllTypeConstructors (pointSpan 1 5))))
  assertEqual
    "selected constructors selector rendering"
    "type 'Choice(First, Second)'"
    ( renderModuleExportSelector
        ( ModuleTypeExportSelector
            (LocatedModuleExportName "Choice" (pointSpan 1 1))
            ( SelectedTypeConstructors
                ( LocatedModuleExportName "First" (pointSpan 1 8)
                    :| [LocatedModuleExportName "Second" (pointSpan 1 15)]
                )
            )
        )
    )

testGroupedTypeSelectorOwnership :: IO ()
testGroupedTypeSelectorOwnership =
  assertEqual
    "grouped type constructor owner"
    (Set.singleton "C")
    ( exportedTypeConstructors
        "A"
        ( selectedExports
            [ModuleTypeExportSelector (LocatedModuleExportName "A" (pointSpan 1 1)) (AllTypeConstructors (pointSpan 1 8))]
            reboundConstructorInventory
        )
    )

testStandaloneConstructorSelectorOwnership :: IO ()
testStandaloneConstructorSelectorOwnership =
  assertEqual
    "standalone constructor has no selected type owner"
    Set.empty
    ( exportedTypeConstructors
        "A"
        ( selectedExports
            [ModuleExportSelector (Just ConstructorNamespace) (LocatedModuleExportName "C" (pointSpan 1 1))]
            reboundConstructorInventory
        )
    )

testSeparateSelectorsKeepTypeAbstract :: IO ()
testSeparateSelectorsKeepTypeAbstract =
  mapM_
    ( \selectors ->
        assertEqual
          "separately selected entries do not restore pruned constructor membership"
          (inventoryFixture [ModuleExport TypeNamespace "A", ModuleExport ConstructorNamespace "C"])
          (selectedExports selectors reboundConstructorInventory)
    )
    [ [abstractType, constructor],
      [constructor, abstractType]
    ]
  where
    abstractType = ModuleTypeExportSelector (LocatedModuleExportName "A" (pointSpan 1 1)) AbstractType
    constructor = ModuleExportSelector (Just ConstructorNamespace) (LocatedModuleExportName "C" (pointSpan 1 10))

testFilteredConstructorOwnership :: IO ()
testFilteredConstructorOwnership = do
  assertEqual
    "filtering constructor drops ownership"
    Set.empty
    (exportedTypeConstructors "A" (selectedImportNames ["A"] ownedConstructorInventory))
  assertEqual
    "filtering owner type drops ownership"
    Set.empty
    (exportedTypeConstructors "A" (selectedImportNames ["C"] ownedConstructorInventory))

testConflictingConstructorOwnership :: IO ()
testConflictingConstructorOwnership =
  assertEqual
    "conflicting selected owners remain explicit"
    [Set.singleton "C", Set.singleton "C"]
    [exportedTypeConstructors typeName (ownedBy "A" <> ownedBy "B") | typeName <- ["A", "B"]]

ownedConstructorInventory :: ExportTable ()
ownedConstructorInventory = ownedBy "A"

ownedBy :: Text -> ExportTable ()
ownedBy typeName =
  selectedExports
    [ModuleTypeExportSelector (LocatedModuleExportName (QualifiedName (mkIdentifier typeName) () []) (pointSpan 1 1)) (AllTypeConstructors (pointSpan 1 8))]
    ( withTypeConstructors (Map.singleton typeName (Set.singleton "C")) $
        inventoryFixture
          [ ModuleExport TypeNamespace typeName,
            ModuleExport ConstructorNamespace "C"
          ]
    )

reboundConstructorInventory :: ExportTable ()
reboundConstructorInventory =
  withTypeConstructors (Map.fromList [("A", Set.singleton "C"), ("B", Set.singleton "C")]) $
    inventoryFixture
      [ ModuleExport TypeNamespace "A",
        ModuleExport ConstructorNamespace "C",
        ModuleExport TypeNamespace "B"
      ]

testPointUpdateLaziness :: IO ()
testPointUpdateLaziness = do
  assertEqual "only the selected target changes" (Just 8) (Map.lookup selected (exportTargets updated))
  assertEqual "point update retains membership" (exportInventoryEntries original) (exportInventoryEntries updated)
  assertEqual
    "inserting an entry preserves constructor ownership"
    (Set.singleton "C")
    (exportedTypeConstructors "A" (insertExportTarget absent () ownedConstructorInventory))
  assertEqual
    "missing point update skips its callback"
    (Just 8)
    (Map.lookup selected (exportTargets (adjustExportTarget absent (error "missing callback demanded") updated)))
  where
    selected = ModuleExport TypeNamespace "Box"
    absent = ModuleExport TypeNamespace "Absent"
    original =
      exportTable $
        LazyMap.fromList
          [ (selected, 7 :: Int),
            (ModuleExport TypeNamespace "Other", error "unrelated target demanded")
          ]
    updated = adjustExportTarget selected (+ 2) (insertExportTarget selected 6 original)

testPublicFactsRetention :: IO ()
testPublicFactsRetention =
  bracket retainPublicFacts (freeStablePtr . fst) $ \(pointer, unused) -> do
    performGC
    performGC
    collected <- deRefWeak unused
    assertEqual "source metadata is collectible while public facts remain" True $
      case collected of
        Nothing -> True
        Just _ -> False
    retained <- deRefStablePtr pointer
    assertEqual "the retained entry still has a lexical target" True $
      case map moduleEntryReference (Map.elems (exportTargets (retained))) of
        [Just (LexicalReference _)] -> True
        _ -> False

retainPublicFacts :: IO (StablePtr ModuleNames, Weak SourcePath)
retainPublicFacts = do
  nonce <- getCPUTime
  let file = mkSourceFile ("public-facts-" <> show nonce <> ".jz")
      source = "module Main (public) { public = 1. private = 2. public. }"
  unit <- either (fail . show) pure (prepareSource (StandaloneInput file) source)
  marker <- maybe (fail "missing fixture source path") evaluate (spanSourcePath (sourceUnitSpan unit))
  weak <- mkWeakPtr marker Nothing
  resolved <- either (fail . show) pure (resolveStandaloneModule mempty unit)
  facts <- evaluate (resolvedModuleNames resolved)
  pointer <- newStablePtr facts
  pure (pointer, weak)
{-# NOINLINE retainPublicFacts #-}

testNameContextRetention :: IO ()
testNameContextRetention =
  bracket retainNameContext (\(pointer, _, _) -> freeStablePtr pointer) $ \(pointer, unused, text) -> do
    performGC
    performGC
    collected <- deRefWeak unused
    assertEqual "unused declaration target is collectible" True $
      case collected of
        Nothing -> True
        Just _ -> False
    context <- deRefStablePtr pointer
    let name = mkIdentifier text
    assertEqual
      "retained local membership still shadows ambient names"
      (Right (resolvedLocalName TypeNamespace name))
      (resolveName context Map.empty TypeNamespace (QualifiedName name (pointSpan 1 1) []))

retainNameContext :: IO (StablePtr NameResolution, Weak ModuleEntry, Text)
retainNameContext = do
  nonce <- getCPUTime
  let text = "Hidden" <> Text.pack (show nonce)
      public = ModuleExport TypeNamespace text
      ambient = exportTable (Map.singleton public (ModuleNominal (resolvedLocalName TypeNamespace (mkIdentifier "Ambient"))))
  target <- evaluate (ModuleNominal (resolvedLocalName TypeNamespace (mkIdentifier text)))
  weak <- mkWeakPtr target Nothing
  context <-
    evaluate $
      withLocalDeclarations
        (exportTable (Map.singleton public target))
        (fixtureNames (StandaloneSourceUnit standaloneModulePath) ambient)
  pointer <- newStablePtr context
  pure (pointer, weak, text)
{-# NOINLINE retainNameContext #-}

testLiteralLookupRetention :: IO ()
testLiteralLookupRetention =
  bracket retainResolvedLiteral (\(pointer, _, _) -> freeStablePtr pointer) $ \(pointer, unused, file) -> do
    performGC
    performGC
    collected <- deRefWeak unused
    assertEqual "resolved literal releases unused lookup target" True $
      case collected of
        Nothing -> True
        Just _ -> False
    expression <- deRefStablePtr pointer
    assertEqual
      "the literal keeps its qualified source path"
      (Just file)
      (sourcePathFilePath <$> spanSourcePath (expressionNode expression))

retainResolvedLiteral :: IO (StablePtr (Expr 'Resolved), Weak ModuleEntry, FilePath)
retainResolvedLiteral = do
  nonce <- getCPUTime
  let text = "Unused" <> Text.pack (show nonce)
      file = "literal-" <> show nonce <> ".jz"
      key = ModuleExport TypeNamespace text
  target <- evaluate (ModuleNominal (resolvedLocalName TypeNamespace (mkIdentifier text)))
  weak <- mkWeakPtr target Nothing
  unit <- either (fail . show) pure (prepareSource (StandaloneInput (mkSourceFile file)) "42.")
  let context =
        ResolutionContext
          (StandaloneSourceUnit standaloneModulePath)
          (exportTable (Map.singleton key target))
          emptyImportScope
  (_, scope, _, _, _) <- either (fail . show) pure (resolveSourceUnitBody context mempty unit)
  expression <- maybe (fail "missing literal result") evaluate (scopeResult scope)
  pointer <- newStablePtr expression
  pure (pointer, weak, file)
{-# NOINLINE retainResolvedLiteral #-}

testInterfaceInventory :: IO ()
testInterfaceInventory = do
  interface <- either (fail . show) pure $
    publishModuleInterface names (void environment) mempty $ \declaration ->
      maybe
        (Left (MissingExportScheme (declarationReference declaration)))
        Right
        (Map.lookup (declarationReference declaration) (declarationValues environment))
  assertEqual
    "interface inventory"
    ( Set.fromList
        [ ModuleExport ValueNamespace "answer",
          ModuleExport CapabilityNamespace "Equatable"
        ]
    )
    (exportInventoryEntries (interfaceNames interface))
  assertEqual "publication selects closed public values" (declarationValues environment) $
    declarationValues (interfaceEnvironment interface)
  where
    names = exportTable (Map.mapWithKey entry (exportTargets exports))
    environment =
      DeclarationEnvironment
        (Map.singleton reference (SchemeTypeBinding (monomorphicScheme (SemanticNumeric NumericInt64))))
        mempty
        ( mempty
            { scopeClassFacts =
                Map.singleton
                  (CapabilityId (resolvedLocalName CapabilityNamespace (mkIdentifier "Equatable")))
                  (ClassDefinition TypeKind [] Map.empty)
            }
        )
    entry key name
      | moduleExportNamespace key == ValueNamespace =
          ModuleTerm
            (Declaration reference name)
            Nothing
      | otherwise = ModuleNominal name
    exports =
      exportTable $
        Map.fromList
          [ (public, resolvedLocalName (moduleExportNamespace public) (mkIdentifier (moduleExportName public)))
          | public <- [ModuleExport ValueNamespace "answer", ModuleExport CapabilityNamespace "Equatable"]
          ]
    reference = LexicalReference (BinderId (StandaloneSourceUnit standaloneModulePath, NodeId 1))

testPublicationRetainsReachablePrivateTypes :: IO ()
testPublicationRetainsReachablePrivateTypes = do
  published <- publishRoot (definitions Map.! name "Root") mempty
  let roots = Map.elems . declarationDataTypes . interfaceEnvironment
      expected = Map.delete (name "Unused") (nominalSnapshot (Map.elems definitions))
  assertEqual "reachable definitions include the private cycle" expected (nominalSnapshot (roots published))
  assertEqual "private support has no public type spelling" (Set.singleton (name "Root")) $
    Map.keysSet (declarationDataTypes (interfaceEnvironment published))
  assertEqual "supporting definitions do not become public exports" exports $
    fmap moduleEntryName ((interfaceNames published))
  let inheritedSupport = Map.restrictKeys definitions (Set.fromList [name "Middle", name "Leaf"])
      inheritedRoots =
        linkNominalGroup
          inheritedSupport
          [(name "Root", [], [(constructorDeclaration member, [SemanticData (name "Middle") []]) | member <- nominalConstructors (definitions Map.! name "Root")])]
  inherited <- case inheritedRoots of
    [root] -> publishRoot root mempty
    _ -> fail "expected one local root"
  assertEqual "required inherited support remains closed" expected (nominalSnapshot (roots inherited))
  let capability = CapabilityId (resolvedLocalName CapabilityNamespace (mkIdentifier "Probe"))
      method = ClassMethodScheme 0 (monomorphicScheme (SemanticData (definitions Map.! name "Root") [])) False
      capabilities =
        mempty
          { scopeClassFacts =
              Map.singleton capability (ClassDefinition TypeKind [] (Map.singleton (mkIdentifier "probe") method))
          }
      publishCapabilities imports =
        either (fail . show) pure $
          publishClosedFixture mempty (mempty {declarationCapabilities = capabilities}) imports
      capabilityRoots interface =
        [ root
        | definition <- Map.elems (scopeClassFacts (interfaceCapabilities interface)),
          member <- Map.elems (classMethods definition),
          SemanticData root _ <- [schemeResultType (classMethodScheme member)]
        ]
  first <- publishCapabilities mempty
  second <- publishCapabilities (interfaceCapabilities first)
  third <- publishCapabilities (interfaceCapabilities second)
  mapM_
    (assertEqual "a transitive capability retains its hidden field types" expected . nominalSnapshot . capabilityRoots)
    [first, second, third]
  where
    publishRoot root inherited =
      either (fail . show) pure $
        publishClosedFixture
          (exportTable (Map.singleton (ModuleExport TypeNamespace "Root") (ModuleNominal (nominalName root))))
          (mempty {declarationDataTypes = Map.singleton (nominalName root) root})
          inherited
    name = resolvedLocalName TypeNamespace . mkIdentifier
    declaration owner fields =
      (name owner, [], [(resolvedLocalName ConstructorNamespace (mkIdentifier owner), fields)])
    definitions =
      nominalFixtures
        [ declaration "Root" [SemanticData (name "Middle") []],
          declaration "Middle" [SemanticData (name "Leaf") []],
          declaration "Leaf" [SemanticData (name "Middle") []],
          declaration "Unused" []
        ]
    exports = exportTable (Map.singleton (ModuleExport TypeNamespace "Root") (name "Root"))

testSelectedTypeRetention :: IO ()
testSelectedTypeRetention =
  bracket retainSelectedType (freeStablePtr . fst) $ \(pointer, unused) -> do
    performGC
    performGC
    collected <- deRefWeak unused
    assertEqual "an unrelated imported definition is collectible" True (case collected of Nothing -> True; Just _ -> False)
    retained <- deRefStablePtr pointer
    assertEqual "the retained public type remains usable" 1 $
      Map.size (exportTargets ((interfaceNames retained)))

retainSelectedType :: IO (StablePtr ModuleInterface, Weak NominalType)
retainSelectedType = do
  let name = resolvedLocalName TypeNamespace . mkIdentifier
      definition owner = (name owner, [], [(resolvedLocalName ConstructorNamespace (mkIdentifier owner), [])])
      definitions = nominalFixtures [definition "Root", definition "Unused"]
      facts names =
        exportTable $
          Map.fromList [(ModuleExport TypeNamespace entry, ModuleNominal (name entry)) | entry <- names]
  original <- either (fail . show) pure (publishClosedFixture (facts ["Root", "Unused"]) (mempty {declarationDataTypes = definitions}) mempty)
  let selectedEntries = restrictExportTable (Set.singleton (ModuleExport TypeNamespace "Root")) ((interfaceNames original))
  selected <- either (fail . show) pure (publishClosedFixture selectedEntries (interfaceEnvironment original) (interfaceCapabilities original))
  unused <- maybe (fail "missing unused fixture") evaluate (Map.lookup (name "Unused") (declarationDataTypes (interfaceEnvironment original)))
  pointer <- newStablePtr selected
  weak <- mkWeakPtr unused Nothing
  pure (pointer, weak)
{-# NOINLINE retainSelectedType #-}

testResolvedSelectionTargets :: IO ()
testResolvedSelectionTargets = do
  let visible = ModuleExport ValueNamespace "visible"
      absent = ModuleExport ValueNamespace "absent"
      target = resolvedLocalName ValueNamespace (mkIdentifier "original")
      entries = Map.singleton visible target
      selected = restrictExportTable (Set.fromList [visible, absent]) (exportTable entries)
  assertEqual "selected name retains the original declaration" entries (exportTargets selected)
  assertEqual
    "a request can still describe an absent name"
    (Set.singleton absent)
    (exportInventoryEntries (inventoryFixture [absent]))

testPublicationChecksAvailability :: IO ()
testPublicationChecksAvailability =
  mapM_
    check
    [ValueNamespace, ConstructorNamespace, TypeNamespace, CapabilityNamespace]
  where
    check namespace = do
      let target = resolvedLocalName namespace (mkIdentifier "Missing")
          exports = exportTable (Map.singleton (ModuleExport namespace "visible") target)
      assertEqual
        "missing resolved export prevents publication"
        (Left (MissingExportDeclaration target))
        (publishClosedFixture (fmap ModuleNominal exports) mempty mempty)

selectedExports :: [ModuleExportSelector] -> ExportTable () -> ExportTable ()
selectedExports selectors inventory =
  either (error . show) fold (traverse (`selectModuleExportSelector` inventory) selectors)

selectedImportNames :: [Text] -> ExportTable () -> ExportTable ()
selectedImportNames names inventory =
  either (error . show) (`restrictExportTable` inventory) $
    selectExportKeys
      Nothing
      [ LocatedModuleExportName (QualifiedName (mkIdentifier name) () []) (pointSpan 1 1)
      | name <- names
      ]
      inventory
