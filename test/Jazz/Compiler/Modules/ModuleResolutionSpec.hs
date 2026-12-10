{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.DeepSeq (rnf)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (void)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    SourceSpan,
    diagnosticCode,
    diagnosticPrimarySpan,
    diagnosticSecondaryLabels,
    diagnosticSubject,
    diagnosticSummary,
    labelSpan,
  )
import Jazz.Compiler.Diagnostics.Catalog
  ( diagnosticCodeText,
  )
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Diagnostics.Warnings (defaultWarningSettings)
import Jazz.Compiler.Driver (buildModuleProgram)
import Jazz.Compiler.Modules.Compiler (BuildResult (..), CompiledProgram)
import Jazz.Compiler.Modules.Exports
  ( ExportTable,
    ModuleExport (..),
    exportInventoryEntries,
    locatedModuleExportName,
  )
import Jazz.Compiler.Modules.Identity
  ( ModulePath,
    SourceUnitOwner (NamedSourceUnit),
    mkModulePath,
    mkSourceFile,
    moduleIdentity,
    modulePathRelativeFile,
    modulePathTextSegments,
    moduleQualifierIdentifier,
    renderModulePath,
  )
import qualified Jazz.Compiler.Modules.Resolved as Resolved
import Jazz.Compiler.Modules.Resolver
  ( ModuleResolutionConfig (..),
    parseModulePathText,
  )
import Jazz.Compiler.Name
  ( NameNamespace (ConstructorNamespace, TypeNamespace, ValueNamespace),
    identifierText,
    mkIdentifier,
  )
import Jazz.Compiler.Parser (parseSourceUnit)
import Jazz.Compiler.Prelude (PreludeSource (PreludeAbsent))
import Jazz.Compiler.SourceRead (SourceRead (..))
import Jazz.Compiler.SourceSpan (pointSpan, qualifySourceSpan, rangeSpan)
import Jazz.Compiler.SourceUnit (SourceUnit, prepareSourceUnit, sourceUnitImports)
import Jazz.TestCore (inventoryFixture, resolveModuleFixture)
import Jazz.TestHarness
  ( NamedTest,
    assertContains,
    assertEqual,
    assertLeftContains,
    assertLeftDiagnosticCodeAndContains,
    assertRight,
    failTest,
    firstSecondarySpan,
    runTestSuite,
    testModulePath,
  )
import System.FilePath (normalise, (</>))

data DeclaredImportSummary = DeclaredImportSummary
  { summaryImportSpan :: SourceSpan,
    summaryImportPath :: [Text],
    summaryImportAlias :: Maybe Text,
    summaryImportSymbols :: Maybe [Text]
  }
  deriving (Eq, Show)

declaredImportSummary :: Resolved.ModuleImport -> DeclaredImportSummary
declaredImportSummary importDecl =
  DeclaredImportSummary
    { summaryImportSpan = Resolved.moduleImportSpan importDecl,
      summaryImportPath = modulePathSegments (Resolved.importedModule importDecl),
      summaryImportAlias = identifierText . moduleQualifierIdentifier <$> Resolved.importAlias importDecl,
      summaryImportSymbols =
        case Resolved.importExposure importDecl of
          Resolved.DeclaredImportAll _ -> Nothing
          Resolved.DeclaredImportOnly names -> Just (map locatedModuleExportName (NonEmpty.toList names))
    }

modulePathSegments :: ModulePath -> [Text]
modulePathSegments = NonEmpty.toList . modulePathTextSegments

resolvedModuleExportInventory :: Resolved.ResolvedModule -> ExportTable ()
resolvedModuleExportInventory =
  void . Resolved.resolvedModuleNames

-- Integration fixtures exercise the production build coordinator.
buildTestProgram :: ModuleResolutionConfig -> (FilePath -> IO SourceRead) -> [Text] -> IO (Either Diagnostic CompiledProgram)
buildTestProgram config load segments = do
  result <-
    buildModuleProgram
      defaultWarningSettings
      PreludeAbsent
      config
      (testModulePath (Text.intercalate "::" segments))
      load
  case result of
    BuildSucceeded checked -> pure (Right checked)
    BuildRejected (diagnostic : _) -> pure (Left diagnostic)
    BuildRejected [] -> fail "rejected build without a diagnostic"

buildTestModules :: ModuleResolutionConfig -> Map.Map FilePath Text -> [Text] -> IO (Either Diagnostic CompiledProgram)
buildTestModules config sources =
  buildTestProgram
    config
    (\path -> pure (maybe SourceMissing SourceLoaded (Map.lookup path sources)))

assertBuildRight :: Text -> IO (Either Diagnostic CompiledProgram) -> (CompiledProgram -> IO ()) -> IO ()
assertBuildRight label compilation check = compilation >>= \result -> assertRight label result check

assertLoadedModules ::
  Text -> ModuleResolutionConfig -> Map.Map FilePath Text -> [Text] -> [[Text]] -> IO ()
assertLoadedModules label config sources entry expected = do
  loaded <- newIORef []
  let load path = case Map.lookup path sources of
        Nothing -> pure SourceMissing
        Just source -> do
          modifyIORef' loaded (path :)
          pure (SourceLoaded source)
      expectedPaths =
        Set.fromList
          [ path
          | segments <- expected,
            root <- moduleRoots config,
            let path =
                  normalise
                    ( root
                        </> modulePathRelativeFile
                          (moduleExtension config)
                          (testModulePath (Text.intercalate "::" segments))
                    ),
            Map.member path sources
          ]
  result <- buildTestProgram config load entry
  assertRight label result $ \_ -> do
    paths <- readIORef loaded
    assertEqual "expected modules have fixture sources" (length expected) (Set.size expectedPaths)
    assertEqual "loaded module paths" expectedPaths (Set.fromList paths)
    assertEqual "each module loads once" (Set.size expectedPaths) (length paths)

-- Name-resolution inspection supplies dependencies explicitly; no test-side graph walk.
inspectResolved :: Map.Map FilePath Text -> [Resolved.ResolvedModule] -> Text -> Resolved.ResolvedModule
inspectResolved sources dependencies name =
  let path = testModulePath name
      file = "src/" <> modulePathRelativeFile ".jz" path
   in either (error . show) id $
        resolveModuleFixture (moduleIdentity path (mkSourceFile file)) dependencies (sources Map.! file)

main :: IO ()
main = runTestSuite "ModuleResolution" tests

tests :: [NamedTest]
tests =
  [ ("whole-module parsing precedes dependency loading and loads sources once", testDiscoveryDependencyOrder),
    ("facade cycles are ordinary dependency cycles", testFacadeCycle),
    ("qualified selectors retain namespace-specific visibility and locations", testFacadeSelectorVisibility),
    ("import failures follow source order across validation categories", testImportValidationOrder),
    ("class exports conflict with explicitly selected local methods", testClassMethodExportConflict),
    ("facade type views merge only compatible visible constructors", testFacadeConstructorViews),
    ("qualified facade conflicts retain both selector locations", testFacadeConflictLocations),
    ("resolved module carries explicit public inventory", testResolvedModuleCarriesExplicitPublicInventory),
    ("resolves mixed module facts without changing inventories", testResolvesMixedModuleFacts),
    ("empty export list produces empty inventory", testEmptyExportListProducesEmptyInventory),
    ("namespace-aware exports select exact public entries", testNamespaceAwareExportsSelectExactEntries),
    ("namespace-aware exports reject same-name wrong namespace", testNamespaceAwareExportsRejectWrongNamespace),
    ("namespace-aware export diagnostics render an empty inventory", testNamespaceAwareExportDiagnosticRendersEmptyInventory),
    ("qualified lookup hints come from the alias", testQualifiedLookupHints),
    ("grouped type exports expand into one flat public inventory", testGroupedTypeExportsExpandFlatInventory),
    ("grouped type exports reject unknown types at the type span", testGroupedTypeExportsRejectUnknownType),
    ("grouped type exports reject unknown constructors at the member span", testGroupedTypeExportsRejectUnknownConstructor),
    ("grouped type exports reject constructors owned by another local type", testGroupedTypeExportsRejectWrongOwner),
    ("grouped type exports reject imported constructors", testGroupedTypeExportsRejectImportedConstructor),
    ("explicit exports keep private local bindings resolvable", testExplicitExportsKeepPrivateLocalsUsable),
    ("rejects unknown module export names", testRejectsUnknownModuleExport),
    ("selects imported module declarations", testSelectsImportedModuleExport),
    ("explicit imports reject private module bindings", testExplicitImportRejectsPrivateModuleBinding),
    ("module paths parse into a non-empty nominal identity", testParseNominalModulePath),
    ("module path forcing preserves unused owners and demands every segment", testModulePathForcing),
    ("invalid module path text retains E4016", testRejectsInvalidModulePathText),
    ("accepts lexer-compatible continuation characters in CLI module paths", testParseModulePathContinuations),
    ("preserves exact module path segments while resolving", testPreservesExactModulePathSegments),
    ("maps module path to relative .jz file", testModulePathMapping),
    ("maps nested module paths to canonical .jz files", testNestedModulePathMapping),
    ("requires matching declarations for named module sources", testRequiresModuleDeclaration),
    ("accepts matching module declaration in resolved file", testAcceptsMatchingModuleDeclaration),
    ("resolves dependency graph in deterministic order", testResolveDependencyGraph),
    ("source loading stops at the first dependency failure", testSourceLoadingStopsAtDependencyFailure),
    ("preserves declared imports and resolved dependency order", testPreservesDeclaredImportsAndDependencyOrder),
    ("resolves imports in structural segment order", testResolveImportsInStructuralPathOrder),
    ("collapses duplicate imports to one dependency edge", testCollapsesDuplicateImports),
    ("reuses already-resolved modules across branches", testReusesAlreadyResolvedModuleAcrossBranches),
    ("deduplicates duplicate module roots before ambiguity checks", testDeduplicatesDuplicateRoots),
    ("deduplicates lexically equivalent module roots before ambiguity checks", testDeduplicatesEquivalentRoots),
    ("reports unresolved import with importer context", testReportsUnresolvedImport),
    ("reports ambiguous module candidates across roots", testReportsAmbiguousImport),
    ("read failures retain the import span even with another readable root", testModuleReadFailure),
    ("reports import cycles with minimal trace", testReportsCycle),
    ("reports nested import cycles with minimal trace", testReportsNestedCycleMinimalTrace),
    ("long cycle labels retain closing-to-opening order", testLongCycleLabelOrder),
    ("reports parse failures while loading imported modules", testReportsImportedModuleParseFailure),
    ("reports module declaration mismatch for resolved file path", testReportsModuleDeclarationMismatch),
    ("reports nested module declaration parse failure in a module file", testReportsNestedModuleDeclarationParseFailure),
    ("accepts symbol-list imports when requested symbols are exported", testAcceptsValidImportSymbolList),
    ("accepts symbol-list imports for data constructors", testAcceptsDataConstructorImportSymbolList),
    ("bare import selectors include abstract types and matching constructors", testBareImportNamespaces),
    ("import and export expression names reject value-constructor collisions", testExpressionNameCollisions),
    ("accepts type applications while collecting module references", testAcceptsTypeApplicationsWhileCollectingModuleReferences),
    ("accepts bare imports as unqualified visible exports", testAcceptsBareImportUnqualifiedExport),
    ("accepts local bindings over hidden symbol-list exports", testAcceptsLocalBindingOverHiddenExplicitImport),
    ("reports non-exported import symbols with module context", testReportsMissingImportSymbol),
    ("reports unqualified references hidden by explicit symbol lists", testReportsHiddenExplicitImportValueReference),
    ("reports import symbol collisions across imported modules", testReportsImportSymbolCollision),
    ("reports import symbol collisions across bare imports", testReportsBareImportSymbolCollision),
    ("reports import symbol collisions across bare and symbol-list imports", testReportsMixedImportSymbolCollision),
    ("reports import alias collisions across imported modules", testReportsImportAliasCollision),
    ("reports pattern references to constructors hidden by explicit imports", testReportsHiddenExplicitImportConstructorPatternReference),
    ("reports unqualified references to bindings imported only by alias", testReportsUnqualifiedAliasImportReference),
    ("reports pattern references to constructors hidden by alias imports", testReportsHiddenAliasImportConstructorPatternReference),
    ("rejects qualified alias references before alias declaration", testRejectsQualifiedAliasReferenceBeforeImport),
    ("accepts local bindings sharing qualified alias names", testAcceptsLocalBindingSharingAliasName),
    ("accepts qualified references through alias imports", testAcceptsQualifiedAliasImportReference),
    ("accepts qualified references to data constructors through alias imports", testAcceptsQualifiedAliasDataConstructorReference),
    ("accepts explicit class import symbols", testAcceptsExplicitClassImportSymbol),
    ("accepts type-only explicit import symbols", testAcceptsTypeOnlyImportSymbol),
    ("reports class import collisions", testReportsClassImportCollision),
    ("reports type import collisions", testReportsTypeImportCollision),
    ("keeps repeated class imports idempotent", testKeepsRepeatedClassImportsIdempotent),
    ("qualified type errors retain source metadata", testQualifiedTypeError),
    ("reports qualified references through unknown aliases", testReportsUnknownQualifiedAliasReference),
    ("reports standalone qualified references through unknown aliases", testReportsStandaloneUnknownQualifiedAliasReference),
    ("reports qualified alias references to missing exports", testReportsMissingQualifiedAliasExport),
    ("implementation methods inventory hidden unqualified references", testImplMethodRejectsHiddenUnqualifiedReference),
    ("implementation methods inventory hidden qualified references", testImplMethodRejectsHiddenQualifiedReference),
    ("module lexer failures retain source-qualified structured detail", testModuleLexerFailureRetainsStructuredDetail)
  ]

testBareImportNamespaces :: IO ()
testBareImportNamespaces = do
  check
    "module Types (type Token) { data Token = MakeToken. }"
    "module Main { import Types(Token). identity : Token -> Token. identity = \\(x) -> x. }"
  check
    "module Types { data Token = Token. }"
    "module Main { import Types(Token). token : Token. token = Token. }"
  where
    check library entry = do
      result <-
        buildTestModules
          testResolverConfig
          (Map.fromList [("src/Main.jz", entry), ("src/Types.jz", library)])
          ["Main"]
      assertRight "bare selector resolves each matching namespace" result (const (pure ()))

testExpressionNameCollisions :: IO ()
testExpressionNameCollisions = do
  check "E4008" "module Main { import Values. import Constructors. X. }"
  check "E4015" "module Main (value A::X, constructor B::X) { import Values as A. import Constructors as B. }"
  grouped <- resolve "module Main (\nvalue A::X,\ntype B::Token(X)\n) { import Values as A. import Constructors as B. }"
  assertLeftDiagnosticMetadata
    "grouped constructor conflict locations"
    (Just ((qualifySourceSpan "src/Main.jz" (rangeSpan 3 15 3 16))))
    (Just ((qualifySourceSpan "src/Main.jz" (rangeSpan 2 7 2 11))))
    (Just "X")
    grouped
  where
    check code entry = do
      result <- resolve entry
      assertLeftDiagnosticCodeAndContains "expression-name collision" code "X" result
    resolve entry =
      buildTestModules
        testResolverConfig
        ( Map.fromList
            [ ("src/Main.jz", entry),
              ("src/Values.jz", "module Values { X = 1. }"),
              ("src/Constructors.jz", "module Constructors { data Token = X. }")
            ]
        )
        ["Main"]

testModuleReadFailure :: IO ()
testModuleReadFailure = do
  result <- buildTestProgram (ModuleResolutionConfig ["src", "other"] ".jz") load ["Main"]
  case result of
    Right _ -> fail "expected failed dependency read"
    Left diagnostic -> do
      assertContains "failed path" "other/Dependency.jz" (diagnosticSummary diagnostic)
      assertContains "failure reason" "permission denied" (diagnosticSummary diagnostic)
      assertEqual "import source" (Just ((qualifySourceSpan "src/Main.jz" (rangeSpan 1 15 1 21)))) (diagnosticPrimarySpan diagnostic)
  where
    load "src/Main.jz" = pure (SourceLoaded "module Main { import Dependency. 1. }")
    load "src/Dependency.jz" = pure (SourceLoaded "module Dependency { value = 1. }")
    load "other/Dependency.jz" = pure (SourceReadFailed "permission denied")
    load _ = pure SourceMissing

prepareImportFixture :: [Text] -> Text -> IO SourceUnit
prepareImportFixture path source =
  case parseSourceUnit source of
    Left diagnostic -> failTest ("invariant fixture parse failed: " <> renderDiagnostic diagnostic)
    Right surface ->
      case NonEmpty.nonEmpty (map mkIdentifier path) of
        Nothing -> failTest "invariant fixture module path must be nonempty"
        Just pathSegments ->
          case prepareSourceUnit
            ( moduleIdentity
                (mkModulePath pathSegments)
                (mkSourceFile (Text.unpack (Text.intercalate "/" path) <> ".jz"))
            )
            surface of
            Left diagnostic -> failTest ("invariant fixture lowering failed: " <> renderDiagnostic diagnostic)
            Right resolvedModule -> pure resolvedModule

testResolvedModuleCarriesExplicitPublicInventory :: IO ()
testResolvedModuleCarriesExplicitPublicInventory = do
  let resolvedModule = inspectResolved sources [] "Lib::Value"
  assertEqual
    "public inventory contains only answer"
    (Set.singleton (ModuleExport ValueNamespace "answer"))
    ( exportInventoryEntries
        (resolvedModuleExportInventory resolvedModule)
    )
  where
    sources =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Value (answer).
            answer.
            }
            """
          ),
          ( "src/Lib/Value.jz",
            """
            module Lib::Value (answer) {
            helper = 1.
            answer = helper.
            }
            """
          )
        ]

testResolvesMixedModuleFacts :: IO ()
testResolvesMixedModuleFacts = do
  let types = inspectResolved sources [] "Lib::Types"
      values = inspectResolved sources [] "Lib::Values"
      resolvedModule = inspectResolved sources [types, values] "App::Main"
  assertEqual
    "mixed public inventory"
    ( Set.fromList
        [ ModuleExport TypeNamespace "Local",
          ModuleExport ConstructorNamespace "Local",
          ModuleExport ValueNamespace "main"
        ]
    )
    (exportInventoryEntries (resolvedModuleExportInventory resolvedModule))
  where
    sources =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main (type Local(..), value main) {
            import Lib::Types as T.
            import Lib::Values (seed).
            import Lib::Values as V.
            data Local = Local T::Box.
            main : Int.
            main = V::box seed.
            }
            """
          ),
          ("src/Lib/Types.jz", "module Lib::Types (type Box(..)) { data Box = Box. }"),
          ("src/Lib/Values.jz", "module Lib::Values (seed, box) { seed = 1. box = \\(candidate) -> candidate. }")
        ]

testEmptyExportListProducesEmptyInventory :: IO ()
testEmptyExportListProducesEmptyInventory = do
  let resolvedModule = inspectResolved sources [] "Lib::Value"
  assertEqual
    "public inventory is empty"
    Set.empty
    ( exportInventoryEntries
        (resolvedModuleExportInventory resolvedModule)
    )
  where
    sources =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Value.
            0.
            }
            """
          ),
          ( "src/Lib/Value.jz",
            """
            module Lib::Value () {
            hidden = 1.
            }
            """
          )
        ]

testNamespaceAwareExportsSelectExactEntries :: IO ()
testNamespaceAwareExportsSelectExactEntries = do
  let resolvedModule = inspectResolved sources [] "Lib::Box"
  assertEqual
    "public inventory contains exact type and value exports"
    ( Set.fromList
        [ ModuleExport TypeNamespace "Box",
          ModuleExport ValueNamespace "Box"
        ]
    )
    ( exportInventoryEntries
        (resolvedModuleExportInventory resolvedModule)
    )
  where
    sources =
      Map.singleton
        "src/Lib/Box.jz"
        """
        module Lib::Box (type Box, value Box) {
        data Box a = MakeBox a.
        Box = 1.
        }
        """

testNamespaceAwareExportsRejectWrongNamespace :: IO ()
testNamespaceAwareExportsRejectWrongNamespace = do
  result <-
    buildTestProgram
      testResolverConfig
      lookupSource
      ["Lib", "Token"]
  assertLeftDiagnosticCodeAndContains
    "wrong namespace module export"
    "E4015"
    "module export type 'Token' is not declared by module 'Lib::Token'"
    result
  where
    sources =
      Map.singleton
        "src/Lib/Token.jz"
        """
        module Lib::Token (type Token) {
        data Box = Token.
        }
        """
    lookupSource path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)

testNamespaceAwareExportDiagnosticRendersEmptyInventory :: IO ()
testNamespaceAwareExportDiagnosticRendersEmptyInventory = do
  result <-
    buildTestProgram
      testResolverConfig
      lookupSource
      ["Lib", "Empty"]
  assertLeftDiagnosticCodeAndContains
    "empty namespace-aware module export inventory"
    "E4015"
    "available declarations: <none>"
    result
  where
    sources =
      Map.singleton
        "src/Lib/Empty.jz"
        """
        module Lib::Empty (type Missing) {
        0.
        }
        """
    lookupSource path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)

testQualifiedLookupHints :: IO ()
testQualifiedLookupHints = do
  check
    "module Main (value A::wanted) { import Lib as A. wanted = True. }"
    "module Lib { fromDependency = True. }"
    "E4015"
    "available declarations: fromDependency"
  check
    "module Main { import Lib as A. A::Availabl. }"
    "module Lib (constructor Available) { data Choice = Available. }"
    "E4014"
    "available exports: Available"
  where
    check mainSource dependencySource code hint = do
      let sources = Map.fromList [("src/Main.jz", mainSource), ("src/Lib.jz", dependencySource)]
      result <- buildTestModules testResolverConfig sources ["Main"]
      assertLeftDiagnosticCodeAndContains "alias hint" code hint result

testGroupedTypeExportsExpandFlatInventory :: IO ()
testGroupedTypeExportsExpandFlatInventory = do
  let resolvedModule = inspectResolved sources [] "Lib::Types"
  assertEqual
    "grouped selectors expand and deduplicate"
    ( Set.fromList
        [ ModuleExport TypeNamespace "Opaque",
          ModuleExport TypeNamespace "Choice",
          ModuleExport ConstructorNamespace "First",
          ModuleExport ConstructorNamespace "Second",
          ModuleExport TypeNamespace "Pair",
          ModuleExport ConstructorNamespace "Pair",
          ModuleExport ConstructorNamespace "Unit"
        ]
    )
    (exportInventoryEntries (resolvedModuleExportInventory resolvedModule))
  where
    sources =
      Map.singleton
        "src/Lib/Types.jz"
        """
        module Lib::Types (type Opaque, type Choice(First), type Choice(Second), type Pair(Pair), constructor Pair, constructor Unit) {
        data Opaque = Hidden.
        data Choice = First | Second.
        data Pair a = Pair a | Unit.
        }
        """

testGroupedTypeExportsRejectUnknownType :: IO ()
testGroupedTypeExportsRejectUnknownType = do
  result <- buildTestProgram testResolverConfig lookupSource ["Lib", "Types"]
  assertLeftDiagnosticCodeAndContains
    "unknown grouped type"
    "E4015"
    "module export type 'Missing(..)' is not declared"
    result
  assertLeftDiagnosticMetadata
    "unknown grouped type metadata"
    (Just ((qualifySourceSpan "src/Lib/Types.jz" (rangeSpan 1 25 1 32))))
    Nothing
    (Just "Missing")
    result
  where
    sources = Map.singleton "src/Lib/Types.jz" "module Lib::Types (type Missing(..)) { data Present = Present. }"
    lookupSource path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)

testGroupedTypeExportsRejectUnknownConstructor :: IO ()
testGroupedTypeExportsRejectUnknownConstructor = do
  result <- buildTestProgram testResolverConfig lookupSource ["Lib", "Types"]
  assertLeftDiagnosticCodeAndContains
    "unknown grouped constructor"
    "E4015"
    "constructor 'Missing' is not declared by type 'Choice'"
    result
  assertLeftDiagnosticMetadata
    "unknown grouped constructor metadata"
    (Just ((qualifySourceSpan "src/Lib/Types.jz" (rangeSpan 1 32 1 39))))
    Nothing
    (Just "Missing")
    result
  where
    sources = Map.singleton "src/Lib/Types.jz" "module Lib::Types (type Choice(Missing)) { data Choice = Present. }"
    lookupSource path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)

testGroupedTypeExportsRejectWrongOwner :: IO ()
testGroupedTypeExportsRejectWrongOwner = do
  result <- buildTestProgram testResolverConfig lookupSource ["Lib", "Types"]
  assertLeftDiagnosticCodeAndContains
    "wrong-owner grouped constructor"
    "E4015"
    "constructor 'RightC' is not declared by type 'Left'"
    result
  assertLeftDiagnosticMetadata
    "wrong-owner grouped constructor metadata"
    (Just ((qualifySourceSpan "src/Lib/Types.jz" (rangeSpan 1 30 1 36))))
    Nothing
    (Just "RightC")
    result
  where
    sources = Map.singleton "src/Lib/Types.jz" "module Lib::Types (type Left(RightC)) { data Left = LeftC. data Right = RightC. }"
    lookupSource path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)

testGroupedTypeExportsRejectImportedConstructor :: IO ()
testGroupedTypeExportsRejectImportedConstructor = do
  result <- buildTestProgram testResolverConfig lookupSource ["Lib", "Wrapper"]
  assertLeftDiagnosticCodeAndContains
    "imported grouped constructor"
    "E4015"
    "constructor 'Origin' is not declared by type 'Local'"
    result
  assertLeftDiagnosticMetadata
    "imported grouped constructor metadata"
    (Just ((qualifySourceSpan "src/Lib/Wrapper.jz" (rangeSpan 1 33 1 39))))
    Nothing
    (Just "Origin")
    result
  where
    sources =
      Map.fromList
        [ ("src/Lib/Wrapper.jz", "module Lib::Wrapper (type Local(Origin)) { import Lib::Origin. data Local = Local. }"),
          ("src/Lib/Origin.jz", "module Lib::Origin { data Origin = Origin. }")
        ]
    lookupSource path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)

testExplicitExportsKeepPrivateLocalsUsable :: IO ()
testExplicitExportsKeepPrivateLocalsUsable = do
  result <- buildTestProgram testResolverConfig lookupSource ["App", "Main"]
  assertRight "private local remains resolvable" result (const (pure ()))
  where
    sources =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Value (answer).
            answer.
            }
            """
          ),
          ( "src/Lib/Value.jz",
            """
            module Lib::Value (answer) {
            helper = 1.
            answer = helper.
            }
            """
          )
        ]
    lookupSource path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)

testRejectsUnknownModuleExport :: IO ()
testRejectsUnknownModuleExport = do
  result <- buildTestProgram testResolverConfig lookupSource ["Lib", "Value"]
  assertLeftDiagnosticCodeAndContains
    "unknown module export"
    "E4015"
    "module export 'missing' is not declared by module 'Lib::Value'"
    result
  assertLeftDiagnosticMetadata
    "unknown module export metadata"
    (Just ((qualifySourceSpan "src/Lib/Value.jz" (rangeSpan 1 20 1 27))))
    Nothing
    (Just "missing")
    result
  where
    sources =
      Map.singleton
        "src/Lib/Value.jz"
        """
        module Lib::Value (missing) {
        answer = 1.
        }
        """
    lookupSource path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)

testSelectsImportedModuleExport :: IO ()
testSelectsImportedModuleExport = do
  let origin = inspectResolved sources [] "Lib::Origin"
      wrapper = inspectResolved sources [origin] "Lib::Wrapper"
  assertEqual
    "selected import"
    (inventoryFixture [ModuleExport ValueNamespace "answer"])
    (resolvedModuleExportInventory wrapper)
  where
    sources =
      Map.fromList
        [ ( "src/Lib/Wrapper.jz",
            """
            module Lib::Wrapper (answer) {
            import Lib::Origin (answer).
            wrapper = answer.
            }
            """
          ),
          ( "src/Lib/Origin.jz",
            """
            module Lib::Origin {
            answer = 1.
            }
            """
          )
        ]

testExplicitImportRejectsPrivateModuleBinding :: IO ()
testExplicitImportRejectsPrivateModuleBinding = do
  result <- buildTestProgram testResolverConfig lookupSource ["App", "Main"]
  assertLeftDiagnosticCodeAndContains
    "private explicit import"
    "E4007"
    "import symbol 'helper' is not exported by module 'Lib::Value'"
    result
  where
    sources =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Value (helper).
            helper.
            }
            """
          ),
          ( "src/Lib/Value.jz",
            """
            module Lib::Value (answer) {
            helper = 1.
            answer = helper.
            }
            """
          )
        ]
    lookupSource path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)

sharedCycleSourceFiles :: Map.Map FilePath Text
sharedCycleSourceFiles =
  Map.fromList
    [ ( "src/A/One.jz",
        """
        module A::One {
        import B::Two.
        a = 1.
        }
        """
      ),
      ( "src/B/Two.jz",
        """
        module B::Two {
        import A::One.
        b = 2.
        }
        """
      )
    ]

testModulePathMapping :: IO ()
testModulePathMapping =
  assertEqual
    "relative file path"
    "App/Core.jz"
    (modulePathRelativeFile ".jz" (mkModulePath (mkIdentifier "App" :| [mkIdentifier "Core"])))

testNestedModulePathMapping :: IO ()
testNestedModulePathMapping = do
  assertEqual
    "nested relative file path"
    "App/Core/Parser.jz"
    (modulePathRelativeFile ".jz" (mkModulePath (mkIdentifier "App" :| [mkIdentifier "Core", mkIdentifier "Parser"])))
  assertEqual
    "punctuated relative file path"
    "Lib/Build!.jz"
    (modulePathRelativeFile ".jz" (mkModulePath (mkIdentifier "Lib" :| [mkIdentifier "Build!"])))

testParseNominalModulePath :: IO ()
testParseNominalModulePath =
  assertEqual
    "parsed path segments and rendering"
    (Right ("Foo" :| ["Bar"], "Foo::Bar"))
    (fmap (\modulePath -> (modulePathTextSegments modulePath, renderModulePath modulePath)) (parseModulePathText "Foo::Bar"))

testModulePathForcing :: IO ()
testModulePathForcing = do
  void (evaluate (NamedSourceUnit (mkModulePath (error "unused module path"))))
  mapM_
    check
    [mkModulePath (root :| [error "module path segment"]), mkModulePath (root :| error "module path spine")]
  where
    root = mkIdentifier "Root"
    check path = do
      result <- try (evaluate (rnf path)) :: IO (Either SomeException ())
      case result of
        Left _ -> pure ()
        Right () -> failTest "module path forcing skipped an undefined segment or spine"

testRejectsInvalidModulePathText :: IO ()
testRejectsInvalidModulePathText =
  mapM_
    ( \modulePath ->
        case parseModulePathText modulePath of
          Left diagnostic ->
            assertEqual
              ("invalid path " <> modulePath)
              "E4016"
              (diagnosticCodeText (diagnosticCode diagnostic))
          Right _ -> failTest ("expected invalid module path: " <> modulePath)
    )
    ["", "::Foo", "Foo::", "Foo::not-valid", "if", "Foo::case"]

testParseModulePathContinuations :: IO ()
testParseModulePathContinuations =
  assertEqual
    "continuation chars"
    (Right ("App" :| ["Main'", "Build!"]))
    (modulePathTextSegments <$> parseModulePathText "App::Main'::Build!")

testPreservesExactModulePathSegments :: IO ()
testPreservesExactModulePathSegments =
  assertLoadedModules
    "case-distinct module paths resolve independently"
    config
    sourceFiles
    ["App", "Main"]
    expectedModules
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Util.
            import lib::Util.
            main = upperValue.
            }
            """
          ),
          ("src/Lib/Util.jz", "module Lib::Util {\nupperValue = 1.\n}"),
          ("src/lib/Util.jz", "module lib::Util {\nlowerValue = 2.\n}")
        ]
    expectedModules =
      [ ["Lib", "Util"],
        ["lib", "Util"],
        ["App", "Main"]
      ]

testRequiresModuleDeclaration :: IO ()
testRequiresModuleDeclaration = do
  missingEntry <-
    buildTestModules
      testResolverConfig
      (Map.singleton "src/App/Main.jz" "answer = 1.")
      ["App", "Main"]
  assertLeftContains "entry needs a header" "E4005" missingEntry
  missingImport <-
    buildTestModules
      testResolverConfig
      ( Map.fromList
          [ ("src/App/Main.jz", "module App::Main { import Text as True. True::answer. }"),
            ("src/Text.jz", "answer = 1.")
          ]
      )
      ["App", "Main"]
  assertLeftContains "import needs a header" "E4005" missingImport
  let valid =
        Map.fromList
          [ ("src/App/Main.jz", "module App::Main { import Text as True. True::answer. }"),
            ("src/Text.jz", "module Text { answer = 1. }")
          ]
  assertBuildRight
    "builtin spellings remain ordinary module and alias names"
    (buildTestModules testResolverConfig valid ["App", "Main"])
    (const (pure ()))
  wrongName <-
    buildTestModules
      testResolverConfig
      (Map.singleton "src/text.jz" "module Text { answer = 1. }")
      ["text"]
  assertLeftContains "physical alias cannot change nominal identity" "E4006" wrongName

testSourceLoadingStopsAtDependencyFailure :: IO ()
testSourceLoadingStopsAtDependencyFailure = do
  loadedPaths <- newIORef []
  let sources =
        Map.fromList
          [ ("src/App/Main.jz", "module App::Main {\nimport A1. import A::B. 1.\n}"),
            ("src/A1.jz", "module A1 {\n1.\n}")
          ]
      loadSource path = do
        modifyIORef' loadedPaths (<> [path])
        pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)
  result <- buildTestProgram testResolverConfig loadSource ["App", "Main"]
  assertLeftDiagnosticCodeAndContains "first structural dependency failure" "E4001" "A::B" result
  paths <- readIORef loadedPaths
  assertEqual "later dependencies are not loaded after failure" ["src/App/Main.jz", "src/A/B.jz"] paths

testResolveDependencyGraph :: IO ()
testResolveDependencyGraph =
  assertLoadedModules
    "resolve graph"
    config
    sourceFiles
    ["App", "Main"]
    expectedModules
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Util.
            main = util.
            }
            """
          ),
          ("src/Lib/Util.jz", "module Lib::Util {\nutil = 1.\n}")
        ]
    expectedModules =
      [ ["Lib", "Util"],
        ["App", "Main"]
      ]

testPreservesDeclaredImportsAndDependencyOrder :: IO ()
testPreservesDeclaredImportsAndDependencyOrder = do
  lowered <- prepareImportFixture ["App", "Main"] mainSource
  assertEqual
    "declared imports preserve source spans, aliases, duplicates and selector order"
    expectedImports
    (map declaredImportSummary (sourceUnitImports lowered))
  assertBuildRight
    "checked dependencies resolve"
    (buildTestModules config sourceFiles ["App", "Main"])
    (const (pure ()))
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    mainSource =
      """
      module App::Main {
      import Lib::Zulu as Zed.
      import Lib::Alpha (second, first).
      import Lib::Middle.
      import Lib::Alpha (second, first).
      main = middle.
      }
      """
    sourceFiles =
      Map.fromList
        [ ("src/App/Main.jz", mainSource),
          ("src/Lib/Alpha.jz", "module Lib::Alpha {\nfirst = 1. second = 2.\n}"),
          ("src/Lib/Middle.jz", "module Lib::Middle {\nmiddle = 3.\n}"),
          ("src/Lib/Zulu.jz", "module Lib::Zulu {\nzulu = 4.\n}")
        ]
    expectedImports =
      [ DeclaredImportSummary
          { summaryImportSpan = (qualifySourceSpan "App/Main.jz" (rangeSpan 2 1 2 7)),
            summaryImportPath = ["Lib", "Zulu"],
            summaryImportAlias = Just "Zed",
            summaryImportSymbols = Nothing
          },
        DeclaredImportSummary
          { summaryImportSpan = (qualifySourceSpan "App/Main.jz" (rangeSpan 3 1 3 7)),
            summaryImportPath = ["Lib", "Alpha"],
            summaryImportAlias = Nothing,
            summaryImportSymbols = Just ["second", "first"]
          },
        DeclaredImportSummary
          { summaryImportSpan = (qualifySourceSpan "App/Main.jz" (rangeSpan 4 1 4 7)),
            summaryImportPath = ["Lib", "Middle"],
            summaryImportAlias = Nothing,
            summaryImportSymbols = Nothing
          },
        DeclaredImportSummary
          { summaryImportSpan = (qualifySourceSpan "App/Main.jz" (rangeSpan 5 1 5 7)),
            summaryImportPath = ["Lib", "Alpha"],
            summaryImportAlias = Nothing,
            summaryImportSymbols = Just ["second", "first"]
          }
      ]

testResolveImportsInStructuralPathOrder :: IO ()
testResolveImportsInStructuralPathOrder =
  assertLoadedModules
    "reverse source imports resolve lexically"
    config
    sourceFiles
    ["App", "Main"]
    expectedModules
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import A1.
            import A::B.
            main = alpha.
            }
            """
          ),
          ("src/A/B.jz", "module A::B {\nalpha = 1.\n}"),
          ("src/A1.jz", "module A1 {\nzoo = 2.\n}")
        ]
    expectedModules =
      [ ["A", "B"],
        ["A1"],
        ["App", "Main"]
      ]

testCollapsesDuplicateImports :: IO ()
testCollapsesDuplicateImports =
  assertLoadedModules
    "duplicate imports collapse"
    config
    sourceFiles
    ["App", "Main"]
    expectedModules
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Util.
            import Lib::Util.
            main = util.
            }
            """
          ),
          ("src/Lib/Util.jz", "module Lib::Util {\nutil = 1.\n}")
        ]
    expectedModules =
      [ ["Lib", "Util"],
        ["App", "Main"]
      ]

testReusesAlreadyResolvedModuleAcrossBranches :: IO ()
testReusesAlreadyResolvedModuleAcrossBranches =
  assertLoadedModules
    "shared dependency is reused"
    config
    sourceFiles
    ["App", "Main"]
    expectedModules
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import A::One.
            import B::Two.
            main = a.
            }
            """
          ),
          ( "src/A/One.jz",
            """
            module A::One {
            import Shared::Util.
            a = shared.
            }
            """
          ),
          ( "src/B/Two.jz",
            """
            module B::Two {
            import Shared::Util.
            b = shared.
            }
            """
          ),
          ("src/Shared/Util.jz", "module Shared::Util {\nshared = 1.\n}")
        ]
    expectedModules =
      [ ["Shared", "Util"],
        ["A", "One"],
        ["B", "Two"],
        ["App", "Main"]
      ]

testAcceptsMatchingModuleDeclaration :: IO ()
testAcceptsMatchingModuleDeclaration =
  assertLoadedModules
    "matching declaration is accepted"
    config
    sourceFiles
    ["App", "Main"]
    expectedModules
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Util.
            util.
            }
            """
          ),
          ( "src/Lib/Util.jz",
            """
            module Lib::Util {
            util = 1.
            }
            """
          )
        ]
    expectedModules =
      [ ["Lib", "Util"],
        ["App", "Main"]
      ]

testDeduplicatesDuplicateRoots :: IO ()
testDeduplicatesDuplicateRoots =
  assertLoadedModules
    "duplicate roots are not treated as ambiguity"
    config
    sourceFiles
    ["App", "Main"]
    expectedModules
  where
    config =
      ModuleResolutionConfig
        { moduleRoots = ["src", "src"],
          moduleExtension = ".jz"
        }
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Util.
            util.
            }
            """
          ),
          ("src/Lib/Util.jz", "module Lib::Util {\nutil = 1.\n}")
        ]
    expectedModules =
      [ ["Lib", "Util"],
        ["App", "Main"]
      ]

testDeduplicatesEquivalentRoots :: IO ()
testDeduplicatesEquivalentRoots =
  assertLoadedModules
    "equivalent roots are not treated as ambiguity"
    config
    sourceFiles
    ["App", "Main"]
    expectedModules
  where
    config =
      ModuleResolutionConfig
        { moduleRoots = ["src", "src/."],
          moduleExtension = ".jz"
        }
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Util.
            util.
            }
            """
          ),
          ( "src/./App/Main.jz",
            """
            module .::App::Main {
            import Lib::Util.
            util.
            }
            """
          ),
          ("src/Lib/Util.jz", "module Lib::Util {\nutil = 1.\n}"),
          ("src/./Lib/Util.jz", "module .::Lib::Util {\nutil = 1.\n}")
        ]
    expectedModules =
      [ ["Lib", "Util"],
        ["App", "Main"]
      ]

testReportsUnresolvedImport :: IO ()
testReportsUnresolvedImport = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  assertLeftContains "unresolved code" "E4001" result
  assertLeftContains "unresolved module" "Missing::Thing" result
  assertLeftContains "importer context" "App::Main" result
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Missing::Thing.
            main = 1.
            }
            """
          )
        ]

testReportsAmbiguousImport :: IO ()
testReportsAmbiguousImport = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  assertLeftContains "ambiguous code" "E4002" result
  assertLeftContains "ambiguous first candidate" "rootA/Lib/Util.jz" result
  assertLeftContains "ambiguous second candidate" "rootB/Lib/Util.jz" result
  assertLeftContains "ambiguous candidate order" "matched rootA/Lib/Util.jz, rootB/Lib/Util.jz" result
  where
    config = ModuleResolutionConfig {moduleRoots = ["rootA", "rootB"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "rootA/App/Main.jz",
            """
            module App::Main {
            import Lib::Util.
            main = util.
            }
            """
          ),
          ("rootA/Lib/Util.jz", "module Lib::Util {\nutil = 1.\n}"),
          ("rootB/Lib/Util.jz", "module Lib::Util {\nutil = 2.\n}")
        ]

testReportsCycle :: IO ()
testReportsCycle = do
  result <- buildTestModules config sourceFiles ["A", "One"]
  assertLeftContains "cycle code" "E4003" result
  assertLeftContains "cycle trace" "A::One -> B::Two -> A::One" result
  case result of
    Left diagnostic ->
      assertEqual
        "cycle-closing import"
        (Just (qualifySourceSpan "src/B/Two.jz" (rangeSpan 2 1 2 7)))
        (diagnosticPrimarySpan diagnostic)
    Right _ -> failTest "expected cycle diagnostic"
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles = sharedCycleSourceFiles

testLongCycleLabelOrder :: IO ()
testLongCycleLabelOrder = do
  result <- buildTestModules config sourceFiles ["A", "One"]
  case result of
    Left diagnostic -> do
      assertContains "long cycle trace" "A::One -> B::Two -> C::Three -> A::One" (diagnosticSummary diagnostic)
      assertEqual
        "closing import is primary"
        (Just (at "src/C/Three.jz"))
        (diagnosticPrimarySpan diagnostic)
      assertEqual
        "secondary cycle labels run back toward the opening import"
        [at "src/B/Two.jz", at "src/A/One.jz"]
        (map labelSpan (diagnosticSecondaryLabels diagnostic))
    Right _ -> failTest "expected long cycle diagnostic"
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    at path = qualifySourceSpan path (rangeSpan 2 1 2 7)
    sourceFiles =
      Map.fromList
        [ ("src/A/One.jz", "module A::One {\nimport B::Two.\n}"),
          ("src/B/Two.jz", "module B::Two {\nimport C::Three.\n}"),
          ("src/C/Three.jz", "module C::Three {\nimport A::One.\n}")
        ]

testReportsNestedCycleMinimalTrace :: IO ()
testReportsNestedCycleMinimalTrace = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  assertLeftContains "nested cycle code" "E4003" result
  assertLeftContains "nested cycle trace" "A::One -> B::Two -> A::One" result
  assertLeftDiagnosticNotContains "nested cycle excludes entry" "App::Main" result
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.insert
        "src/App/Main.jz"
        """
        module App::Main {
        import A::One.
        main = a.
        }
        """
        sharedCycleSourceFiles

testReportsImportedModuleParseFailure :: IO ()
testReportsImportedModuleParseFailure = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  assertLeftContains "parse failure code" "E4004" result
  assertLeftContains "parse failure path" "src/Lib/Util.jz" result
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Util.
            main = util.
            }
            """
          ),
          ("src/Lib/Util.jz", "module Lib::Util {\nbroken = .\n}")
        ]

testModuleLexerFailureRetainsStructuredDetail :: IO ()
testModuleLexerFailureRetainsStructuredDetail = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  case result of
    Left diagnostic -> do
      assertEqual "module lexer failure code" "E4004" (diagnosticCodeText (diagnosticCode diagnostic))
      assertEqual
        "module lexer failure qualified primary span"
        (Just ((qualifySourceSpan "src/Lib/Bad.jz" (pointSpan 2 10))))
        (diagnosticPrimarySpan diagnostic)
      assertLeftContains "module lexer original detail" "unterminated text literal" result
    Right modules -> failTest ("expected module lexer failure, got " <> Text.pack (show modules))
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Bad.
            main = 1.
            }
            """
          ),
          ("src/Lib/Bad.jz", "module Lib::Bad {\nbroken = \"unterminated")
        ]

testImplMethodRejectsHiddenUnqualifiedReference :: IO ()
testImplMethodRejectsHiddenUnqualifiedReference = do
  result <- buildTestProgram testResolverConfig lookupSource ["App", "Main"]
  assertLeftDiagnosticCodeAndContains
    "implementation method hidden unqualified reference"
    "E4011"
    "helper"
    result
  where
    sources =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Value (answer).
            class Use(a) { use : a -> Int. }.
            impl Use(Int) { use = \\(item) -> helper. }.
            main = answer.
            }
            """
          ),
          ("src/Lib/Value.jz", "module Lib::Value { helper = 41. answer = 1. }")
        ]
    lookupSource path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)

testImplMethodRejectsHiddenQualifiedReference :: IO ()
testImplMethodRejectsHiddenQualifiedReference = do
  result <- buildTestProgram testResolverConfig lookupSource ["App", "Main"]
  assertLeftDiagnosticCodeAndContains
    "implementation method hidden qualified reference"
    "E4014"
    "helper"
    result
  where
    sources =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Value as Value.
            class Use(a) { use : a -> Int. }.
            impl Use(Int) { use = \\(item) -> Value::helper. }.
            main = 1.
            }
            """
          ),
          ("src/Lib/Value.jz", "module Lib::Value (answer) { helper = 41. answer = 1. }")
        ]
    lookupSource path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)

testReportsModuleDeclarationMismatch :: IO ()
testReportsModuleDeclarationMismatch = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  assertLeftContains "mismatch code" "E4006" result
  assertLeftContains "declared module name" "Wrong::Name" result
  assertLeftContains "expected module name" "App::Main" result
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module Wrong::Name {
            main = 1.
            }
            """
          )
        ]

testReportsNestedModuleDeclarationParseFailure :: IO ()
testReportsNestedModuleDeclarationParseFailure = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  assertLeftContains "nested module parse failure code" "E4004" result
  assertLeftContains "nested module parse failure path" "src/App/Main.jz" result
  assertLeftContains "nested module parse failure text" "found 'module'" result
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            module App::Main {
            main = 1.
            }
            }
            """
          )
        ]

testAcceptsValidImportSymbolList :: IO ()
testAcceptsValidImportSymbolList =
  assertLoadedModules
    "valid import symbol list resolves"
    config
    sourceFiles
    ["App", "Main"]
    expectedModules
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Math (add).
            main = add.
            }
            """
          ),
          ( "src/Lib/Math.jz",
            """
            module Lib::Math {
            add = 1.
            sub = 2.
            }
            """
          )
        ]
    expectedModules =
      [ ["Lib", "Math"],
        ["App", "Main"]
      ]

testAcceptsDataConstructorImportSymbolList :: IO ()
testAcceptsDataConstructorImportSymbolList =
  assertLoadedModules
    "data constructor import symbol list resolves"
    config
    sourceFiles
    ["App", "Main"]
    expectedModules
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Maybe (Just).
            main = Just 1.
            }
            """
          ),
          ("src/Lib/Maybe.jz", "module Lib::Maybe {\ndata Maybe a = Just a | Nothing.\n}")
        ]
    expectedModules =
      [ ["Lib", "Maybe"],
        ["App", "Main"]
      ]

testAcceptsTypeApplicationsWhileCollectingModuleReferences :: IO ()
testAcceptsTypeApplicationsWhileCollectingModuleReferences =
  assertLoadedModules
    "type applications in module reference collection"
    config
    sourceFiles
    ["App", "Main"]
    expectedModules
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Util as Util.
            main = Util::id @Int 1.
            }
            """
          ),
          ( "src/Lib/Util.jz",
            """
            module Lib::Util {
            id = \\(item) -> item.
            result = id @Int 1.
            }
            """
          )
        ]
    expectedModules =
      [ ["Lib", "Util"],
        ["App", "Main"]
      ]

testAcceptsBareImportUnqualifiedExport :: IO ()
testAcceptsBareImportUnqualifiedExport =
  assertLoadedModules
    "bare import makes exports visible"
    config
    sourceFiles
    ["App", "Main"]
    expectedModules
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Math.
            main = subtract.
            }
            """
          ),
          ( "src/Lib/Math.jz",
            """
            module Lib::Math {
            add = 1.
            subtract = 2.
            }
            """
          )
        ]
    expectedModules =
      [ ["Lib", "Math"],
        ["App", "Main"]
      ]

testAcceptsLocalBindingOverHiddenExplicitImport :: IO ()
testAcceptsLocalBindingOverHiddenExplicitImport =
  assertLoadedModules
    "local binding shadows hidden import export"
    config
    sourceFiles
    ["App", "Main"]
    expectedModules
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Math (add).
            subtract = 0.
            main = subtract.
            }
            """
          ),
          ( "src/Lib/Math.jz",
            """
            module Lib::Math {
            add = 1.
            subtract = 2.
            }
            """
          )
        ]
    expectedModules =
      [ ["Lib", "Math"],
        ["App", "Main"]
      ]

testReportsMissingImportSymbol :: IO ()
testReportsMissingImportSymbol = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  assertLeftContains "missing symbol code" "E4007" result
  assertLeftContains "missing symbol text" "subtract" result
  assertLeftContains "imported module context" "Lib::Math" result
  assertLeftContains "importer context" "App::Main" result
  assertLeftDiagnosticMetadata
    "missing symbol metadata"
    (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 2 19 2 27))))
    Nothing
    (Just "subtract")
    result
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Math (subtract).
            main = 1.
            }
            """
          ),
          ("src/Lib/Math.jz", "module Lib::Math {\nadd = 1.\n}")
        ]

testReportsHiddenExplicitImportValueReference :: IO ()
testReportsHiddenExplicitImportValueReference = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  assertLeftContains "explicit hidden value code" "E4011" result
  assertLeftContains "hidden value text" "subtract" result
  assertLeftContains "imported module context" "Lib::Math" result
  assertLeftContains "importer context" "App::Main" result
  assertLeftDiagnosticMetadata
    "explicit hidden value metadata"
    (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 3 8 3 16))))
    Nothing
    (Just "subtract")
    result
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Math (add).
            main = subtract.
            }
            """
          ),
          ( "src/Lib/Math.jz",
            """
            module Lib::Math {
            add = 1.
            subtract = 2.
            }
            """
          )
        ]

testReportsImportSymbolCollision :: IO ()
testReportsImportSymbolCollision = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  assertLeftContains "symbol collision code" "E4008" result
  assertLeftContains "symbol collision text" "symbol 'map'" result
  assertLeftContains "first module context" "A::Ops" result
  assertLeftContains "second module context" "B::Ops" result
  assertLeftContains "importer context" "App::Main" result
  assertLeftDiagnosticMetadata
    "symbol collision metadata"
    (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 3 1 3 7))))
    (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 2 1 2 7))))
    (Just "map")
    result
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import A::Ops (map).
            import B::Ops (map).
            main = map.
            }
            """
          ),
          ("src/A/Ops.jz", "module A::Ops {\nmap = 1.\n}"),
          ("src/B/Ops.jz", "module B::Ops {\nmap = 2.\n}")
        ]

testReportsBareImportSymbolCollision :: IO ()
testReportsBareImportSymbolCollision = do
  assertCollision
    "A then B"
    """
    import A::Ops.
    import B::Ops.
    main = map.
    """
  assertCollision
    "B then A"
    """
    import B::Ops.
    import A::Ops.
    main = map.
    """
  where
    assertCollision label importerSource = do
      result <- buildTestModules config (sourceFiles importerSource) ["App", "Main"]
      assertLeftContains (label <> " collision code") "E4008" result
      assertLeftContains (label <> " collision symbol") "symbol 'map'" result
      assertLeftDiagnosticMetadata
        (label <> " collision metadata")
        (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 3 1 3 7))))
        (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 2 1 2 7))))
        (Just "map")
        result

    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles importerSource =
      Map.fromList
        [ ("src/App/Main.jz", "module App::Main {\n" <> importerSource <> "\n}"),
          ("src/A/Ops.jz", "module A::Ops {\nmap = 1.\n}"),
          ("src/B/Ops.jz", "module B::Ops {\nmap = 2.\n}")
        ]

testReportsMixedImportSymbolCollision :: IO ()
testReportsMixedImportSymbolCollision = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  assertLeftContains "mixed collision code" "E4008" result
  assertLeftContains "mixed collision symbol" "symbol 'map'" result
  assertLeftDiagnosticMetadata
    "mixed collision metadata"
    (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 3 1 3 7))))
    (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 2 1 2 7))))
    (Just "map")
    result
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import A::Ops.
            import B::Ops (map).
            main = map.
            }
            """
          ),
          ("src/A/Ops.jz", "module A::Ops {\nmap = 1.\n}"),
          ("src/B/Ops.jz", "module B::Ops {\nmap = 2.\n}")
        ]

testReportsImportAliasCollision :: IO ()
testReportsImportAliasCollision = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  assertLeftContains "alias collision code" "E4009" result
  assertLeftContains "alias collision text" "alias collision" result
  assertLeftContains "first module context" "A::Ops" result
  assertLeftContains "second module context" "B::Ops" result
  assertLeftContains "importer context" "App::Main" result
  assertLeftDiagnosticMetadata
    "alias collision metadata"
    (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 3 1 3 7))))
    (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 2 1 2 7))))
    (Just "Ops")
    result
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import A::Ops as Ops.
            import B::Ops as Ops.
            main = 1.
            }
            """
          ),
          ("src/A/Ops.jz", "module A::Ops {\nmap = 1.\n}"),
          ("src/B/Ops.jz", "module B::Ops {\nmap = 2.\n}")
        ]

testReportsHiddenExplicitImportConstructorPatternReference :: IO ()
testReportsHiddenExplicitImportConstructorPatternReference = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  assertLeftContains "explicit hidden constructor code" "E4011" result
  assertLeftContains "hidden constructor text" "Just" result
  assertLeftContains "imported module context" "Lib::Maybe" result
  assertLeftContains "importer context" "App::Main" result
  assertLeftDiagnosticMetadata
    "explicit hidden constructor metadata"
    (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 3 28 3 32))))
    Nothing
    (Just "Just")
    result
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Maybe (Nothing).
            main = case Nothing of { | Just item -> item. | _ -> 0. }.
            }
            """
          ),
          ("src/Lib/Maybe.jz", "module Lib::Maybe {\ndata Maybe a = Just a | Nothing.\n}")
        ]

testReportsUnqualifiedAliasImportReference :: IO ()
testReportsUnqualifiedAliasImportReference = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  assertLeftContains "alias visibility code" "E4012" result
  assertLeftContains "hidden symbol text" "subtract" result
  assertLeftContains "imported module context" "Lib::Math" result
  assertLeftContains "import alias context" "Math" result
  assertLeftContains "importer context" "App::Main" result
  assertLeftDiagnosticMetadata
    "alias visibility metadata"
    (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 3 8 3 16))))
    Nothing
    (Just "subtract")
    result
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Math as Math.
            main = subtract.
            }
            """
          ),
          ( "src/Lib/Math.jz",
            """
            module Lib::Math {
            add = 1.
            subtract = 2.
            }
            """
          )
        ]

testReportsHiddenAliasImportConstructorPatternReference :: IO ()
testReportsHiddenAliasImportConstructorPatternReference = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  assertLeftContains "alias hidden constructor code" "E4012" result
  assertLeftContains "hidden constructor text" "Just" result
  assertLeftContains "imported module context" "Lib::Maybe" result
  assertLeftContains "import alias context" "Maybe" result
  assertLeftContains "importer context" "App::Main" result
  assertLeftDiagnosticMetadata
    "alias hidden constructor metadata"
    (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 3 35 3 39))))
    Nothing
    (Just "Just")
    result
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Maybe as Maybe.
            main = case Maybe::Nothing of { | Just item -> item. | _ -> 0. }.
            }
            """
          ),
          ("src/Lib/Maybe.jz", "module Lib::Maybe {\ndata Maybe a = Just a | Nothing.\n}")
        ]

testRejectsQualifiedAliasReferenceBeforeImport :: IO ()
testRejectsQualifiedAliasReferenceBeforeImport = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  assertLeftContains "imports must precede module statements" "E4004" result
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ("src/App/Main.jz", "module App::Main {\nmain = Math::subtract.\nimport Lib::Math as Math.\n}"),
          ("src/Lib/Math.jz", "module Lib::Math {\nsubtract = 2.\n}")
        ]

testAcceptsLocalBindingSharingAliasName :: IO ()
testAcceptsLocalBindingSharingAliasName =
  assertLoadedModules
    "local binding does not shadow qualified alias"
    config
    sourceFiles
    ["App", "Main"]
    expectedModules
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Math as math.
            math = 0.
            main = math::subtract.
            }
            """
          ),
          ( "src/Lib/Math.jz",
            """
            module Lib::Math {
            add = 1.
            subtract = 2.
            }
            """
          )
        ]
    expectedModules =
      [ ["Lib", "Math"],
        ["App", "Main"]
      ]

testAcceptsQualifiedAliasImportReference :: IO ()
testAcceptsQualifiedAliasImportReference =
  assertLoadedModules
    "qualified alias import reference resolves"
    config
    sourceFiles
    ["App", "Main"]
    expectedModules
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Math as Math.
            main = Math::subtract.
            }
            """
          ),
          ( "src/Lib/Math.jz",
            """
            module Lib::Math {
            add = 1.
            subtract = 2.
            }
            """
          )
        ]
    expectedModules =
      [ ["Lib", "Math"],
        ["App", "Main"]
      ]

testAcceptsQualifiedAliasDataConstructorReference :: IO ()
testAcceptsQualifiedAliasDataConstructorReference =
  assertLoadedModules
    "qualified alias data constructor reference resolves"
    config
    sourceFiles
    ["App", "Main"]
    expectedModules
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Maybe as Maybe.
            main = Maybe::Just 1.
            }
            """
          ),
          ("src/Lib/Maybe.jz", "module Lib::Maybe {\ndata Maybe a = Just a | Nothing.\n}")
        ]
    expectedModules =
      [ ["Lib", "Maybe"],
        ["App", "Main"]
      ]

testReportsUnknownQualifiedAliasReference :: IO ()
testReportsUnknownQualifiedAliasReference = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  assertLeftContains "unknown alias code" "E4013" result
  assertLeftContains "unknown alias text" "Math" result
  assertLeftContains "referenced symbol text" "subtract" result
  assertLeftContains "importer context" "App::Main" result
  assertLeftDiagnosticMetadata
    "unknown alias metadata"
    (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 2 8 2 12))))
    Nothing
    (Just "Math")
    result
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [("src/App/Main.jz", "module App::Main {\nmain = Math::subtract.\n}")]

testReportsStandaloneUnknownQualifiedAliasReference :: IO ()
testReportsStandaloneUnknownQualifiedAliasReference = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  assertLeftContains "standalone unknown alias code" "E4013" result
  assertLeftContains "standalone unknown alias text" "Math" result
  assertLeftContains "standalone referenced symbol text" "subtract" result
  assertLeftContains "standalone importer context" "App::Main" result
  assertLeftDiagnosticMetadata
    "standalone unknown alias metadata"
    (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 2 1 2 5))))
    Nothing
    (Just "Math")
    result
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [("src/App/Main.jz", "module App::Main {\nMath::subtract.\n}")]

testReportsMissingQualifiedAliasExport :: IO ()
testReportsMissingQualifiedAliasExport = do
  result <- buildTestModules config sourceFiles ["App", "Main"]
  assertLeftContains "missing qualified alias code" "E4014" result
  assertLeftContains "missing symbol text" "subtract" result
  assertLeftContains "imported module context" "Lib::Math" result
  assertLeftContains "alias context" "Math" result
  assertLeftContains "importer context" "App::Main" result
  assertLeftDiagnosticMetadata
    "missing qualified alias metadata"
    (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 3 14 3 22))))
    Nothing
    (Just "subtract")
    result
  where
    config = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    sourceFiles =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Math as Math.
            main = Math::subtract.
            }
            """
          ),
          ("src/Lib/Math.jz", "module Lib::Math {\nadd = 1.\n}")
        ]

testResolverConfig :: ModuleResolutionConfig
testResolverConfig =
  ModuleResolutionConfig
    { moduleRoots = ["src"],
      moduleExtension = ".jz"
    }

testAcceptsExplicitClassImportSymbol :: IO ()
testAcceptsExplicitClassImportSymbol = do
  result <- buildTestProgram testResolverConfig lookupSource ["App", "Main"]
  assertRight "explicit class import" result (const (pure ()))
  where
    sources =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Facts (Equatable).
            x : @{Equatable(Int)}: Int.
            x = 1.
            }
            """
          ),
          ( "src/Lib/Facts.jz",
            """
            module Lib::Facts {
            class Equatable(a) { }.
            impl Equatable(Int) { }.
            }
            """
          )
        ]
    lookupSource path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)

testAcceptsTypeOnlyImportSymbol :: IO ()
testAcceptsTypeOnlyImportSymbol = do
  result <- buildTestProgram testResolverConfig lookupSource ["App", "Main"]
  assertRight "type-only import" result (const (pure ()))
  where
    sources =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Types (Optional).
            x = 1.
            }
            """
          ),
          ("src/Lib/Types.jz", "module Lib::Types {\ndata Optional a = Some a | None.\n}")
        ]
    lookupSource path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)

testReportsClassImportCollision :: IO ()
testReportsClassImportCollision = do
  result <- buildTestProgram testResolverConfig lookupSource ["App", "Main"]
  assertLeftDiagnosticCodeAndContains
    "class import collision"
    "E4008"
    "import binding collision for symbol 'Equatable'"
    result
  where
    sources =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import A::Facts.
            import B::Facts.
            x = 1.
            }
            """
          ),
          ("src/A/Facts.jz", "module A::Facts {\nclass Equatable(a) { }.\n}"),
          ("src/B/Facts.jz", "module B::Facts {\nclass Equatable(a) { }.\n}")
        ]
    lookupSource path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)

testReportsTypeImportCollision :: IO ()
testReportsTypeImportCollision = do
  result <- buildTestProgram testResolverConfig lookupSource ["App", "Main"]
  assertLeftDiagnosticCodeAndContains
    "type import collision"
    "E4008"
    "import type collision for 'Box'"
    result
  where
    sources =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import A::Types.
            import B::Types.
            result : Box(Int).
            result = ABox 1.
            }
            """
          ),
          ("src/A/Types.jz", "module A::Types {\ndata Box a = ABox a.\n}"),
          ("src/B/Types.jz", "module B::Types {\ndata Box a = BBox a.\n}")
        ]
    lookupSource path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)

testKeepsRepeatedClassImportsIdempotent :: IO ()
testKeepsRepeatedClassImportsIdempotent = do
  result <- buildTestProgram testResolverConfig lookupSource ["App", "Main"]
  assertRight "repeated class import" result (const (pure ()))
  where
    sources =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Facts.
            import Lib::Facts.
            x : @{Equatable(Int)}: Int.
            x = 1.
            }
            """
          ),
          ( "src/Lib/Facts.jz",
            """
            module Lib::Facts {
            class Equatable(a) { }.
            impl Equatable(Int) { }.
            }
            """
          )
        ]
    lookupSource path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)

assertLeftDiagnosticMetadata ::
  (Show a) =>
  Text ->
  Maybe SourceSpan ->
  Maybe SourceSpan ->
  Maybe Text ->
  Either Diagnostic a ->
  IO ()
assertLeftDiagnosticMetadata label expectedPrimary expectedRelated expectedSubject value =
  case value of
    Left diagnostic -> do
      assertEqual (label <> " primary span") expectedPrimary (diagnosticPrimarySpan diagnostic)
      assertEqual (label <> " related span") expectedRelated (firstSecondarySpan diagnostic)
      assertEqual (label <> " subject") expectedSubject (diagnosticSubject diagnostic)
    Right ok ->
      failTest (label <> ": expected Left, got Right " <> Text.pack (show ok))

assertLeftDiagnosticNotContains ::
  (Show a) =>
  Text ->
  Text ->
  Either Diagnostic a ->
  IO ()
assertLeftDiagnosticNotContains label needle value =
  case value of
    Left diagnostic ->
      let rendered = renderDiagnostic diagnostic
       in if needle `Text.isInfixOf` rendered
            then failTest (label <> ": expected not to find '" <> needle <> "' in '" <> rendered <> "'")
            else pure ()
    Right ok ->
      failTest (label <> ": expected Left, got Right " <> Text.pack (show ok))

testFacadeConstructorViews :: IO ()
testFacadeConstructorViews =
  mapM_
    check
    [ ("import Lib::Original. import Lib::Narrow.", "type Choice(..)", ["C1", "C2"]),
      ("import Lib::Narrow. import Lib::Original.", "type Choice(..)", ["C1", "C2"]),
      ("import Lib::Narrow. import Lib::Other.", "type Choice(..)", ["C1", "C2"]),
      ("import Lib::Other. import Lib::Narrow.", "type Choice(..)", ["C1", "C2"]),
      ("import Lib::Narrow. import Lib::Other. import Lib::Narrow.", "type Choice(C2)", ["C2"]),
      ("import Lib::Original. import Lib::Narrow as B.", "type B::Choice(..)", ["C1"])
    ]
  where
    check (imports, selector, constructors) = do
      let sources =
            Map.fromList
              [ ("src/Lib/Original.jz", "module Lib::Original (type Choice(..)) { data Choice = C1 | C2. }"),
                ("src/Lib/Narrow.jz", "module Lib::Narrow (type A::Choice(C1)) { import Lib::Original as A. }"),
                ("src/Lib/Other.jz", "module Lib::Other (type A::Choice(C2)) { import Lib::Original as A. }"),
                ("src/App/Main.jz", "module App::Main (" <> selector <> ") { " <> imports <> " }")
              ]
      let original = inspectResolved sources [] "Lib::Original"
          narrow = inspectResolved sources [original] "Lib::Narrow"
          other = inspectResolved sources [original] "Lib::Other"
          entry = inspectResolved sources [original, narrow, other] "App::Main"
      result <- buildTestModules testResolverConfig sources ["App", "Main"]
      assertRight "facade view compilation" result (const (pure ()))
      assertEqual
        "visible constructor subset"
        (Set.fromList (ModuleExport TypeNamespace "Choice" : map (ModuleExport ConstructorNamespace) constructors))
        (exportInventoryEntries ((Resolved.resolvedModuleNames entry)))

testFacadeConflictLocations :: IO ()
testFacadeConflictLocations = do
  let sources =
        Map.fromList
          [ ("src/Lib/Left.jz", "module Lib::Left {\nanswer = 1.\n}"),
            ("src/Lib/Right.jz", "module Lib::Right {\nanswer = 2.\n}"),
            ("src/App/Main.jz", "module App::Main (\nvalue Left::answer,\nvalue Right::answer\n) { import Lib::Left as Left. import Lib::Right as Right. }")
          ]
  result <- buildTestProgram testResolverConfig (\path -> pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)) ["App", "Main"]
  assertLeftDiagnosticCodeAndContains "conflicting facade exports" "E4015" "conflicting module export" result
  assertLeftDiagnosticMetadata
    "selector conflict locations"
    (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 3 7 3 20))))
    (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 2 7 2 19))))
    (Just "Right::answer")
    result

testImportValidationOrder :: IO ()
testImportValidationOrder = do
  let sources =
        Map.fromList
          [ ("src/Lib/Base.jz", "module Lib::Base { x = 1. }"),
            ("src/App/Main.jz", "module App::Main { import Lib::Base (missing). import Lib::Base as B. import Lib::Base as B. }")
          ]
  result <- buildTestModules (ModuleResolutionConfig ["src"] ".jz") sources ["App", "Main"]
  assertLeftDiagnosticCodeAndContains "first invalid import" "E4007" "missing" result

testClassMethodExportConflict :: IO ()
testClassMethodExportConflict = do
  let sources =
        Map.fromList
          [ ("src/Lib/Base.jz", "module Lib::Base (class C) { class C(a) { method : a -> Int. }. }"),
            ("src/App/Main.jz", "module App::Main (class C, value method) { import Lib::Base. method = \\(x) -> 9. }")
          ]
  result <- buildTestModules (ModuleResolutionConfig ["src"] ".jz") sources ["App", "Main"]
  assertLeftDiagnosticCodeAndContains "class original method conflict" "E4015" "conflicting module export 'method'" result

testDiscoveryDependencyOrder :: IO ()
testDiscoveryDependencyOrder = do
  let config = ModuleResolutionConfig ["src"] ".jz"
      malformed = Map.singleton "src/App/Main.jz" "module App::Main { import Lib::Missing. broken = . }"
  failure <- buildTestModules config malformed ["App", "Main"]
  assertLeftDiagnosticCodeAndContains "body parse precedes dependencies" "E4004" "module parse error" failure
  counts <- newIORef Map.empty
  requested <- newIORef []
  let sources =
        Map.fromList
          [ ("src/App/Main.jz", "module App::Main { import Lib::Base. import Lib::API. answer. }"),
            ("src/Lib/API.jz", "module Lib::API (answer) { import Lib::Base. }"),
            ("src/Lib/Base.jz", "module Lib::Base {\nanswer = 42.\n}")
          ]
      load path = do
        modifyIORef' requested (<> [path])
        modifyIORef' counts (Map.insertWith (+) path (1 :: Int))
        pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)
  result <- buildTestProgram config load ["App", "Main"]
  assertRight "diamond resolved" result (const (pure ()))
  assertEqual
    "structural DFS loads shared dependencies once"
    ["src/App/Main.jz", "src/Lib/API.jz", "src/Lib/Base.jz"]
    =<< readIORef requested
  actual <- readIORef counts
  assertEqual "one source lookup per module" (Map.map (const 1) sources) actual

testFacadeCycle :: IO ()
testFacadeCycle = do
  let sources =
        Map.fromList
          [ ("src/A.jz", "module A (value B::answer) { import B as B. }"),
            ("src/B.jz", "module B (value A::answer) { import A as A. }")
          ]
  result <- buildTestModules testResolverConfig sources ["A"]
  assertLeftDiagnosticCodeAndContains "facade cycle" "E4003" "A -> B -> A" result

testFacadeSelectorVisibility :: IO ()
testFacadeSelectorVisibility =
  mapM_
    check
    [ ("type A::answer", "A::answer", (qualifySourceSpan "src/App/Main.jz" (rangeSpan 3 6 3 15))),
      ("value A::private", "A::private", (qualifySourceSpan "src/App/Main.jz" (rangeSpan 3 7 3 17))),
      ("type A::T(Hidden)", "Hidden", (qualifySourceSpan "src/App/Main.jz" (rangeSpan 3 11 3 17)))
    ]
  where
    check (selector, subject, spanValue) = do
      let sources =
            Map.fromList
              [ ("src/Lib/Base.jz", "module Lib::Base (value answer, type T) { answer = 1. private = 2. data T = Hidden. }"),
                ("src/App/Main.jz", "module App::Main (\nvalue A::answer,\n" <> selector <> "\n) { import Lib::Base as A. }")
              ]
      result <- buildTestModules testResolverConfig sources ["App", "Main"]
      assertLeftDiagnosticCodeAndContains "private or wrong-namespace selector" "E4015" subject result
      assertLeftDiagnosticMetadata "invalid selector location" (Just spanValue) Nothing (Just subject) result

-- Type-name lookup is deferred to elaboration; test its location independently
-- of term-resolution errors, whose relative diagnostic order is not a contract.
testQualifiedTypeError :: IO ()
testQualifiedTypeError = do
  result <- buildTestModules testResolverConfig sources ["App", "Main"]
  assertLeftContains "qualified type reference" "E4013" result
  assertLeftDiagnosticMetadata
    "qualified type reference"
    (Just ((qualifySourceSpan "src/App/Main.jz" (rangeSpan 2 10 2 11))))
    Nothing
    (Just "A")
    result
  where
    sources = Map.singleton "src/App/Main.jz" "module App::Main {\nsample : A::Missing. sample = 1.\n}"
