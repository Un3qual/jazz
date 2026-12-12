{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

module Main (main) where

import Control.DeepSeq (force)
import Control.Exception (evaluate, try)
import Control.Monad (forM_, void, (<=<))
import Control.Monad.Trans.State.Strict (State, evalState, execState)
import Data.IORef
  ( IORef,
    modifyIORef',
    newIORef,
    readIORef,
  )
import qualified Data.IntMap.Strict as IntMap
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Void (Void)
import Jazz.Compiler.AST
  ( BindingGroup (..),
    Block (..),
    Expr (..),
    FrontendPhase (Resolved),
    Literal (..),
    MatchRow (..),
    NodeId (..),
    ResolvedBinding (..),
    ResolvedScope (scopeGroups),
    ScopeAction (..),
    expressionNode,
  )
import Jazz.Compiler.CheckedSyntax
import qualified Jazz.Compiler.Checking as Inference
import Jazz.Compiler.Checking.Result (CheckResult (..), checkDiagnostics)
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    SourceSpan (..),
    diagnosticCode,
    diagnosticPrimarySpan,
    diagnosticSubject,
    diagnosticSummary,
    isErrorDiagnostic,
  )
import Jazz.Compiler.Diagnostics.Catalog (diagnosticCodeText)
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Diagnostics.Warnings (defaultWarningSettings, resolveWarningSettings)
import Jazz.Compiler.Driver
  ( CompileResult,
    CompilerOptions (..),
    PreludeSource (..),
    RunExecution (..),
    RunResult,
    buildModuleProgram,
    buildSourceProgram,
    compileDiagnostics,
    compileErrors,
    compileModuleGraph,
    compileWarnings,
    defaultCompilerOptions,
    runCompileErrors,
    runExecution,
    runExitStatus,
    runModuleGraph,
    runOutput,
    runRuntimeErrors,
    runRuntimeValue,
    runSource,
  )
import Jazz.Compiler.Identity (BinderId (..), CapabilityId (..), Declaration (..), ResolvedBinder (..), ResolvedReference (..), binderIdentity, selectedReference)
import Jazz.Compiler.Invariant (CompilerInvariantViolation, invariantFailure)
import Jazz.Compiler.Lowering
import Jazz.Compiler.ModuleInspection (CompiledModule (..), compileResolvedModule)
import Jazz.Compiler.Modules.Compiler
  ( BuildResult (..),
    CompiledProgram,
    buildDiagnostics,
  )
import Jazz.Compiler.Modules.Exports
  ( ModuleExport (..),
    exportInventoryEntries,
    exportTable,
    exportTargets,
  )
import Jazz.Compiler.Modules.Identity
  ( ModulePath,
    SourceUnitOwner (..),
    mkModulePath,
    mkSourceFile,
    moduleIdentity,
    preludeModulePath,
    standaloneModulePath,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Modules.ImportScope (dependencyImportInterface)
import Jazz.Compiler.Modules.Interface
  ( ModuleEntry (..),
    ModuleInterface,
    emptyCompileInputs,
    interfaceEnvironment,
    interfaceNames,
    moduleEntryName,
  )
import Jazz.Compiler.Modules.Resolved
  ( ResolvedModule,
    ResolvedPrelude (..),
    preludeNames,
    resolvedModuleImportScope,
    resolvedModuleNames,
    resolvedModuleOwner,
    resolvedModulePath,
    resolvedModuleScope,
  )
import Jazz.Compiler.Modules.Resolver (ModuleResolutionConfig (..), resolveModule, resolveStandaloneModule)
import Jazz.Compiler.Modules.Runtime
  ( compiledExecutable,
    evaluateCompiledProgram,
  )
import Jazz.Compiler.Name
  ( NameNamespace (CapabilityNamespace, ConstructorNamespace, TypeNamespace, ValueNamespace),
    identifierText,
    mkIdentifier,
    resolvedAmbientName,
    resolvedImportedName,
    resolvedLocalName,
    resolvedNameMemberText,
  )
import Jazz.Compiler.NominalFixtures (nominalSnapshot)
import Jazz.Compiler.Prelude (preparePrelude)
import Jazz.Compiler.Runtime
  ( RuntimeValue,
    renderRuntimeValue,
  )
import qualified Jazz.Compiler.Runtime.Executable as Code
import Jazz.Compiler.Runtime.Host
  ( RuntimeHost (..),
    disabledRuntimeHost,
    productionRuntimeHost,
  )
import Jazz.Compiler.Runtime.Outcome (RuntimeOutcome (..))
import Jazz.Compiler.SemanticDeclarations
  ( ClassDefinition (classMethods),
    ClassMethodType (..),
    ConstructorDefinition (..),
    DeclarationEnvironment (..),
    NominalType,
    SchemeBinder (..),
    SchemeConstraint (..),
    SchemeVariable (..),
    ScopeCapabilityFacts (scopeClassFacts),
    SemanticBinding (..),
    SemanticScheme (..),
    linkNominalGroup,
    monomorphicScheme,
    nominalBinders,
    nominalConstructors,
  )
import Jazz.Compiler.SemanticFacts (SemanticFactInvariantFailure (..))
import Jazz.Compiler.SourceRead (SourceRead (..))
import Jazz.Compiler.SourceUnit (SourceInput (..), prepareSource)
import Jazz.Compiler.TypeInference.ModuleBindings (closeModuleBinding)
import Jazz.Compiler.TypeInference.State
  ( SolverState (..),
    initialSolverState,
  )
import Jazz.Compiler.TypeRepresentation
  ( Kind (TypeKind),
    NumericType (NumericInt64),
    SemanticType (..),
  )
import Jazz.TestCore
  ( SourceEntry (..),
    moduleReferences,
    resolveModuleFixture,
    sourceEntries,
  )
import Jazz.TestHarness
  ( NamedTest,
    assertContains,
    assertEqual,
    assertSingleDiagnosticCode,
    noPreludeOptions,
    runTestSuite,
    testModulePath,
  )
import System.Mem (performGC)
import System.Mem.Weak (Weak, deRefWeak, mkWeakPtr)

main :: IO ()
main = runTestSuite "ModulePipelineContract" tests

tests :: [NamedTest]
tests =
  ("imports become visible at their source position in every namespace", testImportSourceOrder)
    : [ ("resolution rejects unknown terms and strict initialization cycles", testResolutionOwnsSourceErrors),
        ("imported marked occurrences use their instantiated type", testImportedMarkedOccurrences),
        ("public exports root their private dependencies for unused warnings", testExportWarningRoots),
        ("graph consumers root explicit Prelude bindings before promotion", testGraphPreludeUses),
        ("rejected ambient Prelude prevents unnecessary source loading", testRejectedPreludeStopsLoading),
        ("module diagnostics preserve independent failures and block dependent diagnostics", testModuleFailureDiagnostics),
        ("forward initialization is cached without reordering explicit effects", testForwardInitializationEffects),
        ("recursive binding members preserve interleaved source effects", testInterleavedRecursiveEffects),
        ("initializer actions discard their resolved binding bodies", testInitializerSourceOwnership),
        ("structural dependency order preserves demand and definition environments", testStructuralDependencyEffects),
        ("facades preserve binding and abstract nominal definitions", testFacadeIdentity),
        ("valid renames and import paths preserve evidence and nominal values", testIntegrationTransformations),
        ("standalone source and prelude keep separate graph identities", testStandaloneProgramOwnership),
        ("standalone prelude expressions retain effects without replacing the entry result", testStandalonePreludeExecution),
        ("ordinary Prelude entries do not execute ambient expressions", testPreludeEntryExecution),
        ("single-module analysis consumes complete imported interfaces", testSingleModuleAnalysis),
        ("exported scheme parameters are independent of private solver allocation", testExportedSchemeParameterIdentity),
        ("module publication rejects free inference variables", testUnclosedExportScheme),
        ("raw header rejections release rendered nominal payloads", testHeaderRejectionOwnership),
        ("imported constructor aliases remain polymorphic", testImportedPolymorphicAliases),
        ("nominal types retain identity across their module boundary", testNominalTypeIdentity),
        ("nominal mismatch diagnostics distinguish local and imported names", testNominalTypeDiagnosticNames),
        ("runtime consumes analyzed declarations after source types are erased", testRuntimeUsesAnalyzedDeclarations),
        ("analyzed operators use ordinary calls and checked types", testAnalyzedOperatorFunctions),
        ("checked subtrees own their facts before finalization", testCheckedSubtreeOwnership),
        ("successful inference attaches complete analyzed facts", testAnalyzedProgramFactsAreComplete),
        ("checked method schemes identify used and unused class parameters", testCheckedMethodParameterIdentity),
        ("dependency expressions are checked but not executed", testDependencyExpressionContract),
        ("analyzed interfaces expose only declared exports", testAnalyzedInterfacesExposeOnlyDeclaredExports),
        ("declared module exports execute", testDeclaredExportsExecute),
        ("analyzed modules retain private interfaces with public inventories", testAnalyzedModulePublishesOnlyPublicDeclarations),
        ("explicit value exports keep private captures", testExplicitExportsKeepPrivateCaptures),
        ("public class methods execute with private support", testPublicClassMethodsExecute),
        ("module export identities distinguish shadowed values and constructors", testModuleExportIdentityPreservesNamespaces),
        ("namespace-selected exported value executes", testNamespaceSelectedValueExecutes),
        ("namespace-selected exported constructor executes", testNamespaceSelectedConstructorExecutes),
        ("grouped exports select callable constructors", testGroupedConstructorSelectionExecutes),
        ("analyzed generic constructor fields remain module-stable", testAnalyzedGenericConstructorFieldsRemainModuleStable),
        ("analyzed dependency terminal expressions are skipped", testAnalyzedDependencyTerminalExpressionIsSkipped),
        ("host-free and host-capable module paths preserve observable results", testModuleRuntimePathParity),
        ("scope storage preserves the recursive group definition site", testScopeStorageDefinitionSites),
        ("deferred cells memoize within each closure invocation", testScopeStorageInvocationIdentity),
        ("run result projections distinguish all execution states", testRunResultProjectionInvariants),
        ("module graph execution carries one host through dependency exports", testModuleGraphInjectsRuntimeHost),
        ("alias imports stay qualified", testAliasIsolationContract),
        ("transitive imports do not leak", testTransitiveVisibilityContract),
        ("module diagnostics retain source paths", testSourcePathContract),
        ("lexical binders shadow imported and builtin names", testLexicalBindersShadowImportedAndBuiltinNames),
        ("explicit instantiations retain lexical binder identities through shadowing", testExplicitInstantiationBinderShadowing),
        ("explicit operator instantiations retain their binder identity", testExplicitOperatorInstantiationBinder),
        ("builtin aliases retain compact execution facts", testBuiltinAliasStatementScheme),
        ("signed builtin aliases retain their authored schemes", testSignedBuiltinAliasStatementScheme)
      ]

testRejectedPreludeStopsLoading :: IO ()
testRejectedPreludeStopsLoading = do
  loaded <- newIORef []
  result <-
    compileModuleGraph
      ( noPreludeOptions
          { compilerPrelude =
              PreludeExplicit
                (mkSourceFile "invalid-prelude.jz")
                "answer : Bool. answer = 1."
          }
      )
      resolverConfig
      (testModulePath "App::Main")
      (\path -> modifyIORef' loaded (<> [path]) >> pure (SourceLoaded "module App::Main { 42. }"))
  assertEqual "Prelude rejection" 1 (length (compileErrors result))
  assertEqual "consumer sources are not loaded" [] =<< readIORef loaded

-- Resolve real modules once, then check the entry from the public dependency
-- interface alone. This covers nominal data, explicit binder instantiation and
-- selected implementation evidence without giving the operation a program graph.
testStandaloneProgramOwnership :: IO ()
testStandaloneProgramOwnership = do
  let source = "saved = make. saved."
      selectedPrelude = PreludeExplicit (mkSourceFile "<explicit-prelude>") "data Token = Token. make = Token."
  prepared <- either (fail . show) pure (preparePrelude selectedPrelude)
  unit <- either (fail . show) pure (prepareSource (StandaloneInput SourceIdentity.standaloneSourceFile) source)
  entry <- either (fail . show) pure (resolveStandaloneModule (preludeNames prepared) unit)
  assertEqual "standalone root owner" (StandaloneSourceUnit standaloneModulePath) (resolvedModuleOwner entry)
  case prepared of
    ResolvedPrelude False prelude -> do
      assertEqual "prelude root owner" (PreludeSourceUnit preludeModulePath) (resolvedModuleOwner prelude)
      let definitions =
            [binder | SourceBinding (ResolvedBinding _ binder _ _) <- sourceEntries (resolvedModuleScope prelude)]
      case (definitions, sourceEntries (resolvedModuleScope entry)) of
        ([definition], SourceBinding (ResolvedBinding _ _ _ (EVar _ use)) : _) ->
          assertEqual "source selects the prelude declaration" (Just (declarationReference (binderDeclaration definition))) (Just (selectedReference use))
        _ -> fail "unexpected standalone identity fixture shape"
    _ -> fail "expected an explicit prelude artifact"
  result <- buildSourceProgram SourceIdentity.standaloneSourceFile defaultWarningSettings selectedPrelude source
  case result of
    BuildRejected diagnostics -> fail (show diagnostics)
    BuildSucceeded checked -> do
      assertEqual "standalone diagnostics" [] (buildDiagnostics result)
      runtime <- executeFixtureProgram checked
      assertEqual "standalone program result" (Just "Token") (renderRuntimeValue <$> runtime)

testStandalonePreludeExecution :: IO ()
testStandalonePreludeExecution = do
  calls <- newIORef []
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") "__kernel_writeStdoutRaw! \"prelude\"."})
      (recordingHost calls)
      "__kernel_writeStdoutRaw! \"source\". 7."
  assertEqual "prelude/source compilation" [] (runCompileErrors result)
  assertEqual "prelude/source execution" [] (runRuntimeErrors result)
  assertEqual "prelude then source effects" ["prelude", "source"] =<< readIORef calls
  assertEqual "source terminal value" (Just "7") (runOutput result)
  emptyResult <- runSource SourceIdentity.standaloneSourceFile (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") "42."}) disabledRuntimeHost ""
  assertEqual "empty source has no terminal value" Nothing (runOutput emptyResult)
  mapM_
    ( \source -> do
        declarationResult <- runSource SourceIdentity.standaloneSourceFile (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") "42."}) disabledRuntimeHost source
        assertEqual "declaration compilation" [] (runCompileErrors declarationResult)
        assertEqual "declaration execution" [] (runRuntimeErrors declarationResult)
        assertEqual "source declaration clears prelude terminal value" Nothing (runOutput declarationResult)
    )
    ["item = 1.", "data Marker = Marker."]

testPreludeEntryExecution :: IO ()
testPreludeEntryExecution = do
  calls <- newIORef []
  let sources =
        Map.singleton
          "src/Prelude.jz"
          "module Prelude { __kernel_writeStdoutRaw! \"entry\". 7. }"
  result <-
    runModuleGraph
      (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") "__kernel_writeStdoutRaw! \"ambient\"."})
      (recordingHost calls)
      (ModuleResolutionConfig ["src"] ".jz")
      preludeModulePath
      (pure . maybe SourceMissing SourceLoaded . (`Map.lookup` sources))
  assertEqual "Prelude entry compilation" [] (runCompileErrors result)
  assertEqual "Prelude entry execution" [] (runRuntimeErrors result)
  assertEqual "only the actual entry executes" ["entry"] =<< readIORef calls
  assertEqual "entry terminal value" (Just "7") (runOutput result)

testSingleModuleAnalysis :: IO ()
testSingleModuleAnalysis = do
  checkedArtifact <- buildFixtureProgram sources
  let (factsUnit, entryUnit) =
        evalState
          ( do
              hidden <- inspectModule sources [] "Lib::Hidden"
              facts <- inspectModule sources [hidden] "Lib::Facts"
              entry <- inspectModule sources [facts] "App::Main"
              pure (facts, entry)
          )
          initialLoweringState
      factsInterface = compiledModuleInterface (snd factsUnit)
  assertEqual
    "dependency interface excludes private and transitive values"
    (Set.fromList [ModuleExport ValueNamespace "equals", ModuleExport ValueNamespace "identity", ModuleExport ConstructorNamespace "Box"])
    (Map.keysSet (publicBindings factsInterface))
  assertEqual
    "unreachable private type metadata remains module-owned"
    (Set.singleton (resolvedImportedName (nominalModulePath ("Lib" :| ["Facts"])) TypeNamespace (mkIdentifier "Box")))
    (Map.keysSet (nominalSnapshot [constructorOwner definition | (_, ConstructorTypeBinding definition) <- Map.elems (publicBindings factsInterface)]))
  assertEqual
    "single-module interface publishes the declared result"
    (Set.singleton (ModuleExport ValueNamespace "result"))
    (Map.keysSet (publicBindings (compiledModuleInterface (snd entryUnit))))
  runtime <- executeFixtureProgram checkedArtifact
  assertEqual "aliased and selective imports retain every view" (Just "1") (renderRuntimeValue <$> runtime)
  let failingSource = "module App::Main { 1 True. }"
  failingEntry <-
    either (fail . show) pure $
      resolveModuleFixture (moduleIdentity (testModulePath "App::Main") (mkSourceFile "src/App/Main.jz")) [] failingSource
  programDiagnostics <- compileErrors <$> compileGraph (Map.singleton "src/App/Main.jz" failingSource)
  failedInference <- evaluate $ evalState (compileResolvedModule mempty failingEntry) initialLoweringState
  case failedInference of
    CheckRejected _ -> pure ()
    CheckComplete {} -> fail "rejected module published an artifact"
  assertEqual "single-module diagnostics match real compilation" programDiagnostics (checkDiagnostics failedInference)
  where
    sources =
      Map.fromList
        [ ("src/App/Main.jz", "module App::Main (result) { import Lib::Facts as Facts. import Lib::Facts (Box). result = Facts::identity @(Int) (case Facts::Box 1 of { | Box item -> if Facts::Equatable::equals item 1 then item else 0. }). result. }"),
          ("src/Lib/Facts.jz", "module Lib::Facts (identity, type Box(Box), Equatable) { import Lib::Hidden. privateHelper = \\(item) -> item. identity : a -> a. identity = \\(item) -> privateHelper item. data Box a = Box a. data Unused = Unused. class Equatable(a) { equals : a -> a -> Bool. }. impl Equatable(Int) { equals = \\(left, right) -> __kernel_equalsInt64 left (__kernel_addInt64 right hiddenZero). }. }"),
          ("src/Lib/Hidden.jz", "module Lib::Hidden { hiddenZero = 0. }")
        ]

testExportedSchemeParameterIdentity :: IO ()
testExportedSchemeParameterIdentity = do
  direct <- exportedPick ""
  shifted <- exportedPick "private = \\(item) -> item. "
  assertEqual "closed exported scheme is stable across private allocations" direct shifted
  where
    exportedPick prefix = do
      let sources = (Map.singleton "src/App/Main.jz" ("module App::Main { " <> prefix <> "pick : a -> b -> a. pick = \\(left, right) -> left. }"))
          interface = inspectInterface sources "App::Main"
      case Map.lookup (ModuleExport ValueNamespace "pick") (publicBindings interface) of
        Just (_, SchemeTypeBinding scheme) ->
          pure scheme {schemeBinders = [binder {schemeBinderSpan = Nothing} | binder <- schemeBinders scheme]}
        _ -> fail "missing exported pick scheme"

testHeaderRejectionOwnership :: IO ()
testHeaderRejectionOwnership = forM_ [False, True] $ \keep -> do
  (reports, retained, weak) <- makeRejectionRoot keep 512
  performGC
  performGC
  collected <- isNothing <$> deRefWeak weak
  assertEqual "only the explicit retention control keeps the nominal" (not keep) collected
  void (evaluate (force reports))
  assertEqual "the retained diagnostic is still usable" 1 (length reports)
  case retained of
    Nothing -> pure ()
    Just nominal -> void (evaluate (length (nominalConstructors nominal)))

makeRejectionRoot :: Bool -> Int -> IO ([Diagnostic], Maybe NominalType, Weak NominalType)
makeRejectionRoot keep width = do
  let name = resolvedAmbientName TypeNamespace "Discarded"
      constructor = resolvedAmbientName ConstructorNamespace "Discarded"
  discarded <- case linkNominalGroup Map.empty [(name, [], [(Declaration (LexicalReference (BinderId (PreludeSourceUnit preludeModulePath, NodeId 1))) constructor, replicate width SemanticBool)])] of
    [nominal] -> evaluate nominal
    _ -> fail "expected one nominal fixture"
  weak <- mkWeakPtr discarded Nothing
  let imported = mempty {declarationDataTypes = Map.singleton name discarded}
      ambient = (exportTable (Map.singleton (ModuleExport TypeNamespace "Discarded") (ModuleNominal name)))
      source =
        "class Root(a) { root : a -> a. }. "
          <> "class @{Root(a)}: Child(a) { child : a -> a. }. "
          <> "impl Child(Discarded) { child = \\(item) -> item. }. 1."
  unit <- either (fail . show) pure (prepareSource (StandaloneInput SourceIdentity.standaloneSourceFile) source)
  resolved <- either (fail . show) pure (resolveStandaloneModule ambient unit)
  reports <- case Inference.checkResolvedModule (emptyCompileInputs defaultWarningSettings) False imported resolved of
    CheckRejected diagnostics -> evaluate diagnostics
    CheckComplete {} -> fail "accepted a missing superclass implementation"
  retained <- evaluate (if keep then Just discarded else Nothing)
  pure (reports, retained, weak)
{-# NOINLINE makeRejectionRoot #-}

testUnclosedExportScheme :: IO ()
testUnclosedExportScheme = do
  mapM_
    ( \scheme ->
        assertEqual
          "an unresolved variable cannot cross a module boundary"
          (Left (UnclosedExportScheme reference))
          (closeModuleBinding initialSolverState reference (SchemeTypeBinding scheme))
    )
    [ monomorphicScheme (SemanticVariable 0),
      monomorphicScheme (SemanticTuple [SemanticBool, SemanticVariable 0]),
      SemanticScheme [] [TypeSchemeConstraint capability (SemanticList (SemanticVariable (FreeVariable 0)))] SemanticBool
    ]
  let binders = [SchemeBinder 0 TypeKind Nothing]
      scheme =
        SemanticScheme
          binders
          []
          (SemanticFunction (SemanticVariable (BoundVariable 0)) (SemanticVariable (FreeVariable 0)))
      closed =
        SemanticScheme
          binders
          []
          (SemanticFunction (SemanticVariable (BoundVariable 0)) (SemanticTuple [SemanticBool, SemanticText]))
      solved =
        initialSolverState
          { solverSubstitution = IntMap.fromList [(0, SemanticVariable 1), (1, SemanticTuple [SemanticBool, SemanticText])]
          }
  assertEqual
    "closing linked compound captures preserves an overlapping bound identity"
    (Right (SchemeTypeBinding closed))
    (closeModuleBinding solved reference (SchemeTypeBinding scheme))
  where
    reference = LexicalReference (BinderId (StandaloneSourceUnit standaloneModulePath, NodeId 0))
    capability = CapabilityId (resolvedLocalName CapabilityNamespace (mkIdentifier "Promise"))

testImportedPolymorphicAliases :: IO ()
testImportedPolymorphicAliases = do
  checkedArtifact <- buildFixtureProgram sources
  runtime <- executeFixtureProgram checkedArtifact
  assertEqual
    "independent imported alias instantiations"
    (Just "(Box(1), Box(True), Box(2), Wrapped([False]))")
    (renderRuntimeValue <$> runtime)
  where
    sources =
      Map.fromList
        [ ("src/Lib/Box.jz", "module Lib::Box { data Box a = Box a. data Wrapped f a = Wrapped f(a). make = Box. other = make. }"),
          ("src/Lib/Alias.jz", "module Lib::Alias { import Lib::Box. another = other. }"),
          ("src/App/Main.jz", "module App::Main { import Lib::Box. import Lib::Alias. import Lib::Box as B. (make @Int 1, another @Bool True, (Box) @Int 2, B::Wrapped @List [False]). }")
        ]

testNominalTypeIdentity :: IO ()
testNominalTypeIdentity = do
  let sources =
        Map.fromList
          [ ("src/Lib/Box.jz", "module Lib::Box { data Box = Box. boxed = Box. }"),
            ("src/App/Main.jz", "module App::Main { import Lib::Box. copy = boxed. }")
          ]
      (defining, importing) =
        evalState
          ( do
              box <- inspectModule sources [] "Lib::Box"
              entry <- inspectModule sources [box] "App::Main"
              pure (compiledModuleInterface (snd box), compiledModuleInterface (snd entry))
          )
          initialLoweringState
      exportedType interface name = snd <$> Map.lookup (ModuleExport ValueNamespace name) (publicBindings interface)
  assertEqual "defining export is present" True $
    Map.member (ModuleExport ValueNamespace "boxed") (publicBindings defining)
  assertEqual "the defining and importing views name the same type" (exportedType defining "boxed") (exportedType importing "copy")

testNominalTypeDiagnosticNames :: IO ()
testNominalTypeDiagnosticNames = do
  result <- compileGraph sources
  assertSingleDiagnosticCode "distinct owners reject the application" "E2006" (compileErrors result)
  assertEqual
    "local and imported types keep their contextual spelling in one diagnostic"
    ["cannot apply function of type Lib::Base::T -> Int64 to argument of type T"]
    (map diagnosticSummary (compileErrors result))
  where
    sources =
      Map.fromList
        [ ( "src/Lib/Base.jz",
            "module Lib::Base { data T = C. take : T -> Int. take = \\(x) -> 3. }"
          ),
          ( "src/App/Main.jz",
            "module App::Main { import Lib::Base as B. data T = C. B::take C. }"
          )
        ]

testAnalyzedOperatorFunctions :: IO ()
testAnalyzedOperatorFunctions = do
  checked <-
    buildFixtureProgram
      (Map.singleton "src/App/Main.jz" "module App::Main { add = __kernel_addInt8. equals = __kernel_equalsInt8. x : Int8. x = 1. x == 2. x + 3. }")
  runtime <- executeFixtureProgram checked
  assertEqual "ordinary checked operator calls" (Just "4") (renderRuntimeValue <$> runtime)

testAnalyzedProgramFactsAreComplete :: IO ()
testAnalyzedProgramFactsAreComplete = do
  let inspected =
        evalState
          ( do
              facts <- inspectModule factCompletenessSources [] "Lib::Facts"
              entry <- inspectModule factCompletenessSources [facts] "App::Main"
              pure [facts, entry]
          )
          initialLoweringState
  forM_ inspected $ \(source, artifact) ->
    assertEqual
      "public nominal/value identities survive emission"
      (fmap moduleEntryName ((resolvedModuleNames source)))
      (fmap moduleEntryName ((interfaceNames (compiledModuleInterface artifact))))
  checked <- buildFixtureProgram factCompletenessSources
  _ <- evaluate (force (compiledExecutable checked))
  runtime <- executeFixtureProgram checked
  assertEqual "complete emitted evidence and links execute" (Just "1") (renderRuntimeValue <$> runtime)
  failing <- compileGraph (Map.singleton "src/App/Main.jz" "module App::Main { 1 True. }")
  assertEqual "rejected compilation has diagnostics" False (null (compileErrors failing))

testCheckedMethodParameterIdentity :: IO ()
testCheckedMethodParameterIdentity = do
  let sources =
        ( Map.singleton
            "src/App/Main.jz"
            "module App::Main { class Probe(a) { nested : [a] -> [a]. constant : Int -> Bool. }. nestedAlias = Probe::nested. 0. }"
        )
      interface = inspectInterface sources "App::Main"
      methods =
        Map.fromList
          [ (identifierText name, (capability, signature))
          | (capability, definition) <- Map.toList (scopeClassFacts ((declarationCapabilities . interfaceEnvironment) interface)),
            (name, signature) <- Map.toList (classMethods definition)
          ]
  case (Map.lookup "nested" methods, Map.lookup "constant" methods) of
    (Just (capability, nested), Just (_, constant)) -> do
      let parameter = SemanticVariable (BoundVariable (classMethodParameter nested))
      assertEqual
        "the published invocation scheme starts with its receiver"
        [TypeSchemeConstraint capability parameter]
        (schemeClassConstraints (classMethodScheme nested))
      assertEqual
        "nested occurrences refer to the explicit class parameter"
        (SemanticFunction (SemanticList parameter) (SemanticList parameter))
        (schemeResultType (classMethodScheme nested))
      assertEqual
        "a method can leave its class parameter unused"
        (SemanticFunction (SemanticNumeric NumericInt64) SemanticBool)
        (schemeResultType (classMethodScheme constant))
    _ -> fail "missing analyzed Probe methods"
  mapM_ (assertMethodBinding interface) ["nested", "constant"]
  case Map.lookup (ModuleExport ValueNamespace "nestedAlias") (publicBindings interface) of
    Just (LexicalReference {}, SchemeTypeBinding scheme) -> do
      assertEqual
        "ordinary method aliases retain independently quantified schemes"
        True
        (not (null (schemeBinders scheme)))
      assertEqual
        "ordinary method aliases retain evidence constraints"
        True
        (not (null (schemeClassConstraints scheme)))
    _ -> fail "missing independently generalized method alias"
  where
    assertMethodBinding interface name =
      case Map.lookup (ModuleExport ValueNamespace name) (publicBindings interface) of
        Just (CapabilityMethodReference capability member, MethodTypeBinding key) ->
          assertEqual "method exports retain their checked declaration identity" (capability, member) key
        _ -> fail "method export copied or lost its checked declaration"

-- Checked syntax releases resolved source; emission also closes span contents.
-- The emission control failed before code was forced outside the lazy State result.
testCheckedSubtreeOwnership :: IO ()
testCheckedSubtreeOwnership = do
  let location = SourceSpan (invariantFailure "unforced source location") 1 Nothing Nothing
      source = CheckedExpr location (CheckedLiteral (LInt 1))
      emit = lowerScope IntMap.empty [] (CheckedScope [] [] (Just source))
  result <- try @CompilerInvariantViolation (evaluate (execState emit initialLoweringState))
  case result of
    Left _ -> pure ()
    Right _ -> fail "module emission advanced with a deferred source location"
  forM_ [True, False] $ \keep -> do
    (tree, retained, weak) <- makeCheckedExpressionRoot keep 512
    performGC
    performGC
    collected <- isNothing <$> deRefWeak weak
    assertEqual "only the explicit control keeps the checked expression's source" (not keep) collected
    assertEqual "checked source location remains usable" 1 (spanLine (checkedLocation tree))
    forM_ retained (evaluate . expressionNode)
  forM_
    [ "(\\(x) -> x) (__kernel_addInt64 1 2).",
      "case (1, [2]) of { | (item, [other]) | (other, [item]) if __kernel_greaterThanInt64 item 0 -> __kernel_addInt64 item other. | _ -> 0. }.",
      "identity : a -> a. identity = \\(item) -> item. first = identity @Int 1. nested = { identity = True. identity. }. (first, nested).",
      "data Box a = Box a. class Equatable(a) { equals : a -> a -> Bool. }. impl Equatable(Int) { equals = __kernel_equalsInt64. }. result = case Box 1 of { | Box item -> Equatable::equals @Int item 1. }. result.",
      "left = \\(item) -> if True then item else right item. right = \\(item) -> left item. after = left 1. (after, right True)."
    ]
    $ \sourceText -> do
      checked <- buildFixtureProgram (Map.singleton "src/App/Main.jz" ("module App::Main { " <> sourceText <> " }"))
      _ <- evaluate (force (compiledExecutable checked))
      _ <- executeFixtureProgram checked
      pure ()

factCompletenessSources :: Map.Map FilePath Text
factCompletenessSources =
  Map.fromList
    [ ( "src/App/Main.jz",
        """
        module App::Main (result) {
        import Lib::Facts.
        result = identity @(Int) (case Box 1 of { | Box item -> if Equatable::equals item 1 then item else 0. }).
        result.
        }
        """
      ),
      ( "src/Lib/Facts.jz",
        """
        module Lib::Facts (identity, countdown, increment, type Box(Box), Equatable) {
        identity : a -> a.
        identity = \\(item) -> item.
        countdown : Int -> Int.
        countdown = \\(number) -> if __kernel_equalsInt64 number 0 then 0 else countdown (__kernel_subtractInt64 number 1).
        increment = \\(number) -> __kernel_addInt64 number 1.
        data Box a = Box a.
        class Equatable(a) { equals : a -> a -> Bool. }.
        impl Equatable(Int) { equals = __kernel_equalsInt64. }.
        }
        """
      )
    ]

testAnalyzedGenericConstructorFieldsRemainModuleStable :: IO ()
testAnalyzedGenericConstructorFieldsRemainModuleStable = do
  checkedArtifact <- buildFixtureProgram sources
  let boxModule = inspectInterface sources "Lib::Box"
  let boxName = resolvedImportedName (nominalModulePath ("Lib" :| ["Box"])) TypeNamespace (mkIdentifier "Box")
  case Map.lookup boxName (declarationDataTypes (interfaceEnvironment boxModule)) of
    Just nominal
      | [_] <- nominalBinders nominal,
        [definition] <- nominalConstructors nominal -> do
          case constructorFields definition of
            [SemanticList (SemanticVariable parameterName)] ->
              assertEqual "stable constructor parameter identity" 0 parameterName
            _ -> fail "unexpected checked Box fields"
          case Map.lookup (ModuleExport ConstructorNamespace "Box") (publicBindings boxModule) of
            Just (_, ConstructorTypeBinding exportedDefinition) ->
              assertEqual "constructor export uses the nominal definition" definition exportedDefinition
            _ -> fail "missing exported Box definition"
    binding ->
      fail ("unexpected checkedArtifact Box constructor metadata: " <> show binding)
  runtime <- executeFixtureProgram checkedArtifact
  assertEqual
    "cross-module structured constructor output"
    (Just "Box([1])")
    (renderRuntimeValue <$> runtime)
  where
    sources =
      Map.fromList
        [ ("src/App/Main.jz", "module App::Main { import Lib::Box. Box [1]. }"),
          ("src/Lib/Box.jz", "module Lib::Box { data Box a = Box [a]. }")
        ]

testRuntimeUsesAnalyzedDeclarations :: IO ()
testRuntimeUsesAnalyzedDeclarations = do
  checked <-
    buildFixtureProgram
      (Map.singleton "src/App/Main.jz" "module App::Main { data Box a = Box a. class Echo(a) { echo : a -> a. }. impl Echo(Int) { echo = \\(item) -> item. }. result = Echo::echo 7. (Box result, result). }")
  runtime <- executeFixtureProgram checked
  assertEqual
    "analyzed declarations evaluate after source payload erasure"
    (Just "(Box(7), 7)")
    (renderRuntimeValue <$> runtime)

testLexicalBindersShadowImportedAndBuiltinNames :: IO ()
testLexicalBindersShadowImportedAndBuiltinNames = do
  checkedArtifact <- buildFixtureProgram sources
  runtime <- executeFixtureProgram checkedArtifact
  assertEqual
    "lexical shadowing output"
    (Just "(1, 2, 3, 4)")
    (renderRuntimeValue <$> runtime)
  where
    sources =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
              import Lib::Value.
              ((\\(x) -> x) 1, case 2 of { | x -> x. }, { x = 3. x. }, (\\(map) -> map) 4).
            }
            """
          ),
          ( "src/Lib/Value.jz",
            """
            module Lib::Value {
              x = 99.
            }
            """
          )
        ]

testExplicitInstantiationBinderShadowing :: IO ()
testExplicitInstantiationBinderShadowing = do
  resolvedModule <-
    either (fail . show) pure $
      resolveModuleFixture (moduleIdentity (testModulePath "App::Main") (mkSourceFile "src/App/Main.jz")) [] ((sources :: Map.Map FilePath Text) Map.! "src/App/Main.jz")
  let identityBinderIds = scopeIdentityBinderIds (resolvedModuleScope resolvedModule)
      instantiations = map snd (moduleReferences resolvedModule)
      instantiatedBinders = [binder | LexicalReference binder <- instantiations, binder `elem` identityBinderIds]
  assertEqual "two lexical identity definitions" 2 (length identityBinderIds)
  assertEqual
    "explicit applications reference their lexical definition-node binders"
    (Set.fromList identityBinderIds)
    (Set.fromList instantiatedBinders)
  where
    sources =
      Map.singleton
        "src/App/Main.jz"
        """
        module App::Main {
          identity = \\(item) -> item.
          outer = identity @Int 1.
          nested = {
            identity = \\(item) -> item.
            identity @Bool True.
          }.
          (outer, nested).
        }
        """

testExplicitOperatorInstantiationBinder :: IO ()
testExplicitOperatorInstantiationBinder = do
  let sources =
        ( Map.singleton
            "src/App/Main.jz"
            """
            module App::Main {
              operator %% tier 2.
              (%%) : a -> a -> a.
              (%%) = \\(left, right) -> left.
              result = (%%) @Int 1 2.
              result.
            }
            """
        )
  resolvedModule <-
    either (fail . show) pure $
      resolveModuleFixture (moduleIdentity (testModulePath "App::Main") (mkSourceFile "src/App/Main.jz")) [] ((sources :: Map.Map FilePath Text) Map.! "src/App/Main.jz")
  let operatorBinders =
        [ binder
        | SourceBinding (ResolvedBinding _ binding _ _) <- sourceEntries (resolvedModuleScope resolvedModule),
          resolvedNameMemberText (declarationName (binderDeclaration binding)) == "%%",
          let binder = binderIdentity binding
        ]
      instantiatedBinders =
        [ binder
        | LexicalReference binder <- map snd (moduleReferences resolvedModule),
          binder `elem` operatorBinders
        ]
  assertEqual "one operator definition binder" 1 (length operatorBinders)
  assertEqual "explicit operator application references its definition binder" (Set.fromList operatorBinders) (Set.fromList instantiatedBinders)

testBuiltinAliasStatementScheme :: IO ()
testBuiltinAliasStatementScheme = do
  checked <- buildFixtureProgram (Map.singleton "src/App/Main.jz" "module App::Main { alias = __kernel_convertInt64ToInt8. alias. }")
  let executable = compiledExecutable checked
      bindings = Code.scopeBindings (Code.executableScope executable)
      ordinary (_, Code.BindingCode _ Code.Ordinary _) = True
      ordinary _ = False
  assertEqual "concrete aliases need no dictionaries" True (all ordinary bindings)

testSignedBuiltinAliasStatementScheme :: IO ()
testSignedBuiltinAliasStatementScheme = do
  checkedArtifact <- buildFixtureProgram (sources "a -> [a] -> [a]" "prepend @Int 1 []")
  runtime <- executeFixtureProgram checkedArtifact
  assertEqual
    "exported generic alias accepts explicit application"
    (Just "[1]")
    (renderRuntimeValue <$> runtime)
  diagnostics <- compileErrors <$> compileGraph (sources "Int -> [Int] -> [Int]" "prepend True []")
  assertSingleDiagnosticCode
    "exported alias enforces its authored signature"
    "E2006"
    (filter isErrorDiagnostic diagnostics)
  where
    sources signature call =
      Map.fromList
        [ ("src/Lib/Prepend.jz", "module Lib::Prepend { prepend : " <> signature <> ". prepend = __kernel_listPrependRaw. }"),
          ("src/App/Main.jz", "module App::Main { import Lib::Prepend. " <> call <> ". }")
        ]

identityDefinitionBinderIds :: Expr 'Resolved -> [BinderId]
identityDefinitionBinderIds expression =
  case expression of
    EFunction _ _ rows -> foldMap armIds rows
    EList _ values -> foldMap identityDefinitionBinderIds values
    ETuple _ values -> foldMap identityDefinitionBinderIds values
    EApply _ function argument -> identityDefinitionBinderIds function <> identityDefinitionBinderIds argument
    ETypeApplication _ function _ _ -> identityDefinitionBinderIds function
    EIf _ condition whenTrue whenFalse -> foldMap identityDefinitionBinderIds [condition, whenTrue, whenFalse]
    ECase _ scrutinee arms -> identityDefinitionBinderIds scrutinee <> foldMap armIds arms
    EBlock _ (ResolvedBlock scope) -> scopeIdentityBinderIds scope
    _ -> []
  where
    armIds (MatchRow _ _ guard body) = foldMap identityDefinitionBinderIds guard <> identityDefinitionBinderIds body

scopeIdentityBinderIds :: ResolvedScope -> [BinderId]
scopeIdentityBinderIds = foldMap statementIds . sourceEntries
  where
    statementIds statement =
      case statement of
        SourceBinding (ResolvedBinding _ binding _ value) ->
          [binderIdentity binding | resolvedNameMemberText (declarationName (binderDeclaration binding)) == "identity"]
            <> identityDefinitionBinderIds value
        SourceExpression value -> identityDefinitionBinderIds value

testDeclaredExportsExecute :: IO ()
testDeclaredExportsExecute = do
  checked <- buildFixtureProgram simpleSources
  assertPublicBindings
    (inspectInterface simpleSources "Lib::Value")
    (Set.singleton (ModuleExport ValueNamespace "answer"))
  runtime <- executeFixtureProgram checked
  assertEqual "imported declared value" (Just "1") (renderRuntimeValue <$> runtime)

testAnalyzedModulePublishesOnlyPublicDeclarations :: IO ()
testAnalyzedModulePublishesOnlyPublicDeclarations = do
  let valueModule = inspectInterface explicitExportSources "Lib::Value"
  assertEqual
    "public analyzed interface"
    (Set.singleton (ModuleExport ValueNamespace "answer"))
    (Map.keysSet (publicBindings valueModule))
  assertEqual
    "public analyzed inventory"
    (Set.singleton (ModuleExport ValueNamespace "answer"))
    ( exportInventoryEntries
        (void ((interfaceNames) valueModule))
    )

testExplicitExportsKeepPrivateCaptures :: IO ()
testExplicitExportsKeepPrivateCaptures = do
  checked <- buildFixtureProgram explicitExportSources
  assertPublicBindings
    (inspectInterface explicitExportSources "Lib::Value")
    (Set.singleton (ModuleExport ValueNamespace "answer"))
  runtime <- executeFixtureProgram checked
  assertEqual
    "exported closure still calls its private helper"
    (Just "42")
    (renderRuntimeValue <$> runtime)

testPublicClassMethodsExecute :: IO ()
testPublicClassMethodsExecute = do
  checked <- buildFixtureProgram explicitCapabilitySources
  assertPublicBindings
    (inspectInterface explicitCapabilitySources "Lib::Facts")
    (Set.singleton (ModuleExport ValueNamespace "equals"))
  runtime <- executeFixtureProgram checked
  assertEqual
    "public method uses private implementation support"
    (Just "True")
    (renderRuntimeValue <$> runtime)

explicitExportSources :: Map.Map FilePath Text
explicitExportSources =
  Map.fromList
    [ ( "src/App/Main.jz",
        """
        module App::Main {
        import Lib::Value (answer).
        answer 41.
        }
        """
      ),
      ( "src/Lib/Value.jz",
        """
        module Lib::Value (answer) {
        helper = \\(x) -> __kernel_addInt64 x 1.
        answer = \\(x) -> helper x.
        }
        """
      )
    ]

explicitCapabilitySources :: Map.Map FilePath Text
explicitCapabilitySources =
  Map.fromList
    [ ( "src/App/Main.jz",
        """
        module App::Main {
        import Lib::Facts (Equatable).
        Equatable::equals 1 1.
        }
        """
      ),
      ( "src/Lib/Facts.jz",
        """
        module Lib::Facts (Equatable) {
        class Equatable(a) {
        equals : a -> a -> Bool.
        }.
        class Hidden(a) {
        secret : a -> Bool.
        }.
        impl Equatable(Int) {
        equals = \\(left, right) -> True.
        }.
        impl Hidden(Int) {
        secret = \\(item) -> False.
        }.
        }
        """
      )
    ]

testModuleExportIdentityPreservesNamespaces :: IO ()
testModuleExportIdentityPreservesNamespaces =
  forM_
    [ "data Maybe a = Just a. Just = 1.",
      "Just = 1. data Maybe a = Just a.",
      "data First = Make. data Second = Make.",
      "answer = 1. class C(a) { answer : a -> a. }.",
      "class C(a) { answer : a -> a. }. answer = 1."
    ]
    $ \declarations -> do
      result <-
        compileGraph
          ( Map.fromList
              [("src/App/Main.jz", "module App::Main {\nimport Lib. 1.\n}"), ("src/Lib.jz", "module Lib { " <> declarations <> " }")]
          )
      assertContains "shared value namespace" "duplicate value declaration" (renderFirstCompileError result)

testNamespaceSelectedValueExecutes :: IO ()
testNamespaceSelectedValueExecutes = do
  checked <- buildFixtureProgram sources
  assertPublicBindings
    (inspectInterface sources "Lib::Maybe")
    (Set.singleton (ModuleExport ValueNamespace "Just"))
  runtime <- executeFixtureProgram checked
  assertEqual
    "namespace-selected value executes"
    (Just "1")
    (renderRuntimeValue <$> runtime)
  where
    sources =
      Map.fromList
        [ ("src/App/Main.jz", "module App::Main { import Lib::Maybe (Just). Just. }"),
          ("src/Lib/Maybe.jz", "module Lib::Maybe (value Just) { data Maybe a = MakeJust a. Just = 1. }")
        ]

testNamespaceSelectedConstructorExecutes :: IO ()
testNamespaceSelectedConstructorExecutes = do
  checked <- buildFixtureProgram sources
  assertPublicBindings
    (inspectInterface sources "Lib::Maybe")
    (Set.singleton (ModuleExport ConstructorNamespace "Just"))
  runtime <- executeFixtureProgram checked
  assertEqual
    "namespace-selected constructor executes"
    (Just "Just(7)")
    (renderRuntimeValue <$> runtime)
  where
    sources =
      Map.fromList
        [ ("src/App/Main.jz", "module App::Main { import Lib::Maybe (Just). Just 7. }"),
          ("src/Lib/Maybe.jz", "module Lib::Maybe (constructor Just) { data Maybe a = Just a. answer = 1. }")
        ]

testGroupedConstructorSelectionExecutes :: IO ()
testGroupedConstructorSelectionExecutes = do
  checked <- buildFixtureProgram sources
  let choiceModule = inspectInterface sources "Lib::Choice"
  assertPublicBindings choiceModule (Set.singleton (ModuleExport ConstructorNamespace "First"))
  assertEqual
    "grouped public inventory"
    (Set.fromList [ModuleExport ConstructorNamespace "First", ModuleExport TypeNamespace "Choice"])
    (exportInventoryEntries (void ((interfaceNames) choiceModule)))
  runtime <- executeFixtureProgram checked
  assertEqual
    "selected grouped constructor executes"
    (Just "First(1)")
    (renderRuntimeValue <$> runtime)
  where
    sources =
      Map.fromList
        [ ("src/App/Main.jz", "module App::Main { import Lib::Choice. First 1. }"),
          ("src/Lib/Choice.jz", "module Lib::Choice (type Choice(First)) { data Choice a = First a | Second a. }")
        ]

testAnalyzedDependencyTerminalExpressionIsSkipped :: IO ()
testAnalyzedDependencyTerminalExpressionIsSkipped = do
  checkedArtifact <- buildFixtureProgram dependencyExpressionSources
  let scope = Code.executableScope (compiledExecutable checkedArtifact)
  assertEqual "keep the result and its private dependency" 2 (length (Code.scopeBindings scope))
  assertEqual "discard unused constructors" 0 (length (Code.scopeDeclarations scope))
  runtime <- executeFixtureProgram checkedArtifact
  assertEqual
    "entry output"
    (Just "1")
    (renderRuntimeValue <$> runtime)

testModuleRuntimePathParity :: IO ()
testModuleRuntimePathParity = do
  forM_ [hostFreeParitySources, hostCapableParitySources] $ \sources -> do
    calls <- newIORef []
    result <-
      runModuleGraph
        noPreludeOptions
        (recordingHost calls)
        resolverConfig
        (testModulePath "App::Main")
        (\path -> pure (maybe SourceMissing SourceLoaded (Map.lookup path sources)))
    assertEqual "module path compile errors" [] (runCompileErrors result)
    assertEqual "module path runtime errors" [] (runRuntimeErrors result)
    assertEqual "module path result" (Just "(Shared, Other)") (runOutput result)
    assertEqual "unselected host branch stays inactive" [] =<< readIORef calls

testScopeStorageDefinitionSites :: IO ()
testScopeStorageDefinitionSites = do
  let source =
        Text.unlines
          [ "offset = 1.",
            "",
            "first = \\(n) -> if __kernel_equalsInt64 n 0 then offset else second (__kernel_subtractInt64 n 1).",
            "second = \\(n) -> if __kernel_equalsInt64 n 0 then offset else first (__kernel_subtractInt64 n 1).",
            "",
            "nested = { offset = 9. offset. }.",
            "(first 1, second 1)."
          ]
      hostSource = "if False then __kernel_writeStdoutRaw! \"unused\" else (True, \"\", \"\", \"\"). " <> source
  calls <- newIORef []
  pureResult <- runSource SourceIdentity.standaloneSourceFile noPreludeOptions disabledRuntimeHost source
  hostResult <- runSource SourceIdentity.standaloneSourceFile noPreludeOptions (recordingHost calls) hostSource
  mapM_
    ( \result -> do
        assertEqual "recursive definition-site compile errors" [] (runCompileErrors result)
        assertEqual "recursive definition-site runtime errors" [] (runRuntimeErrors result)
        assertEqual "recursive definition-site output" (Just "(1, 1)") (runOutput result)
    )
    [pureResult, hostResult]
  assertEqual "unselected host branch" [] =<< readIORef calls

testScopeStorageInvocationIdentity :: IO ()
testScopeStorageInvocationIdentity = do
  calls <- newIORef []
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      (recordingHost calls)
      "emit! = \\(text) -> { receipt! = __kernel_writeStdoutRaw! text. receipt!. receipt!. }. emit! \"first\". emit! \"second\"."
  assertEqual "invocation compile errors" [] (runCompileErrors result)
  assertEqual "invocation runtime errors" [] (runRuntimeErrors result)
  assertEqual "one effect per distinct invocation" ["first", "second"] =<< readIORef calls
  assertEqual "invocation result" (Just "(True, \"\", \"\", \"\")") (runOutput result)

testRunResultProjectionInvariants :: IO ()
testRunResultProjectionInvariants =
  mapM_ assertProjection cases
  where
    assertProjection (label, action, expected) = do
      result <- action
      assertEqual label expected (runResultProjection result)
    cases =
      [ ( "not executed",
          runProjectionFixture disabledRuntimeHost "module App::Main { missing. }",
          ("not-executed", Nothing, Nothing, Nothing)
        ),
        ( "runtime failed",
          runProjectionFixture disabledRuntimeHost "module App::Main { __kernel_divideInt64 1 0. }",
          ("runtime-failed", Nothing, Nothing, Nothing)
        ),
        ( "explicit exit",
          runProjectionFixture productionRuntimeHost "module App::Main { __kernel_exit! 7. }",
          ("exited", Nothing, Just 7, Nothing)
        ),
        ( "completed with value",
          runProjectionFixture disabledRuntimeHost "module App::Main { 42. }",
          ("completed", Just "42", Nothing, Just "42")
        ),
        ( "completed without terminal value",
          runProjectionFixture disabledRuntimeHost "module App::Main { answer = 42. }",
          ("completed", Nothing, Nothing, Nothing)
        )
      ]

runResultProjection :: RunResult -> (Text, Maybe Text, Maybe Integer, Maybe Text)
runResultProjection result =
  ( runExecutionTag (runExecution result),
    renderRuntimeValue <$> runRuntimeValue result,
    runExitStatus result,
    runOutput result
  )

runExecutionTag :: RunExecution -> Text
runExecutionTag execution =
  case execution of
    RunNotExecuted -> "not-executed"
    RunRuntimeFailed -> "runtime-failed"
    RunExited _ -> "exited"
    RunCompleted _ -> "completed"

runProjectionFixture :: RuntimeHost -> Text -> IO RunResult
runProjectionFixture host source =
  runModuleGraph
    noPreludeOptions
    host
    resolverConfig
    (testModulePath "App::Main")
    (\path -> pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources))
  where
    sources = Map.singleton "src/App/Main.jz" source

-- Inspect public spellings through their original identities; the production
-- environment is keyed by references; checked types retain their nominal support.
publicBindings :: ModuleInterface -> Map.Map ModuleExport (ResolvedReference, SemanticBinding Void)
publicBindings interface =
  Map.mapMaybe selected (exportTargets (interfaceNames interface))
  where
    values = declarationValues (interfaceEnvironment interface)
    selected (ModuleTerm key _) =
      let reference = declarationReference key
       in (reference,) <$> Map.lookup reference values
    selected ModuleNominal {} = Nothing

assertPublicBindings :: ModuleInterface -> Set.Set ModuleExport -> IO ()
assertPublicBindings interface expectedExports =
  assertEqual "public interface names and namespaces" expectedExports (Map.keysSet (publicBindings interface))

hostFreeParitySources :: Map.Map FilePath Text
hostFreeParitySources = moduleRuntimeParitySources "(Shared, Other)"

hostCapableParitySources :: Map.Map FilePath Text
hostCapableParitySources =
  moduleRuntimeParitySources
    "if True then (Shared, Other) else (\\(ignored) -> (Shared, Other)) (__kernel_arguments! ())"

moduleRuntimeParitySources :: Text -> Map.Map FilePath Text
moduleRuntimeParitySources entryExpression =
  Map.fromList
    [ ("src/App/Main.jz", "module App::Main { import Lib::Value. " <> entryExpression <> ". }"),
      ("src/Lib/Value.jz", "module Lib::Value { data Marker = Shared | Other. }")
    ]

testModuleGraphInjectsRuntimeHost :: IO ()
testModuleGraphInjectsRuntimeHost = do
  callsRef <- newIORef []
  result <-
    runModuleGraph
      noPreludeOptions
      (recordingHost callsRef)
      resolverConfig
      (testModulePath "App::Main")
      (\path -> pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources))
  calls <- readIORef callsRef
  assertEqual "host module compile errors" [] (runCompileErrors result)
  assertEqual "host module runtime errors" [] (runRuntimeErrors result)
  assertEqual "host module output" (Just "(True, \"\", \"\", \"\")") (runOutput result)
  assertEqual "host module call order" ["entry"] calls
  where
    sources =
      Map.fromList
        [ ( "src/App/Main.jz",
            "module App::Main { import Lib::Emit (emit!). emit! \"entry\". }"
          ),
          ( "src/Lib/Emit.jz",
            "module Lib::Emit (emit!) { emit! = \\(contents) -> __kernel_writeStdoutRaw! contents. }"
          )
        ]

recordingHost :: IORef [Text] -> RuntimeHost
recordingHost callsRef =
  RuntimeHost
    { runtimeHostReadText = \_ -> pure (error "unexpected readText host call"),
      runtimeHostWriteText = \_ _ -> pure (error "unexpected writeText host call"),
      runtimeHostReadStdin = pure (error "unexpected readStdin host call"),
      runtimeHostWriteStdout = \contents -> do
        modifyIORef' callsRef (<> [contents])
        pure (Right ()),
      runtimeHostWriteStderr = \_ -> pure (error "unexpected writeStderr host call"),
      runtimeHostArguments = pure [],
      runtimeHostExit = \_ -> pure (Right ())
    }

-- Integration uses the real coordinator. Semantic inspection checks one unit
-- against explicitly supplied dependencies, with emission state shared by callers.
type ModuleInspection = (ResolvedModule, CompiledModule)

inspectModule ::
  Map.Map FilePath Text -> [ModuleInspection] -> Text -> State ProgramLoweringState ModuleInspection
inspectModule sources dependencies name = do
  let path = testModulePath name
      file = "src/" <> SourceIdentity.modulePathRelativeFile ".jz" path
      identity = moduleIdentity path (mkSourceFile file)
      resolved =
        either
          (error . show)
          id
          ( do
              unit <- prepareSource (ModuleInput identity) (sources Map.! file)
              resolveModule
                mempty
                ( Map.fromList
                    [ (resolvedModulePath dependency, interfaceNames (compiledModuleInterface artifact))
                    | (dependency, artifact) <- dependencies
                    ]
                )
                unit
          )
      imported =
        foldMap
          ( \(dependency, artifact) ->
              dependencyImportInterface
                (resolvedModuleImportScope resolved)
                (resolvedModulePath dependency)
                (compiledModuleInterface artifact)
          )
          dependencies
  result <- compileResolvedModule imported resolved
  case result of
    CheckComplete _ artifact -> pure (resolved, artifact)
    CheckRejected diagnostics -> error ("inspection fixture rejected: " <> show diagnostics)

inspectInterface :: Map.Map FilePath Text -> Text -> ModuleInterface
inspectInterface sources name =
  compiledModuleInterface . snd $ evalState (inspectModule sources [] name) initialLoweringState

buildFixtureProgram :: Map.Map FilePath Text -> IO CompiledProgram
buildFixtureProgram sources = do
  result <-
    buildModuleProgram
      defaultWarningSettings
      PreludeAbsent
      resolverConfig
      (testModulePath "App::Main")
      (\path -> pure (maybe SourceMissing SourceLoaded (Map.lookup path sources)))
  case result of
    BuildRejected diagnostics -> fail ("compilation failed: " <> show (map renderDiagnostic diagnostics))
    BuildSucceeded checked -> pure checked

executeFixtureProgram :: CompiledProgram -> IO (Maybe RuntimeValue)
executeFixtureProgram checked = do
  evaluateCompiledProgram checked >>= \case
    RuntimeOutcomeCompleted runtime -> pure runtime
    RuntimeOutcomeFailed diagnostic -> fail (Text.unpack (renderDiagnostic diagnostic))
    RuntimeOutcomeExited status -> fail ("unexpected runtime exit: " <> show status)

simpleSources :: Map.Map FilePath Text
simpleSources =
  Map.fromList
    [ ("src/App/Main.jz", "module App::Main { import Lib::Value. answer. }"),
      ("src/Lib/Value.jz", "module Lib::Value { answer = 1. }")
    ]

dependencyExpressionSources :: Map.Map FilePath Text
dependencyExpressionSources =
  Map.fromList
    [ ("src/App/Main.jz", "module App::Main { import Lib::Value. result. }"),
      ( "src/Lib/Value.jz",
        "module Lib::Value (result) { data Hidden = Tag. unused = Tag. "
          <> "secret = 1. result = secret. __kernel_divideInt64 1 0. }"
      )
    ]

testAnalyzedInterfacesExposeOnlyDeclaredExports :: IO ()
testAnalyzedInterfacesExposeOnlyDeclaredExports = do
  checked <- buildFixtureProgram sources
  let interface = inspectInterface sources "Lib::Value"
  assertEqual "exported values" (Set.singleton (ModuleExport ValueNamespace "answer")) $
    Map.keysSet (publicBindings interface)
  assertEqual "no diagnostics" [] (buildDiagnostics (BuildSucceeded checked))
  where
    sources =
      Map.fromList
        [ ("src/App/Main.jz", "module App::Main { import Lib::Value. answer. }"),
          ("src/Lib/Value.jz", "module Lib::Value { answer = 1. }")
        ]

testDependencyExpressionContract :: IO ()
testDependencyExpressionContract = do
  result <- runGraph dependencyExpressionSources
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "entry output" (Just "1") (runOutput result)

testAliasIsolationContract :: IO ()
testAliasIsolationContract = do
  result <- runGraph sources
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime output" (Just "1") (runOutput result)
  where
    sources =
      Map.fromList
        [ ("src/App/Main.jz", "module App::Main { import Lib::Value as Value. Value::answer. }"),
          ("src/Lib/Value.jz", "module Lib::Value { answer = 1. }")
        ]

testTransitiveVisibilityContract :: IO ()
testTransitiveVisibilityContract = do
  result <- compileGraph sources
  assertEqual "warning count" 0 (length (compileWarnings result))
  assertEqual "error count" 1 (length (compileErrors result))
  assertContains
    "unbound code"
    "E1001"
    (renderFirstCompileError result)
  assertContains
    "alias-hidden transitive export"
    "unbound variable 'subtract'"
    (renderFirstCompileError result)
  where
    sources =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import App::UsesMath.
            subtract.
            }
            """
          ),
          ( "src/App/UsesMath.jz",
            """
            module App::UsesMath {
            import Lib::Math as Math.
            use = 0.
            }
            """
          ),
          ("src/Lib/Math.jz", "module Lib::Math {\nsubtract = 2.\n}")
        ]

testSourcePathContract :: IO ()
testSourcePathContract = do
  result <- compileGraph sources
  assertEqual "error count" 1 (length (compileErrors result))
  assertContains
    "dependency primary source path"
    "E2005 src/Lib/Bad.jz:3:5"
    (renderFirstCompileError result)
  assertContains
    "dependency related source path"
    "declared signature src/Lib/Bad.jz:2:1"
    (renderFirstCompileError result)
  where
    sources =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Bad (x).
            x.
            }
            """
          ),
          ( "src/Lib/Bad.jz",
            """
            module Lib::Bad {
            x : Int.
            x = True.
            }
            """
          )
        ]

testImportSourceOrder :: IO ()
testImportSourceOrder = do
  let library =
        Text.unlines
          [ "module Lib (value answer, type Box(..), class C, (%%)) {",
            "operator %% tier 2. (%%) = \\(a,b) -> __kernel_addInt64 a b.",
            "data Box = Box Int.",
            "class C(a) { c : a -> Int. }.",
            "impl C(Int) { c = \\(x) -> x. }.",
            "answer = 42.",
            "}"
          ]
      sources body = Map.fromList [("src/Lib.jz", library), ("src/App/Main.jz", body)]
      earlyUses =
        [ "answer. import Lib.",
          "get = \\() -> answer. import Lib. get ().",
          "M::answer. import Lib as M.",
          "get = \\() -> M::answer. import Lib as M. get ().",
          "x : Box. x = Box 1. import Lib.",
          "unbox = \\(Box x) -> x. import Lib. unbox (Box 1).",
          "impl C(Bool) { c = \\(x) -> 1. }. import Lib.",
          "f : @{C(a)}: a -> Int. f = \\(x) -> 1. import Lib.",
          "1 %% 2. import Lib.",
          "f : M::Box -> M::Box. import Lib as M. f = \\(x) -> x.",
          "f = M::answer. import Lib as M. f : Int."
        ]
  forM_ earlyUses $ \body -> do
    result <- compileGraph (sources body)
    assertEqual ("use before import: " <> body) False (null (compileErrors result))
  result <-
    compileGraph
      ( sources
          ( Text.unlines
              [ "local = 1. import Lib.",
                "box : Box. box = Box answer.",
                "unbox = \\(Box x) -> c x.",
                "unbox box %% answer."
              ]
          )
      )
  assertSingleDiagnosticCode "interspersed import" "E4004" (compileErrors result)
  laterSignature <-
    compileGraph
      ( sources
          "f = \\(x) -> x. import Lib as M. f : M::Box -> M::Box. f (M::Box 1)."
      )
  assertSingleDiagnosticCode "late import before signature" "E4004" (compileErrors laterSignature)

runGraph :: Map.Map FilePath Text -> IO RunResult
runGraph sources =
  runModuleGraph noPreludeOptions disabledRuntimeHost resolverConfig (testModulePath "App::Main") lookupSource
  where
    lookupSource path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)

compileGraph :: Map.Map FilePath Text -> IO CompileResult
compileGraph sources =
  compileModuleGraph noPreludeOptions resolverConfig (testModulePath "App::Main") lookupSource
  where
    lookupSource path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)

renderFirstCompileError :: CompileResult -> Text
renderFirstCompileError result =
  case compileErrors result of
    [] -> "<no compile error>"
    firstError : _ -> renderDiagnostic firstError

resolverConfig :: ModuleResolutionConfig
resolverConfig = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}

testImportedMarkedOccurrences :: IO ()
testImportedMarkedOccurrences =
  forM_
    [ ("scalar : Int. scalar = value!.", []),
      ("scalar : Int. scalar = value!. callable : Int -> Int. callable = value!.", ["E1010"]),
      ("callable : Int -> Int. callable = value!. scalar : Int. scalar = value!.", ["E1010"]),
      ("scalar = value! @Int. callable = value! @(Int -> Int).", ["E1010"]),
      ("saved! = emit!. pure = \\(item) -> item. emit! 1.", [])
    ]
    $ \(body, expected) -> do
      result <-
        compileGraph $
          Map.fromList
            [ ("src/App/Main.jz", "module App::Main { import Lib::Effects (value!, emit!). " <> body <> " }"),
              ("src/Lib/Effects.jz", "module Lib::Effects (value!, emit!) { loop = \\(item) -> loop item. value! = loop (). emit! = \\(item) -> item. }")
            ]
      assertEqual "per-occurrence imported marker rule" expected (map (diagnosticCodeText . diagnosticCode) (compileErrors result))

testResolutionOwnsSourceErrors :: IO ()
testResolutionOwnsSourceErrors =
  forM_
    [ ("missing.", "E1001"),
      ("first = second. second = first. first.", "E2021")
    ]
    $ \(body, expected) ->
      case resolveModuleFixture identity [] ("module App::Main { " <> body <> " }") of
        Left diagnostic -> assertEqual "resolution-owned error" expected (diagnosticCodeText (diagnosticCode diagnostic))
        Right _ -> fail "resolution accepted a known source error"
  where
    identity = moduleIdentity (testModulePath "App::Main") (mkSourceFile "src/App/Main.jz")

testExportWarningRoots :: IO ()
testExportWarningRoots = do
  warnings <- either (fail . show) pure (resolveWarningSettings ["-Wunused-binding"] Nothing Nothing Nothing)
  let source = "module App::Main (public) { helper = \\(x) -> x. public = \\(x) -> helper x. dead = \\(x) -> dead x. }"
  result <-
    compileModuleGraph
      (noPreludeOptions {compilerWarnings = warnings})
      resolverConfig
      (testModulePath "App::Main")
      (\_ -> pure (SourceLoaded source))
  assertEqual "export roots compile" [] (compileErrors result)
  assertEqual "only private dead function warns" [Just "dead"] (map diagnosticSubject (compileWarnings result))

testGraphPreludeUses :: IO ()
testGraphPreludeUses = do
  warnings <- either (fail . show) pure (resolveWarningSettings ["-Werror=unused-binding"] Nothing Nothing Nothing)
  let prelude = "helper = \\(x) -> x. identity = \\(x) -> helper x."
      options =
        noPreludeOptions
          { compilerWarnings = warnings,
            compilerPrelude = PreludeExplicit (mkSourceFile "custom.jz") prelude
          }
      entry = testModulePath "App::Main"
      load body path = pure $ case path of
        "src/App/Main.jz" -> SourceLoaded ("module App::Main { " <> body <> " }")
        "src/Lib.jz" -> SourceLoaded "module Lib { answer = identity 1. }"
        _ -> SourceMissing
      check body = compileModuleGraph options resolverConfig entry (load body)
  direct <- check "identity 1."
  assertEqual "entry uses the Prelude transitively" [] (compileDiagnostics direct)
  imported <- runModuleGraph options disabledRuntimeHost resolverConfig entry (load "import Lib. answer.")
  assertEqual "dependency uses the Prelude" (Just "1") (runOutput imported)
  unused <- check "1."
  assertEqual
    "unused Prelude promoted in source order"
    [Just "helper", Just "identity"]
    (map diagnosticSubject (compileErrors unused))
  rejected <- check "if 1 then 2 else 3."
  assertEqual
    "a resolved entry retains Prelude diagnostics ahead of its own type error"
    [Just "helper", Just "identity", Nothing]
    (map diagnosticSubject (compileErrors rejected))
  incomplete <- check "import Missing. identity 1."
  assertEqual
    "missing import takes precedence"
    ["E4001"]
    (map (diagnosticCodeText . diagnosticCode) (compileErrors incomplete))

testModuleFailureDiagnostics :: IO ()
testModuleFailureDiagnostics = do
  forM_ ["-Wunused-binding", "-Werror=unused-binding"] $ \flag -> do
    warnings <- either (fail . show) pure (resolveWarningSettings [flag] Nothing Nothing Nothing)
    checkedLoads <- newIORef []
    builtLoads <- newIORef []
    let entry = testModulePath "App::Main"
        load trace path = do
          modifyIORef' trace (path :)
          pure (maybe SourceMissing SourceLoaded (Map.lookup path sources))
    checked <- compileModuleGraph (noPreludeOptions {compilerWarnings = warnings}) resolverConfig entry (load checkedLoads)
    result <-
      buildModuleProgram
        warnings
        PreludeAbsent
        resolverConfig
        entry
        (load builtLoads)
    assertEqual "both outputs report the same diagnostics" (buildDiagnostics result) (compileDiagnostics checked)
    fullTrace <- readIORef builtLoads
    assertEqual "both outputs load the same sources in order" fullTrace =<< readIORef checkedLoads
    case result of
      BuildSucceeded {} -> fail "failed modules published a checked program"
      BuildRejected diagnostics -> do
        assertEqual
          "independent failures and warning survive, blocked modules report nothing"
          ( Map.fromList
              [ (Just "src/A/Bad.jz", True),
                (Just "src/B/Other.jz", True),
                (Just "src/Z/Good.jz", flag == "-Werror=unused-binding")
              ]
          )
          ( Map.fromList
              [ (spanSourcePath <=< diagnosticPrimarySpan $ diagnostic, isErrorDiagnostic diagnostic)
              | diagnostic <- diagnostics
              ]
          )
        assertEqual
          "successful-module warning survives"
          [Just "dead"]
          [diagnosticSubject diagnostic | diagnostic <- diagnostics, (spanSourcePath <=< diagnosticPrimarySpan) diagnostic == Just "src/Z/Good.jz"]
        assertEqual "all three independent reports remain" 3 (length diagnostics)
  where
    sources =
      Map.fromList
        [ ("src/App/Main.jz", "module App::Main { import Z::Good. import A::Blocked. import B::Other. 7. }"),
          ("src/Z/Good.jz", "module Z::Good (answer) { answer = 1. dead = \\(x) -> x. }"),
          ("src/A/Bad.jz", "module A::Bad (answer) { answer : Bool. answer = 1. }"),
          ( "src/A/Blocked.jz",
            "module A::Blocked (answer2) { import A::Bad (answer). answer2 = answer. 1 True. }"
          ),
          ("src/B/Other.jz", "module B::Other { other = 1 True. }")
        ]

nominalModulePath :: NonEmpty Text -> ModulePath
nominalModulePath = mkModulePath . fmap mkIdentifier

testFacadeIdentity :: IO ()
testFacadeIdentity = do
  _ <- buildFixtureProgram sources
  let (originalInterface, facadeInterface) =
        evalState
          ( do
              original <- inspectModule sources [] "Lib::Original"
              facade <- inspectModule sources [original] "Lib::API"
              pure (compiledModuleInterface (snd original), compiledModuleInterface (snd facade))
          )
          initialLoweringState
  assertEqual "same reference and scheme" (publicBindings originalInterface) (publicBindings facadeInterface)
  assertEqual
    "abstract definition retains parameter kind"
    (nominalSnapshot (Map.elems (declarationDataTypes (interfaceEnvironment originalInterface))))
    (nominalSnapshot (Map.elems (declarationDataTypes (interfaceEnvironment facadeInterface))))
  assertEqual
    "same original published names"
    (exportTargets ((interfaceNames originalInterface)))
    (exportTargets ((interfaceNames facadeInterface)))
  assertEqual "no constructor leaks" Set.empty $
    Set.filter ((== ConstructorNamespace) . moduleExportNamespace) $
      exportInventoryEntries ((interfaceNames facadeInterface))
  where
    sources =
      Map.fromList
        [ ("src/Lib/Original.jz", "module Lib::Original (value answer, type Box) { data Box a = Box a. answer = 42. }"),
          ("src/Lib/API.jz", "module Lib::API (value A::answer, type A::Box) { import Lib::Original as A. }"),
          ("src/App/Main.jz", "module App::Main { import Lib::API as API. identity : API::Box(Int) -> API::Box(Int). identity = \\(x) -> x. API::answer. }")
        ]

testStructuralDependencyEffects :: IO ()
testStructuralDependencyEffects = do
  calls <- newIORef []
  result <-
    runModuleGraph
      noPreludeOptions
      (recordingHost calls)
      resolverConfig
      (testModulePath "App::Main")
      (\path -> pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources))
  assertEqual "structural dependency compile errors" [] (runCompileErrors result)
  assertEqual "structural dependency runtime errors" [] (runRuntimeErrors result)
  assertEqual "closures retain each dependency's private definition" (Just "(1, 2)") (runOutput result)
  assertEqual "demand order, one initialization and no dependency expressions" ["A1", "A::B"] =<< readIORef calls
  where
    sources =
      Map.fromList
        [ ( "src/App/Main.jz",
            "module App::Main { import A1 as Z. import A::B as A. "
              <> "Z::ready!. A::ready!. Z::ready!. (A::read (), Z::read ()). }"
          ),
          ( "src/A/B.jz",
            "module A::B (read, ready!) { secret = 1. read = \\(x) -> secret. "
              <> "ready! = __kernel_writeStdoutRaw! \"A::B\". __kernel_writeStdoutRaw! \"ignored A::B\". }"
          ),
          ( "src/A1.jz",
            "module A1 (read, ready!) { secret = 2. read = \\(x) -> secret. "
              <> "ready! = __kernel_writeStdoutRaw! \"A1\". __kernel_writeStdoutRaw! \"ignored A1\". }"
          )
        ]

testForwardInitializationEffects :: IO ()
testForwardInitializationEffects = do
  calls <- newIORef []
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      (recordingHost calls)
      "first! = later!. __kernel_writeStdoutRaw! \"middle\". later! = __kernel_writeStdoutRaw! \"init\". later!."
  assertEqual "forward initialization compile errors" [] (runCompileErrors result)
  assertEqual "forward initialization runtime errors" [] (runRuntimeErrors result)
  assertEqual "initialization runs once before the demanded use" ["init", "middle"] =<< readIORef calls

testInterleavedRecursiveEffects :: IO ()
testInterleavedRecursiveEffects = do
  calls <- newIORef []
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      (recordingHost calls)
      """
      first! = if True then __kernel_writeStdoutRaw! "first" else second!.
      __kernel_writeStdoutRaw! "middle".
      second! = if True then __kernel_writeStdoutRaw! "second" else first!.
      second!.
      """
  assertEqual "interleaved recursion compile errors" [] (runCompileErrors result)
  assertEqual "interleaved recursion runtime errors" [] (runRuntimeErrors result)
  assertEqual "SCC members do not move across actions" ["first", "middle", "second"] =<< readIORef calls

testInitializerSourceOwnership :: IO ()
testInitializerSourceOwnership = forM_ [False, True] $ \keep -> do
  (actions, retained, weak) <- makeInitializerRoot keep 512
  performGC
  performGC
  collected <- isNothing <$> deRefWeak weak
  assertEqual "only the explicit control keeps resolved source" (not keep) collected
  assertEqual "retained actions remain usable" 2 (length actions)
  forM_ actions $ \case
    InitializeBinding binder -> void (evaluate binder)
    Evaluate body -> void (evaluate (checkedForm body))
  case retained of
    Nothing -> pure ()
    Just body -> void (evaluate (expressionNode body))

makeInitializerRoot :: Bool -> Int -> IO ([CheckedAction], Maybe (Expr 'Resolved), Weak (Expr 'Resolved))
makeInitializerRoot keep width = do
  (body, checked) <- makeCheckedBodyFixture width
  weak <- mkWeakPtr body Nothing
  actions <- evaluate (checkedActions (Inference.checkedModuleScope checked))
  retained <- evaluate (if keep then Just body else Nothing)
  pure (actions, retained, weak)
{-# NOINLINE makeInitializerRoot #-}

makeCheckedExpressionRoot :: Bool -> Int -> IO (CheckedExpr, Maybe (Expr 'Resolved), Weak (Expr 'Resolved))
makeCheckedExpressionRoot keep width = do
  (body, checked) <- makeCheckedBodyFixture width
  weak <- mkWeakPtr body Nothing
  tree <- evaluate $ case checkedBindings (Inference.checkedModuleScope checked) of
    binding : _ -> checkedBindingBody binding
    _ -> invariantFailure "missing checked binding fixture"
  retained <- evaluate (if keep then Just body else Nothing)
  pure (tree, retained, weak)
{-# NOINLINE makeCheckedExpressionRoot #-}

makeCheckedBodyFixture :: Int -> IO (Expr 'Resolved, Inference.CheckedModule)
makeCheckedBodyFixture width = do
  let source = "payload = [" <> Text.intercalate "," (replicate width "True") <> "]. True. False."
  unit <- either (fail . show) pure (prepareSource (StandaloneInput SourceIdentity.standaloneSourceFile) source)
  resolved <- either (fail . show) pure (resolveStandaloneModule mempty unit)
  body <- evaluate $ case [binding | BindingGroup _ (binding :| []) <- scopeGroups (resolvedModuleScope resolved)] of
    binding : _ -> resolvedBindingExpression binding
    _ -> invariantFailure "missing source binding fixture"
  checked <- case Inference.checkResolvedModule (emptyCompileInputs defaultWarningSettings) False mempty resolved of
    CheckRejected reports -> fail (show reports)
    CheckComplete _ value -> evaluate value
  pure (body, checked)
{-# NOINLINE makeCheckedBodyFixture #-}

-- Perturb source names and graph shape together. All variants pass through
-- resolution, checked certification, preparation and a fresh execution.
testIntegrationTransformations :: IO ()
testIntegrationTransformations =
  mapM_
    checkVariant
    [(depth, alias, renamed, extra) | depth <- [0, 1, 3], alias <- ["A", "Renamed"], renamed <- [False, True], extra <- [False, True]]
  where
    checkVariant (depth, alias, renamed, extra) = do
      let callable = if renamed then "project!" else "call!"
          parameter = if renamed then "candidate" else "item"
          moduleName 0 = "Original"
          moduleName level = "Facade" <> Text.pack (show (level :: Int))
          original =
            "module Original { data Box a = Box a. class Extract(a) { extract : a -> Int. }. "
              <> "impl Extract(Box(Int)) { extract = \\(box) -> case box of { | Box x -> x. }. }. "
              <> callable
              <> " : @{Extract(a)}: a -> Int. "
              <> callable
              <> " = \\("
              <> parameter
              <> ") -> Extract::extract "
              <> parameter
              <> ". }"
          facade level =
            "module "
              <> moduleName level
              <> " (class Up::Extract, type Up::Box(..), value Up::"
              <> callable
              <> ") { import "
              <> moduleName (level - 1)
              <> " as Up. }"
          entry =
            "module App::Main { import "
              <> moduleName depth
              <> " as "
              <> alias
              <> ". "
              <> (if extra then "import Unrelated. " else "")
              <> "invoke! = "
              <> alias
              <> "::"
              <> callable
              <> ". case "
              <> alias
              <> "::Box 7 of { | "
              <> alias
              <> "::Box "
              <> parameter
              <> " -> invoke! ("
              <> alias
              <> "::Box "
              <> parameter
              <> "). }. }"
          sources =
            Map.fromList $
              [ ("src/Original.jz", original),
                ("src/App/Main.jz", entry),
                ("src/Unrelated.jz", "module Unrelated { class Other(a) { other : a -> a. }. impl Other(Bool) { other = \\(x) -> x. }. }")
              ]
                <> [("src/" <> Text.unpack (moduleName level) <> ".jz", facade level) | level <- [1 .. depth]]
          label = Text.pack (show (depth, alias, renamed, extra))
      result <- runGraph sources
      assertEqual (label <> " compile") [] (runCompileErrors result)
      assertEqual (label <> " runtime") [] (runRuntimeErrors result)
      assertEqual (label <> " output") (Just "7") (runOutput result)
