{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (IOException, bracket, try)
import Control.Monad (void)
import Data.Foldable (toList)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import Jazz.Benchmark.Metadata (BenchmarkEnvironmentCapture (captureTimeMode), BenchmarkTimeMode (..))
import Jazz.Benchmark.ScaleCases
  ( CompilerScaleCase,
    CompilerScaleScenario (..),
    compilerScaleCaseBenchmarks,
    compilerScaleCaseEntrySource,
    compilerScaleCaseExpectedOutput,
    compilerScaleCaseIdentifier,
    compilerScaleCaseInterfaceWidth,
    compilerScaleCaseScenario,
    compilerScaleCaseSize,
    compilerScaleCaseSourceCount,
    compilerScaleCases,
    selectCompilerScaleCases,
  )
import Jazz.Benchmark.StageInputs
  ( prepareBenchmark,
    prepareCompilerScaleBenchmark,
    runCompilerScaleCase,
    runPreparedBenchmark,
    selectProgramCases,
  )
import Jazz.Benchmark.Stages
  ( BenchmarkCommand (benchmarkCommandImplementations, benchmarkCommandSelectedCases, benchmarkCommandSelectedScaleCases),
    benchmarkIngredientsWithFinalizer,
    parseBenchmarkCommand,
    runBenchmarkMainWithEnvironmentCapture,
  )
import Jazz.Compiler.AST (Expr (..), FrontendPhase (Parsed), Literal (..), MatchRow (..), Pattern (..), Statement (..), parsedSourceBody)
import Jazz.Compiler.BundledPrelude (Implementation (..), LibraryImplementations (..), defaultLibraryImplementations)
import Jazz.Compiler.Name (identifierText)
import Jazz.Compiler.Parser (parseSourceUnit)
import Jazz.Compiler.Parser.Lexer (LexedSource (..), tokenize)
import Jazz.Compiler.Profiling (BenchmarkGroup (..))
import Jazz.Compiler.SourceSpan (rangeSpan)
import Jazz.ProgramCorpus.Manifest (loadProgramCorpus, programCaseById, renderProgramCorpusViolation)
import Jazz.ProgramCorpus.Types (ProgramCase (..), ProgramCorpus (..))
import Jazz.TestHarness (NamedTest, assertEqual, failTest, runTestSuite, testModulePath)
import System.Directory (createDirectory, getTemporaryDirectory, removeFile, removePathForcibly)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (ExitSuccess), exitSuccess)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Test.Tasty.Ingredients (tryIngredients)
import Test.Tasty.Providers (IsTest (..), singleTest, testFailed, testPassed)

main :: IO ()
main = runTestSuite "BenchmarkStages" tests

tests :: [NamedTest]
tests =
  [ ("registers stable generated scale identities and sizes", testCompilerScaleRegistry),
    ("selects generated scale cases before stage preparation", testCompilerScaleSelection),
    ("parses opt-in generated scale case selectors", testCompilerScaleCommandSelection),
    ("list implementation selection reaches benchmark stages", testListImplementationSelection),
    ("rejects ambiguous generated scale case selectors", testCompilerScaleCommandRejection),
    ("generated compilation workloads preserve exact results", testCompilationSemantics),
    ("wide module fanout preserves exact compiler semantics", testWideModuleFanoutSemantics),
    ("resolver fact-rich modules preserve exact compiler semantics", testResolverFactRichSemantics),
    ("wide constructor scale cases preserve currying and field order", testWideConstructorApplicationSemantics),
    ("capability candidate width scale cases have exact metadata", testCapabilityCandidateWidthRegistry),
    ("smallest capability candidate width case preserves real and prepared semantics", testCapabilityCandidateWidthSemantics),
    ("host-free opaque environments preserve exact runtime output", testHostFreeOpaqueEnvironmentSemantics),
    ("inferred recursive components preserve exact compiler semantics", testRecursiveComponentSemantics),
    ("runtime evidence compiler scale families are registered", testRuntimeEvidenceScaleFamilies),
    ("smallest runtime evidence cases execute through prepared and real pipelines", testRuntimeEvidenceSmallestCases),
    ("forward dependency chains preserve exact compiler semantics", testForwardBindingChainSemantics),
    ("constrained signatures preserve exact compiler semantics", testConstrainedSignatureSemantics),
    ("deferred constraint bursts preserve exact compiler semantics", testDeferredConstraintBurstSemantics),
    ("deep nested lambdas preserve exact compiler semantics", testDeepNestedLambdaSemantics),
    ("large operator tables exercise parse and lower", testLargeOperatorTableParsing),
    ("nested blocks exercise parse and lower", testNestedBlocksParsing),
    ("ambiguous case-arm pipes preserve one left-associated body", testAmbiguousCaseArmPipesParsing),
    ("long token streams have exact token counts", testLongTokenStreamExactSize),
    ("identifier and literal token controls have exact token counts", testTokenStreamControlsExactSize),
    ("selects requested cases before stage preparation", testCaseSelection),
    ("parsing setup does not require module compilation", testParsingSetupBoundary),
    ("parsing setup reports entry-source read failures", testParsingSourceReadFailure),
    ("compilation uses module-aware imported interfaces", testModuleAwareCompilation),
    ("prepared module benchmarks defer work and rerun it on each invocation", testPreparedModuleBenchmarkReruns),
    ("runtime benchmarks reject unexpected results", testRuntimeResultValidation),
    ("recorded benchmark clock follows Tasty option precedence", testRecordedBenchmarkClock),
    ("failed benchmark runs do not finalize recorded artifacts", testFailedBenchmarkDoesNotFinalizeArtifacts),
    ("successful benchmark runs finalize recorded artifacts once", testSuccessfulBenchmarkFinalizesArtifactsOnce)
  ]

data SyntheticBenchmark = SyntheticBenchmark Bool

instance IsTest SyntheticBenchmark where
  run _ (SyntheticBenchmark successful) _ =
    pure
      ( if successful
          then testPassed "synthetic benchmark success"
          else testFailed "synthetic benchmark failure"
      )
  testOptions = pure []

testRecordedBenchmarkClock :: IO ()
testRecordedBenchmarkClock =
  bracket
    (lookupEnv "TASTY_TIME_MODE")
    (maybe (unsetEnv "TASTY_TIME_MODE") (setEnv "TASTY_TIME_MODE"))
    $ \_ -> do
      setEnv "TASTY_TIME_MODE" "wall"
      check WallBenchmarkTime []
      check CpuBenchmarkTime ["--time-mode=cpu"]
  where
    check expected arguments = do
      captured <- newIORef Nothing
      let capture details = do
            writeIORef captured (Just (captureTimeMode details))
            exitSuccess
      result <-
        try $
          runBenchmarkMainWithEnvironmentCapture
            capture
            (["--environment-label=clock-test", "--jazz-case=identifier-classifier", "--list-tests"] <> arguments)
      assertEqual "capture exits without a timed run" (Left ExitSuccess) result
      assertEqual "effective clock" (Just expected) =<< readIORef captured

testFailedBenchmarkDoesNotFinalizeArtifacts :: IO ()
testFailedBenchmarkDoesNotFinalizeArtifacts = do
  finalized <- newIORef False
  let benchmarkTree = singleTest "synthetic failure" (SyntheticBenchmark False)
      ingredients = benchmarkIngredientsWithFinalizer (writeIORef finalized True)
  successful <-
    case tryIngredients ingredients mempty benchmarkTree of
      Nothing -> failTest "benchmark ingredients did not select a reporter"
      Just runBenchmarks -> runBenchmarks
  artifactsFinalized <- readIORef finalized
  assertEqual "failed benchmark reporter result" False successful
  assertEqual "failed benchmark artifact finalization" False artifactsFinalized

testSuccessfulBenchmarkFinalizesArtifactsOnce :: IO ()
testSuccessfulBenchmarkFinalizesArtifactsOnce = do
  finalizationCount <- newIORef (0 :: Int)
  let benchmarkTree = singleTest "synthetic success" (SyntheticBenchmark True)
      ingredients = benchmarkIngredientsWithFinalizer (modifyIORef' finalizationCount (+ 1))
  successful <-
    case tryIngredients ingredients mempty benchmarkTree of
      Nothing -> failTest "benchmark ingredients did not select a reporter"
      Just runBenchmarks -> runBenchmarks
  artifactsFinalized <- readIORef finalizationCount
  assertEqual "successful benchmark reporter result" True successful
  assertEqual "successful benchmark artifact finalization count" 1 artifactsFinalized

testRuntimeEvidenceScaleFamilies :: IO ()
testRuntimeEvidenceScaleFamilies = do
  assertEqual
    "nested runtime application registry"
    [ ("nested-runtime-applications-0064", 64, 1, [RuntimeBenchmark], "7"),
      ("nested-runtime-applications-0128", 128, 1, [RuntimeBenchmark], "7"),
      ("nested-runtime-applications-0256", 256, 1, [RuntimeBenchmark], "7"),
      ("nested-runtime-applications-0512", 512, 1, [RuntimeBenchmark], "7")
    ]
    [ ( compilerScaleCaseIdentifier programCase,
        compilerScaleCaseSize programCase,
        compilerScaleCaseSourceCount programCase,
        compilerScaleCaseBenchmarks programCase,
        compilerScaleCaseExpectedOutput programCase
      )
    | programCase <- compilerScaleCases,
      compilerScaleCaseScenario programCase == NestedRuntimeApplications
    ]
  assertEqual
    "runtime import width registry"
    [ ("runtime-import-width-0064", 64, Just 64, 2, [RuntimeBenchmark, WholeProgramBenchmark], "7"),
      ("runtime-import-width-0128", 128, Just 128, 2, [RuntimeBenchmark, WholeProgramBenchmark], "7"),
      ("runtime-import-width-0256", 256, Just 256, 2, [RuntimeBenchmark, WholeProgramBenchmark], "7"),
      ("runtime-import-width-0512", 512, Just 512, 2, [RuntimeBenchmark, WholeProgramBenchmark], "7")
    ]
    [ ( compilerScaleCaseIdentifier programCase,
        compilerScaleCaseSize programCase,
        compilerScaleCaseInterfaceWidth programCase,
        compilerScaleCaseSourceCount programCase,
        compilerScaleCaseBenchmarks programCase,
        compilerScaleCaseExpectedOutput programCase
      )
    | programCase <- compilerScaleCases,
      compilerScaleCaseScenario programCase == RuntimeImportWidth
    ]

testRuntimeEvidenceSmallestCases :: IO ()
testRuntimeEvidenceSmallestCases =
  mapM_
    assertRuntimeCase
    [ "nested-runtime-applications-0064",
      "runtime-import-width-0064"
    ]
  where
    assertRuntimeCase identifier = do
      programCase <- loadCompilerScaleCase identifier
      mapM_
        ( \benchmarkGroup -> do
            prepared <- prepareCompilerScaleBenchmark defaultLibraryImplementations benchmarkGroup programCase
            runPreparedBenchmark prepared
        )
        (compilerScaleCaseBenchmarks programCase)
      output <- runCompilerScaleCase defaultLibraryImplementations programCase
      assertEqual
        (identifier <> " real-pipeline output")
        (compilerScaleCaseExpectedOutput programCase)
        output

testCompilerScaleRegistry :: IO ()
testCompilerScaleRegistry =
  assertEqual
    "generated scale registry"
    [ ("sequential-polymorphic-bindings-0064", SequentialPolymorphicBindings, 64, Nothing),
      ("sequential-polymorphic-bindings-0128", SequentialPolymorphicBindings, 128, Nothing),
      ("sequential-polymorphic-bindings-0256", SequentialPolymorphicBindings, 256, Nothing),
      ("sequential-polymorphic-bindings-0512", SequentialPolymorphicBindings, 512, Nothing),
      ("repeated-pair-types-0010", RepeatedPairTypes, 10, Nothing),
      ("repeated-pair-types-0012", RepeatedPairTypes, 12, Nothing),
      ("repeated-pair-types-0014", RepeatedPairTypes, 14, Nothing),
      ("repeated-pair-types-0016", RepeatedPairTypes, 16, Nothing),
      ("constructor-alternatives-0128", ConstructorAlternatives, 128, Nothing),
      ("constructor-alternatives-0256", ConstructorAlternatives, 256, Nothing),
      ("constructor-alternatives-0512", ConstructorAlternatives, 512, Nothing),
      ("constructor-alternatives-1024", ConstructorAlternatives, 1024, Nothing),
      ("wide-module-fanout-0008x0016", WideModuleFanout, 8, Just 16),
      ("wide-module-fanout-0016x0016", WideModuleFanout, 16, Just 16),
      ("wide-module-fanout-0032x0016", WideModuleFanout, 32, Just 16),
      ("wide-module-fanout-0064x0016", WideModuleFanout, 64, Just 16),
      ("wide-module-fanout-0064x0001", WideModuleFanout, 64, Just 1),
      ("wide-module-fanout-0128x0001", WideModuleFanout, 128, Just 1),
      ("wide-module-fanout-0256x0001", WideModuleFanout, 256, Just 1),
      ("wide-module-fanout-0512x0001", WideModuleFanout, 512, Just 1),
      ("shared-interface-fanout-0016x0016", SharedInterfaceFanout, 16, Just 16),
      ("shared-interface-fanout-0032x0016", SharedInterfaceFanout, 32, Just 16),
      ("shared-interface-fanout-0064x0016", SharedInterfaceFanout, 64, Just 16),
      ("shared-interface-fanout-0128x0016", SharedInterfaceFanout, 128, Just 16),
      ("resolver-fact-rich-0016", ResolverFactRich, 16, Nothing),
      ("resolver-fact-rich-0032", ResolverFactRich, 32, Nothing),
      ("resolver-fact-rich-0064", ResolverFactRich, 64, Nothing),
      ("resolver-fact-rich-0128", ResolverFactRich, 128, Nothing),
      ("wide-constructor-application-0032", WideConstructorApplication, 32, Nothing),
      ("wide-constructor-application-0064", WideConstructorApplication, 64, Nothing),
      ("wide-constructor-application-0128", WideConstructorApplication, 128, Nothing),
      ("wide-constructor-application-0256", WideConstructorApplication, 256, Nothing),
      ("capability-candidate-width-0016", CapabilityCandidateWidth, 16, Nothing),
      ("capability-candidate-width-0032", CapabilityCandidateWidth, 32, Nothing),
      ("capability-candidate-width-0064", CapabilityCandidateWidth, 64, Nothing),
      ("capability-candidate-width-0128", CapabilityCandidateWidth, 128, Nothing),
      ("host-free-opaque-environment-0064", HostFreeOpaqueEnvironment, 64, Nothing),
      ("host-free-opaque-environment-0256", HostFreeOpaqueEnvironment, 256, Nothing),
      ("host-free-opaque-environment-1024", HostFreeOpaqueEnvironment, 1024, Nothing),
      ("host-free-opaque-environment-4096", HostFreeOpaqueEnvironment, 4096, Nothing),
      ("recursive-components-0016", RecursiveComponents, 16, Nothing),
      ("recursive-components-0032", RecursiveComponents, 32, Nothing),
      ("recursive-components-0064", RecursiveComponents, 64, Nothing),
      ("recursive-components-0128", RecursiveComponents, 128, Nothing),
      ("forward-binding-chain-0128", ForwardBindings, 128, Nothing),
      ("forward-binding-chain-0256", ForwardBindings, 256, Nothing),
      ("forward-binding-chain-0512", ForwardBindings, 512, Nothing),
      ("forward-binding-chain-1024", ForwardBindings, 1024, Nothing),
      ("constrained-signatures-0032", ConstrainedSignatures, 32, Nothing),
      ("constrained-signatures-0064", ConstrainedSignatures, 64, Nothing),
      ("constrained-signatures-0128", ConstrainedSignatures, 128, Nothing),
      ("constrained-signatures-0256", ConstrainedSignatures, 256, Nothing),
      ("deferred-constraint-burst-0128", DeferredConstraintBursts, 128, Nothing),
      ("deferred-constraint-burst-0256", DeferredConstraintBursts, 256, Nothing),
      ("deferred-constraint-burst-0512", DeferredConstraintBursts, 512, Nothing),
      ("deferred-constraint-burst-1024", DeferredConstraintBursts, 1024, Nothing),
      ("deep-nested-lambdas-0016", DeepNestedLambdas, 16, Nothing),
      ("deep-nested-lambdas-0032", DeepNestedLambdas, 32, Nothing),
      ("deep-nested-lambdas-0064", DeepNestedLambdas, 64, Nothing),
      ("deep-nested-lambdas-0128", DeepNestedLambdas, 128, Nothing),
      ("large-operator-tables-0016", LargeOperatorTables, 16, Nothing),
      ("large-operator-tables-0032", LargeOperatorTables, 32, Nothing),
      ("large-operator-tables-0064", LargeOperatorTables, 64, Nothing),
      ("large-operator-tables-0128", LargeOperatorTables, 128, Nothing),
      ("nested-blocks-0016", NestedBlocks, 16, Nothing),
      ("nested-blocks-0032", NestedBlocks, 32, Nothing),
      ("nested-blocks-0064", NestedBlocks, 64, Nothing),
      ("nested-blocks-0128", NestedBlocks, 128, Nothing),
      ("ambiguous-case-arm-pipes-0064", AmbiguousCaseArmPipes, 64, Nothing),
      ("ambiguous-case-arm-pipes-0128", AmbiguousCaseArmPipes, 128, Nothing),
      ("ambiguous-case-arm-pipes-0256", AmbiguousCaseArmPipes, 256, Nothing),
      ("ambiguous-case-arm-pipes-0512", AmbiguousCaseArmPipes, 512, Nothing),
      ("long-token-stream-01024", LongTokenStream, 1024, Nothing),
      ("long-token-stream-04096", LongTokenStream, 4096, Nothing),
      ("long-token-stream-16384", LongTokenStream, 16384, Nothing),
      ("long-token-stream-65536", LongTokenStream, 65536, Nothing),
      ("identifier-token-stream-01024", IdentifierTokenStream, 1024, Nothing),
      ("identifier-token-stream-04096", IdentifierTokenStream, 4096, Nothing),
      ("identifier-token-stream-16384", IdentifierTokenStream, 16384, Nothing),
      ("identifier-token-stream-65536", IdentifierTokenStream, 65536, Nothing),
      ("literal-token-stream-01024", LiteralTokenStream, 1024, Nothing),
      ("literal-token-stream-04096", LiteralTokenStream, 4096, Nothing),
      ("literal-token-stream-16384", LiteralTokenStream, 16384, Nothing),
      ("literal-token-stream-65536", LiteralTokenStream, 65536, Nothing),
      ("nested-runtime-applications-0064", NestedRuntimeApplications, 64, Nothing),
      ("nested-runtime-applications-0128", NestedRuntimeApplications, 128, Nothing),
      ("nested-runtime-applications-0256", NestedRuntimeApplications, 256, Nothing),
      ("nested-runtime-applications-0512", NestedRuntimeApplications, 512, Nothing),
      ("runtime-import-width-0064", RuntimeImportWidth, 64, Just 64),
      ("runtime-import-width-0128", RuntimeImportWidth, 128, Just 128),
      ("runtime-import-width-0256", RuntimeImportWidth, 256, Just 256),
      ("runtime-import-width-0512", RuntimeImportWidth, 512, Just 512)
    ]
    ( map
        ( \programCase ->
            ( compilerScaleCaseIdentifier programCase,
              compilerScaleCaseScenario programCase,
              compilerScaleCaseSize programCase,
              compilerScaleCaseInterfaceWidth programCase
            )
        )
        compilerScaleCases
    )

testCompilerScaleSelection :: IO ()
testCompilerScaleSelection = do
  selected <-
    case selectCompilerScaleCases ["wide-module-fanout-0016x0016"] compilerScaleCases of
      Left message -> failTest message
      Right value -> pure value
  assertEqual
    "selected generated scale identifiers"
    ["wide-module-fanout-0016x0016"]
    (map compilerScaleCaseIdentifier selected)
  case selectCompilerScaleCases ["missing-scale-case"] compilerScaleCases of
    Left message
      | "missing-scale-case" `Text.isInfixOf` message -> pure ()
    other -> failTest ("expected unknown generated scale case rejection, got " <> Text.pack (show other))

testCompilerScaleCommandSelection :: IO ()
testCompilerScaleCommandSelection =
  case parseBenchmarkCommand
    [ "--jazz-scale-case=sequential-polymorphic-bindings-0064",
      "--jazz-scale-case",
      "wide-module-fanout-0008x0016"
    ] of
    Left message -> failTest message
    Right benchmarkCommand -> do
      assertEqual
        "selected generated scale identifiers"
        ["sequential-polymorphic-bindings-0064", "wide-module-fanout-0008x0016"]
        (benchmarkCommandSelectedScaleCases benchmarkCommand)
      assertEqual
        "generated selector leaves corpus selection empty"
        []
        (benchmarkCommandSelectedCases benchmarkCommand)

testListImplementationSelection :: IO ()
testListImplementationSelection = do
  mapM_
    ( \(arguments, expected) ->
        case parseBenchmarkCommand arguments of
          Left message -> failTest message
          Right command ->
            assertEqual
              "benchmark list implementation"
              expected
              (benchmarkCommandImplementations command)
    )
    [ ([], defaultLibraryImplementations),
      (["--list-implementation=jazz"], (defaultLibraryImplementations {listImplementation = JazzImplementation})),
      (["--list-implementation", "jazz"], defaultLibraryImplementations {listImplementation = JazzImplementation}),
      (["--stdlib-implementation=jazz"], defaultLibraryImplementations {stdlibImplementation = JazzImplementation}),
      (["--stdlib-implementation", "jazz"], defaultLibraryImplementations {stdlibImplementation = JazzImplementation}),
      (["--stdlib-implementation=jazz", "--list-implementation=jazz"], LibraryImplementations JazzImplementation JazzImplementation)
    ]
  assertCommandError
    "invalid list implementation"
    "unknown list implementation 'other' (expected haskell or jazz)"
    ["--list-implementation=other"]
  assertCommandError
    "missing list implementation"
    "--list-implementation requires haskell or jazz"
    ["--list-implementation"]
  assertCommandError
    "invalid stdlib implementation"
    "unknown stdlib implementation 'other' (expected haskell or jazz)"
    ["--stdlib-implementation=other"]
  assertCommandError
    "missing stdlib implementation"
    "--stdlib-implementation requires haskell or jazz"
    ["--stdlib-implementation"]
  corpusResult <- loadProgramCorpus
  corpus <- either (failTest . Text.unlines . map renderProgramCorpusViolation) pure corpusResult
  programCase <-
    maybe
      (failTest "missing text-processing case")
      pure
      (programCaseById "text-processing" corpus)
  mapM_
    ( \implementations ->
        mapM_
          (\group -> prepareBenchmark implementations group programCase >>= runPreparedBenchmark)
          [CompilationBenchmark, RuntimeBenchmark, WholeProgramBenchmark]
    )
    [ defaultLibraryImplementations {listImplementation = JazzImplementation},
      defaultLibraryImplementations {stdlibImplementation = JazzImplementation},
      LibraryImplementations JazzImplementation JazzImplementation
    ]

testCompilerScaleCommandRejection :: IO ()
testCompilerScaleCommandRejection = do
  assertCommandError
    "missing generated selector value"
    "--jazz-scale-case requires a value"
    ["--jazz-scale-case"]
  assertCommandError
    "duplicate generated selector"
    "duplicate --jazz-scale-case: sequential-polymorphic-bindings-0064"
    [ "--jazz-scale-case=sequential-polymorphic-bindings-0064",
      "--jazz-scale-case=sequential-polymorphic-bindings-0064"
    ]
  assertCommandError
    "mixed corpus and generated selectors"
    "--jazz-case and --jazz-scale-case cannot be combined"
    ["--jazz-case=identifier-classifier", "--jazz-scale-case=sequential-polymorphic-bindings-0064"]
  assertCommandError
    "smoke mode with generated selectors"
    "--jazz-smoke cannot select compiler scale cases"
    ["--jazz-smoke", "--jazz-scale-case=sequential-polymorphic-bindings-0064"]

assertCommandError :: Text -> Text -> [String] -> IO ()
assertCommandError label expected arguments =
  case parseBenchmarkCommand arguments of
    Left message -> assertEqual label expected message
    Right _ -> failTest ("expected benchmark command rejection: " <> label)

testCompilationSemantics :: IO ()
testCompilationSemantics =
  mapM_
    check
    [ ("sequential-polymorphic-bindings-0064", "(42, True)"),
      ("repeated-pair-types-0010", "1"),
      ("constructor-alternatives-0128", "1")
    ]
  where
    check (identifier, expected) = do
      programCase <- loadCompilerScaleCase identifier
      actual <- runCompilerScaleCase defaultLibraryImplementations programCase
      assertEqual identifier expected actual
      prepared <- prepareCompilerScaleBenchmark defaultLibraryImplementations CompilationBenchmark programCase
      runPreparedBenchmark prepared

testWideModuleFanoutSemantics :: IO ()
testWideModuleFanoutSemantics = do
  programCase <- loadCompilerScaleCase "wide-module-fanout-0008x0016"
  assertEqual "wide fanout virtual source count" 9 (compilerScaleCaseSourceCount programCase)
  actualOutput <- runCompilerScaleCase defaultLibraryImplementations programCase
  assertEqual "wide fanout output" "0" actualOutput
  prepared <- prepareCompilerScaleBenchmark defaultLibraryImplementations CompilationBenchmark programCase
  runPreparedBenchmark prepared
  lookupCase <- loadCompilerScaleCase "wide-module-fanout-0064x0001"
  assertEqual "lookup fanout virtual source count" 65 (compilerScaleCaseSourceCount lookupCase)
  lookupOutput <- runCompilerScaleCase defaultLibraryImplementations lookupCase
  assertEqual "lookup fanout output" "0" lookupOutput
  lookupPrepared <- prepareCompilerScaleBenchmark defaultLibraryImplementations CompilationBenchmark lookupCase
  runPreparedBenchmark lookupPrepared
  sharedCase <- loadCompilerScaleCase "shared-interface-fanout-0016x0016"
  assertEqual "shared-interface fanout virtual source count" 18 (compilerScaleCaseSourceCount sharedCase)
  sharedOutput <- runCompilerScaleCase defaultLibraryImplementations sharedCase
  assertEqual "shared-interface fanout output" "0" sharedOutput
  sharedPrepared <- prepareCompilerScaleBenchmark defaultLibraryImplementations CompilationBenchmark sharedCase
  runPreparedBenchmark sharedPrepared

testResolverFactRichSemantics :: IO ()
testResolverFactRichSemantics = do
  programCase <- loadCompilerScaleCase "resolver-fact-rich-0016"
  assertEqual "resolver fact-rich virtual source count" 3 (compilerScaleCaseSourceCount programCase)
  actualOutput <- runCompilerScaleCase defaultLibraryImplementations programCase
  assertEqual "resolver fact-rich output" "Token" actualOutput
  prepared <- prepareCompilerScaleBenchmark defaultLibraryImplementations CompilationBenchmark programCase
  runPreparedBenchmark prepared

testWideConstructorApplicationSemantics :: IO ()
testWideConstructorApplicationSemantics = do
  programCase <- loadCompilerScaleCase "wide-constructor-application-0032"
  assertEqual
    "wide constructor benchmark groups"
    [CompilationBenchmark, RuntimeBenchmark, WholeProgramBenchmark]
    (compilerScaleCaseBenchmarks programCase)
  actualOutput <- runCompilerScaleCase defaultLibraryImplementations programCase
  assertEqual "wide constructor output" "(<function>, (0, 16, 31))" actualOutput
  runtimePrepared <- prepareCompilerScaleBenchmark defaultLibraryImplementations RuntimeBenchmark programCase
  runPreparedBenchmark runtimePrepared

testCapabilityCandidateWidthRegistry :: IO ()
testCapabilityCandidateWidthRegistry =
  assertEqual
    "capability candidate width registry"
    [ ("capability-candidate-width-0016", 16, 1, [CompilationBenchmark, RuntimeBenchmark, WholeProgramBenchmark], "15"),
      ("capability-candidate-width-0032", 32, 1, [CompilationBenchmark, RuntimeBenchmark, WholeProgramBenchmark], "31"),
      ("capability-candidate-width-0064", 64, 1, [CompilationBenchmark, RuntimeBenchmark, WholeProgramBenchmark], "63"),
      ("capability-candidate-width-0128", 128, 1, [CompilationBenchmark, RuntimeBenchmark, WholeProgramBenchmark], "127")
    ]
    [ ( compilerScaleCaseIdentifier programCase,
        compilerScaleCaseSize programCase,
        compilerScaleCaseSourceCount programCase,
        compilerScaleCaseBenchmarks programCase,
        compilerScaleCaseExpectedOutput programCase
      )
    | programCase <- compilerScaleCases,
      compilerScaleCaseScenario programCase == CapabilityCandidateWidth
    ]

testCapabilityCandidateWidthSemantics :: IO ()
testCapabilityCandidateWidthSemantics = do
  programCase <- loadCompilerScaleCase "capability-candidate-width-0016"
  actualOutput <- runCompilerScaleCase defaultLibraryImplementations programCase
  assertEqual "capability candidate width final-target output" "15" actualOutput
  mapM_
    ( \benchmarkGroup -> do
        prepared <- prepareCompilerScaleBenchmark defaultLibraryImplementations benchmarkGroup programCase
        runPreparedBenchmark prepared
    )
    [CompilationBenchmark, RuntimeBenchmark, WholeProgramBenchmark]

testHostFreeOpaqueEnvironmentSemantics :: IO ()
testHostFreeOpaqueEnvironmentSemantics = do
  programCase <- loadCompilerScaleCase "host-free-opaque-environment-0064"
  assertEqual
    "host-free opaque environment benchmark groups"
    [RuntimeBenchmark, WholeProgramBenchmark]
    (compilerScaleCaseBenchmarks programCase)
  actualOutput <- runCompilerScaleCase defaultLibraryImplementations programCase
  assertEqual "host-free opaque environment output" "1" actualOutput
  runtimePrepared <- prepareCompilerScaleBenchmark defaultLibraryImplementations RuntimeBenchmark programCase
  runPreparedBenchmark runtimePrepared

testRecursiveComponentSemantics :: IO ()
testRecursiveComponentSemantics = do
  programCase <- loadCompilerScaleCase "recursive-components-0016"
  actualOutput <- runCompilerScaleCase defaultLibraryImplementations programCase
  assertEqual "inferred recursive component output" "(1, True)" actualOutput
  prepared <- prepareCompilerScaleBenchmark defaultLibraryImplementations CompilationBenchmark programCase
  runPreparedBenchmark prepared

testForwardBindingChainSemantics :: IO ()
testForwardBindingChainSemantics = do
  programCase <- loadCompilerScaleCase "forward-binding-chain-0128"
  actualOutput <- runCompilerScaleCase defaultLibraryImplementations programCase
  assertEqual "forward dependency chain output" "127" actualOutput
  prepared <- prepareCompilerScaleBenchmark defaultLibraryImplementations CompilationBenchmark programCase
  runPreparedBenchmark prepared

testConstrainedSignatureSemantics :: IO ()
testConstrainedSignatureSemantics = do
  programCase <- loadCompilerScaleCase "constrained-signatures-0032"
  assertEqual
    "constrained signature benchmark boundaries"
    [SourcePreparationBenchmark, CompilationBenchmark]
    (compilerScaleCaseBenchmarks programCase)
  actualOutput <- runCompilerScaleCase defaultLibraryImplementations programCase
  assertEqual "constrained signature output" "(1, True)" actualOutput
  preparedParsing <- prepareCompilerScaleBenchmark defaultLibraryImplementations SourcePreparationBenchmark programCase
  runPreparedBenchmark preparedParsing
  prepared <- prepareCompilerScaleBenchmark defaultLibraryImplementations CompilationBenchmark programCase
  runPreparedBenchmark prepared

testDeferredConstraintBurstSemantics :: IO ()
testDeferredConstraintBurstSemantics = do
  programCase <- loadCompilerScaleCase "deferred-constraint-burst-0128"
  actualOutput <- runCompilerScaleCase defaultLibraryImplementations programCase
  assertEqual
    "deferred constraint burst output"
    ("[" <> Text.intercalate ", " (replicate 128 "1") <> "]")
    actualOutput
  prepared <- prepareCompilerScaleBenchmark defaultLibraryImplementations CompilationBenchmark programCase
  runPreparedBenchmark prepared

testDeepNestedLambdaSemantics :: IO ()
testDeepNestedLambdaSemantics = do
  programCase <- loadCompilerScaleCase "deep-nested-lambdas-0016"
  assertEqual
    "deep nested lambda benchmark boundaries"
    [CompilationBenchmark, WholeProgramBenchmark]
    (compilerScaleCaseBenchmarks programCase)
  actualOutput <- runCompilerScaleCase defaultLibraryImplementations programCase
  assertEqual "deep nested lambda output" "(1, 16)" actualOutput
  prepared <- prepareCompilerScaleBenchmark defaultLibraryImplementations CompilationBenchmark programCase
  runPreparedBenchmark prepared
  preparedWholeProgram <- prepareCompilerScaleBenchmark defaultLibraryImplementations WholeProgramBenchmark programCase
  runPreparedBenchmark preparedWholeProgram

testLargeOperatorTableParsing :: IO ()
testLargeOperatorTableParsing = do
  programCase <- loadCompilerScaleCase "large-operator-tables-0016"
  prepared <- prepareCompilerScaleBenchmark defaultLibraryImplementations SourcePreparationBenchmark programCase
  runPreparedBenchmark prepared

testNestedBlocksParsing :: IO ()
testNestedBlocksParsing = do
  programCase <- loadCompilerScaleCase "nested-blocks-0016"
  prepared <- prepareCompilerScaleBenchmark defaultLibraryImplementations SourcePreparationBenchmark programCase
  runPreparedBenchmark prepared

testAmbiguousCaseArmPipesParsing :: IO ()
testAmbiguousCaseArmPipesParsing = do
  programCase <- loadCompilerScaleCase "ambiguous-case-arm-pipes-0064"
  assertEqual
    "ambiguous case-arm pipe benchmark boundary"
    [SourcePreparationBenchmark]
    (compilerScaleCaseBenchmarks programCase)
  assertEqual
    "ambiguous case-arm pipe source count"
    1
    (compilerScaleCaseSourceCount programCase)
  source <-
    case compilerScaleCaseEntrySource programCase of
      Nothing -> failTest "ambiguous case-arm pipe scale case is missing its entry source"
      Just value -> pure value
  surfaceProgram <-
    case parseSourceUnit Nothing source of
      Left diagnostic -> failTest ("ambiguous case-arm pipe source did not parse: " <> Text.pack (show diagnostic))
      Right value -> pure value
  case parsedSourceBody surfaceProgram of
    [ SLet
        bindingNode
        bindingName
        (ECase _ (ELit _ (LInt scrutinee)) (MatchRow _ (PWildcard _ :| []) Nothing body :| []))
      ] -> do
        assertEqual "ambiguous case-arm pipe binding" "ambiguousPipe" (identifierText bindingName)
        assertEqual "ambiguous case-arm pipe binding span" (rangeSpan 1 1 1 14) bindingNode
        assertEqual "ambiguous case-arm pipe scrutinee" 0 scrutinee
        case leftAssociatedPipeOperands body of
          Nothing -> failTest ("ambiguous case-arm pipe body was not exactly left-associated: " <> Text.pack (show body))
          Just operands -> assertEqual "ambiguous case-arm pipe operands" [0 .. 63] operands
    other ->
      failTest
        ( "ambiguous case-arm pipe source did not preserve exactly one wildcard arm: "
            <> Text.pack (show other)
        )
  prepared <- prepareCompilerScaleBenchmark defaultLibraryImplementations SourcePreparationBenchmark programCase
  runPreparedBenchmark prepared

leftAssociatedPipeOperands :: Expr 'Parsed -> Maybe [Integer]
leftAssociatedPipeOperands = go []
  where
    go :: [Integer] -> Expr 'Parsed -> Maybe [Integer]
    go trailingOperands expression = case expression of
      EChain _ (ELit _ (LInt first)) rest
        | all ((== "|") . identifierText . fst) rest ->
            (first :) . (<> trailingOperands) <$> traverse (literal . snd) (toList rest)
      ELit _ (LInt first) -> Just (first : trailingOperands)
      _ -> Nothing
    literal (ELit _ (LInt value)) = Just value
    literal _ = Nothing

testLongTokenStreamExactSize :: IO ()
testLongTokenStreamExactSize = assertExactTokenCount "long-token-stream-01024"

testTokenStreamControlsExactSize :: IO ()
testTokenStreamControlsExactSize =
  mapM_ assertExactTokenCount ["identifier-token-stream-01024", "literal-token-stream-01024"]

assertExactTokenCount :: Text -> IO ()
assertExactTokenCount identifier = do
  programCase <- loadCompilerScaleCase identifier
  source <-
    case compilerScaleCaseEntrySource programCase of
      Nothing -> failTest (identifier <> " is missing its entry source")
      Just value -> pure value
  tokens <-
    case tokenize Nothing source of
      Left diagnostic -> failTest (identifier <> " did not tokenize: " <> Text.pack (show diagnostic))
      Right values -> pure (lexedTokens values)
  assertEqual
    (identifier <> " token count")
    (compilerScaleCaseSize programCase)
    (length tokens)
  prepared <- prepareCompilerScaleBenchmark defaultLibraryImplementations SourcePreparationBenchmark programCase
  runPreparedBenchmark prepared

testCaseSelection :: IO ()
testCaseSelection = do
  corpus <- loadCheckedInCorpus
  selected <-
    case selectProgramCases ["identifier-classifier"] (programCorpusCases corpus) of
      Left message -> failTest message
      Right value -> pure value
  assertEqual "selected identifiers" ["identifier-classifier"] (map programCaseIdentifier selected)
  case selectProgramCases ["missing-case"] (programCorpusCases corpus) of
    Left message
      | "missing-case" `Text.isInfixOf` message -> pure ()
    other -> failTest ("expected unknown case rejection, got " <> Text.pack (show other))

testParsingSetupBoundary :: IO ()
testParsingSetupBoundary = do
  programCase <- loadCase "identifier-classifier"
  prepared <-
    prepareBenchmark
      defaultLibraryImplementations
      SourcePreparationBenchmark
      programCase {programCaseModuleRoot = "/path/that/cannot-resolve-modules"}
  runPreparedBenchmark prepared

testParsingSourceReadFailure :: IO ()
testParsingSourceReadFailure = do
  programCase <- loadCase "identifier-classifier"
  result <-
    try
      ( void
          ( prepareBenchmark
              defaultLibraryImplementations
              SourcePreparationBenchmark
              programCase {programCaseEntrySource = programCaseEntrySource programCase <> ".missing"}
          )
      ) ::
      IO (Either IOException ())
  case result of
    Left exception
      | "could not read corpus entry source for case 'identifier-classifier'"
          `Text.isInfixOf` Text.pack (show exception) ->
          pure ()
    Left exception ->
      failTest ("expected a structured entry-source read failure, got " <> Text.pack (show exception))
    Right () -> failTest "expected parsing setup to reject an unreadable entry source"

testModuleAwareCompilation :: IO ()
testModuleAwareCompilation = do
  programCase <- loadCase "mini-frontend"
  prepared <- prepareBenchmark defaultLibraryImplementations CompilationBenchmark programCase
  runPreparedBenchmark prepared

testPreparedModuleBenchmarkReruns :: IO ()
testPreparedModuleBenchmarkReruns =
  bracket createWorkspace removePathForcibly $ \root -> do
    programCase <- loadCase "identifier-classifier"
    let sourcePath = root </> "Main.jz"
    prepared <-
      prepareBenchmark
        defaultLibraryImplementations
        CompilationBenchmark
        programCase
          { programCaseModuleRoot = root,
            programCaseEntryModulePath = testModulePath "Main",
            programCaseEntrySource = sourcePath
          }
    TextIO.writeFile sourcePath "module Main { 1. }"
    runPreparedBenchmark prepared
    removeFile sourcePath
    result <- try (runPreparedBenchmark prepared) :: IO (Either IOException ())
    case result of
      Left exception
        | "unresolved import 'Main'" `Text.isInfixOf` Text.pack (show exception) -> pure ()
      Left exception -> failTest ("expected a fresh source-loading failure, got " <> Text.pack (show exception))
      Right () -> failTest "prepared module benchmark reused the previous run after its source disappeared"
  where
    createWorkspace = do
      temporaryRoot <- getTemporaryDirectory
      (path, handle) <- openTempFile temporaryRoot "jazz-benchmark-rerun"
      hClose handle
      removeFile path
      createDirectory path
      pure path

testRuntimeResultValidation :: IO ()
testRuntimeResultValidation = do
  programCase <- loadCase "identifier-classifier"
  prepared <-
    prepareBenchmark
      defaultLibraryImplementations
      RuntimeBenchmark
      programCase {programCaseExpectedStdout = "not the program output\n"}
  result <- try (runPreparedBenchmark prepared) :: IO (Either IOException ())
  case result of
    Left _ -> pure ()
    Right () -> failTest "expected the runtime benchmark to reject mismatched output"

loadCase :: Text -> IO ProgramCase
loadCase identifier = do
  corpus <- loadCheckedInCorpus
  case programCaseById identifier corpus of
    Nothing -> failTest ("missing checked-in corpus case: " <> identifier)
    Just programCase -> pure programCase

loadCompilerScaleCase :: Text -> IO CompilerScaleCase
loadCompilerScaleCase identifier =
  case selectCompilerScaleCases [identifier] compilerScaleCases of
    Left message -> failTest message
    Right [programCase] -> pure programCase
    Right selected ->
      failTest
        ( "expected one generated scale case for "
            <> identifier
            <> ", got "
            <> Text.pack (show (map compilerScaleCaseIdentifier selected))
        )

loadCheckedInCorpus :: IO ProgramCorpus
loadCheckedInCorpus = do
  result <- loadProgramCorpus
  case result of
    Left violations ->
      failTest
        ("could not load checked-in corpus:\n" <> Text.unlines (map renderProgramCorpusViolation violations))
    Right corpus -> pure corpus
