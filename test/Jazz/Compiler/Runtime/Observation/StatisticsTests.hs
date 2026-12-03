{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Runtime.Observation.StatisticsTests
  ( tests,
  )
where

import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad (forM_, void)
import Data.Aeson (eitherDecode, object, (.=))
import qualified Data.ByteString.Lazy.Char8 as LazyByteString
import qualified Data.IntMap.Lazy as LazyMap
import qualified Data.IntSet as IntSet
import Data.List (isInfixOf)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import Jazz.Compiler.AST
  ( Literal (..),
  )
import Jazz.Compiler.BuiltinCatalog
  ( BuiltinSymbol (BuiltinArguments, BuiltinFilter, BuiltinMap, BuiltinTextLength, BuiltinTextUnconsRaw),
    builtinSymbolKernelName,
  )
import Jazz.Compiler.Diagnostics
  ( diagnosticCode,
  )
import Jazz.Compiler.Diagnostics.Catalog (ErrorCode (E3021), errorCode)
import Jazz.Compiler.Driver
  ( CompilerOptions (..),
    RunResult,
    defaultCompilerOptions,
    runCompileErrors,
    runDiagnostics,
    runModuleGraph,
    runOutput,
    runRuntimeErrors,
    runRuntimeObservation,
    runSource,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Modules.Resolver (ModuleResolutionConfig (..))
import Jazz.Compiler.Modules.Runtime (ExecutableProgram (..), interpretExecutableProgram)
import Jazz.Compiler.Name
  ( mkIdentifier,
  )
import Jazz.Compiler.Runtime
  ( renderRuntimeValue,
  )
import qualified Jazz.Compiler.Runtime.Executable as Code
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.Runtime.Observation
  ( RuntimeCallableIdentity (..),
    RuntimeObservationReport (..),
    RuntimeObservationRequest (..),
    RuntimeObservationResult (..),
    RuntimeOutcome (..),
    RuntimeProfileEvent (..),
    RuntimeSemanticProfile (..),
    RuntimeStatistics (..),
    RuntimeTermination (..),
    emptyRuntimeStatistics,
    finishRuntimeObservationResult,
    initialRuntimeObservationState,
  )
import Jazz.Compiler.Runtime.Observation.ProfileEncoding (encodeRuntimeSemanticProfile)
import Jazz.Compiler.Runtime.Observation.Render
  ( encodeRuntimeObservationJson,
    renderRuntimeObservationHuman,
  )
import Jazz.Compiler.Semantics.Runtime.Fixtures
  ( FixtureExpr,
    caseArm,
    dataConstructor,
    expressionApply,
    expressionBlock,
    expressionConstructor,
    expressionKernelBinary,
    expressionLambda,
    expressionList,
    expressionLiteral,
    expressionPatternCase,
    expressionTuple,
    expressionVariable,
    patternLiteral,
    patternTuple,
    patternVariable,
    statementData,
    statementExpression,
    statementLet,
  )
import Jazz.Compiler.Semantics.Runtime.ResolvedFixture
import Jazz.Compiler.SourceRead (readSourceFile)
import Jazz.Compiler.SourceSpan (pointSpan)
import qualified Jazz.Compiler.TypeRepresentation as TypeRep
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    failTest,
    noPreludeOptions,
    testModulePath,
  )
import System.FilePath ((</>))

tests :: [NamedTest]
tests =
  [ ("default execution succeeds without an observation report", testDisabledBehavior),
    ("observed driver transports a report", testDriverTransport),
    ("recursive values detect demanded cycles in every observation mode", testRecursiveValueParity),
    ("observed module runtime shares one report", testModuleRuntimeTransport),
    ("literal evaluation records work without applications", testLiteralTransitions),
    ("scope actions preserve logical transitions and bounded continuation depth", testScopeActionAccounting),
    ("nested applications preserve profile accounting and bounded depth", testNestedApplicationAccounting),
    ("closure application records forcing and continuation depth", testClosureApplication),
    ("disabled and statistics-only execution leave callable identity lazy", testLazyCallableIdentity),
    ("observation finishing leaves unused outcomes and published payloads lazy", testLazyObservationOutcome),
    ("nested evaluator machines preserve outer continuation depth", testNestedContinuationDepth),
    ("builtin application is classified independently", testBuiltinApplication),
    ("arithmetic uses ordinary builtin calls", testArithmeticBuiltinApplication),
    ("callback builtins count saturation independently of list length", testCallbackBuiltinSaturation),
    ("constructor application is classified independently", testConstructorApplication),
    ("closures capture only the bindings their bodies reference", testClosureCaptureWidths),
    ("dictionary captures count retained references", testDictionaryTemplateCaptureWidths),
    ("capture counting leaves ordinary and method cells lazy", testCaptureCountingLeavesCellsLazy),
    ("declared right sections capture only their generated operands", testDeclaredRightSectionCaptureWidth),
    ("source values record each logical construction category", testSourceConstructions),
    ("builtin results record their logical constructions", testBuiltinConstructions),
    ("case evaluation records attempts, matches, and introduced bindings", testPatternStatistics),
    ("builtin calls and host operations remain distinct", testBuiltinAndHostStatistics),
    ("deferred binding caches distinguish misses and hits", testDeferredCacheHitAndMiss),
    ("literal and builtin bindings avoid deferred cache work", testDirectValueBindings),
    ("recursive deferred evaluation records its own cache outcome", testDeferredCacheRecursion),
    ("human statistics use stable meaningful labels", testHumanRenderer),
    ("JSON statistics encode each field independently", testJsonRenderer),
    ("runtime failure retains a partial report", testRuntimeFailureReport),
    ("compile failure has no runtime report", testCompileFailureHasNoReport)
  ]

testLazyObservationOutcome :: IO ()
testLazyObservationOutcome =
  forM_ [minBound .. maxBound] $ \request -> do
    let poison = error "unused observation payload demanded"
        result = finishRuntimeObservationResult (poison :: RuntimeOutcome ()) (initialRuntimeObservationState request)
        final = Code.Code (pointSpan 1 1) (Code.Constant (Code.TextConstant poison))
    assertEqual
      "statistics do not inspect the outcome"
      0
      (maybe 0 (runtimeEvaluatorTransitions . runtimeObservationStatistics) (runtimeObservationReport result))
    observed <-
      interpretExecutableProgram request disabledRuntimeHost $
        ExecutableProgram
          (Code.ScopeCode [] [] [] (Just final))
    void (evaluate (force (show (runtimeObservationReport observed))))
    case runtimeObservationOutcome observed of
      RuntimeOutcomeCompleted _ -> pure ()
      _ -> failTest "lazy observation did not complete"

testLazyCallableIdentity :: IO ()
testLazyCallableIdentity =
  forM_ [RuntimeObservationDisabled, RuntimeObservationStatistics] $ \request -> do
    result <- interpretExecutableProgram request disabledRuntimeHost executable
    case runtimeObservationOutcome result of
      RuntimeOutcomeCompleted program ->
        assertEqual "anonymous closure output" (Just "7") (renderRuntimeValue <$> program)
      _ -> failTest "anonymous closure did not complete"
    _ <- evaluate (force (show (runtimeObservationReport result)))
    pure ()
  where
    code = Code.Code (pointSpan 1 1)
    function =
      Code.FunctionCode
        0
        IntSet.empty
        (code (Code.Reference 0))
        (error "statistics-only execution demanded callable identity")
    application = code (Code.Apply (code (Code.Lambda function)) (code (Code.Constant (Code.IntegerConstant 7))))
    executable =
      ExecutableProgram (Code.ScopeCode [] [] [] (Just application))

testRecursiveValueParity :: IO ()
testRecursiveValueParity =
  forM_ cases $ \(source, expected) ->
    forM_ [RuntimeObservationDisabled, RuntimeObservationStatistics, RuntimeObservationProfile] $ \request -> do
      result <- runSource SourceIdentity.standaloneSourceFile (defaultCompilerOptions {compilerObservation = request}) disabledRuntimeHost source
      assertEqual (source <> " compile errors") [] (runCompileErrors result)
      case expected of
        Just output -> do
          assertEqual (source <> " runtime errors") [] (runRuntimeErrors result)
          assertEqual source (Just output) (runOutput result)
        Nothing ->
          assertEqual source [errorCode E3021] (map diagnosticCode (runRuntimeErrors result))
  where
    cases =
      [ (" x = 1.  x.", Just "1"),
        ( " x = 1.  if True then x else { __kernel_writeStdoutRaw! \"unused\". x. }.",
          Just "1"
        ),
        (" x = 1. y = x.  y.", Just "1"),
        (" x = { 1. }.  x.", Just "1"),
        (" x = y + 1. y = 1.  x.", Just "2"),
        (" x = if True then 1 else x.  x.", Just "1"),
        (" x = case 1 of { | 1 -> 2. | _ -> x. }.  x.", Just "2"),
        ( "make = \\(n) -> { held = n. \\(ignored) -> held. }. first = make 1. second = make 2. (first (), second ()).",
          Just "(1, 2)"
        ),
        ("if True then 1 else { f = \\(v) -> x. x = f 0. x. }.", Just "1"),
        (" f = \\(v) -> x. x = f 0. x.", Nothing),
        (" x = if True then y + 1 else 0. y = x. x.", Nothing)
      ]

testDisabledBehavior :: IO ()
testDisabledBehavior = do
  source <- readFixture "literal-success.jz"
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost source
  assertEqual "default diagnostics" [] (runDiagnostics result)
  assertEqual "default output" (Just "42") (runOutput result)
  assertEqual "disabled report" Nothing (runRuntimeObservation result)

testDriverTransport :: IO ()
testDriverTransport = do
  source <- readFixture "literal-success.jz"
  result <-
    runSource SourceIdentity.standaloneSourceFile (defaultCompilerOptions {compilerObservation = RuntimeObservationStatistics}) disabledRuntimeHost source
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "successful diagnostic stream" [] (runDiagnostics result)
  assertEqual "output" (Just "42") (runOutput result)
  report <- requireReport result
  assertEqual "successful termination" RuntimeSucceeded (runtimeObservationTermination report)
  assertPositive "driver transitions" (runtimeEvaluatorTransitions (runtimeObservationStatistics report))

testModuleRuntimeTransport :: IO ()
testModuleRuntimeTransport = do
  let fixtureRoot = "test/fixtures/runtime-observation/module-success"
      resolutionConfig =
        ModuleResolutionConfig
          { moduleRoots = [fixtureRoot </> "src"],
            moduleExtension = ".jz"
          }
      lookupSource = readSourceFile
  result <-
    runModuleGraph
      (defaultCompilerOptions {compilerObservation = RuntimeObservationStatistics})
      disabledRuntimeHost
      resolutionConfig
      (testModulePath "App::Main")
      lookupSource
  assertEqual "module compile errors" [] (runCompileErrors result)
  assertEqual "module runtime errors" [] (runRuntimeErrors result)
  assertEqual "module output" (Just "42") (runOutput result)
  report <- requireReport result
  assertEqual "module termination" RuntimeSucceeded (runtimeObservationTermination report)
  assertPositive "module transitions" (runtimeEvaluatorTransitions (runtimeObservationStatistics report))

testLiteralTransitions :: IO ()
testLiteralTransitions = do
  observed <- observeFixture RuntimeObservationStatistics (expressionLiteral (LInt 1))
  assertEqual
    "literal result"
    (RuntimeOutcomeCompleted (Just "1"))
    (fmap (fmap renderRuntimeValue) (runtimeObservationOutcome observed))
  report <- requireObservedReport observed
  let statistics = runtimeObservationStatistics report
  assertEqual "literal logical transitions" 3 (runtimeEvaluatorTransitions statistics)
  assertEqual "literal forced values" 0 (runtimeForcedValues statistics)
  assertEqual "literal applications" 0 (runtimeApplications statistics)
  assertEqual "literal continuation depth" 0 (runtimeMaximumContinuationDepth statistics)

testScopeActionAccounting :: IO ()
testScopeActionAccounting =
  forM_ [0, 1, 64] $ \count -> do
    let expression =
          expressionBlock
            ( replicate count (statementExpression (pointSpan 1 1) (expressionLiteral (LInt 1)))
                <> [statementExpression (pointSpan 2 1) (expressionLiteral (LInt 7))]
            )
    observed <- observeFixture RuntimeObservationStatisticsAndProfile expression
    assertEqual
      "scope result"
      (RuntimeOutcomeCompleted (Just "7"))
      (fmap (fmap renderRuntimeValue) (runtimeObservationOutcome observed))
    report <- requireObservedSuccess observed
    let statistics = runtimeObservationStatistics report
    assertEqual "scope logical transitions" (3 + 3 * fromIntegral count) (runtimeEvaluatorTransitions statistics)
    assertEqual "scope continuation depth" (if count == 0 then 0 else 1) (runtimeMaximumContinuationDepth statistics)
    assertEqual "scope final continuation depth" 0 (runtimeCurrentContinuationDepth statistics)
    profile <- requireObservedProfile report
    assertEqual
      "scope profile time"
      (runtimeEvaluatorTransitions statistics)
      (runtimeSemanticProfileEndValue profile)
    profileOnlyReport <- requireObservedSuccess =<< observeFixture RuntimeObservationProfile expression
    profileOnly <- requireObservedProfile profileOnlyReport
    assertEqual
      "scope profile accounting"
      (encodeRuntimeSemanticProfile profile)
      (encodeRuntimeSemanticProfile profileOnly)

testNestedApplicationAccounting :: IO ()
testNestedApplicationAccounting = do
  let expression = nestedIdentityApplication 64
  observed <- observeFixture RuntimeObservationStatisticsAndProfile expression
  assertEqual
    "nested application result"
    (RuntimeOutcomeCompleted (Just "7"))
    (fmap (fmap renderRuntimeValue) (runtimeObservationOutcome observed))
  report <- requireObservedReport observed
  let statistics = runtimeObservationStatistics report
  assertEqual "nested application logical transitions" (3 + 7 * 64) (runtimeEvaluatorTransitions statistics)
  assertEqual "nested application count" 64 (runtimeApplications statistics)
  assertEqual "nested closure application count" 64 (runtimeClosureApplications statistics)
  assertEqual "nested final continuation depth" 0 (runtimeCurrentContinuationDepth statistics)
  assertEqual
    "nested continuation depth is bounded by application depth"
    True
    (runtimeMaximumContinuationDepth statistics <= 64)
  profile <- requireObservedProfile report
  let closureFrames = [index | (index, ClosureCallable {}) <- zip [0 ..] (runtimeSemanticProfileFrames profile)]
  assertEqual
    "profile time agrees with recorded transitions"
    (runtimeEvaluatorTransitions statistics)
    (runtimeSemanticProfileEndValue profile)
  assertEqual
    "profile records every closure application"
    64
    (length [() | RuntimeProfileOpen index _ <- runtimeSemanticProfileEvents profile, index `elem` closureFrames])
  profileOnlyReport <-
    requireObservedSuccess
      =<< observeFixture RuntimeObservationProfile expression
  profileOnly <- requireObservedProfile profileOnlyReport
  assertEqual
    "nested profile bytes are independent of statistics collection"
    (encodeRuntimeSemanticProfile profile)
    (encodeRuntimeSemanticProfile profileOnly)

testClosureApplication :: IO ()
testClosureApplication = do
  let expression =
        expressionApply
          (expressionLambda "value" (expressionVariable "value"))
          (expressionLiteral (LInt 7))
  observed <- observeFixture RuntimeObservationStatistics expression
  report <- requireObservedSuccess observed
  let statistics = runtimeObservationStatistics report
  assertEqual "closure applications" 1 (runtimeClosureApplications statistics)
  assertEqual "builtin applications" 0 (runtimeBuiltinApplications statistics)
  assertPositive "forced values" (runtimeForcedValues statistics)
  assertPositive "maximum continuation depth" (runtimeMaximumContinuationDepth statistics)
  assertEqual "final continuation depth" 0 (runtimeCurrentContinuationDepth statistics)

testNestedContinuationDepth :: IO ()
testNestedContinuationDepth = do
  let value = expressionLiteral (LInt 7)
      callback =
        expressionLambda
          "value"
          (expressionList [expressionList [expressionList [expressionVariable "value"]]])
  directStatistics <- statisticsFor (expressionApply callback value)
  nestedStatistics <-
    statisticsFor
      ( expressionApply
          (expressionApply (kernelBuiltin BuiltinMap) callback)
          (expressionList [value, value])
      )
  assertEqual
    "higher-order callback adds its implicit outer continuation"
    (runtimeMaximumContinuationDepth directStatistics + 1)
    (runtimeMaximumContinuationDepth nestedStatistics)
  assertEqual
    "nested evaluation restores final continuation depth"
    0
    (runtimeCurrentContinuationDepth nestedStatistics)

testBuiltinApplication :: IO ()
testBuiltinApplication = do
  let expression =
        expressionApply
          (expressionVariable (mkIdentifier (builtinSymbolKernelName BuiltinTextLength)))
          (expressionLiteral (LText "Jazz"))
  observed <- observeFixture RuntimeObservationStatistics expression
  report <- requireObservedSuccess observed
  let statistics = runtimeObservationStatistics report
  assertEqual "builtin applications" 1 (runtimeBuiltinApplications statistics)
  assertEqual "closure applications" 0 (runtimeClosureApplications statistics)
  assertEqual "total applications" 1 (runtimeApplications statistics)

testArithmeticBuiltinApplication :: IO ()
testArithmeticBuiltinApplication = do
  statistics <- statisticsFor (expressionKernelBinary "+" (expressionLiteral (LInt 1)) (expressionLiteral (LInt 2)))
  assertEqual "arithmetic builtin applications" 2 (runtimeBuiltinApplications statistics)
  assertEqual "arithmetic total applications" 2 (runtimeApplications statistics)
  assertEqual "arithmetic builtin calls" 1 (runtimeBuiltinCalls statistics)

testCallbackBuiltinSaturation :: IO ()
testCallbackBuiltinSaturation =
  forM_ [BuiltinMap, BuiltinFilter] $ \symbol ->
    forM_ [Nothing, Just [], Just [expressionLiteral (LInt 7)]] $ \elements -> do
      let callback =
            expressionLambda "value" $
              if symbol == BuiltinMap then expressionVariable "value" else expressionLiteral (LBool True)
          partial = expressionApply (kernelBuiltin symbol) callback
          expression = maybe partial (expressionApply partial . expressionList) elements
          expectedCalls = maybe 0 (const 1) elements
          expectedCallbacks = maybe 0 (fromIntegral . length) elements
      statistics <- statisticsFor expression
      assertEqual "partial/empty/nonempty builtin calls" expectedCalls (runtimeBuiltinCalls statistics)
      assertEqual "callback invocations" expectedCallbacks (runtimeClosureApplications statistics)

testConstructorApplication :: IO ()
testConstructorApplication = do
  let expression =
        expressionBlock
          [ statementData
              (pointSpan 1 1)
              "Box"
              []
              [dataConstructor "Box" [(TypeRep.SemanticNumeric TypeRep.NumericInt64)]],
            statementExpression
              (pointSpan 2 1)
              (expressionApply (expressionConstructor "Box") (expressionLiteral (LInt 1)))
          ]
  observed <- observeFixture RuntimeObservationStatistics expression
  report <- requireObservedSuccess observed
  let statistics = runtimeObservationStatistics report
  assertEqual "constructor applications" 1 (runtimeConstructorApplications statistics)
  assertEqual "total applications" 1 (runtimeApplications statistics)

testClosureCaptureWidths :: IO ()
testClosureCaptureWidths = do
  zero <- statisticsFor (expressionLambda "value" (expressionVariable "value"))
  one <-
    statisticsFor
      ( expressionBlock
          [ statementLet "first" (pointSpan 1 1) (expressionLiteral (LInt 1)),
            statementExpression (pointSpan 2 1) (expressionLambda "value" (expressionVariable "first"))
          ]
      )
  multiple <-
    statisticsFor
      ( expressionBlock
          [ statementLet "first" (pointSpan 1 1) (expressionLiteral (LInt 1)),
            statementLet "second" (pointSpan 2 1) (expressionLiteral (LInt 2)),
            statementExpression (pointSpan 3 1) (expressionLambda "value" (expressionTuple [expressionVariable "first", expressionVariable "second"]))
          ]
      )
  oneAmongUnused <-
    statisticsFor
      ( expressionBlock
          [ statementLet "unusedBefore" (pointSpan 1 1) (expressionLiteral (LInt 0)),
            statementLet "captured" (pointSpan 2 1) (expressionLiteral (LInt 1)),
            statementLet "unusedAfter" (pointSpan 3 1) (expressionLiteral (LInt 2)),
            statementExpression (pointSpan 4 1) (expressionLambda "value" (expressionVariable "captured"))
          ]
      )
  assertEqual "zero-capture closures" 1 (runtimeClosuresCreated zero)
  assertEqual "zero captured bindings" 0 (runtimeBindingsCaptured zero)
  assertEqual "zero maximum capture width" 0 (runtimeMaximumCaptureWidth zero)
  assertEqual "one-capture closures" 1 (runtimeClosuresCreated one)
  assertEqual "one captured binding" 1 (runtimeBindingsCaptured one)
  assertEqual "one maximum capture width" 1 (runtimeMaximumCaptureWidth one)
  assertEqual "multiple-capture closures" 1 (runtimeClosuresCreated multiple)
  assertEqual "multiple captured bindings" 2 (runtimeBindingsCaptured multiple)
  assertEqual "multiple maximum capture width" 2 (runtimeMaximumCaptureWidth multiple)
  assertEqual "one-among-unused closures" 1 (runtimeClosuresCreated oneAmongUnused)
  assertEqual "one binding captured among unused bindings" 1 (runtimeBindingsCaptured oneAmongUnused)
  assertEqual "one-among-unused maximum capture width" 1 (runtimeMaximumCaptureWidth oneAmongUnused)

testDictionaryTemplateCaptureWidths :: IO ()
testDictionaryTemplateCaptureWidths = mapM_ checkCapture cases
  where
    checkCapture (label, width, source) = do
      result <-
        runSource
          SourceIdentity.standaloneSourceFile
          (noPreludeOptions {compilerObservation = RuntimeObservationStatistics})
          disabledRuntimeHost
          (Text.unlines source)
      assertEqual (label <> " compile errors") [] (runCompileErrors result)
      assertEqual (label <> " runtime errors") [] (runRuntimeErrors result)
      statistics <- runtimeObservationStatistics <$> requireReport result
      assertEqual (label <> " closures") 1 (runtimeClosuresCreated statistics)
      assertEqual (label <> " captured slots") width (runtimeBindingsCaptured statistics)
      assertEqual (label <> " maximum capture width") width (runtimeMaximumCaptureWidth statistics)
    cases =
      [ ( "one captured method from a two-method implementation",
          1,
          [ "class C(a) { first : a -> a. second : a -> a. }.",
            "impl C(Int) { first = \\(x) -> x. second = \\(x) -> x. }.",
            "f : Int -> Int. f = \\(x) -> first x. f."
          ]
        ),
        ( "default-only methods",
          2,
          [ "class C(a) {",
            "first : a -> a. second : a -> a.",
            "first = \\(x) -> x. second = \\(x) -> first x.",
            "}.",
            "impl C(Int) { }.",
            "f : Int -> Int. f = \\(x) -> first (second x). f."
          ]
        ),
        ( "marker evidence",
          1,
          [ "class Marker(a) { }. impl Marker(Int) { }.",
            "identity : @{Marker(a)}: a -> a. identity = \\(x) -> x.",
            "f : Int -> Int. f = \\(x) -> identity @Int x. f."
          ]
        )
      ]

testCaptureCountingLeavesCellsLazy :: IO ()
testCaptureCountingLeavesCellsLazy =
  assertEqual "retained references" 3 (LazyMap.size captured)
  where
    captured =
      LazyMap.fromList
        [(reference, error "capture counting forced a cell") | reference <- [0 .. 2]]

testDeclaredRightSectionCaptureWidth :: IO ()
testDeclaredRightSectionCaptureWidth = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      (noPreludeOptions {compilerObservation = RuntimeObservationStatistics})
      disabledRuntimeHost
      "operator %% tier 2. unused = 0. (%%) = \\(left, right) -> left. (%% 2)."
  assertEqual "section compile errors" [] (runCompileErrors result)
  assertEqual "section runtime errors" [] (runRuntimeErrors result)
  statistics <- runtimeObservationStatistics <$> requireReport result
  assertEqual "right-section maximum capture width" 2 (runtimeMaximumCaptureWidth statistics)

testSourceConstructions :: IO ()
testSourceConstructions = do
  statistics <-
    statisticsFor
      ( expressionBlock
          [ statementData
              (pointSpan 1 1)
              "Box"
              []
              [dataConstructor "Box" [(TypeRep.SemanticNumeric TypeRep.NumericInt64)]],
            statementExpression
              (pointSpan 2 1)
              ( expressionTuple
                  [ expressionList [expressionLiteral (LInt 1), expressionLiteral (LInt 2)],
                    expressionApply (expressionConstructor "Box") (expressionLiteral (LInt 3))
                  ]
              )
          ]
      )
  assertEqual "list cells" 2 (runtimeListCellsConstructed statistics)
  assertEqual "tuples" 1 (runtimeTuplesConstructed statistics)
  assertEqual "saturated ADT values" 1 (runtimeSaturatedAdtValuesConstructed statistics)

testBuiltinConstructions :: IO ()
testBuiltinConstructions = do
  statistics <-
    statisticsFor
      ( expressionApply
          (kernelBuiltin BuiltinTextUnconsRaw)
          (expressionLiteral (LText "Jazz"))
      )
  assertEqual "builtin list cells" 1 (runtimeListCellsConstructed statistics)
  assertEqual "builtin tuples" 1 (runtimeTuplesConstructed statistics)

testPatternStatistics :: IO ()
testPatternStatistics = do
  statistics <-
    statisticsFor
      ( expressionPatternCase
          (expressionTuple [expressionLiteral (LInt 1), expressionLiteral (LInt 2)])
          [ caseArm (patternLiteral (LInt 0)) Nothing (expressionLiteral (LInt 0)),
            caseArm (patternTuple [patternVariable "left", patternVariable "right"]) Nothing (expressionVariable "left")
          ]
      )
  assertEqual "pattern attempts" 2 (runtimePatternAttempts statistics)
  assertEqual "pattern matches" 1 (runtimePatternMatches statistics)
  assertEqual "pattern bindings" 2 (runtimePatternBindings statistics)

testBuiltinAndHostStatistics :: IO ()
testBuiltinAndHostStatistics = do
  pureBuiltin <-
    statisticsFor
      ( expressionApply
          (kernelBuiltin BuiltinTextLength)
          (expressionLiteral (LText "Jazz"))
      )
  hostBuiltin <-
    statisticsFor
      ( expressionApply
          (kernelBuiltin BuiltinArguments)
          (expressionTuple [])
      )
  assertEqual "pure builtin calls" 1 (runtimeBuiltinCalls pureBuiltin)
  assertEqual "pure builtin host operations" 0 (runtimeHostOperations pureBuiltin)
  assertEqual "host builtin calls" 1 (runtimeBuiltinCalls hostBuiltin)
  assertEqual "host builtin host operations" 1 (runtimeHostOperations hostBuiltin)

testDeferredCacheHitAndMiss :: IO ()
testDeferredCacheHitAndMiss = do
  let fixtureRoot = "test/fixtures/runtime-observation/module-cache"
      resolutionConfig =
        ModuleResolutionConfig
          { moduleRoots = [fixtureRoot </> "src"],
            moduleExtension = ".jz"
          }
      lookupSource = readSourceFile
  result <-
    runModuleGraph
      (noPreludeOptions {compilerObservation = RuntimeObservationStatistics})
      disabledRuntimeHost
      resolutionConfig
      (testModulePath "App::Main")
      lookupSource
  report <- requireReport result
  let statistics = runtimeObservationStatistics report
  assertEqual "cache misses" 1 (runtimeDeferredCacheMisses statistics)
  assertEqual "cache hits" 1 (runtimeDeferredCacheHits statistics)
  assertEqual "recursive cache evaluations" 0 (runtimeDeferredCacheRecursiveEvaluations statistics)

testDirectValueBindings :: IO ()
testDirectValueBindings = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      (noPreludeOptions {compilerObservation = RuntimeObservationStatisticsAndProfile})
      disabledRuntimeHost
      "answer = 42. length = __kernel_textLength. (answer, answer, length \"abc\")."
  assertEqual "direct binding diagnostics" [] (runDiagnostics result)
  assertEqual "direct binding output" (Just "(42, 42, 3)") (runOutput result)
  report <- requireReport result
  let statistics = runtimeObservationStatistics report
  assertEqual "direct binding cache misses" 0 (runtimeDeferredCacheMisses statistics)
  assertEqual "direct binding cache hits" 0 (runtimeDeferredCacheHits statistics)
  assertEqual "direct builtin calls" 1 (runtimeBuiltinCalls statistics)
  profile <- requireObservedProfile report
  assertEqual
    "direct builtin identity"
    [RootCallable, BuiltinCallable BuiltinTextLength]
    (runtimeSemanticProfileFrames profile)

testDeferredCacheRecursion :: IO ()
testDeferredCacheRecursion = do
  observed <-
    observeFixture
      RuntimeObservationStatistics
      ( expressionBlock
          [ statementLet "loop" (pointSpan 1 1) (expressionVariable "loop"),
            statementExpression (pointSpan 2 1) (expressionVariable "loop")
          ]
      )
  case runtimeObservationOutcome observed of
    RuntimeOutcomeFailed _ -> pure ()
    outcome -> failTest ("expected recursive evaluation failure, got " <> Text.pack (show outcome))
  report <- requireObservedReport observed
  let statistics = runtimeObservationStatistics report
  assertEqual "recursive cache misses" 1 (runtimeDeferredCacheMisses statistics)
  assertEqual "recursive cache evaluations" 1 (runtimeDeferredCacheRecursiveEvaluations statistics)

testHumanRenderer :: IO ()
testHumanRenderer = do
  let rendered = renderRuntimeObservationHuman zeroReport
  assertTextContains "human termination" "termination: succeeded" rendered
  assertTextContains "human transition label" "evaluator transitions: 0" rendered
  assertTextContains "human cache label" "deferred cache recursive evaluations: 0" rendered

testJsonRenderer :: IO ()
testJsonRenderer = do
  let statistics =
        RuntimeStatistics
          { runtimeEvaluatorTransitions = 1,
            runtimeForcedValues = 2,
            runtimeApplications = 3,
            runtimeClosureApplications = 4,
            runtimeBuiltinApplications = 5,
            runtimeConstructorApplications = 6,
            runtimeMethodApplications = 7,
            runtimeCurrentContinuationDepth = 8,
            runtimeMaximumContinuationDepth = 9,
            runtimeClosuresCreated = 10,
            runtimeBindingsCaptured = 11,
            runtimeMaximumCaptureWidth = 12,
            runtimeListCellsConstructed = 13,
            runtimeTuplesConstructed = 14,
            runtimeSaturatedAdtValuesConstructed = 15,
            runtimePatternAttempts = 16,
            runtimePatternMatches = 17,
            runtimePatternBindings = 18,
            runtimeBuiltinCalls = 19,
            runtimeHostOperations = 20,
            runtimeDeferredCacheHits = 21,
            runtimeDeferredCacheMisses = 22,
            runtimeDeferredCacheRecursiveEvaluations = 23
          }
      expectedStatistics =
        object
          [ "evaluatorTransitions" .= (1 :: Int),
            "forcedValues" .= (2 :: Int),
            "applications" .= (3 :: Int),
            "closureApplications" .= (4 :: Int),
            "builtinApplications" .= (5 :: Int),
            "constructorApplications" .= (6 :: Int),
            "methodApplications" .= (7 :: Int),
            "currentContinuationDepth" .= (8 :: Int),
            "maximumContinuationDepth" .= (9 :: Int),
            "closuresCreated" .= (10 :: Int),
            "bindingsCaptured" .= (11 :: Int),
            "maximumCaptureWidth" .= (12 :: Int),
            "listCellsConstructed" .= (13 :: Int),
            "tuplesConstructed" .= (14 :: Int),
            "saturatedAdtValuesConstructed" .= (15 :: Int),
            "patternAttempts" .= (16 :: Int),
            "patternMatches" .= (17 :: Int),
            "patternBindings" .= (18 :: Int),
            "builtinCalls" .= (19 :: Int),
            "hostOperations" .= (20 :: Int),
            "deferredCacheHits" .= (21 :: Int),
            "deferredCacheMisses" .= (22 :: Int),
            "deferredCacheRecursiveEvaluations" .= (23 :: Int)
          ]
      expected =
        object
          [ "schemaVersion" .= (2 :: Int),
            "termination" .= ("succeeded" :: Text),
            "statistics" .= expectedStatistics
          ]
      encoded = encodeRuntimeObservationJson (zeroReport {runtimeObservationStatistics = statistics})
  assertEqual "JSON fields" (Right expected) (eitherDecode encoded)
  assertLazyBytesContain "JSON explicit zero" "\"closuresCreated\":0" (encodeRuntimeObservationJson zeroReport)
  assertEqual "compact JSON" False (LazyByteString.elem '\n' encoded)

testRuntimeFailureReport :: IO ()
testRuntimeFailureReport = do
  source <- readFixture "runtime-failure.jz"
  result <-
    runSource SourceIdentity.standaloneSourceFile (defaultCompilerOptions {compilerObservation = RuntimeObservationStatistics}) disabledRuntimeHost source
  assertEqual "compile errors" [] (runCompileErrors result)
  case runRuntimeErrors result of
    [] -> failTest "expected a runtime diagnostic"
    _ -> pure ()
  assertEqual "runtime failure stream" (runRuntimeErrors result) (runDiagnostics result)
  report <- requireReport result
  assertEqual "failed termination" RuntimeFailed (runtimeObservationTermination report)
  assertPositive "partial transitions" (runtimeEvaluatorTransitions (runtimeObservationStatistics report))

testCompileFailureHasNoReport :: IO ()
testCompileFailureHasNoReport = do
  source <- readFixture "compile-failure.jz"
  result <-
    runSource SourceIdentity.standaloneSourceFile (defaultCompilerOptions {compilerObservation = RuntimeObservationStatistics}) disabledRuntimeHost source
  case runCompileErrors result of
    [] -> failTest "expected a compile diagnostic"
    _ -> pure ()
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "compile failure stream" (runCompileErrors result) (runDiagnostics result)
  assertEqual "runtime report" Nothing (runRuntimeObservation result)

requireReport :: RunResult -> IO RuntimeObservationReport
requireReport result =
  case runRuntimeObservation result of
    Nothing -> failTest "expected a runtime observation report"
    Just report -> pure report

requireObservedReport :: RuntimeObservationResult value -> IO RuntimeObservationReport
requireObservedReport observed =
  case runtimeObservationReport observed of
    Nothing -> failTest "expected a direct runtime observation report"
    Just report -> pure report

requireObservedSuccess :: RuntimeObservationResult value -> IO RuntimeObservationReport
requireObservedSuccess observed = do
  case runtimeObservationOutcome observed of
    RuntimeOutcomeCompleted _ -> pure ()
    RuntimeOutcomeFailed diagnostic ->
      failTest ("expected runtime success, got diagnostic " <> Text.pack (show diagnostic))
    RuntimeOutcomeExited status ->
      failTest ("expected runtime success, got exit status " <> Text.pack (show status))
  requireObservedReport observed

requireObservedProfile :: RuntimeObservationReport -> IO RuntimeSemanticProfile
requireObservedProfile report =
  case runtimeObservationProfile report of
    Nothing -> failTest "expected a semantic runtime profile"
    Just profile -> pure profile

assertPositive :: (Ord number, Num number, Show number) => Text -> number -> IO ()
assertPositive label value =
  if value > 0
    then pure ()
    else failTest (label <> ": expected a positive value, got " <> Text.pack (show value))

statisticsFor :: FixtureExpr -> IO RuntimeStatistics
statisticsFor expression = do
  report <- requireObservedSuccess =<< observeFixture RuntimeObservationStatistics expression
  pure (runtimeObservationStatistics report)

kernelBuiltin :: BuiltinSymbol -> FixtureExpr
kernelBuiltin = expressionVariable . mkIdentifier . builtinSymbolKernelName

nestedIdentityApplication :: Int -> FixtureExpr
nestedIdentityApplication depth =
  foldr
    (\_ argument -> expressionApply identity argument)
    (expressionLiteral (LInt 7))
    [1 .. depth]
  where
    identity = expressionLambda "value" (expressionVariable "value")

zeroReport :: RuntimeObservationReport
zeroReport =
  RuntimeObservationReport
    { runtimeObservationTermination = RuntimeSucceeded,
      runtimeObservationStatistics = emptyRuntimeStatistics,
      runtimeObservationProfile = Nothing
    }

assertTextContains :: Text -> Text -> Text -> IO ()
assertTextContains label expected actual =
  if expected `Text.isInfixOf` actual
    then pure ()
    else failTest (label <> ": expected " <> Text.pack (show expected) <> " in " <> Text.pack (show actual))

assertLazyBytesContain :: Text -> LazyByteString.ByteString -> LazyByteString.ByteString -> IO ()
assertLazyBytesContain label expected actual =
  if LazyByteString.unpack expected `isInfixOf` LazyByteString.unpack actual
    then pure ()
    else failTest (label <> ": expected " <> Text.pack (show expected) <> " in " <> Text.pack (show actual))

readFixture :: FilePath -> IO Text
readFixture name = TextIO.readFile ("test/fixtures/runtime-observation/" <> name)
