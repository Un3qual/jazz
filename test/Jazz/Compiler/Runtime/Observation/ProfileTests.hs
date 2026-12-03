{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Runtime.Observation.ProfileTests
  ( tests,
  )
where

import Control.Exception (evaluate)
import Data.Aeson (eitherDecode, withObject, (.:))
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString.Lazy as LazyByteString
import qualified Data.IntMap.Strict as IntMap
import Data.List (find)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.AST
  ( Literal (..),
  )
import Jazz.Compiler.BuiltinCatalog
  ( BuiltinSymbol (BuiltinAdd, BuiltinArguments, BuiltinHd, BuiltinTextLength),
    builtinSymbolKernelName,
  )
import Jazz.Compiler.Diagnostics.Warnings (defaultWarningSettings)
import Jazz.Compiler.Driver
  ( CompilerOptions (..),
    PreludeSource (PreludeAbsent),
    RunResult,
    buildSourceProgram,
    runCompileErrors,
    runModuleGraph,
    runOutput,
    runRuntimeErrors,
    runRuntimeObservation,
    runSource,
  )
import Jazz.Compiler.Modules.Compiler (BuildResult (..))
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Modules.Resolver (ModuleResolutionConfig (..))
import Jazz.Compiler.Modules.Runtime
  ( ExecutableProgram (executableScope),
    compiledExecutable,
  )
import Jazz.Compiler.Name
  ( mkIdentifier,
    renderName,
  )
import Jazz.Compiler.Runtime (renderRuntimeValue)
import Jazz.Compiler.Runtime.Engine (evaluateScope)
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
    finishRuntimeObservationResult,
    initialRuntimeObservationState,
    runtimeCallableDisplayName,
  )
import Jazz.Compiler.Runtime.Observation.ProfileEncoding
  ( encodeRuntimeSemanticProfile,
  )
import Jazz.Compiler.Runtime.Outcome (runtimeControlOutcome)
import Jazz.Compiler.Runtime.ScopeCells (newMemoAllocator)
import Jazz.Compiler.Semantics.Runtime.Fixtures
  ( FixtureExpr,
    dataConstructor,
    expressionApply,
    expressionBlock,
    expressionConstructor,
    expressionKernelBinary,
    expressionLambda,
    expressionList,
    expressionLiteral,
    expressionTuple,
    expressionVariable,
    statementData,
    statementExpression,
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
  [ ("tail calls replace live profile frames and retain history", testTailProfile),
    ("semantic profiles use balanced Speedscope evented structure", testProfileStructure),
    ("semantic profile frames classify core callable kinds", testCallableIdentities),
    ("named closure frames use fully qualified binding identities", testNamedClosureIdentity),
    ("aliases preserve the original callable identity", testAliasIdentity),
    ("profiles distinguish implementation bodies and share inherited defaults", testMethodBodies),
    ("semantic profile encoding is byte deterministic", testProfileDeterminism),
    ("observation snapshots extend and branch without changing prior history", testResumedProfile),
    ("runtime failures close frames and mark profiles incomplete", testFailureProfile)
  ]

testProfileStructure :: IO ()
testProfileStructure = do
  report <-
    reportFor
      RuntimeObservationStatisticsAndProfile
      (expressionApply (expressionLambda "value" (expressionVariable "value")) (expressionLiteral (LInt 7)))
  profile <- requireProfile report
  assertEqual "profile termination" RuntimeSucceeded (runtimeSemanticProfileTermination profile)
  assertEqual
    "profile logical end"
    (runtimeEvaluatorTransitions (runtimeObservationStatistics report))
    (runtimeSemanticProfileEndValue profile)
  case runtimeSemanticProfileFrames profile of
    RootCallable : _ -> pure ()
    frames -> failTest ("expected root frame first, got " <> Text.pack (show frames))
  assertBalancedEvents profile
  assertProfileJson "Jazz runtime" profile

testCallableIdentities :: IO ()
testCallableIdentities = do
  closureProfile <- profileFor (expressionApply (expressionLambda "value" (expressionVariable "value")) (expressionLiteral (LInt 1)))
  builtinProfile <-
    profileFor
      (expressionApply (kernelBuiltin BuiltinTextLength) (expressionLiteral (LText "Jazz")))
  operatorProfile <- profileFor (expressionKernelBinary "+" (expressionLiteral (LInt 1)) (expressionLiteral (LInt 2)))
  constructorProfile <-
    profileFor
      ( expressionBlock
          [ statementData
              (pointSpan 1 1)
              "Box"
              []
              [dataConstructor "Box" [(TypeRep.SemanticNumeric TypeRep.NumericInt64)]],
            statementExpression (pointSpan 2 1) (expressionApply (expressionConstructor "Box") (expressionLiteral (LInt 1)))
          ]
      )
  methodResult <-
    runSource
      SourceIdentity.standaloneSourceFile
      (noPreludeOptions {compilerObservation = RuntimeObservationProfile})
      disabledRuntimeHost
      "class Probe(a) { identity : a -> Bool. }. impl Probe(Int) { identity = \\(item) -> True. }. impl Probe(UInt8) { identity = \\(item) -> False. }. (Probe::identity 1)."
  assertEqual "method compile errors" [] (runCompileErrors methodResult)
  methodProfile <- requireRunReport methodResult >>= requireProfile
  assertEqual "method profile termination" RuntimeSucceeded (runtimeSemanticProfileTermination methodProfile)
  generatedResult <-
    runSource
      SourceIdentity.standaloneSourceFile
      (noPreludeOptions {compilerObservation = RuntimeObservationProfile})
      disabledRuntimeHost
      "operator %% tier 2. (%%) = \\(left, right) -> left. (%% 2) 1."
  assertEqual "section compile errors" [] (runCompileErrors generatedResult)
  generatedProfile <- requireRunReport generatedResult >>= requireProfile
  assertEqual "section profile termination" RuntimeSucceeded (runtimeSemanticProfileTermination generatedProfile)
  hostProfile <- profileFor (expressionApply (kernelBuiltin BuiltinArguments) (expressionTuple []))
  assertHasIdentity "closure identity" isClosure closureProfile
  assertHasIdentity "builtin identity" (== BuiltinCallable BuiltinTextLength) builtinProfile
  assertHasIdentity "arithmetic builtin identity" (== BuiltinCallable (BuiltinAdd TypeRep.NumericInt64)) operatorProfile
  assertHasIdentity "constructor identity" isBoxConstructor constructorProfile
  assertHasIdentity
    "method identity"
    ( \case
        MethodCallable _ "Probe::identity" -> True
        _ -> False
    )
    methodProfile
  assertHasIdentity
    "generated-section identity"
    ( \case
        ClosureCallable _ name _ _ -> "<lambda " `Text.isPrefixOf` name
        _ -> False
    )
    generatedProfile
  assertHasIdentity "host identity" (== HostCallable "arguments") hostProfile
  where
    isClosure identity =
      case identity of
        ClosureCallable _ name 1 "value" -> "<lambda " `Text.isPrefixOf` name
        _ -> False
    isBoxConstructor identity =
      case identity of
        ConstructorCallable name -> "Box" `Text.isSuffixOf` renderName name
        _ -> False

testNamedClosureIdentity :: IO ()
testNamedClosureIdentity = do
  let fixtureRoot = "test/fixtures/runtime-observation/module-profile"
      resolutionConfig =
        ModuleResolutionConfig
          { moduleRoots = [fixtureRoot </> "src"],
            moduleExtension = ".jz"
          }
      lookupSource = readSourceFile
  result <-
    runModuleGraph
      (noPreludeOptions {compilerObservation = RuntimeObservationProfile})
      disabledRuntimeHost
      resolutionConfig
      (testModulePath "App::Main")
      lookupSource
  report <- requireRunReport result
  profile <- requireProfile report
  assertHasIdentity
    "fully qualified first curried stage"
    ( \case
        ClosureCallable _ "App::Main::identity" 1 "left" -> True
        _ -> False
    )
    profile
  assertHasIdentity
    "fully qualified second curried stage"
    ( \case
        ClosureCallable _ "App::Main::identity" 2 "right" -> True
        _ -> False
    )
    profile

testMethodBodies :: IO ()
testMethodBodies = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      (noPreludeOptions {compilerObservation = RuntimeObservationProfile})
      disabledRuntimeHost
      ( Text.unwords
          [ "class Probe(a) { pick : a -> Int. }.",
            "impl Probe(Int) { pick = \\(x) -> 1. }.",
            "impl Probe(Bool) { pick = \\(x) -> 2. }.",
            "class Shared(a) { same : a -> Bool. same = \\(x) -> True. }.",
            "impl Shared(Int) { }. impl Shared(Bool) { }.",
            "(Probe::pick 1, Probe::pick True, Probe::pick 2, Shared::same 1, Shared::same False)."
          ]
      )
  assertEqual "method body compile errors" [] (runCompileErrors result)
  assertEqual "method body runtime errors" [] (runRuntimeErrors result)
  assertEqual "method body results" (Just "(1, 2, 1, True, True)") (runOutput result)
  profile <- requireRunReport result >>= requireProfile
  let frames = runtimeSemanticProfileFrames profile
      bodies = [frame | frame@ClosureCallable {} <- frames]
      methods = [frame | frame@MethodCallable {} <- frames]
  assertEqual "two supplied bodies and one shared default" 3 (length bodies)
  assertEqual "body keys remain distinct" 3 (Set.size (Set.fromList bodies))
  assertEqual "one logical frame per class method" 2 (length methods)
  case bodies of
    ClosureCallable binder label stage parameter : _ ->
      assertEqual
        "labels do not define identity"
        (ClosureCallable binder label stage parameter)
        (ClosureCallable binder "renamed display" stage "renamed parameter")
    _ -> failTest "expected a body frame"

testProfileDeterminism :: IO ()
testProfileDeterminism = do
  let expression = expressionApply (expressionLambda "value" (expressionVariable "value")) (expressionLiteral (LInt 7))
  first <- profileFor expression
  second <- profileFor expression
  assertEqual "profile domain" first second
  assertEqual
    "profile bytes"
    (encodeRuntimeSemanticProfile first)
    (encodeRuntimeSemanticProfile second)

testResumedProfile :: IO ()
testResumedProfile = do
  firstCode <- prepare "identity = \\(item) -> item. identity 1."
  allocator <- newMemoAllocator
  (firstOutcome, firstSnapshot) <-
    evaluateScope
      allocator
      (initialRuntimeObservationState RuntimeObservationStatisticsAndProfile)
      disabledRuntimeHost
      IntMap.empty
      (executableScope firstCode)
  let first =
        finishRuntimeObservationResult
          (runtimeControlOutcome firstOutcome)
          firstSnapshot
  firstReport <- requireObservedReport first
  firstProfile <- requireProfile firstReport
  let firstBytes = encodeRuntimeSemanticProfile firstProfile
  _ <- evaluate (LazyByteString.length firstBytes)
  case runtimeObservationOutcome first of
    RuntimeOutcomeCompleted value -> assertEqual "initial result" (Just "1") (renderRuntimeValue <$> value)
    _ -> failTest "initial profiled program failed"
  (outcome, snapshot) <- evaluateScope allocator firstSnapshot disabledRuntimeHost IntMap.empty (executableScope firstCode)
  case outcome of
    Right value -> assertEqual "resumed result" (Just "1") (renderRuntimeValue <$> value)
    Left _ -> failTest "resumed profiled program failed"
  nextReport <-
    requireObservedReport (finishRuntimeObservationResult (runtimeControlOutcome outcome) snapshot)
  nextProfile <- requireProfile nextReport
  assertEqual
    "statistics continue"
    True
    (runtimeEvaluatorTransitions (runtimeObservationStatistics nextReport) > runtimeSemanticProfileEndValue firstProfile)
  let firstEvents = runtimeSemanticProfileEvents firstProfile
  assertEqual
    "history continues before the synthetic root close"
    (init firstEvents)
    (take (length firstEvents - 1) (runtimeSemanticProfileEvents nextProfile))
  assertEqual "earlier snapshot stays immutable" firstBytes (encodeRuntimeSemanticProfile firstProfile)
  assertBalancedEvents firstProfile
  assertBalancedEvents nextProfile
  (branchOutcome, branchSnapshot) <-
    evaluateScope allocator firstSnapshot disabledRuntimeHost IntMap.empty (executableScope firstCode)
  branchReport <-
    requireObservedReport (finishRuntimeObservationResult (runtimeControlOutcome branchOutcome) branchSnapshot)
  assertEqual "independent histories agree" nextReport branchReport
  assertEqual "branch leaves earlier profile unchanged" firstBytes (encodeRuntimeSemanticProfile firstProfile)
  where
    prepare source = do
      result <- buildSourceProgram SourceIdentity.standaloneSourceFile defaultWarningSettings PreludeAbsent source
      case result of
        BuildSucceeded checked -> pure (compiledExecutable checked)
        BuildRejected errors -> failTest ("profile fixture compile failed: " <> Text.pack (show errors))

testFailureProfile :: IO ()
testFailureProfile = do
  observed <-
    observeFixture
      RuntimeObservationStatisticsAndProfile
      (expressionApply (kernelBuiltin BuiltinHd) (expressionList []))
  case runtimeObservationOutcome observed of
    RuntimeOutcomeFailed _ -> pure ()
    outcome -> failTest ("expected runtime failure, got " <> Text.pack (show outcome))
  report <- requireObservedReport observed
  profile <- requireProfile report
  assertEqual "failed termination" RuntimeFailed (runtimeSemanticProfileTermination profile)
  assertEqual
    "failed profile logical end"
    (runtimeEvaluatorTransitions (runtimeObservationStatistics report))
    (runtimeSemanticProfileEndValue profile)
  assertBalancedEvents profile
  assertProfileJson "Jazz runtime (incomplete: failed)" profile

profileFor :: FixtureExpr -> IO RuntimeSemanticProfile
profileFor expression = do
  report <- reportFor RuntimeObservationProfile expression
  requireProfile report

reportFor :: RuntimeObservationRequest -> FixtureExpr -> IO RuntimeObservationReport
reportFor request expression = do
  observed <- observeFixture request expression
  case runtimeObservationOutcome observed of
    RuntimeOutcomeCompleted _ -> pure ()
    outcome -> failTest ("expected runtime success, got " <> Text.pack (show outcome))
  requireObservedReport observed

requireObservedReport :: RuntimeObservationResult value -> IO RuntimeObservationReport
requireObservedReport observed =
  case runtimeObservationReport observed of
    Nothing -> failTest "expected a runtime observation report"
    Just report -> pure report

requireRunReport :: RunResult -> IO RuntimeObservationReport
requireRunReport result =
  case runRuntimeObservation result of
    Nothing -> failTest "expected a module runtime observation report"
    Just report -> pure report

requireProfile :: RuntimeObservationReport -> IO RuntimeSemanticProfile
requireProfile report =
  case runtimeObservationProfile report of
    Nothing -> failTest "expected a semantic runtime profile"
    Just profile -> pure profile

assertHasIdentity :: Text -> (RuntimeCallableIdentity -> Bool) -> RuntimeSemanticProfile -> IO ()
assertHasIdentity label matches profile =
  case find matches (runtimeSemanticProfileFrames profile) of
    Just _ -> pure ()
    Nothing ->
      failTest
        ( label
            <> ": expected matching identity in "
            <> Text.pack (show (map runtimeCallableDisplayName (runtimeSemanticProfileFrames profile)))
        )

assertBalancedEvents :: RuntimeSemanticProfile -> IO ()
assertBalancedEvents profile =
  go [] (runtimeSemanticProfileEvents profile)
  where
    go stack remainingEvents =
      case remainingEvents of
        [] -> assertEqual "closed semantic stack" [] stack
        RuntimeProfileOpen frameIndex _ : rest -> go (frameIndex : stack) rest
        RuntimeProfileClose frameIndex _ : rest ->
          case stack of
            openFrame : openRest
              | openFrame == frameIndex -> go openRest rest
            _ -> failTest ("unbalanced semantic profile event: " <> Text.pack (show (frameIndex, stack)))

assertProfileJson :: Text -> RuntimeSemanticProfile -> IO ()
assertProfileJson name profile =
  assertEqual
    "Speedscope metadata"
    (Right ("https://www.speedscope.app/file-format-schema.json", [("evented", name, "none")]))
    decoded
  where
    decoded :: Either String (Text, [(Text, Text, Text)])
    decoded =
      eitherDecode (encodeRuntimeSemanticProfile profile)
        >>= parseEither
          ( withObject "Speedscope document" $ \document ->
              (,)
                <$> document .: "$schema"
                <*> ( document .: "profiles"
                        >>= traverse
                          ( withObject "evented profile" $ \entry ->
                              (,,) <$> entry .: "type" <*> entry .: "name" <*> entry .: "unit"
                          )
                    )
          )

kernelBuiltin :: BuiltinSymbol -> FixtureExpr
kernelBuiltin = expressionVariable . mkIdentifier . builtinSymbolKernelName

testAliasIdentity :: IO ()
testAliasIdentity = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      (noPreludeOptions {compilerObservation = RuntimeObservationProfile})
      disabledRuntimeHost
      "original = { if True then \\(item) -> item else \\(item) -> 0. }. alias = original. alias 7."
  assertEqual "alias compile errors" [] (runCompileErrors result)
  profile <- requireRunReport result >>= requireProfile
  assertHasIdentity
    "definition identity"
    ( \case
        ClosureCallable _ "original" 1 "item" -> True
        _ -> False
    )
    profile
  assertEqual
    "alias does not rename the definition"
    []
    [name | ClosureCallable _ name _ _ <- runtimeSemanticProfileFrames profile, name == "alias"]

testTailProfile :: IO ()
testTailProfile = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      (noPreludeOptions {compilerObservation = RuntimeObservationProfile})
      disabledRuntimeHost
      "loop = \\(n) -> if __kernel_equalsInt64 n 0 then 0 else loop (__kernel_subtractInt64 n 1). loop 10000."
  assertEqual "tail profile compile errors" [] (runCompileErrors result)
  assertEqual "tail profile runtime errors" [] (runRuntimeErrors result)
  profile <- requireRunReport result >>= requireProfile
  assertBalancedEvents profile
  let (_, peak) = foldl' count ((0, 0) :: (Int, Int)) (runtimeSemanticProfileEvents profile)
      count (depth, maximumDepth) event = case event of
        RuntimeProfileOpen _ _ -> (depth + 1, max maximumDepth (depth + 1))
        RuntimeProfileClose _ _ -> (depth - 1, maximumDepth)
  assertEqual "bounded live profile stack" True (peak <= 5)
  assertEqual "full event history retained" True (length (runtimeSemanticProfileEvents profile) > 20000)
