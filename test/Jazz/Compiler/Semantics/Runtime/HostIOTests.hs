{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Semantics.Runtime.HostIOTests
  ( hostIOTests,
    hostScaleTests,
  )
where

import Control.Exception (AsyncException (ThreadKilled), finally, throwIO, try)
import Control.Monad (void)
import qualified Data.ByteString as ByteString
import Data.IORef
  ( IORef,
    modifyIORef',
    newIORef,
    readIORef,
  )
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.AST
  ( Literal (..),
  )
import Jazz.Compiler.Diagnostics (Diagnostic, diagnosticPrimarySpan)
import Jazz.Compiler.Driver
  ( runCompileErrors,
    runExitStatus,
    runModuleGraph,
    runOutput,
    runRuntimeErrors,
    runRuntimeValue,
    runSource,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Modules.Resolver (ModuleResolutionConfig (..))
import Jazz.Compiler.Name (Identifier, ResolvedName)
import Jazz.Compiler.Runtime
  ( RuntimeValue (..),
    renderRuntimeValue,
  )
import Jazz.Compiler.Runtime.Cell (CellState (..), readCell)
import Jazz.Compiler.Runtime.Engine (evaluateScope)
import Jazz.Compiler.Runtime.Executable (Code (..), Instruction (Reference), RuntimeAddress, ScopeRecipe (..))
import Jazz.Compiler.Runtime.Host
  ( HostIOCategory (..),
    RuntimeHost (..),
    disabledRuntimeHost,
    hostIOCategoryToken,
    hostIOFailureMessage,
    mapRuntimeHost,
    productionRuntimeHost,
  )
import Jazz.Compiler.Runtime.Observation
  ( RuntimeObservationRequest (RuntimeObservationDisabled, RuntimeObservationStatisticsAndProfile),
    RuntimeOutcome (RuntimeOutcomeCompleted),
    finishRuntimeObservationResult,
    initialRuntimeObservationState,
    runtimeObservationReport,
  )
import Jazz.Compiler.Runtime.Outcome (RuntimeControl (..))
import Jazz.Compiler.Runtime.ScopeCells (allocateScope, newMemoAllocator)
import Jazz.Compiler.Runtime.Types (ExecutionEnv, MemoAllocator, RuntimeEntry (DeferredEntry))
import Jazz.Compiler.Semantics.Runtime.Fixtures
import Jazz.Compiler.Semantics.Runtime.ResolvedFixture
import Jazz.Compiler.Semantics.Runtime.Shared (assertRuntimeBool)
import Jazz.Compiler.SourceRead (SourceRead (..))
import Jazz.Compiler.SourceSpan (pointSpan)
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    assertLeftDiagnosticContains,
    failTest,
    noPreludeOptions,
    testModulePath,
  )
import System.Directory
  ( getTemporaryDirectory,
    removeFile,
  )
import System.Environment (getArgs)
import System.IO
  ( hClose,
    openBinaryTempFile,
  )
import System.Timeout (timeout)

hostScaleTests :: [NamedTest]
hostScaleTests =
  [("host-backed tail recursion is stack safe and preserves effect order", testHostTailRecursionIsStackSafe)]

hostIOTests :: [NamedTest]
hostIOTests =
  [ ("dictionary-specialized local values share once per invocation", testLocalDictionarySharing),
    ("selected methods in untaken branches remain lazy", testUndemandedSelectedMethod),
    ("escaped selected callables retain separate local recipes", testEscapedSelectedCallables),
    ("re-entered method selectors keep the dictionary recursion diagnostic", testRecursiveSelectedMethod),
    ("host-aware evaluator preserves pure expressions", testHostAwareEvaluatorPreservesPureExpressions),
    ("host intrinsics return raw values and preserve call order", testHostIntrinsicsReturnRawValues),
    ("successful host exit stops subsequent expressions", testHostExitStopsEvaluation),
    ("host failures normalize every category", testHostFailuresNormalizeEveryCategory),
    ("host effects execute at selected expression depth", testHostEffectsExecuteAtSelectedExpressionDepth),
    ("host-dependent function selectors use the injected host", testHostDependentFunctionSelector),
    ("host scopes preserve mutually recursive functions", testHostScopePreservesMutualRecursion),
    ("host scopes preserve hostful recursive peers", testHostScopePreservesHostfulRecursivePeers),
    ("host scopes evaluate impl method selectors with the injected host", testHostImplMethodSelector),
    ("host method signatures retain numeric conversions", testHostImplMethodNumericSignature),
    ("host scopes preserve binding signature hints", testHostScopePreservesBindingSignatureHints),
    ("host dependency scopes keep unused bindings lazy", testHostDependencyScopeKeepsUnusedBindingLazy),
    ("host dependency bindings are shared when forced", testHostDependencyBindingIsShared),
    ("interrupted forcing abandons all pending cells without repeating effects", testInterruptedForcing),
    ("failed forcing caches the original diagnostic and effects", testFailedForcing),
    ("host map callbacks preserve the active host cache and effect order", testHostMapCallbackPreservesActiveHostCacheAndEffectOrder),
    ("public host scopes keep imported deferred cells on the active host", testPublicHostScopeKeepsImportedDeferredCellOnActiveHost),
    ("host dependency scopes keep deferred cells on the active host", testHostDependencyScopeKeepsDeferredCellsOnActiveHost),
    ("host dependency bindings retain their analyzed runtime facts", testHostDependencyBindingRetainsRuntimeFacts),
    ("host binding cache separates dynamic scope invocations", testHostBindingCacheSeparatesDynamicScopeInvocations),
    ("host scopes force zero-argument impl methods", testHostZeroArgumentImplMethod),
    ("nullary evidence selection preserves host method caching", testNullaryEvidencePreservesHostMethodCaching),
    ("direct runtime wrappers normalize disabled host calls", testDirectRuntimeWrapperUsesDisabledHost),
    ("direct runtime wrappers reject disabled host exits", testDirectRuntimeWrapperRejectsDisabledExit),
    ("exit rejects statuses outside the portable range", testExitRejectsInvalidStatus),
    ("standalone source execution injects its runtime host", testStandaloneSourceInjectsRuntimeHost),
    ("production host round trips multibyte UTF-8", testProductionHostRoundTripsUtf8),
    ("production host classifies missing files", testProductionHostClassifiesMissingFile),
    ("production host rejects invalid UTF-8", testProductionHostRejectsInvalidUtf8),
    ("production host exposes process arguments", testProductionHostExposesArguments)
  ]

testHostTailRecursionIsStackSafe :: IO ()
testHostTailRecursionIsStackSafe = do
  callsRef <- newIORef []
  let isZero = expressionKernelBinary "==" (expressionVariable "remaining") (expressionLiteral (LInt 0))
      decrement =
        expressionApply
          (expressionVariable "countDown!")
          (expressionKernelBinary "-" (expressionVariable "remaining") (expressionLiteral (LInt 1)))
      expression =
        expressionBlock
          [ statementLet
              "countDown!"
              (pointSpan 1 1)
              (expressionLambda "remaining" (expressionIf isZero (expressionLiteral (LInt 0)) decrement)),
            statementExpression
              (pointSpan 2 1)
              (hostCall "__kernel_writeStdoutRaw!" [expressionLiteral (LText "before")]),
            statementExpression
              (pointSpan 3 1)
              (expressionApply (expressionVariable "countDown!") (expressionLiteral (LInt 20000)))
          ]
  maybeOutcome <-
    timeout
      30000000
      (evaluateFixtureWithHost (recordingIOHost callsRef) expression)
  case maybeOutcome of
    Nothing -> failTest "20,000-call host-path tail recursion timed out"
    Just result -> do
      calls <- readIORef callsRef
      assertEqual
        "host-path tail result"
        (Right (Just "0"))
        (fmap (fmap renderRuntimeValue) result)
      assertEqual "host-path effects execute once" [WriteStdoutCall "before"] calls

testHostAwareEvaluatorPreservesPureExpressions :: IO ()
testHostAwareEvaluatorPreservesPureExpressions = do
  mapM_ assertPreserved expressions
  where
    expressions =
      [ expressionKernelBinary "+" (expressionLiteral (LInt 20)) (expressionLiteral (LInt 22)),
        expressionApply (expressionLambda "itemValue" (expressionKernelBinary "+" (expressionVariable "itemValue") (expressionLiteral (LInt 2)))) (expressionLiteral (LInt 40)),
        expressionBlock
          [ statementLet "itemValue" (pointSpan 1 1) (expressionLiteral (LInt 40)),
            statementExpression (pointSpan 2 1) (expressionKernelBinary "+" (expressionVariable "itemValue") (expressionLiteral (LInt 2)))
          ]
      ]

    assertPreserved expression = do
      expected <- evaluateFixture expression
      actual <- evaluateFixtureWithHost deterministicHost expression
      assertEqual
        "host-aware pure result"
        (fmap (fmap renderRuntimeValue) expected)
        (fmap (fmap renderRuntimeValue) actual)

deterministicHost :: RuntimeHost
deterministicHost =
  RuntimeHost
    { runtimeHostReadText = \_ -> pure (Right "unused"),
      runtimeHostWriteText = \_ _ -> pure (Right ()),
      runtimeHostReadStdin = pure (Right "unused"),
      runtimeHostWriteStdout = \_ -> pure (Right ()),
      runtimeHostWriteStderr = \_ -> pure (Right ()),
      runtimeHostArguments = pure [],
      runtimeHostExit = \_ -> pure (Right ())
    }

data HostCall
  = ReadTextCall Text
  | WriteTextCall Text Text
  | ReadStdinCall
  | WriteStdoutCall Text
  | WriteStderrCall Text
  | ArgumentsCall
  | ExitCall Integer
  deriving (Eq, Show)

testHostIntrinsicsReturnRawValues :: IO ()
testHostIntrinsicsReturnRawValues = do
  let expressions =
        [ hostCall "__kernel_readTextRaw!" [expressionLiteral (LText "source.jz")],
          hostCall "__kernel_writeTextRaw!" [expressionLiteral (LText "output.txt"), expressionLiteral (LText "Jazz")],
          hostCall "__kernel_readStdinRaw!" [expressionTuple []],
          hostCall "__kernel_writeStdoutRaw!" [expressionLiteral (LText "out")],
          hostCall "__kernel_writeStderrRaw!" [expressionLiteral (LText "err")],
          hostCall "__kernel_arguments!" [expressionTuple []]
        ]
  countRef <- newIORef (0 :: Int)
  (results, calls) <- withHostTrace $ \statefulHost -> do
    let countedHost = mapRuntimeHost (\action -> modifyIORef' countRef (+ 1) >> action) statefulHost
    traverse (evaluateFixtureWithHost countedHost) expressions
  operationCount <- readIORef countRef
  assertEqual "host mapper wraps every operation exactly once" 6 operationCount
  assertEqual
    "host intrinsic raw values"
    [ Right (Just "(True, \"file text\", \"\", \"\")"),
      Right (Just "(True, \"\", \"\", \"\")"),
      Right (Just "(True, \"stdin text\", \"\", \"\")"),
      Right (Just "(True, \"\", \"\", \"\")"),
      Right (Just "(True, \"\", \"\", \"\")"),
      Right (Just "[\"one\", \"two\"]")
    ]
    (map (fmap (fmap renderRuntimeValue)) results)
  assertEqual
    "host call order"
    [ ReadTextCall "source.jz",
      WriteTextCall "output.txt" "Jazz",
      ReadStdinCall,
      WriteStdoutCall "out",
      WriteStderrCall "err",
      ArgumentsCall
    ]
    calls

testHostExitStopsEvaluation :: IO ()
testHostExitStopsEvaluation = do
  callsRef <- newIORef []
  countRef <- newIORef (0 :: Int)
  let host = mapRuntimeHost (\action -> modifyIORef' countRef (+ 1) >> action) (recordingIOHost callsRef)
  result <- runSource SourceIdentity.standaloneSourceFile noPreludeOptions host "__kernel_exit! 7. __kernel_writeStdoutRaw! \"unreachable\". 42."
  assertEqual "exit compile errors" [] (runCompileErrors result)
  assertEqual "exit runtime errors" [] (runRuntimeErrors result)
  assertEqual "requested status" (Just 7) (runExitStatus result)
  assertEqual "exit has no value" Nothing (runOutput result)
  assertEqual "exit is the only host call" [ExitCall 7] =<< readIORef callsRef
  assertEqual "exit mapper runs once" 1 =<< readIORef countRef

testHostFailuresNormalizeEveryCategory :: IO ()
testHostFailuresNormalizeEveryCategory =
  mapM_ assertCategory allCategories
  where
    allCategories =
      [ HostNotFound,
        HostPermissionDenied,
        HostAlreadyExists,
        HostInvalidData,
        HostResourceExhausted,
        HostInterrupted,
        HostUnsupported,
        HostOther
      ]

    assertCategory category = do
      let host = deterministicHost {runtimeHostReadText = \_ -> pure (Left category)}
          expression = hostCall "__kernel_readTextRaw!" [expressionLiteral (LText "missing.jz")]
          expected = Right (Just (rawFailure category))
      actual <- evaluateFixtureWithHost host expression
      assertEqual
        "normalized host failure category"
        (fmap (fmap renderRuntimeValue) expected)
        (fmap (fmap renderRuntimeValue) actual)

testHostEffectsExecuteAtSelectedExpressionDepth :: IO ()
testHostEffectsExecuteAtSelectedExpressionDepth = do
  let expressions =
        [ expressionApply
            (expressionLambda "itemValue" (hostCall "__kernel_writeStdoutRaw!" [expressionVariable "itemValue"]))
            (expressionLiteral (LText "closure")),
          expressionIf
            (expressionLiteral (LBool False))
            (hostCall "__kernel_writeStderrRaw!" [expressionLiteral (LText "skipped")])
            (hostCall "__kernel_writeStdoutRaw!" [expressionLiteral (LText "branch")]),
          expressionPatternCase
            (expressionLiteral (LBool True))
            [ caseArm (patternLiteral (LBool True)) Nothing (hostCall "__kernel_writeStderrRaw!" [expressionLiteral (LText "arm")]),
              caseArm patternWildcard Nothing (hostCall "__kernel_writeStderrRaw!" [expressionLiteral (LText "fallback")])
            ],
          expressionBlock
            [ statementExpression (pointSpan 1 1) (hostCall "__kernel_writeStdoutRaw!" [expressionLiteral (LText "block")])
            ]
        ]
  (results, calls) <- withHostTrace $ \statefulHost -> traverse (evaluateFixtureWithHost statefulHost) expressions
  assertEqual
    "nested effect results"
    (replicate 4 (Right (Just "(True, \"\", \"\", \"\")")))
    (map (fmap (fmap renderRuntimeValue)) results)
  assertEqual
    "only selected nested effects run"
    [ WriteStdoutCall "closure",
      WriteStdoutCall "branch",
      WriteStderrCall "arm",
      WriteStdoutCall "block"
    ]
    calls

testHostDependentFunctionSelector :: IO ()
testHostDependentFunctionSelector = do
  let selector =
        expressionPatternCase
          (hostCall "__kernel_arguments!" [expressionTuple []])
          [ caseArm (patternList [patternLiteral (LText "one"), patternLiteral (LText "two")]) Nothing (expressionLiteral (LBool True)),
            caseArm patternWildcard Nothing (expressionLiteral (LBool False))
          ]
      expression =
        expressionBlock
          [ statementLet
              "choose!"
              (pointSpan 1 1)
              ( expressionIf
                  selector
                  (expressionLambda "ignored" (expressionLiteral (LInt 1)))
                  (expressionLambda "ignored" (expressionLiteral (LInt 2)))
              ),
            statementExpression (pointSpan 2 1) (expressionApply (expressionVariable "choose!") (expressionTuple []))
          ]
  (result, calls) <- withHostTrace $ \statefulHost -> evaluateFixtureWithHost statefulHost expression
  assertEqual "host-selected closure result" (Right (Just "1")) (fmap (fmap renderRuntimeValue) result)
  assertEqual "host selector call" [ArgumentsCall] calls

testHostScopePreservesMutualRecursion :: IO ()
testHostScopePreservesMutualRecursion = do
  let decrement name = expressionApply (expressionVariable name) (expressionKernelBinary "-" (expressionVariable "itemValue") (expressionLiteral (LInt 1)))
      isZero = expressionKernelBinary "==" (expressionVariable "itemValue") (expressionLiteral (LInt 0))
      expression =
        expressionBlock
          [ statementLet
              "even"
              (pointSpan 1 1)
              (expressionLambda "itemValue" (expressionIf isZero (expressionLiteral (LBool True)) (decrement "odd"))),
            statementLet
              "odd"
              (pointSpan 2 1)
              (expressionLambda "itemValue" (expressionIf isZero (expressionLiteral (LBool False)) (decrement "even"))),
            statementExpression (pointSpan 3 1) (hostCall "__kernel_writeStdoutRaw!" [expressionLiteral (LText "once")]),
            statementExpression (pointSpan 4 1) (expressionApply (expressionVariable "even") (expressionLiteral (LInt 4)))
          ]
  (result, calls) <- withHostTrace $ \statefulHost -> evaluateFixtureWithHost statefulHost expression
  assertRuntimeBool "mutually recursive result" True result
  assertEqual "unrelated host call" [WriteStdoutCall "once"] calls

testHostScopePreservesHostfulRecursivePeers :: IO ()
testHostScopePreservesHostfulRecursivePeers = do
  let decrement name = expressionApply (expressionVariable name) (expressionKernelBinary "-" (expressionVariable "itemValue") (expressionLiteral (LInt 1)))
      isZero = expressionKernelBinary "==" (expressionVariable "itemValue") (expressionLiteral (LInt 0))
      expression =
        expressionBlock
          [ statementLet
              "even!"
              (pointSpan 1 1)
              ( expressionLambda
                  "itemValue"
                  ( expressionIf
                      isZero
                      (expressionLiteral (LBool True))
                      ( expressionBlock
                          [ statementExpression (pointSpan 2 1) (hostCall "__kernel_writeStdoutRaw!" [expressionLiteral (LText "even")]),
                            statementExpression (pointSpan 3 1) (decrement "odd!")
                          ]
                      )
                  )
              ),
            statementLet
              "odd!"
              (pointSpan 4 1)
              (expressionLambda "itemValue" (expressionIf isZero (expressionLiteral (LBool False)) (decrement "even!"))),
            statementExpression (pointSpan 5 1) (expressionApply (expressionVariable "even!") (expressionLiteral (LInt 2)))
          ]
  (result, calls) <- withHostTrace $ \statefulHost -> evaluateFixtureWithHost statefulHost expression
  assertRuntimeBool "hostful mutually recursive result" True result
  assertEqual "hostful recursive call" [WriteStdoutCall "even"] calls

testHostImplMethodSelector :: IO ()
testHostImplMethodSelector = do
  callsRef <- newIORef []
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      (recordingIOHost callsRef)
      """
      class RuntimePick(a) { pick! : a -> Bool. }.
      impl RuntimePick(Int) {
        pick! = if case (__kernel_arguments! ()) of { | ["one", "two"] -> True. | _ -> False. } then \\(ignored) -> True else \\(ignored) -> False.
      }.
      RuntimePick::pick! 1.
      """
  assertEqual "host selector compile errors" [] (runCompileErrors result)
  assertEqual "host selector runtime errors" [] (runRuntimeErrors result)
  assertEqual "host selector result" (Just "True") (runOutput result)
  calls <- readIORef callsRef
  assertEqual "host selector runs once" [ArgumentsCall] calls

testHostImplMethodNumericSignature :: IO ()
testHostImplMethodNumericSignature =
  mapM_
    check
    [ ("a -> a", "\\(item) -> item", "RuntimePick::pick! 1.0"),
      ("a", "1.0", "(RuntimePick::pick! @Float)")
    ]
  where
    check (signature, body, invocation) = do
      callsRef <- newIORef []
      result <-
        runSource
          SourceIdentity.standaloneSourceFile
          noPreludeOptions
          (recordingIOHost callsRef)
          ("class RuntimePick(a) { pick! : " <> signature <> ". }. impl RuntimePick(Float) { pick! = if case (__kernel_arguments! ()) of { | [\"one\", \"two\"] -> True. | _ -> False. } then " <> body <> " else " <> body <> ". }. " <> invocation <> ".")
      assertEqual "numeric method compile errors" [] (runCompileErrors result)
      assertEqual "numeric method runtime errors" [] (runRuntimeErrors result)
      assertEqual "numeric method result" (Just "1.0") (runOutput result)
      calls <- readIORef callsRef
      assertEqual "host selector runs once" [ArgumentsCall] calls

testHostScopePreservesBindingSignatureHints :: IO ()
testHostScopePreservesBindingSignatureHints = do
  let expression =
        expressionBlock
          [ statementLet
              "itemValue"
              (pointSpan 2 1)
              (expressionLiteral (LInt 1)),
            statementExpression (pointSpan 3 1) (hostCall "__kernel_writeStdoutRaw!" [expressionLiteral (LText "once")]),
            statementExpression (pointSpan 4 1) (expressionVariable "itemValue")
          ]
  (result, calls) <- withHostTrace $ \statefulHost -> evaluateFixtureWithHost statefulHost expression
  assertEqual "signature host call" [WriteStdoutCall "once"] calls
  case result of
    Right (Just (VInt value)) ->
      assertEqual "host scope keeps the checked integer payload" 1 value
    _ -> assertEqual "host scope produces signed itemValue" True False

testHostDependencyScopeKeepsUnusedBindingLazy :: IO ()
testHostDependencyScopeKeepsUnusedBindingLazy = do
  (value, calls) <- withHostTrace $ \host ->
    runDependencyProgram
      host
      "unused! = __kernel_writeStdoutRaw! \"unused\"."
      "1."
  assertEqual "entry result" (Just "1") (renderRuntimeValue <$> value)
  assertEqual "unused dependency host calls" [] calls

testHostDependencyBindingIsShared :: IO ()
testHostDependencyBindingIsShared = do
  (value, calls) <- withHostTrace $ \host ->
    runDependencyProgram
      host
      "token! = __kernel_readStdinRaw! ()."
      "(token!, token!)."
  assertEqual
    "shared dependency values"
    (Just "((True, \"stdin text\", \"\", \"\"), (True, \"stdin text\", \"\", \"\"))")
    (renderRuntimeValue <$> value)
  assertEqual "shared dependency host call" [ReadStdinCall] calls

testHostMapCallbackPreservesActiveHostCacheAndEffectOrder :: IO ()
testHostMapCallbackPreservesActiveHostCacheAndEffectOrder = do
  (value, calls) <- withHostTrace $ \host ->
    runDependencyProgram
      host
      "token! = __kernel_readStdinRaw! ()."
      "__kernel_map (\\(label) -> { __kernel_writeStdoutRaw! label. token!. }) [\"first\", \"second\"]."
  assertEqual
    "map callback shares the dependency result"
    (Just "[(True, \"stdin text\", \"\", \"\"), (True, \"stdin text\", \"\", \"\")]")
    (renderRuntimeValue <$> value)
  assertEqual
    "map callbacks keep effect order and share the read"
    [WriteStdoutCall "first", ReadStdinCall, WriteStdoutCall "second"]
    calls

testPublicHostScopeKeepsImportedDeferredCellOnActiveHost :: IO ()
testPublicHostScopeKeepsImportedDeferredCellOnActiveHost = do
  (value, calls) <- withHostTrace $ \host ->
    runDependencyProgram host "token! = __kernel_readStdinRaw! ()." "token!."
  assertEqual
    "imported binding uses the supplied host"
    (Just "(True, \"stdin text\", \"\", \"\")")
    (renderRuntimeValue <$> value)
  assertEqual "imported binding call" [ReadStdinCall] calls

testHostDependencyScopeKeepsDeferredCellsOnActiveHost :: IO ()
testHostDependencyScopeKeepsDeferredCellsOnActiveHost = do
  (value, calls) <- withHostTrace $ \host ->
    runDependencyProgram
      host
      "token! = __kernel_readStdinRaw! ()."
      "selected = if True then token! else peer. peer = selected. selected."
  assertEqual
    "mixed recursive aliases keep the original dependency"
    (Just "(True, \"stdin text\", \"\", \"\")")
    (renderRuntimeValue <$> value)
  assertEqual "mixed dependency call" [ReadStdinCall] calls

testHostDependencyBindingRetainsRuntimeFacts :: IO ()
testHostDependencyBindingRetainsRuntimeFacts = do
  (value, calls) <- withHostTrace $ \host ->
    runDependencyProgram
      host
      "identity = \\(item) -> item. token! = identity 1."
      "token!."
  assertEqual
    "dependency retains its checked integer payload"
    (Just "1")
    (renderRuntimeValue <$> value)
  assertEqual "pure dependency performs no host calls" [] calls

testDirectRuntimeWrapperUsesDisabledHost :: IO ()
testDirectRuntimeWrapperUsesDisabledHost = do
  actual <- evaluateFixture (hostCall "__kernel_readTextRaw!" [expressionLiteral (LText "disabled.jz")])
  let result = fmap (fmap renderRuntimeValue) actual
  assertEqual
    "disabled host raw failure"
    (fmap (fmap renderRuntimeValue) (Right (Just (rawFailure HostUnsupported))))
    result

testHostBindingCacheSeparatesDynamicScopeInvocations :: IO ()
testHostBindingCacheSeparatesDynamicScopeInvocations = do
  let expression =
        expressionBlock
          [ statementLet
              "capture!"
              (pointSpan 1 1)
              ( expressionLambda
                  "itemValue"
                  ( expressionBlock
                      [ statementLet
                          "local!"
                          (pointSpan 2 1)
                          ( expressionBlock
                              [ statementExpression
                                  (pointSpan 3 1)
                                  (hostCall "__kernel_writeStdoutRaw!" [expressionVariable "itemValue"]),
                                statementExpression (pointSpan 4 1) (expressionVariable "itemValue")
                              ]
                          ),
                        statementExpression (pointSpan 5 1) (expressionVariable "local!")
                      ]
                  )
              ),
            statementExpression
              (pointSpan 6 1)
              ( expressionTuple
                  [ expressionApply (expressionVariable "capture!") (expressionLiteral (LText "first")),
                    expressionApply (expressionVariable "capture!") (expressionLiteral (LText "second"))
                  ]
              )
          ]
  (result, calls) <- withHostTrace $ \statefulHost -> evaluateFixtureWithHost statefulHost expression
  assertEqual
    "dynamic host binding values"
    (Right (Just "(\"first\", \"second\")"))
    (fmap (fmap renderRuntimeValue) result)
  assertEqual
    "dynamic host binding calls"
    [WriteStdoutCall "first", WriteStdoutCall "second"]
    calls

testHostZeroArgumentImplMethod :: IO ()
testHostZeroArgumentImplMethod = do
  callsRef <- newIORef []
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      (recordingIOHost callsRef)
      """
      class RuntimeFlag(a) { enabled! : Bool. }.
      impl RuntimeFlag(Int) { enabled! = { __kernel_writeStdoutRaw! "enabled". True. }. }.
      (RuntimeFlag::enabled! @Int).
      """
  assertEqual "nullary method compile errors" [] (runCompileErrors result)
  assertEqual "nullary method runtime errors" [] (runRuntimeErrors result)
  assertEqual "nullary method result" (Just "True") (runOutput result)
  calls <- readIORef callsRef
  assertEqual "nullary host call" [WriteStdoutCall "enabled"] calls

testNullaryEvidencePreservesHostMethodCaching :: IO ()
testNullaryEvidencePreservesHostMethodCaching = do
  callsRef <- newIORef []
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      (recordingIOHost callsRef)
      """
      class RuntimeDefault(a) {
        defaultValue! : a.
      }.
      impl RuntimeDefault(Int) {
        defaultValue! = { __kernel_writeStdoutRaw! "int". 41. }.
      }.
      impl RuntimeDefault(Bool) {
        defaultValue! = { __kernel_writeStdoutRaw! "bool". True. }.
      }.
      first! : Int.
      first! = RuntimeDefault::defaultValue!.
      (first!, RuntimeDefault::defaultValue! @Bool, first!,
       RuntimeDefault::defaultValue! @Int, __kernel_equalsInt64 (RuntimeDefault::defaultValue! @Int) 41).
      """
  calls <- readIORef callsRef
  assertEqual "nullary host compile errors" [] (runCompileErrors result)
  assertEqual "nullary host runtime errors" [] (runRuntimeErrors result)
  assertEqual "nullary host output" (Just "(41, True, 41, 41, True)") (runOutput result)
  assertEqual "each selected host method runs once" [WriteStdoutCall "int", WriteStdoutCall "bool"] calls

testDirectRuntimeWrapperRejectsDisabledExit :: IO ()
testDirectRuntimeWrapperRejectsDisabledExit = do
  result <- evaluateFixture (hostCall "__kernel_exit!" [expressionLiteral (LInt 7)])
  assertLeftDiagnosticContains "disabled exit code" "E3031" result
  assertLeftDiagnosticContains "disabled exit message" "operation unsupported" result

testExitRejectsInvalidStatus :: IO ()
testExitRejectsInvalidStatus = do
  (result, calls) <- withHostTrace $ \statefulHost ->
    evaluateFixtureWithHost statefulHost (hostCall "__kernel_exit!" [expressionLiteral (LInt 256)])
  assertLeftDiagnosticContains "invalid exit status" "E3030" result
  assertLeftDiagnosticContains "invalid exit status range" "range 0..255" result
  assertEqual "invalid exit does not call host" [] calls

testStandaloneSourceInjectsRuntimeHost :: IO ()
testStandaloneSourceInjectsRuntimeHost = do
  callsRef <- newIORef []
  let host = recordingIOHost callsRef
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      host
      "__kernel_writeStdoutRaw! \"standalone\"."
  calls <- readIORef callsRef
  assertEqual "standalone compile errors" [] (runCompileErrors result)
  assertEqual "standalone runtime errors" [] (runRuntimeErrors result)
  assertEqual "standalone raw output" (Just "(True, \"\", \"\", \"\")") (runOutput result)
  assertEqual "standalone host calls" [WriteStdoutCall "standalone"] calls

recordingIOHost :: IORef [HostCall] -> RuntimeHost
recordingIOHost callsRef =
  RuntimeHost
    { runtimeHostReadText = \path -> record (ReadTextCall path) (Right "file text"),
      runtimeHostWriteText = \path contents -> record (WriteTextCall path contents) (Right ()),
      runtimeHostReadStdin = record ReadStdinCall (Right "stdin text"),
      runtimeHostWriteStdout = \contents -> record (WriteStdoutCall contents) (Right ()),
      runtimeHostWriteStderr = \contents -> record (WriteStderrCall contents) (Right ()),
      runtimeHostArguments = record ArgumentsCall ["one", "two"],
      runtimeHostExit = \status -> record (ExitCall status) (Right ())
    }
  where
    record call result = do
      modifyIORef' callsRef (<> [call])
      pure result

testProductionHostRoundTripsUtf8 :: IO ()
testProductionHostRoundTripsUtf8 =
  withTemporaryPath $ \path -> do
    writeResult <- runtimeHostWriteText productionRuntimeHost (Text.pack path) "Jazz λ 🎷"
    readResult <- runtimeHostReadText productionRuntimeHost (Text.pack path)
    assertEqual "production UTF-8 write" (Right ()) writeResult
    assertEqual "production UTF-8 read" (Right "Jazz λ 🎷") readResult

testProductionHostClassifiesMissingFile :: IO ()
testProductionHostClassifiesMissingFile =
  withTemporaryPath $ \path -> do
    removeFile path
    readResult <- runtimeHostReadText productionRuntimeHost (Text.pack path)
    assertEqual
      "production missing-file category"
      (Left HostNotFound)
      readResult

testProductionHostRejectsInvalidUtf8 :: IO ()
testProductionHostRejectsInvalidUtf8 =
  withTemporaryPath $ \path -> do
    ByteString.writeFile path (ByteString.pack [0xC3, 0x28])
    readResult <- runtimeHostReadText productionRuntimeHost (Text.pack path)
    assertEqual
      "production invalid UTF-8 category"
      (Left HostInvalidData)
      readResult

testProductionHostExposesArguments :: IO ()
testProductionHostExposesArguments = do
  expected <- map Text.pack <$> getArgs
  actual <- runtimeHostArguments productionRuntimeHost
  assertEqual "production process arguments" expected actual

withTemporaryPath :: (FilePath -> IO a) -> IO a
withTemporaryPath action = do
  temporaryDirectory <- getTemporaryDirectory
  (path, handle) <- openBinaryTempFile temporaryDirectory "jazz-host-io"
  hClose handle
  action path `finally` removeIfPresent path
  where
    removeIfPresent path = do
      result <- runtimeHostReadText productionRuntimeHost (Text.pack path)
      case result of
        Left HostNotFound -> pure ()
        _ -> removeFile path

withHostTrace :: (RuntimeHost -> IO value) -> IO (value, [HostCall])
withHostTrace action = do
  callsRef <- newIORef []
  result <- action (recordingIOHost callsRef)
  calls <- readIORef callsRef
  pure (result, calls)

hostCall :: Identifier -> [FixtureExpr] -> FixtureExpr
hostCall name = foldl expressionApply (expressionVariable name)

rawFailure :: HostIOCategory -> RuntimeValue
rawFailure category =
  VTuple
    [ VBool False,
      VText "",
      VText (hostIOCategoryToken category),
      VText (hostIOFailureMessage category)
    ]

runDependencyProgram :: RuntimeHost -> Text -> Text -> IO (Maybe RuntimeValue)
runDependencyProgram host declarations body = do
  let sources =
        Map.fromList
          [ ("src/Dependency.jz", "module Dependency { " <> declarations <> " }"),
            ("src/Main.jz", "module Main { import Dependency. " <> body <> " }")
          ]
  result <-
    runModuleGraph
      noPreludeOptions
      host
      (ModuleResolutionConfig ["src"] ".jz")
      (testModulePath "Main")
      (\path -> pure (maybe SourceMissing SourceLoaded (Map.lookup path sources)))
  assertEqual "dependency program compiles" [] (runCompileErrors result)
  assertEqual "dependency program executes" [] (runRuntimeErrors result)
  pure (runRuntimeValue result)

allocateHeldFixture ::
  FixtureExpr -> IO (ExecutionEnv, Map.Map ResolvedName RuntimeAddress, MemoAllocator)
allocateHeldFixture fixture = case resolveRuntimeFixture fixture of
  ExecutableFixture scope declarations -> do
    allocator <- newMemoAllocator
    environment <- allocateScope allocator IntMap.empty scope
    pure (environment, declarations, allocator)
  _ -> failTest "cell fixture did not compile"

forceHeldBinding ::
  MemoAllocator -> RuntimeHost -> ExecutionEnv -> RuntimeAddress -> IO (Either Diagnostic (Maybe RuntimeValue))
forceHeldBinding allocator host environment address = do
  (outcome, _) <-
    evaluateScope
      allocator
      (initialRuntimeObservationState RuntimeObservationDisabled)
      host
      environment
      (ScopeCode [] [] [] (Just (Code (pointSpan 9 9) (Reference address))))
  case outcome of
    Left (RuntimeDiagnostic diagnostic) -> pure (Left diagnostic)
    Left (RuntimeExitRequested status) -> failTest ("unexpected cell fixture exit: " <> Text.pack (show status))
    Right value -> pure (Right value)

-- Retain the numeric environment across failed runs: these checks exercise
-- the ownership and unwind boundary, rather than rebuilding fresh cells.
testInterruptedForcing :: IO ()
testInterruptedForcing = do
  calls <- newIORef (0 :: Int)
  let host = deterministicHost {runtimeHostReadStdin = modifyIORef' calls (+ 1) >> throwIO ThreadKilled}
      fixture =
        expressionBlock
          [ statementLet "outer!" (pointSpan 1 1) (expressionVariable "inner!"),
            statementLet "inner!" (pointSpan 2 1) (hostCall "__kernel_readStdinRaw!" [expressionTuple []])
          ]
  (environment, declarations, allocator) <- allocateHeldFixture fixture
  let address name = declarations Map.! fixtureValueName name
      force name = forceHeldBinding allocator host environment (address name)
  let before = initialRuntimeObservationState RuntimeObservationStatisticsAndProfile
  let report = runtimeObservationReport . finishRuntimeObservationResult (RuntimeOutcomeCompleted ())
      demand = ScopeCode [] [] [] (Just (Code (pointSpan 9 9) (Reference (address "outer!"))))
  interrupted <- try (evaluateScope allocator before host environment demand)
  case interrupted of
    Left ThreadKilled -> pure ()
    _ -> failTest "expected interruption during host call"
  mapM_
    ( \name -> do
        case IntMap.lookup (address name) environment of
          Just (DeferredEntry cell) -> do
            state <- readCell cell
            case state of
              Abandoned -> pure ()
              _ -> failTest "original interrupted cell was not abandoned"
          _ -> failTest "missing original deferred cell"
        resumed <- force name
        assertLeftDiagnosticContains "abandoned cell" "abandoned" (void resumed)
    )
    ["outer!", "inner!"]
  let empty = ScopeCode [] [] [] Nothing
  (resumed, actual) <- evaluateScope allocator before deterministicHost IntMap.empty empty
  case resumed of
    Right Nothing -> pure ()
    _ -> failTest "reusing prior observation snapshot failed"
  (_, expected) <-
    evaluateScope
      allocator
      (initialRuntimeObservationState RuntimeObservationStatisticsAndProfile)
      deterministicHost
      IntMap.empty
      empty
  assertEqual "interrupted observations do not escape into later history" (report expected) (report actual)
  assertEqual "interrupted effect executes once" 1 =<< readIORef calls

testFailedForcing :: IO ()
testFailedForcing = do
  calls <- newIORef (0 :: Int)
  let host = deterministicHost {runtimeHostReadStdin = modifyIORef' calls (+ 1) >> pure (Right "read")}
      fixture =
        expressionBlock
          [ statementLet "outer!" (pointSpan 1 1) (expressionVariable "inner!"),
            statementLet "inner!" (pointSpan 2 1) $
              expressionBlock
                [ statementExpression (pointSpan 3 1) (hostCall "__kernel_readStdinRaw!" [expressionTuple []]),
                  statementExpression
                    (pointSpan 4 1)
                    (expressionKernelBinary "/" (expressionLiteral (LInt 1)) (expressionLiteral (LInt 0)))
                ]
          ]
  (environment, declarations, allocator) <- allocateHeldFixture fixture
  mapM_
    ( \name -> do
        let address = declarations Map.! fixtureValueName name
        result <- forceHeldBinding allocator host environment address
        assertLeftDiagnosticContains "cached division failure" "division by zero" (void result)
        case result of
          Left diagnostic -> assertEqual "cached original location" (Just (pointSpan 1 1)) (diagnosticPrimarySpan diagnostic)
          Right _ -> failTest "expected cached failure"
        case IntMap.lookup address environment of
          Just (DeferredEntry cell) -> do
            state <- readCell cell
            case state of
              Completed (Left (RuntimeDiagnostic diagnostic)) ->
                assertEqual "original cell retains failure location" (Just (pointSpan 1 1)) (diagnosticPrimarySpan diagnostic)
              _ -> failTest "original failed cell did not cache its diagnostic"
          _ -> failTest "missing original deferred cell"
    )
    ["outer!", "inner!", "outer!"]
  assertEqual "failed effect executes once" 1 =<< readIORef calls

testLocalDictionarySharing :: IO ()
testLocalDictionarySharing = do
  calls <- newIORef (0 :: Int)
  let host = deterministicHost {runtimeHostReadStdin = modifyIORef' calls (+ 1) >> pure (Right "read")}
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      host
      """
      class LocalValue(a) { item : a. }.
      impl LocalValue(Int) { item = 7. }.
      run! = \\(unit) -> {
        cached! : @{LocalValue(a)}: a.
        cached! = { __kernel_readStdinRaw! (). item. }.
        (cached! @Int, cached! @Int).
      }.
      (run! (), run! ()).
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "specialized values" (Just "((7, 7), (7, 7))") (runOutput result)
  assertEqual "one effect per local recipe" 2 =<< readIORef calls

testUndemandedSelectedMethod :: IO ()
testUndemandedSelectedMethod = do
  calls <- newIORef []
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      (recordingIOHost calls)
      """
      class Pick(a) { pick! : a -> Text. }.
      impl Pick(Int) {
        pick! = { __kernel_writeStdoutRaw! "selected". \\(ignored) -> "used". }.
      }.
      choose! = \\(take) -> if take then pick! 1 else "skipped".
      choose! False.
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "untaken selection" (Just "\"skipped\"") (runOutput result)
  assertEqual "unused method selector has no effect" [] =<< readIORef calls

testRecursiveSelectedMethod :: IO ()
testRecursiveSelectedMethod = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      disabledRuntimeHost
      """
      class Pick(a) { pick! : a -> Int. }.
      call! = \\(unit) -> Pick::pick! 1.
      impl Pick(Int) { pick! = { call! (). \\(item) -> item. }. }.
      call! ().
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertLeftDiagnosticContains
    "re-entered selector"
    "runtime recursive dictionary binding has no concrete value"
    ( case runRuntimeErrors result of
        diagnostic : _ -> Left diagnostic
        [] -> Right ()
    )

testEscapedSelectedCallables :: IO ()
testEscapedSelectedCallables = do
  calls <- newIORef []
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      (recordingIOHost calls)
      """
      class Marker(a) { }.
      impl Marker(Int) { }.
      impl Marker(Bool) { }.
      make! = \\(label, item) -> {
        cached! : @{Marker(a)}: a -> Text.
        cached! = { __kernel_writeStdoutRaw! label. \\(ignored) -> label. }.
        \\(unit) -> cached! item.
      }.
      first! = make! "first" 1.
      second! = make! "second" 2.
      third! = make! "third" True.
      (first! (), first! (), second! (), second! (), third! (), third! ()).
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual
    "escaped local recipes remain separate"
    (Just "(\"first\", \"first\", \"second\", \"second\", \"third\", \"third\")")
    (runOutput result)
  assertEqual
    "each local selector runs once"
    [WriteStdoutCall "first", WriteStdoutCall "second", WriteStdoutCall "third"]
    =<< readIORef calls
