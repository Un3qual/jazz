{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Jazz.Compiler.Semantics.Runtime.CapabilitiesTests
  ( capabilityTests,
  )
where

import Control.Exception
  ( SomeException,
    evaluate,
    try,
  )
import Control.Monad (forM_, void)
import Control.Monad.Trans.Except (runExceptT)
import Control.Monad.Trans.State.Strict (execState, runState)
import Data.IORef (newIORef, readIORef)
import qualified Data.IntMap.Strict as IntMap
import Data.List (sort)
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Maybe (maybeToList)
import qualified Data.Text as Text
import Data.Unique (newUnique)
import Jazz.Compiler.CheckedSyntax
import Jazz.Compiler.Checking.Result (CheckResult (..), checkDiagnostics)
import Jazz.Compiler.Diagnostics
  ( isErrorDiagnostic,
  )
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Diagnostics.Warnings
  ( defaultWarningSettings,
  )
import Jazz.Compiler.DictionaryRecipe (DictionaryRecipe (..))
import Jazz.Compiler.Driver
  ( RunResult,
    defaultCompilerOptions,
    runCompileErrors,
    runOutput,
    runRuntimeErrors,
    runSource,
  )
import Jazz.Compiler.Identity
  ( BinderId (..),
    ImplId (..),
    NodeId (..),
    ResolvedReference (..),
  )
import Jazz.Compiler.Invariant (CompilerInvariantViolation)
import Jazz.Compiler.Lowering
import Jazz.Compiler.Modules.Compiler
  ( CompiledModule (..),
    compileResolvedModule,
  )
import Jazz.Compiler.Modules.Identity (SourceUnitOwner (..), mkModulePath, standaloneModulePath)
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Modules.Interface (emptyCompileInputs)
import Jazz.Compiler.Name (mkIdentifier)
import Jazz.Compiler.Runtime.Callable (RuntimeCallableIdentity (RootCallable))
import Jazz.Compiler.Runtime.Cell (CellState (..), completeCell, newCell, readCell)
import Jazz.Compiler.Runtime.Dictionaries (applyDictionaryArguments, invalidDictionaryCode)
import Jazz.Compiler.Runtime.Executable (ActionCode (..), ArmCode (..), BindingCode (..), BindingMode (WithDictionaries), Code (..), DeclarationCode (..), FunctionCode (..), Instruction (..), PreparedLiteral (..), RuntimeAddress, ScopeCode, ScopeRecipe (..))
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.Runtime.ScopeCells (allocateScope, newMemoAllocator)
import Jazz.Compiler.Runtime.Types (DeferredRecipe (..), MemoOwner (..), RuntimeDictionary (..), RuntimeEntry (..), RuntimeValue (..))
import Jazz.Compiler.Semantics.Runtime.Fixtures (FixtureExpr (ExecutableFixture))
import Jazz.Compiler.Semantics.Runtime.ResolvedFixture
import Jazz.Compiler.Semantics.Runtime.Shared
import Jazz.Compiler.SourceSpan (pointSpan)
import Jazz.Compiler.TypeInference.Evidence
import Jazz.TestCore (resolveSourceFixture)
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    assertLeftDiagnosticContains,
    assertSingleDiagnosticContains,
    failTest,
    noPreludeOptions,
  )
import Jazz.TestSource (readCheckedInJazzTestFixture)
import System.Timeout
  ( timeout,
  )

capabilityTests :: [NamedTest]
capabilityTests =
  [ ("method slots agree with implementation order", assertSourceOutput (Just "(1, 2, 3)") "reverse-method-order.jz"),
    ("superclass templates select the matching prerequisite target", assertSourceOutput (Just "(True, False)") "different-target-prerequisite.jz"),
    ("method-local constructor constraints support nested traversal", testMethodLocalTraversal),
    ("recursive constrained helpers forward dictionaries through their group", testRecursiveHelperEvidence),
    ("superclass evidence and generic method aliases retain their parameters", testSuperclassAndAliasEvidence),
    ("generic methods carry recursive evidence, defaults, and ordinary aliases", assertSourceOutput (Just "(True, False, True, False, True, 42)") "generic-defaults-and-aliases.jz"),
    ("generic mapping preserves constructors and instantiates method locals independently", assertSourceOutput (Just "([True, False], Error(\"bad\"), Success(True))") "generic-constructor-mapping.jz"),
    ("runtime rejects qualified methods without checked evidence", testRuntimeFallbackRejectsQualifiedMethodStructuralEquality),
    ("emission rejects missing dictionary evidence before publication", testDictionaryReceiverInvariant),
    ("scope with only capability declarations has no runtime output", assertSourceOutput Nothing "capability-declaration-only-scope-has-no-output.jz"),
    ("capability declarations are inert at runtime", assertSourceOutput (Just "1") "capability-declarations-runtime-inert.jz"),
    ("raw execution rejects invalid selected method slots", testSelectedMethodRejectsMismatchedEvidence),
    ("dictionary resolution follows receiving entry demand", testDictionaryResolutionDemand),
    ("fresh sessions cache specializations on the younger owner", testCrossSessionSpecializationOwner),
    ("memo hits skip dictionary construction and reuse specialized cells", testMemoHitSkipsConstruction),
    ("specializations reject unrelated memo allocators before caching", testIncompatibleMemoAllocators),
    ("qualified method application preserves argument order", assertSourceOutput (Just "12") "qualified-method-application-preserves-argument-order.jz"),
    ("qualified method dispatch executes selected impl body", testQualifiedMethodDispatchExecutesImplBody),
    ("let-bound qualified method dispatch executes selected impl body", testLetBoundQualifiedMethodDispatchExecutesImplBody),
    ("qualified method dispatch selects runtime body by argument types", testQualifiedMethodDispatchSelectsRuntimeBodyByArgumentTypes),
    ("qualified method dispatch executes same-impl qualified method call", assertSourceOutput (Just "True") "executes-same-impl-qualified-method-call.jz"),
    ("qualified method dispatch selects width-specific integer body", assertSourceOutput (Just "True") "selects-width-specific-integer-body.jz"),
    ("qualified method dispatch selects width-specific integer body for direct literals", assertSourceOutput (Just "True") "selects-width-specific-integer-body-for-direct-literals.jz"),
    ("qualified method dispatch preserves direct explicit type application hints", assertSourceOutput (Just "False") "preserves-direct-explicit-type-application-hint.jz"),
    ("qualified method dispatch selects a nullary body by explicit target", assertSourceOutput (Just "(41, True)") "selects-nullary-body-by-explicit-target.jz"),
    ("qualified method dispatch selects a nullary body by binding result type", assertSourceOutput (Just "41") "selects-nullary-body-by-binding-result-type.jz"),
    ("nullary method selection records canonical analyzed evidence", testNullaryMethodSelectionRecordsCanonicalAnalyzedEvidence),
    ("qualified method dispatch preserves inferred explicit type application tuple hints", assertSourceOutput (Just "False") "preserves-inferred-explicit-type-application-tuple-hint.jz"),
    ("qualified method dispatch applies explicit type argument to matching parameter", assertSourceOutput (Just "False") "applies-explicit-type-argument-to-matching-parameter.jz"),
    ("qualified method dispatch preserves partially instantiated function templates", assertSourceOutput (Just "True") "preserves-partially-instantiated-function-template.jz"),
    ("qualified method dispatch preserves non-literal integer signature targets", assertSourceOutput (Just "False") "preserves-non-literal-integer-signature-target.jz"),
    ("qualified method dispatch preserves direct closure result signatures", assertSourceOutput (Just "False") "preserves-direct-closure-result-signature.jz"),
    ("qualified method dispatch preserves tuple binding signatures", assertSourceOutput (Just "False") "preserves-tuple-binding-signature.jz"),
    ("qualified method dispatch preserves tuple exact signatures", assertSourceOutput (Just "False") "preserves-tuple-exact-signature.jz"),
    ("qualified method dispatch preserves section binding signatures", assertSourceOutput (Just "False") "preserves-section-binding-signature.jz"),
    ("numeric aliases share implementation identity and reject duplicate heads", testNumericAliasIdentity),
    ("qualified method dispatch treats Float as Float64 alias at runtime", assertSourceOutput (Just "True") "treats-float-as-float64-alias.jz"),
    ("qualified method dispatch mirrors runtime Float64-domain arithmetic", assertSourceOutput (Just "False") "mirrors-runtime-float64-domain-arithmetic.jz"),
    ("qualified method dispatch executes Float equality body", assertSourceOutput (Just "(True, False)") "executes-float-equality-body.jz"),
    ("qualified method dispatch executes Float16 equality body", assertSourceOutput (Just "(True, False)") "executes-float16-equality-body.jz"),
    ("qualified method dispatch executes Float32 equality body", assertSourceOutput (Just "(True, False)") "executes-float32-equality-body.jz"),
    ("qualified method dispatch executes Float64 equality body", assertSourceOutput (Just "True") "executes-float64-equality-body.jz"),
    ("qualified method dispatch treats Int as Int64 alias at runtime", assertSourceOutput (Just "True") "treats-int-as-int64-alias.jz"),
    ("raw list prepend re-hints the head to the concrete tail element type", assertSourceOutput (Just "False") "raw-list-prepend-preserves-numeric-alias-identity.jz"),
    ("qualified method dispatch preserves bound nested list runtime hints", assertSourceOutput (Just "False") "preserves-bound-nested-list-runtime-hint.jz"),
    ("qualified method dispatch instantiates explicit empty list type application hints", assertSourceOutput (Just "True") "instantiates-explicit-empty-list-type-application-hint.jz"),
    ("qualified method dispatch infers nested list helper targets", assertSourceOutput (Just "True") "infers-nested-list-helper-exact-selection.jz"),
    ("qualified method dispatch uses structured constructor payloads for exact selection", assertSourceOutput (Just "True") "uses-structured-constructor-payload-for-exact-selection.jz"),
    ("qualified method dispatch preserves the inferred Int type through applications", assertSourceOutput (Just "True") "preserves-inferred-integer-type.jz"),
    ("qualified method dispatch preserves higher-order binding signatures", assertSourceOutput (Just "True") "preserves-higher-order-binding-signature.jz"),
    ("qualified method dispatch preserves higher-order exact signatures", assertSourceOutput (Just "False") "preserves-higher-order-exact-signature.jz"),
    ("qualified method dispatch infers function argument targets", assertSourceOutput (Just "True") "infers-function-argument-exact-selection.jz"),
    ("qualified method dispatch defers exact filtering until target argument", assertSourceOutput (Just "True") "defers-exact-filtering-until-target-argument.jz"),
    ("qualified method dispatch preserves selected method signatures", assertSourceOutput (Just "True") "preserves-selected-method-signature.jz"),
    ("qualified method dispatch applies typed callable argument hints", testQualifiedMethodDispatchAppliesTypedCallableArgumentHint),
    ("qualified method dispatch applies typed callable argument hints through prefix dollar", testQualifiedMethodDispatchAppliesTypedCallableArgumentHintThroughPrefixDollar),
    ("qualified method dispatch applies closure argument signature hints", testQualifiedMethodDispatchAppliesClosureArgumentSignatureHint),
    ("qualified method dispatch preserves defaulted closure result metadata", assertSourceOutput (Just "True") "preserves-defaulted-closure-result-metadata.jz"),
    ("qualified method dispatch preserves empty list binding signatures", assertSourceOutput (Just "True") "preserves-empty-list-binding-signature.jz"),
    ("qualified method dispatch preserves list-returning application signatures", assertSourceOutput (Just "False") "preserves-list-returning-application-signature.jz"),
    ("qualified method dispatch preserves dollar-applied list-returning signatures", assertSourceOutput (Just "False") "preserves-dollar-applied-list-returning-signature.jz"),
    ("qualified method dispatch preserves ADT-returning application signatures", assertSourceOutput (Just "False") "preserves-adt-returning-application-signature.jz"),
    ("qualified method dispatch preserves branch result signatures", assertSourceOutput (Just "False") "preserves-branch-result-signature.jz"),
    ("qualified method dispatch preserves block result signatures", assertSourceOutput (Just "False") "preserves-block-result-signature.jz"),
    ("qualified method dispatch preserves mapped empty list result signatures", assertSourceOutput (Just "False") "preserves-mapped-empty-list-result-signature.jz"),
    ("qualified method dispatch preserves identity-mapped empty list result signatures", assertSourceOutput (Just "False") "preserves-identity-mapped-empty-list-result-signature.jz"),
    ("qualified method dispatch preserves mapped hd empty nested list result signatures", assertSourceOutput (Just "False") "preserves-mapped-hd-empty-nested-list-result-signature.jz"),
    ("qualified method dispatch preserves hd element signatures", assertSourceOutput (Just "False") "preserves-hd-element-signature.jz"),
    ("qualified method dispatch normalizes hinted list aliases", assertSourceOutput (Just "True") "normalizes-hinted-list-aliases.jz"),
    ("qualified method dispatch normalizes hinted function aliases", assertSourceOutput (Just "True") "normalizes-hinted-function-aliases.jz"),
    ("qualified method dispatch treats defaulted integer bindings as Int64", assertSourceOutput (Just "True") "treats-defaulted-integer-binding-as-int64.jz"),
    ("successful direct-driver execution projects complete plans for inferred narrow bindings", assertSourceOutput (Just "False") "preserves-inferred-narrow-integer-binding.jz"),
    ("qualified method dispatch preserves ADT application binding hints", assertSourceOutput (Just "False") "preserves-adt-application-binding-hint.jz"),
    ("qualified method dispatch preserves phantom ADT application binding hints", testQualifiedMethodDispatchPreservesPhantomAdtApplicationBindingHint),
    ("qualified method dispatch preserves ADT concrete payload hints", testQualifiedMethodDispatchPreservesAdtConcretePayloadHint),
    ("qualified method dispatch preserves monomorphic ADT concrete payload hints", testQualifiedMethodDispatchPreservesMonomorphicAdtConcretePayloadHint),
    ("qualified method dispatch keeps nested inferred hints scoped", testQualifiedMethodDispatchKeepsNestedInferredHintsScoped),
    ("authored module transitions own standalone plans and evidence", testAuthoredModuleTransitionOwnsFactsAndEvidence),
    ("qualified zero-argument method dispatch returns itemValue", assertSourceOutput (Just "True") "qualified-zero-argument-method-dispatch-returns-value.jz"),
    ("qualified method dispatch rejects direct self alias", testQualifiedMethodDispatchRejectsDirectSelfAlias),
    ("qualified method dispatch rejects wrapped self alias", testQualifiedMethodDispatchRejectsWrappedSelfAlias),
    ("qualified method dispatch rejects block-local self alias", testQualifiedMethodDispatchRejectsBlockLocalSelfAlias),
    ("qualified method dispatch follows block-local alias branches with local bindings", assertSourceOutput (Just "True") "follows-block-local-alias-branches-with-local-bindings.jz"),
    ("qualified method dispatch follows block-local alias branches with local signature hints", assertSourceOutput (Just "True") "follows-block-local-alias-branches-with-local-signature-hints.jz"),
    ("qualified method dispatch requires checked full-arity evidence", testQualifiedMethodDispatchRejectsFullArityRuntimeAmbiguity),
    ("qualified method dispatch executes local ADT impl body", testQualifiedMethodDispatchExecutesLocalAdtImplBody),
    ("method-bearing capability declarations are inert at runtime", testMethodBearingCapabilityDeclarationsRuntimeInert)
  ]

-- Source cases share their harness; bespoke runtime/evidence assertions stay below.
testNumericAliasIdentity :: IO ()
testNumericAliasIdentity =
  forM_ [("Int", "Int64", "1"), ("Float", "Float64", "1.0"), ("[Int]", "[Int64]", "[1]")] $
    \(alias, width, literal) -> do
      let header = "class Flag(a) { flag : a -> Bool. }. "
          impl target = "impl Flag(" <> target <> ") { flag = \\(x) -> True. }. "
          use =
            "item : "
              <> alias
              <> ". item = "
              <> literal
              <> ". (flag "
              <> literal
              <> ", flag item, flag @"
              <> width
              <> " item)."
      forM_ [alias, width] $ \target -> do
        result <- runSource SourceIdentity.standaloneSourceFile noPreludeOptions disabledRuntimeHost (header <> impl target <> use)
        assertEqual "alias identity compile errors" [] (runCompileErrors result)
        assertEqual "alias identity runtime errors" [] (runRuntimeErrors result)
        assertEqual "same implementation for direct, signed and explicit calls" (Just "(True, True, True)") (runOutput result)
      rejected <- runSource SourceIdentity.standaloneSourceFile noPreludeOptions disabledRuntimeHost (header <> impl alias <> impl width)
      assertSingleDiagnosticContains "alias heads overlap" "E2009" (runCompileErrors rejected)

assertSourceOutput :: Maybe Text.Text -> FilePath -> IO ()
assertSourceOutput expected path = do
  source <- readCheckedInJazzTestFixture ("semantics/runtime/capabilities/" <> path)
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost source
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" expected (runOutput result)

testRuntimeFallbackRejectsQualifiedMethodStructuralEquality :: IO ()
testRuntimeFallbackRejectsQualifiedMethodStructuralEquality = do
  result <- evaluateFixture qualifiedMethodStructuralEqualityExpr
  assertRuntimeErrorContains "runtime fallback qualified method structural equality" "E3020" result
  assertRuntimeErrorContains
    "runtime fallback qualified method structural equality callable text"
    "missing or inconsistent checked capability evidence"
    result

testSelectedMethodRejectsMismatchedEvidence :: IO ()
testSelectedMethodRejectsMismatchedEvidence = do
  (_, addresses, scope) <- analyzeRuntimeFacts "class RuntimeDefault(a) { defaultValue : a. }. impl RuntimeDefault(Int) { defaultValue = 41. }. (RuntimeDefault::defaultValue @Int)."
  let invalidSlot (MethodReference address identity _) = MethodReference address identity 99
      invalidSlot declaration = declaration
      malformed = scope {scopeDeclarations = map invalidSlot (scopeDeclarations scope)}
  assertEqual "fixture contains a selected method" True (not (null (expressionEvidenceInventory addresses scope)))
  result <- evaluateFixture (ExecutableFixture malformed Map.empty)
  assertRuntimeErrorContains "invalid selected member" "E3020" result

-- Nonbinding receivers cannot carry evidence in CheckedForm. A missing evidence
-- hole must fail during emission, before any executable product is published.
testDictionaryReceiverInvariant :: IO ()
testDictionaryReceiverInvariant = do
  let source =
        CheckedExpr
          (pointSpan 1 1)
          ( CheckedReference
              (LexicalReference (BinderId (StandaloneSourceUnit standaloneModulePath, NodeId 0)))
              [EvidenceHoleId 0]
          )
      emit = lowerScope IntMap.empty [] (CheckedScope [] [] (Just source))
  result <- try @CompilerInvariantViolation (evaluate (execState emit initialLoweringState))
  case result of
    Left _ -> pure ()
    Right _ -> failTest "emission published code with missing dictionary evidence"

testDictionaryResolutionDemand :: IO ()
testDictionaryResolutionDemand = do
  let missingEvidence = DictionaryParameter 404 [] NonEmpty.:| []
      supply = runExceptT . applyDictionaryArguments IntMap.empty missingEvidence
      code = Code (pointSpan 1 1) (Constant (IntegerConstant 41))
  ordinary <- supply (ValueEntry (VInt 41))
  case ordinary of
    Right (ValueEntry (VInt value)) -> assertEqual "ordinary value" 41 value
    _ -> failTest "unused evidence must not be resolved for an ordinary value"
  annotated <- supply (AnnotatedEntry RootCallable (ValueEntry (VInt 41)))
  case annotated of
    Right (AnnotatedEntry identity (ValueEntry (VInt value))) -> do
      assertEqual "preserved method annotation" RootCallable identity
      assertEqual "annotated value" 41 value
    _ -> failTest "unused evidence must preserve the annotated value"
  cell <- newCell (DeferredRecipe invalidDictionaryCode code IntMap.empty)
  deferred <- supply (DeferredEntry cell)
  case deferred of
    Right (DeferredEntry returned) -> do
      completeCell cell (Right (VInt 41))
      state <- readCell returned
      case state of
        Completed (Right (VInt value)) -> assertEqual "original shared cell" 41 value
        _ -> failTest "dictionary supply must retain the original deferred cell"
    _ -> failTest "unused evidence must not be resolved for a deferred binding"
  allocator <- newMemoAllocator
  cache <- MemoOwner allocator 0 <$> newIORef Map.empty
  forM_
    [MethodEntry RootCallable 0, DictionaryFunction cache [(0, 0)] code IntMap.empty]
    ( \entry -> do
        result <- supply entry
        assertLeftDiagnosticContains "required evidence" "E3020" (void result)
    )

testCrossSessionSpecializationOwner :: IO ()
testCrossSessionSpecializationOwner = do
  allocator <- newMemoAllocator
  let code = Code (pointSpan 1 1) (Constant (IntegerConstant 41))
      binding = BindingCode code (WithDictionaries (NonEmpty.singleton (0, 0))) mempty
      allocate = allocateScope allocator IntMap.empty
  earlier <- allocate (ScopeCode [(slot, binding) | slot <- [1 .. 100]] [] [] Nothing)
  later <- allocate (ScopeCode [] [Implementation 0 [] []] [] Nothing)
  case (IntMap.lookup 100 earlier, IntMap.lookup 0 later) of
    (Just receiver@DictionaryFunction {recipeMemo = older}, Just (ImplementationEntry younger _ _)) -> do
      identity <- newUnique
      let dictionary = RuntimeDictionary identity younger mempty mempty []
          evidence = DictionaryParameter 0 [] NonEmpty.:| []
          supply =
            runExceptT $
              applyDictionaryArguments (IntMap.singleton 0 (DictionaryEntry dictionary)) evidence receiver
      first <- supply
      second <- supply
      case (first, second) of
        (Right (DeferredEntry original), Right (DeferredEntry shared)) -> do
          completeCell original (Right (VInt 41))
          state <- readCell shared
          case state of
            Completed (Right (VInt value)) -> assertEqual "shared specialization" 41 value
            _ -> failTest "specialization must share its cell across repeated demand"
        _ -> failTest "expected specialized deferred cells"
      assertEqual "older recipe cache stays empty" 0 . Map.size =<< readIORef (memoEntries older)
      assertEqual "younger invocation owns the specialization" 1 . Map.size =<< readIORef (memoEntries younger)
    _ -> failTest "expected naturally allocated memo owners"

testMemoHitSkipsConstruction :: IO ()
testMemoHitSkipsConstruction = do
  allocator <- newMemoAllocator
  let code = Code (pointSpan 1 1) (Constant (IntegerConstant 41))
      scope = ScopeCode [(1, BindingCode code (WithDictionaries (NonEmpty.singleton (3, 0))) mempty)] [Implementation 2 [] []] [] Nothing
  environment <- allocateScope allocator IntMap.empty scope
  case IntMap.lookup 1 environment of
    Just receiver -> do
      let supply env =
            runExceptT $
              applyDictionaryArguments
                env
                (DictionaryImplementation 2 [] NonEmpty.:| [])
                receiver
          poison (ImplementationEntry owner _ _) =
            ImplementationEntry
              owner
              (error "cache hit inspected superclass layout")
              (error "cache hit inspected method table")
          poison entry = entry
      first <- supply environment
      second <- supply (IntMap.adjust poison 2 environment)
      case (first, second) of
        (Right (DeferredEntry original), Right (DeferredEntry shared)) -> do
          completeCell original (Right (VInt 41))
          state <- readCell shared
          case state of
            Completed (Right (VInt value)) -> assertEqual "memoized binding cell" 41 value
            _ -> failTest "cache hit rebuilt its specialization"
        _ -> failTest "cache hit evaluated dictionary construction"
    _ -> failTest "missing generic binding"

testIncompatibleMemoAllocators :: IO ()
testIncompatibleMemoAllocators = forM_ [False, True] $ \factory -> do
  local <- newMemoAllocator
  foreignAllocator <- newMemoAllocator
  receiverEnvironment <- allocate local (if factory then implementation else binding)
  foreignEnvironment <- allocate foreignAllocator implementation
  case (IntMap.lookup 0 receiverEnvironment, IntMap.lookup 0 foreignEnvironment) of
    (Just receiver, Just (ImplementationEntry foreignOwner _ _)) -> do
      owner <- case receiver of
        DictionaryFunction {recipeMemo = cache} -> pure cache
        ImplementationEntry cache _ _ -> pure cache
        _ -> failTest "expected a memoized receiver"
      assertEqual
        "independent allocators have colliding local IDs"
        (memoIdentity owner)
        (memoIdentity foreignOwner)
      identity <- newUnique
      let dictionary = RuntimeDictionary identity foreignOwner mempty mempty []
          environment = IntMap.insert 1 (DictionaryEntry dictionary) receiverEnvironment
          selected =
            if factory
              then DictionaryImplementation 0 [DictionaryParameter 1 []]
              else DictionaryParameter 1 []
          entry = if factory then MethodEntry RootCallable 0 else receiver
          evidence = selected NonEmpty.:| []
      result <- runExceptT (applyDictionaryArguments environment evidence entry)
      assertLeftDiagnosticContains "unrelated allocator rejection" "different memo allocators" (void result)
      assertEqual "receiver cache untouched" 0 . Map.size =<< readIORef (memoEntries owner)
      assertEqual "foreign cache untouched" 0 . Map.size =<< readIORef (memoEntries foreignOwner)
    _ -> failTest "expected naturally allocated memo owners"
  where
    allocate allocator = allocateScope allocator IntMap.empty
    implementation = ScopeCode [] [Implementation 0 [] []] [] Nothing
    binding =
      ScopeCode
        [ ( 0,
            BindingCode
              (Code (pointSpan 1 1) (Constant (IntegerConstant 41)))
              (WithDictionaries (NonEmpty.singleton (0, 0)))
              mempty
          )
        ]
        []
        []
        Nothing

testQualifiedMethodDispatchExecutesImplBody :: IO ()
testQualifiedMethodDispatchExecutesImplBody = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost (runtimeEqSource <> "RuntimeEq::equals 1 1.")
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "True") (runOutput result)

testLetBoundQualifiedMethodDispatchExecutesImplBody :: IO ()
testLetBoundQualifiedMethodDispatchExecutesImplBody = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      ( runtimeEqSource
          <> """
             result = RuntimeEq::equals 1 1.
             result.
             """
      )
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "True") (runOutput result)

testQualifiedMethodDispatchSelectsRuntimeBodyByArgumentTypes :: IO ()
testQualifiedMethodDispatchSelectsRuntimeBodyByArgumentTypes = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      ( runtimeEqSource
          <> """
             impl RuntimeEq(Bool) {
             equals = \\(left, right) -> left != right.
             }.
             (RuntimeEq::equals 1 2, RuntimeEq::equals True False).
             """
      )
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(False, True)") (runOutput result)

testNullaryMethodSelectionRecordsCanonicalAnalyzedEvidence :: IO ()
testNullaryMethodSelectionRecordsCanonicalAnalyzedEvidence = do
  (inference, addresses, analyzedExpression) <-
    analyzeRuntimeFacts
      """
      class RuntimeDefault(a) {
      defaultValue : a.
      }.
      impl RuntimeDefault(Int) {
      defaultValue = 41.
      }.
      impl RuntimeDefault(Bool) {
      defaultValue = True.
      }.
      expected : Int.
      expected = RuntimeDefault::defaultValue.
      (expected, RuntimeDefault::defaultValue @Bool).
      """
  assertEqual "nullary evidence inference errors" [] (filter isErrorDiagnostic (checkDiagnostics inference))
  assertEqual
    "the class selector owns the canonical method slot"
    [0]
    [slot | MethodReference _ _ slot <- scopeDeclarations analyzedExpression]
  case implementationIdentities addresses of
    [runtimeIntImpl, runtimeBoolImpl] -> do
      let expectedResultEvidence = runtimeIntImpl
          explicitTargetEvidence = runtimeBoolImpl
      assertEqual
        "all nullary selection modes retain their exact selected evidence"
        (sort [expectedResultEvidence, explicitTargetEvidence])
        (sort (expressionEvidenceInventory addresses analyzedExpression))
    implementations ->
      failTest ("expected two nullary implementation identities, got " <> Text.pack (show implementations))

testQualifiedMethodDispatchAppliesTypedCallableArgumentHint :: IO ()
testQualifiedMethodDispatchAppliesTypedCallableArgumentHint = do
  result <- runTypedCallablePlanCase "RuntimePick::pick" "choose 1"
  assertTypedCallablePlanResult "typed callable argument plan" result

testQualifiedMethodDispatchAppliesTypedCallableArgumentHintThroughPrefixDollar :: IO ()
testQualifiedMethodDispatchAppliesTypedCallableArgumentHintThroughPrefixDollar = do
  result <- runTypedCallablePlanCase "RuntimePick::pick" "($) choose 1"
  assertTypedCallablePlanResult "typed callable argument plan through prefix dollar" result

testQualifiedMethodDispatchAppliesClosureArgumentSignatureHint :: IO ()
testQualifiedMethodDispatchAppliesClosureArgumentSignatureHint = do
  result <- runTypedCallablePlanCase "\\(itemValue) -> RuntimePick::pick itemValue" "choose 1"
  assertTypedCallablePlanResult "closure argument signature plan" result

runTypedCallablePlanCase :: Text.Text -> Text.Text -> IO RunResult
runTypedCallablePlanCase chooseExpression resultExpression =
  runSource
    SourceIdentity.standaloneSourceFile
    defaultCompilerOptions
    disabledRuntimeHost
    ( "class RuntimePick(a) { pick : a -> Bool. }.\n"
        <> "impl RuntimePick(Int) { pick = \\(itemValue) -> True. }.\n"
        <> "impl RuntimePick(UInt8) { pick = \\(itemValue) -> False. }.\n"
        <> "choose : UInt8 -> Bool.\nchoose = "
        <> chooseExpression
        <> ".\n"
        <> resultExpression
        <> "."
    )

assertTypedCallablePlanResult :: Text.Text -> RunResult -> IO ()
assertTypedCallablePlanResult label result = do
  assertEqual (label <> " compile errors") [] (runCompileErrors result)
  assertEqual (label <> " runtime errors") [] (runRuntimeErrors result)
  assertEqual (label <> " output") (Just "False") (runOutput result)

testQualifiedMethodDispatchPreservesPhantomAdtApplicationBindingHint :: IO ()
testQualifiedMethodDispatchPreservesPhantomAdtApplicationBindingHint = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      data Tag a = Tag.
      class RuntimePick(a) { pick : a -> Bool. }.
      impl RuntimePick(Tag(Int)) { pick = \\(tag) -> True. }.
      impl RuntimePick(Tag(UInt8)) { pick = \\(tag) -> False. }.
      tag : Tag(UInt8).
      tag = Tag.
      RuntimePick::pick tag.
      """
  assertTypedCallablePlanResult "phantom ADT application plan" result

testQualifiedMethodDispatchPreservesAdtConcretePayloadHint :: IO ()
testQualifiedMethodDispatchPreservesAdtConcretePayloadHint = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      data Box a = Box Float32 a.
      class RuntimePick(a) { pick : a -> Bool. }.
      impl RuntimePick(Box(UInt8)) { pick = \\(box) -> False. }.
      box : Box(UInt8).
      box = Box 1.5f32 (toUInt8 2).
      RuntimePick::pick box.
      """
  assertTypedCallablePlanResult "ADT concrete payload plan" result

testQualifiedMethodDispatchPreservesMonomorphicAdtConcretePayloadHint :: IO ()
testQualifiedMethodDispatchPreservesMonomorphicAdtConcretePayloadHint = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      data Token = Token UInt8.
      class RuntimePick(a) { pick : a -> Bool. }.
      impl RuntimePick(Int) { pick = \\(itemValue) -> True. }.
      impl RuntimePick(UInt8) { pick = \\(itemValue) -> False. }.
      token = Token 1.
      case token of { | Token itemValue -> RuntimePick::pick itemValue. }.
      """
  assertTypedCallablePlanResult "monomorphic ADT concrete payload plan" result

testQualifiedMethodDispatchKeepsNestedInferredHintsScoped :: IO ()
testQualifiedMethodDispatchKeepsNestedInferredHintsScoped = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      disabledRuntimeHost
      ( """
        dummy = 0.
        z = 1.
        x = { y : UInt8.
        y = 1.
        y. }.
        class RuntimePick(a) {
        pick : a -> Bool.
        }.
        impl RuntimePick(Int) {
        pick = \\(itemValue) -> True.
        }.
        impl RuntimePick(UInt8) {
        pick = \\(itemValue) -> False.
        }.
        RuntimePick::pick z.
        """
      )
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "True") (runOutput result)

testAuthoredModuleTransitionOwnsFactsAndEvidence :: IO ()
testAuthoredModuleTransitionOwnsFactsAndEvidence = do
  (inference, addresses, analyzedExpression) <-
    analyzeRuntimeFacts
      """
      module App::Main {
      class RuntimePick(a) {
      pick : a -> Bool.
      }.
      impl RuntimePick(Int) {
      pick = \\(itemValue) -> True.
      }.
      owned = 1.
      RuntimePick::pick owned.
      }
      """
  assertEqual "authored-module inference errors" [] (filter isErrorDiagnostic (checkDiagnostics inference))
  let authoredPath = mkModulePath (mkIdentifier "App" NonEmpty.:| [mkIdentifier "Main"])
      implementationIds =
        [ identity
        | identity@(ImplId (NamedSourceUnit owner, _)) <- implementationIdentities addresses,
          owner == authoredPath
        ]
      selectedEvidence = expressionEvidenceInventory addresses analyzedExpression
  assertEqual "one authored implementation" 1 (length implementationIds)
  assertEqual
    "qualified method evidence uses the authored module implementation id"
    implementationIds
    selectedEvidence

implementationIdentities :: Map.Map ResolvedReference RuntimeAddress -> [ImplId]
implementationIdentities addresses = [identity | ImplementationDictionaryReference identity <- Map.keys addresses]

expressionEvidenceInventory :: Map.Map ResolvedReference RuntimeAddress -> ScopeCode -> [ImplId]
expressionEvidenceInventory addresses executable = scope executable
  where
    identities = Map.fromList [(address, identity) | (ImplementationDictionaryReference identity, address) <- Map.toList addresses]
    scope recipe =
      foldMap (expression . bindingBody . snd) (scopeBindings recipe)
        <> foldMap declaration (scopeDeclarations recipe)
        <> foldMap action (scopeActions recipe)
        <> foldMap expression (scopeFinal recipe)
    declaration (Implementation _ _ methods) = foldMap (expression . bindingBody) methods
    declaration _ = []
    action (Execute value) = expression value
    action _ = []
    expression (Code _ instruction) = case instruction of
      SupplyDictionaries _ selections -> foldMap selection selections
      Lambda function -> expression (functionBody function)
      List values -> foldMap expression values
      Tuple values -> foldMap expression values
      Apply function argument -> expression function <> expression argument
      Branch condition yes no -> foldMap expression [condition, yes, no]
      Match subject arms -> expression subject <> foldMap arm arms
      Block recipe -> scope (recipe {scopeFinal = Just (scopeFinal recipe)})
      _ -> []
    arm (ArmCode _ guard body) = foldMap expression guard <> expression body
    selection (DictionaryImplementation address _) = maybeToList (Map.lookup address identities)
    selection _ = []

analyzeRuntimeFacts :: Text.Text -> IO (CheckResult (), Map.Map ResolvedReference RuntimeAddress, ScopeCode)
analyzeRuntimeFacts source = do
  resolved <- either (failTest . renderDiagnostic) pure (resolveSourceFixture source)
  let (inference, emitted) =
        runState
          (compileResolvedModule (emptyCompileInputs defaultWarningSettings) False mempty resolved)
          initialLoweringState
  case inference of
    CheckRejected _ -> failTest ("runtime-facts analysis failed: " <> Text.unlines (map renderDiagnostic (checkDiagnostics inference)))
    CheckComplete _ artifact -> pure (void inference, loweringAddresses emitted, loweredScopeCode (compiledModuleScope artifact))

testQualifiedMethodDispatchRejectsDirectSelfAlias :: IO ()
testQualifiedMethodDispatchRejectsDirectSelfAlias = do
  maybeResult <-
    timeout
      1000000
      ( try
          ( runSource
              SourceIdentity.standaloneSourceFile
              defaultCompilerOptions
              disabledRuntimeHost
              ( """
                class RuntimeEq(a) {
                equals : a -> a -> Bool.
                }.
                impl RuntimeEq(Int) {
                equals = RuntimeEq::equals.
                }.
                RuntimeEq::equals 1 1.
                """
              )
          ) ::
          IO (Either SomeException RunResult)
      )
  case maybeResult of
    Nothing ->
      failTest "expected direct qualified method self alias to terminate with a runtime diagnostic, but evaluation timed out"
    Just (Left err) ->
      failTest ("expected deterministic runtime diagnostic for direct qualified method self alias, but evaluation raised " <> Text.pack (show err))
    Just (Right result) -> do
      assertEqual "compile errors" [] (runCompileErrors result)
      assertSingleDiagnosticContains
        "direct qualified method self alias runtime code"
        "E3021"
        (runRuntimeErrors result)
      assertSingleDiagnosticContains
        "direct qualified method self alias runtime text"
        "recursive dictionary binding"
        (runRuntimeErrors result)
      assertEqual "runtime output is suppressed on runtime failure" Nothing (runOutput result)

testQualifiedMethodDispatchRejectsWrappedSelfAlias :: IO ()
testQualifiedMethodDispatchRejectsWrappedSelfAlias = do
  maybeResult <-
    timeout
      1000000
      ( try
          ( runSource
              SourceIdentity.standaloneSourceFile
              defaultCompilerOptions
              disabledRuntimeHost
              ( """
                class RuntimeEq(a) {
                equals : a -> a -> Bool.
                }.
                impl RuntimeEq(Int) {
                equals = if True then RuntimeEq::equals else \\(left, right) -> left == right.
                }.
                RuntimeEq::equals 1 1.
                """
              )
          ) ::
          IO (Either SomeException RunResult)
      )
  case maybeResult of
    Nothing ->
      failTest "expected wrapped qualified method self alias to terminate with a runtime diagnostic, but evaluation timed out"
    Just (Left err) ->
      failTest ("expected deterministic runtime diagnostic for wrapped qualified method self alias, but evaluation raised " <> Text.pack (show err))
    Just (Right result) -> do
      assertEqual "compile errors" [] (runCompileErrors result)
      assertSingleDiagnosticContains
        "wrapped qualified method self alias runtime code"
        "E3021"
        (runRuntimeErrors result)
      assertSingleDiagnosticContains
        "wrapped qualified method self alias runtime text"
        "recursive dictionary binding"
        (runRuntimeErrors result)
      assertEqual "runtime output is suppressed on runtime failure" Nothing (runOutput result)

testQualifiedMethodDispatchRejectsBlockLocalSelfAlias :: IO ()
testQualifiedMethodDispatchRejectsBlockLocalSelfAlias = do
  maybeResult <-
    timeout
      1000000
      ( try
          ( runSource
              SourceIdentity.standaloneSourceFile
              defaultCompilerOptions
              disabledRuntimeHost
              ( """
                class RuntimeFlag(a) {
                enabled : Bool.
                }.
                impl RuntimeFlag(Int) {
                enabled = { helper = (RuntimeFlag::enabled @Int).
                helper. }.
                }.
                (RuntimeFlag::enabled @Int).
                """
              )
          ) ::
          IO (Either SomeException RunResult)
      )
  case maybeResult of
    Nothing ->
      failTest "expected block-local qualified method self alias to terminate with a runtime diagnostic, but evaluation timed out"
    Just (Left err) ->
      failTest ("expected deterministic runtime diagnostic for block-local qualified method self alias, but evaluation raised " <> Text.pack (show err))
    Just (Right result) -> do
      assertEqual "compile errors" [] (runCompileErrors result)
      assertSingleDiagnosticContains
        "block-local qualified method self alias runtime code"
        "E3021"
        (runRuntimeErrors result)
      assertSingleDiagnosticContains
        "block-local qualified method self alias runtime text"
        "recursive dictionary binding"
        (runRuntimeErrors result)
      assertEqual "runtime output is suppressed on runtime failure" Nothing (runOutput result)

testQualifiedMethodDispatchRejectsFullArityRuntimeAmbiguity :: IO ()
testQualifiedMethodDispatchRejectsFullArityRuntimeAmbiguity =
  assertRuntimeErrorContains
    "fully applied ambiguous qualified method"
    "missing or inconsistent checked capability evidence"
    =<< evaluateFixture ambiguousQualifiedMethodRuntimeExpr

testQualifiedMethodDispatchExecutesLocalAdtImplBody :: IO ()
testQualifiedMethodDispatchExecutesLocalAdtImplBody = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      ( runtimeEqSource
          <> """
             data Token = Token Int.
             data Box a = Box a.
             impl RuntimeEq(Token) {
             equals = \\(left, right) -> True.
             }.
             impl RuntimeEq(Box(Int)) {
             equals = \\(left, right) -> True.
             }.
             result = (RuntimeEq::equals (Token 1) (Token 2), RuntimeEq::equals (Box 1) (Box 2)).
             result.
             """
      )
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(True, True)") (runOutput result)

testMethodBearingCapabilityDeclarationsRuntimeInert :: IO ()
testMethodBearingCapabilityDeclarationsRuntimeInert = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      ( runtimeEqSource
          <> """
             x = 1.
             x.
             """
      )
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "method-bearing capability declarations do not affect runtime output" (Just "1") (runOutput result)

testSuperclassAndAliasEvidence :: IO ()
testSuperclassAndAliasEvidence = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      disabledRuntimeHost
      """
      data Box a = Box a.
      class Parent(a) { parentSame : a -> a -> Bool. }.
      impl Parent(Int) { parentSame = \\(x, y) -> __kernel_equalsInt64 x y. }.
      impl @{Parent(a)}: Parent(Box(a)) { parentSame = \\(Box x, Box y) -> parentSame x y. }.
      class @{Parent(a)}: Child(a) {
        childSame : a -> a -> Bool.
        childSame = \\(x, y) -> parentSame x y.
      }.
      impl Child(Int) { }.
      impl @{Child(a)}: Child(Box(a)) { }.
      check : @{Child(a)}: a -> a -> Bool.
      check = \\(x, y) -> if childSame x y then parentSame x y else False.
      class Transforming(f) { transform : (a -> b) -> f(a) -> f(b). }.
      impl Transforming(Box) { transform = \\(change, Box x) -> Box (change x). }.
      saved = transform.
      (check (Box 1) (Box 1), check (Box 1) (Box 2), saved @(Int) (\\(x) -> __kernel_equalsInt64 x 1) (Box 1)).
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(True, False, Box(True))") (runOutput result)

testRecursiveHelperEvidence :: IO ()
testRecursiveHelperEvidence = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      disabledRuntimeHost
      """
      class Same(a) { same : a -> Bool. }.
      impl Same(Int) { same = \\(x) -> True. }.
      impl Same(Bool) { same = \\(x) -> False. }.
      signed : @{Same(a)}: [a] -> Bool.
      signed = \\(xs) -> case xs of { | [] -> True. | [x | rest] -> if same x then signed rest else False. }.

        first = \\(xs) -> case xs of { | [] -> True. | [x | rest] -> if same x then second rest else False. }.
        second = \\(xs) -> case xs of { | [] -> True. | [x | rest] -> if same x then first rest else False. }.

      (signed [1,2,3], signed [True], first [1,2,3,4], second [False]).
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(True, False, True, False)") (runOutput result)

testMethodLocalTraversal :: IO ()
testMethodLocalTraversal = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      disabledRuntimeHost
      """
      data Box a = Box a.
      data Wrap a = Wrap a.
      class Transforming(f) { transform : (a -> b) -> f(a) -> f(b). }.
      impl Transforming(Wrap) { transform = \\(change, Wrap x) -> Wrap (change x). }.
      class Traversing(f) {
        traverse : @{Transforming(g)}: (a -> g(b)) -> f(a) -> g(f(b)).
      }.
      impl Traversing(Box) {
        traverse = \\(change, Box x) -> transform Box (change x).
      }.
      (traverse (\\(x) -> Wrap (__kernel_equalsInt64 x 1)) (Box 1),
       traverse (\\(x) -> Wrap [x]) (Box True)).
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(Wrap(Box(True)), Wrap(Box([True])))") (runOutput result)
