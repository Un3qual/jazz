{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Semantics.Runtime.RenderingTests
  ( renderingTests,
  )
where

import Control.Exception
  ( SomeException,
    try,
  )
import Control.Monad (void)
import qualified Data.Text as Text
import Jazz.Compiler.AST
  ( Literal (..),
  )
import Jazz.Compiler.BuiltinCatalog (BuiltinSymbol (..))
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Diagnostics.Runtime (BooleanContext (BranchCondition))
import Jazz.Compiler.Driver
  ( RunResult,
    defaultCompilerOptions,
    runCompileErrors,
    runOutput,
    runRuntimeErrors,
    runSource,
  )
import Jazz.Compiler.FractionalLiteral
  ( fractionalLiteralToRational,
    mkFractionalLiteralSource,
  )
import Jazz.Compiler.Literal (LiteralAtom (..), mkFloatLiteral)
import Jazz.Compiler.Lowering (prepareLiteral)
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Runtime
  ( RuntimeValue (..),
    renderRuntimeValue,
  )
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.Runtime.Numeric (roundFloatTarget)
import Jazz.Compiler.Runtime.Primitives (evalBuiltin)
import Jazz.Compiler.Runtime.Semantics
  ( matchesLiteral,
    preparedLiteralValue,
    runtimeBoolean,
  )
import Jazz.Compiler.Semantics.Runtime.Fixtures
import Jazz.Compiler.Semantics.Runtime.ResolvedFixture
import Jazz.Compiler.Semantics.Runtime.Shared
import Jazz.Compiler.TypeRepresentation
  ( NumericType (..),
  )
import Jazz.TestHarness
  ( NamedTest,
    assertContains,
    assertEqual,
    assertLeftDiagnosticCodeAndContains,
    assertSingleDiagnosticContains,
    failTest,
    noPreludeOptions,
  )
import System.Timeout
  ( timeout,
  )

renderingTests :: [NamedTest]
renderingTests =
  [ ("deep values render without repeated prefix copying", testDeepRendering),
    ("fixity option names remain ordinary values", testFixityOptionNames),
    ("Unit renders and participates in structural equality", testUnitRenderingAndEquality),
    ("Char and Text literals evaluate and render", testCharTextLiteralRendering),
    ("quoted Text preserves ordinary runs and scalar escapes", testQuotedTextRuns),
    ("Char and Text strict equality evaluates", testCharTextStrictEquality),
    ("Char and Text literal patterns match", testCharTextLiteralPatterns),
    ("literal matching avoids comparing callables", testRuntimeValueMatchesLiteral),
    ("private text traversal primitives evaluate Unicode scalars", testPrivateTextTraversalRuntimeSuccess),
    ("private itemValue rendering primitive uses deterministic source rendering", testPrivateValueRenderingRuntimeSuccess),
    ("collection and scalar primitives evaluate", testCollectionScalarRuntimeSuccess),
    ("Unicode case and bulk text primitives evaluate", testUnicodeCaseAndBulkTextRuntimeSuccess),
    ("checked scalar conversion rejects non-scalars", testCheckedScalarConversionRejectsNonScalars),
    ("runtime fallback rejects invalid primitive arguments", testRuntimeFallbackRejectsInvalidPrimitiveArguments),
    ("runtime type errors leave rejected payloads lazy", testRuntimeTypeErrorPayloads),
    ("direct self alias produces deterministic runtime diagnostic", testDirectSelfAliasRuntimeError),
    ("wrapped direct self alias produces deterministic runtime diagnostic", testWrappedDirectSelfAliasRuntimeError),
    ("constructor over-application rejects a non-function", testConstructorOverApplicationRuntimeError),
    ("bare dollar operator itemValue applies at runtime", testDollarOperatorValueRuntimeSuccess),
    ("bare operator itemValue applies at runtime", testBareOperatorValueRuntimeSuccess),
    ("explicit partial application of bare operator itemValue applies at runtime", testExplicitPartialOperatorValueRuntimeSuccess),
    ("left operator section applies at runtime", testLeftOperatorSectionRuntimeSuccess),
    ("right operator section applies at runtime", testRightOperatorSectionRuntimeSuccess),
    ("declared user operator infix applies at runtime", testDeclaredUserOperatorInfixRuntimeSuccess),
    ("declared custom precedence user operator groups at runtime", testDeclaredCustomPrecedenceUserOperatorRuntimeSuccess),
    ("declared user operator signature applies at runtime", testDeclaredUserOperatorSignatureRuntimeSuccess),
    ("declared user operator itemValue applies at runtime", testDeclaredUserOperatorValueRuntimeSuccess),
    ("declared user left operator section applies at runtime", testDeclaredUserLeftOperatorSectionRuntimeSuccess),
    ("declared user right operator section preserves argument order", testDeclaredUserRightOperatorSectionRuntimeSuccess),
    ("map + hd evaluates over nested list literals", testMapHdNestedListsRuntimeSuccess),
    ("filter keeps only matching list elements", testFilterRuntimeSuccess),
    ("tl returns the tail of a non-empty list", testTlReturnsTailRuntimeValue),
    ("tuple literal evaluates and renders at runtime", testTupleLiteralRuntimeValue),
    ("hd on empty list produces fatal runtime diagnostic", testHdEmptyListRuntimeError),
    ("tl on empty list produces fatal runtime diagnostic", testTlEmptyListRuntimeError),
    ("direct runtime helper rejects canonical prelude alias without bundled prelude", testRuntimeHelperRejectsCanonicalAlias),
    ("runtime fallback rejects kernel filter predicate returning non-Bool", testRuntimeFallbackRejectsFilterPredicateNonBool),
    ("structural list equality evaluates at runtime", testStructuralListEqualityRuntimeSuccess),
    ("structural tuple equality evaluates at runtime", testStructuralTupleEqualityRuntimeSuccess),
    ("explicit ADT equality evaluates at runtime", testExplicitAdtEqualityRuntimeSuccess),
    ("runtime fallback rejects direct callable equality", testRuntimeFallbackRejectsDirectCallableEquality),
    ("callable container equality is rejected by checking", testCallableContainerEqualityRejectedByChecking),
    ("scope with only declarations has no runtime output", testDeclarationOnlyScopeHasNoOutput),
    ("scope result requires terminal expression", testScopeDeclarationAfterExprClearsResult)
  ]

testRuntimeTypeErrorPayloads :: IO ()
testRuntimeTypeErrorPayloads =
  mapM_
    check
    [ ("List", VList (error "rejected list contents demanded")),
      ("Function", VClosure (error "rejected closure fields demanded")),
      ( "Text",
        VAnnotated
          (error "rejected annotation identity demanded")
          (VText (error "rejected text contents demanded"))
      )
    ]
  where
    check (name, value) =
      mapM_
        (assertLeftDiagnosticCodeAndContains "lazy rejected payload" "E3020" name)
        [ void (runtimeBoolean BranchCondition value),
          void (evalBuiltin False (BuiltinConvert NumericInt64 NumericFloat64) [value]),
          void (evalBuiltin False BuiltinTextLength [value])
        ]

testUnitRenderingAndEquality :: IO ()
testUnitRenderingAndEquality = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "(() == (), ())."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(True, ())") (runOutput result)

testCharTextLiteralRendering :: IO ()
testCharTextLiteralRendering = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "('a', '\\n', \"Jazz\", \"a\\n\\\"b\")."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "('a', '\\n', \"Jazz\", \"a\\n\\\"b\")") (runOutput result)

testQuotedTextRuns :: IO ()
testQuotedTextRuns = do
  assertEqual
    "ordinary Unicode, named escapes and hexadecimal controls"
    "\"Jazz🙂\\0\\u{1}\\u{8}\\t\\n\\r\\\\\\'\\\"\\u{7F}\\u{85}é\""
    (renderRuntimeValue (VText "Jazz🙂\NUL\SOH\b\t\n\r\\'\"\DEL\x85\&é"))

  let plain = Text.replicate 2000 "a🙂"
  assertEqual
    "dense escapes across batch boundaries followed by ordinary Unicode"
    ("\"" <> Text.replicate 1030 "\\n" <> plain <> "\\t\"")
    (renderRuntimeValue (VText (Text.replicate 1030 "\n" <> plain <> "\t")))

testCharTextStrictEquality :: IO ()
testCharTextStrictEquality = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "('a' == 'a', 'a' != 'b', \"Jazz\" == \"Jazz\", \"Jazz\" != \"jazz\", Equatable::equals 'a' 'a', Equatable::equals \"Jazz\" \"Jazz\")."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(True, True, True, True, True, True)") (runOutput result)

testCharTextLiteralPatterns :: IO ()
testCharTextLiteralPatterns = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "(case 'a' of { | 'a' -> 1. | _ -> 0. }, case \"Jazz\" of { | \"Jazz\" -> 1. | _ -> 0. })."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(1, 1)") (runOutput result)

testRuntimeValueMatchesLiteral :: IO ()
testRuntimeValueMatchesLiteral = do
  assertEqual
    "integer literal matches"
    True
    (matchesLiteral (VInt 7) (Right (IntegerAtom 7)))
  assertEqual
    "different text literal does not match"
    False
    (matchesLiteral (VText "Jazz") (Right (TextAtom "jazz")))
  assertEqual
    "narrowing finite values saturates at the signed Float16 limits"
    [65504, -65504]
    (map (roundFloatTarget NumericFloat16) [65536, -1e10])
  let float32Literal = mkFloatLiteral (fractionalLiteralToRational (mkFractionalLiteralSource 1 1 1)) NumericFloat32
  assertEqual
    "targeted Float32 test value rounds away from source Double"
    False
    (1.1 == roundFloatTarget NumericFloat32 1.1)
  case preparedLiteralValue (prepareLiteral float32Literal) of
    VFloat value -> assertEqual "targeted Float32 expression retains rounding" (roundFloatTarget NumericFloat32 1.1) value
    _ -> failTest "expected a floating expression constant"
  closureResult <- evaluateFixture (runtimeExpr (expressionLambda "item" (expressionVariable "item")))
  case closureResult of
    Right (Just closureRuntimeValue) ->
      assertEqual
        "closure is never a literal match"
        False
        (matchesLiteral closureRuntimeValue (Left True))
    otherResult ->
      failTest ("expected closure runtime value, got " <> Text.pack (show otherResult))

testPrivateTextTraversalRuntimeSuccess :: IO ()
testPrivateTextTraversalRuntimeSuccess = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      "(__kernel_textLength \"\", __kernel_textLength \"a🙂é\", __kernel_textUnconsRaw \"\", __kernel_textUnconsRaw \"🙂x\")."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(0, 3, [], [('🙂', \"x\")])") (runOutput result)

testPrivateValueRenderingRuntimeSuccess :: IO ()
testPrivateValueRenderingRuntimeSuccess = do
  result <-
    evaluateFixture
      ( runtimeExpr
          ( expressionApply
              (expressionVariable "__kernel_renderValue")
              (expressionTuple [expressionLiteral (LChar 'a'), expressionLiteral (LText "\n")])
          )
      )
  case result of
    Right (Just (VText renderedValue)) ->
      assertEqual "private itemValue renderer" "('a', \"\\n\")" renderedValue
    Right otherValue ->
      failTest ("expected rendered Text value, got " <> Text.pack (show otherValue))
    Left runtimeError ->
      failTest ("expected rendered Text value, got " <> Text.pack (show runtimeError))

testCollectionScalarRuntimeSuccess :: IO ()
testCollectionScalarRuntimeSuccess = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      ( "(__kernel_listPrependRaw \"first\" [\"second\"], "
          <> "__kernel_listReverseRaw [\"first\", \"second\"], "
          <> "__kernel_charToUInt32 '\\u{1F642}', "
          <> "__kernel_charFromUInt32Raw (toUInt32 128578), "
          <> "(__kernel_charIsAlpha 'é', __kernel_charIsAlphaNum '9', __kernel_charIsDigit '9', __kernel_charIsSpace '\\t', __kernel_charIsHexDigit 'F'), "
          <> "__kernel_textAppendChar (__kernel_textAppend \"Ja\" \"z\") 'z', "
          <> "__kernel_textFromChars ['J', '🙂', 'z'])."
      )
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual
    "primitive output"
    (Just "([\"first\", \"second\"], [\"second\", \"first\"], 128578, ['🙂'], (True, True, True, True, True), \"Jazz\", \"J🙂z\")")
    (runOutput result)

testUnicodeCaseAndBulkTextRuntimeSuccess :: IO ()
testUnicodeCaseAndBulkTextRuntimeSuccess = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      (__kernel_charIsLower 'é', __kernel_charIsUpper 'É',
       __kernel_charToLower 'É', __kernel_charToUpper 'é',
       __kernel_textConcat ["Ja", "zz", "🙂"]).
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual
    "case and bulk text output"
    (Just "(True, True, 'é', 'É', \"Jazz🙂\")")
    (runOutput result)

testCheckedScalarConversionRejectsNonScalars :: IO ()
testCheckedScalarConversionRejectsNonScalars = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      "(__kernel_charFromUInt32Raw (toUInt32 55296), __kernel_charFromUInt32Raw (toUInt32 1114112))."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "non-scalar conversion" (Just "([], [])") (runOutput result)

testRuntimeFallbackRejectsInvalidPrimitiveArguments :: IO ()
testRuntimeFallbackRejectsInvalidPrimitiveArguments =
  mapM_
    check
    [ ("__kernel_textLength", [integer 1]),
      ("__kernel_hd", [integer 1]),
      ("__kernel_map", [expressionVariable "__kernel_hd", integer 1]),
      ("__kernel_textAppend", [expressionLiteral (LText "a"), integer 1]),
      ("__kernel_textFromChars", [expressionList [integer 1]]),
      ("__kernel_textConcat", [expressionList [integer 1]])
    ]
  where
    integer = expressionLiteral . LInt
    check (primitive, arguments) =
      assertRuntimeErrorContains
        "invalid primitive arguments"
        "E3020"
        =<< evaluateFixture
          (runtimeExpr (foldl expressionApply (expressionVariable primitive) arguments))

testDirectSelfAliasRuntimeError :: IO ()
testDirectSelfAliasRuntimeError = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "f = f. f."
  assertSingleDiagnosticContains "direct self initialization" "E2021" (runCompileErrors result)
  assertEqual "no runtime execution" [] (runRuntimeErrors result)

testWrappedDirectSelfAliasRuntimeError :: IO ()
testWrappedDirectSelfAliasRuntimeError = do
  maybeResult <- timeout 1000000 (try (runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost " f = if True then f else 0.  f.") :: IO (Either SomeException RunResult))
  case maybeResult of
    Nothing ->
      failTest "expected wrapped direct self alias to terminate with a runtime diagnostic, but evaluation timed out"
    Just (Left err) ->
      failTest ("expected deterministic runtime diagnostic for wrapped direct self alias, but evaluation raised " <> Text.pack (show err))
    Just (Right result) -> do
      assertEqual "compile errors" [] (runCompileErrors result)
      assertSingleDiagnosticContains
        "wrapped direct self alias runtime code"
        "E3021"
        (runRuntimeErrors result)
      assertSingleDiagnosticContains
        "wrapped direct self alias runtime text"
        "recursive binding"
        (runRuntimeErrors result)
      assertEqual "runtime output is suppressed on runtime failure" Nothing (runOutput result)

testConstructorOverApplicationRuntimeError :: IO ()
testConstructorOverApplicationRuntimeError = do
  result <- evaluateFixture overAppliedConstructorExpr
  assertLeftDiagnosticCodeAndContains
    "constructor over-application runtime code"
    "E3020"
    "non-function"
    result

testDollarOperatorValueRuntimeSuccess :: IO ()
testDollarOperatorValueRuntimeSuccess = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "($) (1 +) 2."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "3") (runOutput result)

testBareOperatorValueRuntimeSuccess :: IO ()
testBareOperatorValueRuntimeSuccess = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "(+) 1 2."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "3") (runOutput result)

testExplicitPartialOperatorValueRuntimeSuccess :: IO ()
testExplicitPartialOperatorValueRuntimeSuccess = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "((+) 1) 2."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "3") (runOutput result)

testLeftOperatorSectionRuntimeSuccess :: IO ()
testLeftOperatorSectionRuntimeSuccess = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "(1 +) 2."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "3") (runOutput result)

testRightOperatorSectionRuntimeSuccess :: IO ()
testRightOperatorSectionRuntimeSuccess = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "(+ 1) 2."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "3") (runOutput result)

testDeclaredUserOperatorInfixRuntimeSuccess :: IO ()
testDeclaredUserOperatorInfixRuntimeSuccess = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      operator %% tier 2.
      (%%) = \\(left, right) -> left + right.
      1 %% 2.
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "3") (runOutput result)

testDeclaredCustomPrecedenceUserOperatorRuntimeSuccess :: IO ()
testDeclaredCustomPrecedenceUserOperatorRuntimeSuccess = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      operator %% precedence 99.
      (%%) = \\(left, right) -> left - right.
      20 + 10 %% 3 * 2.
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "34") (runOutput result)

testDeclaredUserOperatorSignatureRuntimeSuccess :: IO ()
testDeclaredUserOperatorSignatureRuntimeSuccess = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      operator %% tier 2.
      (%%) : Int -> Int -> Int.
      (%%) = \\(left, right) -> left + right.
      1 %% 2.
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "3") (runOutput result)

testDeclaredUserOperatorValueRuntimeSuccess :: IO ()
testDeclaredUserOperatorValueRuntimeSuccess = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      operator %% tier 2.
      (%%) = \\(left, right) -> left + right.
      (%%) 1 2.
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "3") (runOutput result)

testDeclaredUserLeftOperatorSectionRuntimeSuccess :: IO ()
testDeclaredUserLeftOperatorSectionRuntimeSuccess = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      operator %% tier 2.
      (%%) = \\(left, right) -> left - right.
      (2 %%) 10.
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "-8") (runOutput result)

testDeclaredUserRightOperatorSectionRuntimeSuccess :: IO ()
testDeclaredUserRightOperatorSectionRuntimeSuccess = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      operator %% tier 2.
      (%%) = \\(left, right) -> left - right.
      (%% 2) 10.
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "8") (runOutput result)

testMapHdNestedListsRuntimeSuccess :: IO ()
testMapHdNestedListsRuntimeSuccess = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "map hd [[1, 2], [3], [4, 5]]."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "[1, 3, 4]") (runOutput result)

testFilterRuntimeSuccess :: IO ()
testFilterRuntimeSuccess = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "filter (> 1) [1, 2, 3, 1]."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "[2, 3]") (runOutput result)

testTlReturnsTailRuntimeValue :: IO ()
testTlReturnsTailRuntimeValue = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "tl [1, 2, 3]."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "[2, 3]") (runOutput result)

testTupleLiteralRuntimeValue :: IO ()
testTupleLiteralRuntimeValue = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "(1, True)."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(1, True)") (runOutput result)

testHdEmptyListRuntimeError :: IO ()
testHdEmptyListRuntimeError = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "hd []."
  let runtimeErrors = runRuntimeErrors result
  assertEqual "compile errors" [] (runCompileErrors result)
  assertSingleDiagnosticContains
    "runtime fatal empty-list hd"
    "E3009"
    runtimeErrors
  case runtimeErrors of
    [] ->
      fail "expected empty-list hd runtime error, but got no runtime errors"
    runtimeError : _ ->
      assertContains
        "runtime fatal mentions empty list"
        "empty list"
        (renderDiagnostic runtimeError)
  assertEqual "runtime output is suppressed on runtime failure" Nothing (runOutput result)

testTlEmptyListRuntimeError :: IO ()
testTlEmptyListRuntimeError = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "tl []."
  let runtimeErrors = runRuntimeErrors result
  assertEqual "compile errors" [] (runCompileErrors result)
  assertSingleDiagnosticContains
    "runtime fatal empty-list tl"
    "E3010"
    runtimeErrors
  case runtimeErrors of
    [] ->
      fail "expected empty-list tl runtime error, but got no runtime errors"
    runtimeError : _ ->
      assertContains
        "runtime fatal mentions empty list"
        "empty list"
        (renderDiagnostic runtimeError)
  assertEqual "runtime output is suppressed on runtime failure" Nothing (runOutput result)

testRuntimeHelperRejectsCanonicalAlias :: IO ()
testRuntimeHelperRejectsCanonicalAlias = do
  result <- evaluateFixture (runtimeExpr (expressionVariable "filter"))
  assertRuntimeErrorContains "missing prepared reference is an internal failure" "E3020" result

testRuntimeFallbackRejectsFilterPredicateNonBool :: IO ()
testRuntimeFallbackRejectsFilterPredicateNonBool = do
  result <- evaluateFixture (runtimeExpr (expressionApply (expressionApply (expressionVariable "__kernel_filter") (expressionApply (expressionKernelFunction "+") (expressionLiteral (LInt 1)))) (expressionList [expressionLiteral (LInt 1)])))
  assertRuntimeErrorContains "runtime fallback filter predicate bool result" "E3020" result

testStructuralListEqualityRuntimeSuccess :: IO ()
testStructuralListEqualityRuntimeSuccess = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      same = [1, 2] == [1, 2].
      different = [1, 2] != [1, 3].
      shorter = [1] == [1, 2].
      nested = [[True], [False]] == [[True], [False]].
      [same, different, shorter, nested].
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "[True, True, False, True]") (runOutput result)

testStructuralTupleEqualityRuntimeSuccess :: IO ()
testStructuralTupleEqualityRuntimeSuccess = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      same = (1, True) == (1, True).
      different = (1, (True, 2)) != (1, (True, 3)).
      [same, different].
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "[True, True]") (runOutput result)

testExplicitAdtEqualityRuntimeSuccess :: IO ()
testExplicitAdtEqualityRuntimeSuccess = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      data Maybe a = Nothing | Just a.
      impl @{Equatable(a)}: Equatable(Maybe(a)) {
        equals = \\(left, right) -> case (left, right) of {
          | (Nothing, Nothing) -> True.
          | (Just x, Just y) -> equals x y.
          | _ -> False.
        }.
      }.
      same = Just 1 == Just 1.
      differentPayload = Just 1 != Just 2.
      differentCtor = Just 1 == Nothing.
      nested = Just [True] == Just [True].
      [same, differentPayload, differentCtor, nested].
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "[True, True, False, True]") (runOutput result)

testRuntimeFallbackRejectsDirectCallableEquality :: IO ()
testRuntimeFallbackRejectsDirectCallableEquality = do
  assertCallableRuntimeEqualityRejected
    "runtime closure equality"
    (expressionKernelBinary "==" closureValue closureValue)
  assertCallableRuntimeEqualityRejected
    "runtime builtin equality"
    (expressionKernelBinary "==" builtinValue builtinValue)

testCallableContainerEqualityRejectedByChecking :: IO ()
testCallableContainerEqualityRejectedByChecking =
  mapM_
    check
    [ "f = \\(x) -> x. __kernel_equalsInt64 [f] [f].",
      "f = \\(x) -> x. __kernel_equalsInt64 [f] [f, f].",
      "data Maybe a = Nothing | Just a. f = \\(x) -> x. __kernel_equalsInt64 (Just f) Nothing."
    ]
  where
    check source = do
      result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost source
      assertSingleDiagnosticContains "callable container equality fails during checking" "E2006" (runCompileErrors result)
      assertEqual "invalid program does not run" [] (runRuntimeErrors result)

testDeclarationOnlyScopeHasNoOutput :: IO ()
testDeclarationOnlyScopeHasNoOutput = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "x = 1."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "declaration-only scope produces no output" Nothing (runOutput result)

testScopeDeclarationAfterExprClearsResult :: IO ()
testScopeDeclarationAfterExprClearsResult =
  mapM_ check ["x = 1. x. y = 2.", "x = True. x. x : Bool.", "True. operator %% tier 2."]
  where
    check source = do
      result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost source
      assertEqual "compile errors" [] (runCompileErrors result)
      assertEqual "runtime errors" [] (runRuntimeErrors result)
      assertEqual "declaration after expression clears scope result" Nothing (runOutput result)

testFixityOptionNames :: IO ()
testFixityOptionNames =
  mapM_
    check
    [ name <> " = \\(x,y) -> x. x=1. " <> name <> " x { (). }."
    | name <- ["trait", "tier", "precedence", "left", "right", "nonassoc"]
    ]
  where
    check source = do
      result <- runSource SourceIdentity.standaloneSourceFile noPreludeOptions disabledRuntimeHost source
      assertEqual source [] (runCompileErrors result)
      assertEqual source [] (runRuntimeErrors result)
      assertEqual source (Just "1") (runOutput result)

testDeepRendering :: IO ()
testDeepRendering = do
  let depth = 50000 :: Int
      value = foldl' (\nested _ -> VList [nested]) (VBool True) [1 .. depth]
      rendered = renderRuntimeValue value
  assertEqual "deep rendered length" (2 * depth + 4) (Text.length rendered)
  assertEqual "ordered delimiters" True (Text.replicate depth "[" `Text.isPrefixOf` rendered)
