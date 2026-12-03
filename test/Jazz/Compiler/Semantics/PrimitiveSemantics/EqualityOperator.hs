{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Semantics.PrimitiveSemantics.EqualityOperator
  ( basicEqualityTests,
    primitiveMismatchTests,
    structuralEqualityTests,
    operatorTests,
  )
where

import qualified Data.Text as Text
import Jazz.Compiler.BundledPrelude
  ( bundledPreludeSource,
  )
import Jazz.Compiler.Diagnostics (diagnosticPrimarySpan)
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Driver
  ( CompileResult,
    CompilerOptions (..),
    PreludeSource (..),
    compileErrors,
    compileSource,
    defaultCompilerOptions,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Semantics.PrimitiveSemantics.Shared
  ( assertCompileError,
    assertCompileErrorWithBundledPrelude,
    assertCompiles,
    assertCompilesWithBundledPrelude,
  )
import Jazz.Compiler.SourceSpan (qualifySourceSpan, rangeSpan)
import Jazz.TestHarness
  ( NamedTest,
    assertContains,
    assertEqual,
    assertSingleDiagnosticContains,
    failTest,
    noPreludeOptions,
  )
import System.Timeout
  ( timeout,
  )

basicEqualityTests :: [NamedTest]
basicEqualityTests =
  [ ("strict equality accepts same-type Int operands", testAcceptsIntEquality),
    ("strict equality accepts same-type Bool operands", testAcceptsBoolEquality),
    ("source pipeline accepts Char and Text equality", testSourcePipelineAcceptsCharTextEquality),
    ("source pipeline rejects Char/Text equality mismatch", testSourcePipelineRejectsCharTextMismatch),
    ("source pipeline accepts Char/Text equality values and sections", testSourcePipelineAcceptsCharTextEqualityValuesAndSections),
    ("source pipeline types Char and Text literal patterns", testSourcePipelineTypesCharTextPatterns)
  ]

primitiveMismatchTests :: [NamedTest]
primitiveMismatchTests =
  [ ("strict equality rejects mismatched operand types", testRejectsEqualityTypeMismatch),
    ("strict inequality rejects mismatched operand types", testRejectsInequalityTypeMismatch),
    ("comparison primitives reject non-Int operands", testRejectsComparisonTypeMismatch)
  ]

structuralEqualityTests :: [NamedTest]
structuralEqualityTests =
  [ ("source pipeline accepts equality section application", testSourcePipelineAcceptsEqualitySection),
    ("source pipeline accepts deferred left equality section once constrained", testSourcePipelineAcceptsDeferredLeftEqualitySection),
    ("source pipeline accepts deferred right equality section once constrained", testSourcePipelineAcceptsDeferredRightEqualitySection),
    ("source pipeline accepts deferred direct equality once constrained", testSourcePipelineAcceptsDeferredDirectEquality),
    ("source pipeline accepts structural list equality", testSourcePipelineAcceptsStructuralListEquality),
    ("source pipeline accepts structural tuple equality", testSourcePipelineAcceptsStructuralTupleEquality),
    ("source pipeline accepts explicit ADT equality", testSourcePipelineAcceptsStructuralAdtEquality),
    ("source pipeline accepts explicit recursive ADT equality", testSourcePipelineAcceptsSelfReferentialStructuralAdtEquality),
    ("source pipeline accepts structural equality sections", testSourcePipelineAcceptsStructuralEqualitySections),
    ("source pipeline rejects structural equality with function elements", testSourcePipelineRejectsStructuralFunctionEquality),
    ("source pipeline rejects structural ADT equality with function payloads", testSourcePipelineRejectsStructuralAdtFunctionEquality),
    ("source pipeline rejects duplicate ADT declarations before structural equality", testSourcePipelineRejectsDuplicateAdtDeclarationBeforeStructuralEquality),
    ("source pipeline rejects structural ADT equality for partial constructors", testSourcePipelineRejectsStructuralAdtPartialConstructorEquality),
    ("source pipeline rejects structural ADT equality across different types", testSourcePipelineRejectsStructuralAdtTypeMismatch),
    ("source pipeline rejects equality over operator-section callable values", testSourcePipelineRejectsOperatorSectionCallableEquality),
    ("source pipeline rejects equality over bare operator callable values", testSourcePipelineRejectsBareOperatorCallableEquality),
    ("source pipeline rejects equality over bundled callable values", testSourcePipelineRejectsBundledCallableEquality)
  ]

operatorTests :: [NamedTest]
operatorTests =
  [ ("source pipeline rejects equality section mismatched application", testSourcePipelineRejectsEqualitySectionTypeMismatch),
    ("source pipeline rejects deferred equality section constrained to unresolved list", testSourcePipelineRejectsDeferredEqualitySectionUnresolvedListConstraint),
    ("source pipeline accepts dollar sections", testSourcePipelineAcceptsDollarSections),
    ("unsupported operator values retain their own source spans", testUnsupportedOperatorValueSpans),
    ("source pipeline accepts bare operator value", testSourcePipelineAcceptsBareOperatorValue),
    ("source pipeline accepts bare operator value application", testSourcePipelineAcceptsBareOperatorValueApplication),
    ("source pipeline accepts explicit partial application of bare operator value", testSourcePipelineAcceptsExplicitPartialOperatorApplication),
    ("source pipeline rejects an unbound builtin pipe operator", testSourcePipelineRejectsUnboundPipeOperator),
    ("source pipeline accepts declared user operator infix binding", testSourcePipelineAcceptsDeclaredUserOperatorInfixBinding),
    ("source pipeline accepts declared user operator signature", testSourcePipelineAcceptsDeclaredUserOperatorSignature),
    ("source pipeline rejects declared user operator signature mismatch", testSourcePipelineRejectsDeclaredUserOperatorSignatureMismatch),
    ("source pipeline checks non-adjacent declared user operator signature", testSourcePipelineChecksNonAdjacentDeclaredUserOperatorSignature),
    ("source pipeline accepts declared user operator value application", testSourcePipelineAcceptsDeclaredUserOperatorValueApplication),
    ("source pipeline rejects declared user operator without binding", testSourcePipelineRejectsDeclaredUserOperatorWithoutBinding),
    ("source pipeline rejects non-callable declared user operator binding", testSourcePipelineRejectsNonCallableDeclaredUserOperatorBinding)
  ]

assertCallableEqualityRejected :: String -> Text.Text -> IO ()
assertCallableEqualityRejected failureLabel source = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions source
  assertCallableEqualityDiagnostic failureLabel result

assertCallableEqualityRejectedWithBundledPrelude :: String -> Text.Text -> IO ()
assertCallableEqualityRejectedWithBundledPrelude failureLabel source = do
  result <- compileSource SourceIdentity.standaloneSourceFile (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") bundledPreludeSource}) source
  assertEqual
    (Text.pack failureLabel <> " reports unsolved ordinary class requirements")
    True
    (not (null (compileErrors result)) && all (Text.isInfixOf "E2009" . renderDiagnostic) (compileErrors result))

assertCallableEqualityDiagnostic :: String -> CompileResult -> IO ()
assertCallableEqualityDiagnostic failureLabel result = do
  assertSingleDiagnosticContains
    (Text.pack (failureLabel <> " code"))
    "E2009"
    (compileErrors result)
  assertSingleDiagnosticContains
    (Text.pack (failureLabel <> " callable text"))
    "Equatable"
    (compileErrors result)

testAcceptsIntEquality :: IO ()
testAcceptsIntEquality = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "1 == 1."
  assertEqual "compile errors" [] (compileErrors result)

testAcceptsBoolEquality :: IO ()
testAcceptsBoolEquality = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "True == False."
  assertEqual "compile errors" [] (compileErrors result)

testSourcePipelineAcceptsCharTextEquality :: IO ()
testSourcePipelineAcceptsCharTextEquality = do
  assertCompiles "same = 'a' == 'a'. different = 'a' != 'b'."
  assertCompiles "same = \"Jazz\" == \"Jazz\". different = \"Jazz\" != \"jazz\"."

testSourcePipelineRejectsCharTextMismatch :: IO ()
testSourcePipelineRejectsCharTextMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "bad = 'a' == \"a\"."
  assertSingleDiagnosticContains "Char/Text mismatch" "E2006" (compileErrors result)

testSourcePipelineAcceptsCharTextEqualityValuesAndSections :: IO ()
testSourcePipelineAcceptsCharTextEqualityValuesAndSections =
  assertCompiles
    "eq = (==). char = eq 'a' 'a'. text = (\"Jazz\" ==) \"Jazz\". other = (!= \"Jazz\") \"jazz\"."

testSourcePipelineTypesCharTextPatterns :: IO ()
testSourcePipelineTypesCharTextPatterns = do
  assertCompiles "x = case 'a' of { | 'a' -> True. | _ -> False. }."
  assertCompiles "x = case \"Jazz\" of { | \"Jazz\" -> True. | _ -> False. }."
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "x = case 'a' of { | \"a\" -> True. | _ -> False. }."
  assertSingleDiagnosticContains "Char/Text pattern mismatch" "E2011" (compileErrors result)

testRejectsEqualityTypeMismatch :: IO ()
testRejectsEqualityTypeMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "1 == True."
  assertSingleDiagnosticContains
    "strict equality type error"
    "E2006"
    (compileErrors result)

testRejectsInequalityTypeMismatch :: IO ()
testRejectsInequalityTypeMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "True != 1."
  assertSingleDiagnosticContains
    "strict inequality type error"
    "E2006"
    (compileErrors result)

testRejectsComparisonTypeMismatch :: IO ()
testRejectsComparisonTypeMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "True < False."
  assertSingleDiagnosticContains
    "comparison type error"
    "E2009"
    (compileErrors result)

testSourcePipelineAcceptsEqualitySection :: IO ()
testSourcePipelineAcceptsEqualitySection =
  assertCompiles "x = (True ==) False."

testSourcePipelineAcceptsDeferredLeftEqualitySection :: IO ()
testSourcePipelineAcceptsDeferredLeftEqualitySection =
  assertCompilesWithBundledPrelude "x = (hd [] ==) 1."

testSourcePipelineAcceptsDeferredRightEqualitySection :: IO ()
testSourcePipelineAcceptsDeferredRightEqualitySection =
  assertCompilesWithBundledPrelude "x = (== hd []) 1."

testSourcePipelineAcceptsStructuralListEquality :: IO ()
testSourcePipelineAcceptsStructuralListEquality =
  assertCompiles
    """
    same = [1, 2] == [1, 2].
    nested = [[True], [False]] != [[True], [True]].
    """

testSourcePipelineAcceptsStructuralTupleEquality :: IO ()
testSourcePipelineAcceptsStructuralTupleEquality =
  assertCompiles
    """
    same = (1, True) == (1, True).
    nested = (1, (True, 2)) != (1, (True, 3)).
    """

testSourcePipelineAcceptsStructuralAdtEquality :: IO ()
testSourcePipelineAcceptsStructuralAdtEquality = do
  assertCompiles
    """
    data Maybe = Nothing | Just Int.
    impl Equatable(Maybe) { equals = \\(left, right) -> case (left, right) of { | (Nothing, Nothing) -> True. | (Just x, Just y) -> x == y. | _ -> False. }. }.
    left = Just 1.
    right = Just 1.
    same = left == right.
    different = left != Nothing.
    eqOp = (==).
    sameViaOp = eqOp left right.
    sameViaLeftSection = (left ==) right.
    sameViaRightSection = (== right) left.
    """
  assertCompiles
    """
    data Box a = Box a.
    impl @{Equatable(a)}: Equatable(Box(a)) { equals = \\(Box left, Box right) -> equals left right. }.
    left = Box [1, 2].
    right = Box [1, 2].
    same = left == right.
    """

testSourcePipelineAcceptsSelfReferentialStructuralAdtEquality :: IO ()
testSourcePipelineAcceptsSelfReferentialStructuralAdtEquality = do
  maybeResult <-
    timeout
      2000000
      ( compileSource
          SourceIdentity.standaloneSourceFile
          defaultCompilerOptions
          """
          data IntList = Nil | Cons Int IntList.
          impl Equatable(IntList) { equals = \\(left, right) -> case (left, right) of { | (Nil, Nil) -> True. | (Cons x xs, Cons y ys) -> if x == y then equals xs ys else False. | _ -> False. }. }.
          left = Cons 1 Nil.
          right = Cons 1 Nil.
          same = left == right.
          """
      )
  case maybeResult of
    Nothing ->
      failTest "expected self-referential ADT equality support check to terminate, but compilation timed out"
    Just result ->
      assertEqual "compile errors" [] (compileErrors result)

testSourcePipelineAcceptsStructuralEqualitySections :: IO ()
testSourcePipelineAcceptsStructuralEqualitySections =
  assertCompiles
    """
    listEq = (== [1, 2]) [1, 2].
    tupleNe = ((1, True) !=) (1, False).
    """

testSourcePipelineRejectsStructuralFunctionEquality :: IO ()
testSourcePipelineRejectsStructuralFunctionEquality = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      f : Int -> Int.
      f = \\(x) -> x.
      x = [f] == [f].
      """
  assertSingleDiagnosticContains
    "function-valued structural equality code"
    "E2009"
    (compileErrors result)
  assertSingleDiagnosticContains
    "function-valued structural equality summary"
    "Equatable(Int64 -> Int64)"
    (compileErrors result)

testSourcePipelineRejectsStructuralAdtFunctionEquality :: IO ()
testSourcePipelineRejectsStructuralAdtFunctionEquality = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      data Box a = Box a.
      f : Int -> Int.
      f = \\(x) -> x.
      left = Box f.
      right = Box f.
      x = left == right.
      """
  assertSingleDiagnosticContains
    "function-valued ADT equality code"
    "E2009"
    (compileErrors result)
  assertSingleDiagnosticContains
    "function-valued ADT equality summary"
    "Equatable(Box(Int64 -> Int64))"
    (compileErrors result)

testSourcePipelineRejectsDuplicateAdtDeclarationBeforeStructuralEquality :: IO ()
testSourcePipelineRejectsDuplicateAdtDeclarationBeforeStructuralEquality = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      data Box a = Box a.
      data Box a = Empty.
      f = Box (\\(x) -> x).
      g = Box (\\(x) -> x).
      ok = f == g.
      """
  assertContains
    "duplicate ADT declaration before equality metadata overwrite"
    "E2014"
    (Text.unlines (map renderDiagnostic (compileErrors result)))

testSourcePipelineRejectsStructuralAdtPartialConstructorEquality :: IO ()
testSourcePipelineRejectsStructuralAdtPartialConstructorEquality =
  assertCompileError
    """
    data Box a = Box a.
    partial : Int -> Box(Int).
    partial = Box.
    x = partial == partial.
    """
    "partial constructor equality"
    "E2009"

testSourcePipelineRejectsStructuralAdtTypeMismatch :: IO ()
testSourcePipelineRejectsStructuralAdtTypeMismatch =
  assertCompileError
    """
    data Lefty = Lefty.
    data Righty = Righty.
    x = Lefty == Righty.
    """
    "different ADT type equality"
    "E2006"

testSourcePipelineRejectsOperatorSectionCallableEquality :: IO ()
testSourcePipelineRejectsOperatorSectionCallableEquality = do
  assertCallableEqualityRejected
    "left operator section equality"
    """
    left = (1 +).
    right = (1 +).
    same = left == right.
    """
  assertCallableEqualityRejected
    "right operator section inequality"
    """
    left = (+ 1).
    right = (+ 1).
    different = left != right.
    """

testSourcePipelineRejectsBareOperatorCallableEquality :: IO ()
testSourcePipelineRejectsBareOperatorCallableEquality = do
  assertCallableEqualityRejected
    "bare arithmetic operator equality"
    "plus : Int -> Int -> Int. plus = (+). same = plus == plus."
  assertCallableEqualityRejected
    "bare equality operator inequality"
    "eq : Int -> Int -> Bool. eq = (==). different = eq != eq."

testSourcePipelineRejectsBundledCallableEquality :: IO ()
testSourcePipelineRejectsBundledCallableEquality = do
  assertCallableEqualityRejectedWithBundledPrelude
    "bundled builtin equality"
    "same = hd == hd."
  assertCallableEqualityRejectedWithBundledPrelude
    "bundled builtin inequality"
    "different = map != map."

testSourcePipelineRejectsEqualitySectionTypeMismatch :: IO ()
testSourcePipelineRejectsEqualitySectionTypeMismatch =
  assertCompileError
    "x = (True ==) 1."
    "equality section operand mismatch"
    "E2006"

testSourcePipelineRejectsDeferredEqualitySectionUnresolvedListConstraint :: IO ()
testSourcePipelineRejectsDeferredEqualitySectionUnresolvedListConstraint =
  assertCompileErrorWithBundledPrelude
    "x = (hd [] ==) []."
    "deferred equality section must still reject unresolved list equality"
    "E2009"

testSourcePipelineAcceptsDeferredDirectEquality :: IO ()
testSourcePipelineAcceptsDeferredDirectEquality =
  assertCompilesWithBundledPrelude
    """
    candidate : Int.
    candidate = hd [].
    same = candidate == candidate.
    sum = candidate + 1.
    sum.
    """

testSourcePipelineAcceptsDollarSections :: IO ()
testSourcePipelineAcceptsDollarSections =
  assertCompiles "x = ($ 1). y = (not $)."

testSourcePipelineAcceptsBareOperatorValue :: IO ()
testSourcePipelineAcceptsBareOperatorValue =
  assertCompiles "x = (+)."

testUnsupportedOperatorValueSpans :: IO ()
testUnsupportedOperatorValueSpans =
  mapM_
    check
    [ ("\n  (1, (|)).", (qualifySourceSpan "<standalone>" (rangeSpan 2 8 2 9))),
      ("\n  invalid = (|).", (qualifySourceSpan "<standalone>" (rangeSpan 2 14 2 15)))
    ]
  where
    check (source, expectedSpan) = do
      result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions source
      case compileErrors result of
        [diagnostic] -> do
          assertContains "unsupported operator code" "E1001" (renderDiagnostic diagnostic)
          assertEqual "unsupported operator span" (Just expectedSpan) (diagnosticPrimarySpan diagnostic)
        _ -> failTest "expected exactly one unsupported operator value diagnostic"

testSourcePipelineAcceptsBareOperatorValueApplication :: IO ()
testSourcePipelineAcceptsBareOperatorValueApplication =
  assertCompiles "x = (+) 1 2."

testSourcePipelineAcceptsExplicitPartialOperatorApplication :: IO ()
testSourcePipelineAcceptsExplicitPartialOperatorApplication =
  assertCompiles "x = ((+) 1) 2."

testSourcePipelineRejectsUnboundPipeOperator :: IO ()
testSourcePipelineRejectsUnboundPipeOperator = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "x = True | False."
  case compileErrors result of
    [err] -> do
      let rendered = renderDiagnostic err
      assertContains "builtin pipe diagnostic code" "E1001" rendered
      assertContains "builtin pipe diagnostic text" "unbound variable '|'" rendered
    _ -> failTest "expected exactly one builtin pipe type diagnostic"

testSourcePipelineAcceptsDeclaredUserOperatorInfixBinding :: IO ()
testSourcePipelineAcceptsDeclaredUserOperatorInfixBinding =
  assertCompiles
    """
    operator %% tier 2.
    (%%) = \\(left, right) -> left + right.
    x = 1 %% 2.
    """

testSourcePipelineAcceptsDeclaredUserOperatorSignature :: IO ()
testSourcePipelineAcceptsDeclaredUserOperatorSignature =
  assertCompiles
    """
    operator %% tier 2.
    (%%) : Int -> Int -> Int.
    (%%) = \\(left, right) -> left + right.
    x = 1 %% 2.
    """

testSourcePipelineRejectsDeclaredUserOperatorSignatureMismatch :: IO ()
testSourcePipelineRejectsDeclaredUserOperatorSignatureMismatch =
  assertCompileError
    """
    operator %% tier 2.
    (%%) : Int -> Int -> Bool.
    (%%) = \\(left, right) -> left + right.
    x = 1 %% 2.
    """
    "declared user operator signature mismatch"
    "E2005"

testSourcePipelineChecksNonAdjacentDeclaredUserOperatorSignature :: IO ()
testSourcePipelineChecksNonAdjacentDeclaredUserOperatorSignature =
  assertCompileError
    """
    operator %% tier 2.
    (%%) : Int -> Int -> Int.
    gap = 0.
    (%%) = \\(left, right) -> toFloat64 1.
    x = 1 %% 2.
    """
    "non-adjacent declared user operator signature mismatch"
    "E2005"

testSourcePipelineAcceptsDeclaredUserOperatorValueApplication :: IO ()
testSourcePipelineAcceptsDeclaredUserOperatorValueApplication =
  assertCompiles
    """
    operator %% tier 2.
    (%%) = \\(left, right) -> left == right.
    x = (%%) 1 1.
    """

testSourcePipelineRejectsDeclaredUserOperatorWithoutBinding :: IO ()
testSourcePipelineRejectsDeclaredUserOperatorWithoutBinding = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      operator %% tier 2.
      x = 1 %% 2.
      """
  assertSingleDiagnosticContains
    "declared user operator missing binding code"
    "E1001"
    (compileErrors result)
  assertSingleDiagnosticContains
    "declared user operator missing binding text"
    "unbound variable '%%'"
    (compileErrors result)

testSourcePipelineRejectsNonCallableDeclaredUserOperatorBinding :: IO ()
testSourcePipelineRejectsNonCallableDeclaredUserOperatorBinding = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      operator %% tier 2.
      (%%) = 1.
      x = 1 %% 2.
      """
  assertSingleDiagnosticContains
    "declared user operator non-callable binding code"
    "E2006"
    (compileErrors result)
  assertSingleDiagnosticContains
    "declared user operator non-callable binding text"
    "cannot apply function of type"
    (compileErrors result)
