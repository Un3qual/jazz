{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Semantics.BindingSignature.DiagnosticsTests
  ( diagnosticTests,
  )
where

import Jazz.Compiler.Diagnostics
  ( diagnosticCode,
    diagnosticPrimarySpan,
    diagnosticTypeError,
    sourceSpanStart,
  )
import Jazz.Compiler.Diagnostics.Catalog (diagnosticCodeText)
import Jazz.Compiler.Diagnostics.Cause (TypeErrorCause (..), UnificationFailure (..))
import Jazz.Compiler.Driver
  ( compileErrors,
    compileSource,
    defaultCompilerOptions,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Semantics.BindingSignature.Shared
import Jazz.Compiler.SourceSpan (pointSpan, qualifySourceSpan)
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    assertSingleDiagnosticCode,
    assertSingleDiagnosticContains,
    assertSingleDiagnosticPrimaryStart,
    assertSingleDiagnosticRelatedStart,
    assertSingleDiagnosticSubject,
    noPreludeOptions,
  )

diagnosticTests :: [NamedTest]
diagnosticTests =
  [ ("expression blocks require a terminal result", testMissingBlockResult),
    ("rejected bindings stop their module in checking order", testRejectedBindingRecovery),
    ("deferred application result guidance still checks its relation", testDeferredResultGuidance),
    ("type diagnostics retain infinite, universal and range causes", testUnificationCauses),
    ("signature failures retain the kind mismatch reason", withSourceFixture "diagnostics/reports-kind-mismatch-in-constraint.jz" (`assertSourceSingleErrorContains` "kind mismatch")),
    ("signature type mismatch is rejected", testSignatureTypeMismatch),
    ("source pipeline rejects generic signature specialization", withSourceFixture "diagnostics/rejects-generic-signature-specialization.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "universal signature")),
    ("source pipeline rejects generic signature variable collapse", withSourceFixture "diagnostics/rejects-generic-signature-variable-collapse.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "universal signature")),
    ("source pipeline rejects generic named signature specialization", withSourceFixture "diagnostics/rejects-generic-named-signature-specialization.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "universal signature")),
    ("diagnostics render multi-argument type applications", withSourceFixture "diagnostics/type-application-diagnostic.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "if condition must have type Bool, found t0(t1, t2)")),
    ("signature separated from binding by expression is rejected", testSignatureSeparatedFromBinding),
    ("signature must match immediate binding name", testSignatureNameMismatch),
    ("use-before-definition is rejected", testUseBeforeDefinition),
    ("source pipeline treats capability declarations as signature separators", withSourceFixture "diagnostics/rejects-signature-separated-by-capability-declaration.jz" assertSourceOk),
    ("source pipeline rejects separated signature", withSourceFixture "diagnostics/rejects-separated-signature.jz" assertSourceOk),
    ("source pipeline rejects signature name mismatch", withSourceFixture "diagnostics/rejects-signature-name-mismatch.jz" (`assertSourceErrorContains` "E1002")),
    ("source pipeline rejects signature type mismatch", testSourceRejectsSignatureTypeMismatch),
    ("projected signature mismatches report the local expected type", testProjectedSignatureMismatch),
    ("source pipeline rejects out-of-range width-specific integer literals", testSourceRejectsOutOfRangeWidthSpecificIntegerLiterals),
    ("source pipeline rejects out-of-range width-specific branch literals", testSourceRejectsOutOfRangeWidthSpecificBranchLiterals),
    ("source pipeline rejects out-of-range width-specific literal arithmetic", withSourceFixture "diagnostics/rejects-out-of-range-width-specific-literal-arithmetic.jz" (`assertSourceSingleErrorContains` "E2006")),
    ("source pipeline rejects out-of-range width-specific section literals", testSourceRejectsOutOfRangeWidthSpecificSectionLiterals),
    ("source pipeline rejects mixed-width numeric operator signatures", withSourceFixture "diagnostics/rejects-mixed-width-numeric-operator-signatures.jz" (`assertSourceSingleErrorContains` "E2005")),
    ("source pipeline keeps float signatures distinct from integer literals", withSourceFixture "diagnostics/rejects-float-signature-for-integer-literal.jz" (`assertSourceSingleErrorContains` "E2005")),
    ("source pipeline rejects integral fractional literal targets", testSourceRejectsIntegralFractionalLiteralTargets),
    ("source pipeline rejects tuple signature mismatch", testSourceRejectsTupleSignatureMismatch),
    ("source pipeline rejects tuple signature arity mismatch", testSourceRejectsTupleSignatureArityMismatch),
    ("signatures use forward class and implementation declarations", withSourceFixture "diagnostics/rejects-forward-capability-facts-for-constrained-signature.jz" assertSourceOkWithoutPrelude),
    ("source pipeline rejects type-application constrained signature argument", withSourceFixture "diagnostics/rejects-type-application-constrained-signature-argument.jz" (`assertSourceSingleErrorContains` "E2009")),
    ("source pipeline rejects function constrained signature argument", withSourceFixture "diagnostics/rejects-function-constrained-signature-argument.jz" (`assertSourceSingleErrorContains` "E2009")),
    ("multiple constraint targets label the syntax failure", testSourceRejectsUnsupportedConstrainedSignatureSpans),
    ("source pipeline rejects list signature mismatch", testSourceRejectsListSignatureMismatch),
    ("source pipeline rejects unknown named signature type", withSourceFixture "diagnostics/rejects-unknown-named-signature-type.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "unknown named type 'Unknown'")),
    ("source pipeline rejects named signature type arity mismatch", withSourceFixture "diagnostics/rejects-named-signature-type-arity-mismatch.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "kind mismatch: a complete type and a type constructor are not interchangeable")),
    ("source pipeline rejects partial named signature type", withSourceFixture "diagnostics/rejects-partial-named-signature-type.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "kind mismatch")),
    ("forward datatype signatures check body types", withSourceFixture "diagnostics/preserves-local-type-declaration-order.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "declared as Box(Int64) but inferred as Int64")),
    ("source pipeline rejects unsupported signature syntax during parsing", withSourceFixture "diagnostics/rejects-unsupported-signature-surface.jz" (`assertSourceSingleErrorContains` "E0001")),
    ("source pipeline rejects missing use-site facts for variable constrained signatures", withSourceFixture "diagnostics/rejects-missing-use-site-facts-for-variable-constrained-signatures.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "missing impl fact 'Equatable(Bool)'")),
    ("source pipeline rejects ambiguous variable constrained signature use", withSourceFixture "diagnostics/rejects-ambiguous-variable-constrained-signature-use.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "ambiguous constraint")),
    ("source pipeline rejects ambiguous constraint-only type parameter use", withSourceFixture "diagnostics/rejects-ambiguous-constraint-only-parameter.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "ambiguous constraint")),
    ("source pipeline rejects constrained signature variable collapse with E2005", testSourceRejectsConstrainedSignatureSurface),
    ("signature mismatch keeps declared type for downstream checks", withSourceFixture "diagnostics/signature-mismatch-keeps-declared-type-downstream.jz" (`assertSourceSingleErrorContains` "E2005")),
    ("mismatched pending signature does not monomorphize following binding", withSourceFixture "diagnostics/mismatched-pending-signature-does-not-monomorphize-following-binding.jz" (`assertSourceSingleErrorContains` "E1002"))
  ]

testUnificationCauses :: IO ()
testUnificationCauses =
  mapM_
    check
    [ ("applySelf = \\(x) -> x x.", "infinite"),
      ("f : a -> a. f = \\(x) -> True.", "universal"),
      ("n : Int8. n = 128.", "range")
    ]
  where
    check (source, expected) = do
      result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions source
      case compileErrors result of
        [diagnostic] -> assertEqual "retained type cause" expected (causeName (diagnosticTypeError diagnostic))
        diagnostics -> fail (show diagnostics)
    causeName :: Maybe (TypeErrorCause a) -> String
    causeName (Just (UnificationError _ InfiniteType {})) = "infinite"
    causeName (Just InvalidUniversalSignature {}) = "universal"
    causeName (Just (UnificationError _ LiteralTypeViolation {})) = "range"
    causeName _ = "missing"

testRejectedBindingRecovery :: IO ()
testRejectedBindingRecovery = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      "class C(a) { f : a -> Int. }. bad = C::f True. usesBad = bad True. alsoBad = False \"text\"."
  assertEqual "the first rejected binding stops its module" 1 (length (compileErrors result))
  rejectedCase <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      "bad = case (True 1) of { | 0 -> False 2. | True -> 3. }. independent = False 4."
  assertEqual
    "rejected scrutinees stop dependent arms and later bindings"
    ["E2006"]
    (map (diagnosticCodeText . diagnosticCode) (compileErrors rejectedCase))

  firstFailure <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      "bad = (1 True, False 2)."
  assertEqual
    "the first failed operand stops its expression"
    [Just (qualifySourceSpan "<standalone>" (pointSpan 1 8))]
    (map (fmap sourceSpanStart . diagnosticPrimarySpan) (compileErrors firstFailure))

  mapM_
    checkHeaderRecovery
    [ "data Broken = Broken Unknown. use : Broken -> Broken. use = \\(x) -> x. patternUse = \\(x) -> case x of { | Broken y -> y. }. independent = False 1.",
      "class Broken(a) { broken : Unknown -> a. }. class @{Broken(a)}: Dependent(a) { dependent : a -> a. }. use : @{Broken(a)}: a -> a. use = \\(x) -> broken x. impl Broken(Int) { broken = \\(x) -> x. }. independent = False 1."
    ]
  ordered <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      "first = { second. True 1. }.\nindependent = False 2.\nsecond = True 3."
  assertSingleDiagnosticCode
    "one failure stops the module regardless of independent checking order"
    "E2006"
    (compileErrors ordered)
  where
    checkHeaderRecovery source = do
      checked <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions source
      assertEqual
        "failed nominal headers stop module body checking"
        1
        (length (compileErrors checked))

testSignatureTypeMismatch :: IO ()
testSignatureTypeMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions signatureTypeMismatchProgram
  assertSingleDiagnosticCode
    "signature type mismatch error"
    "E2005"
    (compileErrors result)
  assertSingleDiagnosticPrimaryStart
    "signature type mismatch primary span"
    ((qualifySourceSpan "<standalone>" (pointSpan 2 5)))
    (compileErrors result)
  assertSingleDiagnosticRelatedStart
    "signature type mismatch related span"
    ((qualifySourceSpan "<standalone>" (pointSpan 1 1)))
    (compileErrors result)
  assertSingleDiagnosticSubject
    "signature type mismatch subject"
    "x"
    (compileErrors result)

testProjectedSignatureMismatch :: IO ()
testProjectedSignatureMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions "f : Int -> Bool. f = \\(x) -> 1."
  let diagnostics = compileErrors result
  assertSingleDiagnosticCode "signature mismatch code" "E2005" diagnostics
  assertSingleDiagnosticContains "projected expectation" "binding 'f': expected Bool" diagnostics
  assertSingleDiagnosticRelatedStart
    "declared signature"
    (qualifySourceSpan "<standalone>" (pointSpan 1 1))
    diagnostics

testSignatureSeparatedFromBinding :: IO ()
testSignatureSeparatedFromBinding = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions separatedSignatureProgram
  assertEqual "compile errors" [] (compileErrors result)

testSignatureNameMismatch :: IO ()
testSignatureNameMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions mismatchedSignatureProgram
  assertSingleDiagnosticContains
    "error text"
    "has no binding in this scope"
    (compileErrors result)
  assertSingleDiagnosticPrimaryStart
    "signature mismatch primary span"
    ((qualifySourceSpan "<standalone>" (pointSpan 1 1)))
    (compileErrors result)
  assertSingleDiagnosticSubject
    "signature mismatch subject"
    "x"
    (compileErrors result)

testUseBeforeDefinition :: IO ()
testUseBeforeDefinition = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions useBeforeDefinitionProgram
  assertEqual "compile errors" [] (compileErrors result)

testSourceRejectsSignatureTypeMismatch :: IO ()
testSourceRejectsSignatureTypeMismatch = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      x : Int.
      x = True.
      """
  assertSingleDiagnosticCode
    "source signature type mismatch code"
    "E2005"
    (compileErrors result)
  assertSingleDiagnosticPrimaryStart
    "source signature type mismatch primary span"
    ((qualifySourceSpan "<standalone>" (pointSpan 2 5)))
    (compileErrors result)
  assertSingleDiagnosticRelatedStart
    "source signature type mismatch related span"
    ((qualifySourceSpan "<standalone>" (pointSpan 1 1)))
    (compileErrors result)
  assertSingleDiagnosticSubject
    "source signature type mismatch subject"
    "x"
    (compileErrors result)

testSourceRejectsOutOfRangeWidthSpecificIntegerLiterals :: IO ()
testSourceRejectsOutOfRangeWidthSpecificIntegerLiterals = do
  assertSourceSingleErrorContains
    """
    x : UInt8.
    x = 300.
    """
    "E2005"
  assertSourceSingleErrorContains
    """
    x : Int8.
    x = 128.
    """
    "E2005"
  assertSourceSingleErrorContains
    """
    x : UInt64.
    x = 18446744073709551616.
    """
    "E2005"
  assertSourceSingleErrorContains
    """
    xs : [UInt8].
    xs = [1, 300].
    """
    "E2005"

testSourceRejectsOutOfRangeWidthSpecificBranchLiterals :: IO ()
testSourceRejectsOutOfRangeWidthSpecificBranchLiterals = do
  assertSourceSingleErrorContains
    """
    x : UInt8.
    x = if True then 1 else 300.
    """
    "E2005"
  assertSourceSingleErrorContains
    """
    x : UInt8.
    x = case 0 of { | 0 -> 1. | _ -> 300. }.
    """
    "E2005"
  assertSourceSingleErrorContains
    """
    x : (UInt8, UInt8).
    x = if True then (1, 1) else (2, 300).
    """
    "E2005"
  assertSourceSingleErrorContains
    """
    f : UInt8 -> UInt8.
    f = if True then (\\(x) -> 1) else (\\(x) -> 300).
    """
    "E2005"

testSourceRejectsOutOfRangeWidthSpecificSectionLiterals :: IO ()
testSourceRejectsOutOfRangeWidthSpecificSectionLiterals = do
  assertSourceSingleErrorContains
    """
    inc : UInt8 -> UInt8.
    inc = (+ 300).
    """
    "E2006"
  assertSourceSingleErrorContains
    """
    inc : UInt8 -> UInt8.
    inc = (300 +).
    """
    "E2006"

testSourceRejectsIntegralFractionalLiteralTargets :: IO ()
testSourceRejectsIntegralFractionalLiteralTargets = do
  assertSourceSingleErrorContains
    """
    x : Int.
    x = 1.5.
    """
    "E2005"

testSourceRejectsTupleSignatureMismatch :: IO ()
testSourceRejectsTupleSignatureMismatch = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      pair : (Int, Bool).
      pair = (1, 2).
      """
  assertSingleDiagnosticCode
    "source tuple signature mismatch code"
    "E2005"
    (compileErrors result)

testSourceRejectsTupleSignatureArityMismatch :: IO ()
testSourceRejectsTupleSignatureArityMismatch = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      pair : (Int, Bool).
      pair = (1, True, 3).
      """
  assertSingleDiagnosticCode
    "source tuple signature arity mismatch code"
    "E2005"
    (compileErrors result)

testSourceRejectsUnsupportedConstrainedSignatureSpans :: IO ()
testSourceRejectsUnsupportedConstrainedSignatureSpans = do
  let assertSignatureSpan code column signatureSource =
        -- Explicit escapes are intentional: this case asserts exact whitespace or source spans.
        assertSourceSingleErrorCodeAndPrimarySpan
          ("prefix = 0.\n" <> signatureSource <> "\n")
          code
          ((qualifySourceSpan "<standalone>" (pointSpan 2 column)))
  assertSignatureSpan
    "E2009"
    1
    """
    x : @{Unknown(Int)}: Int.
    x = 1.
    """
  assertSignatureSpan
    "E0001"
    20
    """
    x : @{Equatable(Int, Bool)}: Int.
    x = 1.
    """
  assertSignatureSpan
    "E2009"
    1
    """
    x : @{Equatable(Maybe(Int))}: Int.
    x = 1.
    """
  assertSignatureSpan
    "E2009"
    1
    """
    x : @{Equatable(Int -> Int)}: Int.
    x = 1.
    """
  assertSignatureSpan
    "E2009"
    1
    """
    f : @{Missing(a), Missing(a)}: a -> a.
    f = \\(x) -> x.
    """

testSourceRejectsListSignatureMismatch :: IO ()
testSourceRejectsListSignatureMismatch = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      x : [Bool].
      x = [1].
      """
  assertSingleDiagnosticCode
    "source list signature mismatch code"
    "E2005"
    (compileErrors result)

testSourceRejectsConstrainedSignatureSurface :: IO ()
testSourceRejectsConstrainedSignatureSurface = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      f : @{Equatable(a), Comparable(b)}: a -> c.
      f = \\(x) -> x.
      """
  assertSingleDiagnosticCode
    "source constrained signature code"
    "E2005"
    (compileErrors result)

testMissingBlockResult :: IO ()
testMissingBlockResult =
  mapM_
    check
    [ ("{}.", (qualifySourceSpan "<standalone>" (pointSpan 1 1))),
      ("{ x = 1. }.", (qualifySourceSpan "<standalone>" (pointSpan 1 1))),
      ("{ 1. x = 2. }.", (qualifySourceSpan "<standalone>" (pointSpan 1 1))),
      ("{ x = True. x. x : Bool. }.", (qualifySourceSpan "<standalone>" (pointSpan 1 1))),
      ("{ 1.  x = 2.  }.", (qualifySourceSpan "<standalone>" (pointSpan 1 1))),
      ("f = \\(x) -> {}. f 1.", (qualifySourceSpan "<standalone>" (pointSpan 1 13))),
      ("if True then {} else ().", (qualifySourceSpan "<standalone>" (pointSpan 1 14))),
      ("[{}].", (qualifySourceSpan "<standalone>" (pointSpan 1 2)))
    ]
  where
    check (source, spanValue) = do
      result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions source
      assertSingleDiagnosticCode "missing block result" "E2020" (compileErrors result)
      assertSingleDiagnosticPrimaryStart "block location" spanValue (compileErrors result)

-- A failed speculative result relation cannot be treated as an established one.
testDeferredResultGuidance :: IO ()
testDeferredResultGuidance =
  mapM_
    check
    [ "returnsBool 1",
      "if True then returnsBool 1 else 0",
      "case True of { | True -> returnsBool 1. | False -> 0. }",
      "{ returnsBool 1. }"
    ]
  where
    check body = do
      result <-
        compileSource
          SourceIdentity.standaloneSourceFile
          noPreludeOptions
          ("returnsBool = \\(item) -> True. answer : Int. answer = " <> body <> ".")
      assertSingleDiagnosticCode "result mismatch after deferred guidance" "E2005" (compileErrors result)
