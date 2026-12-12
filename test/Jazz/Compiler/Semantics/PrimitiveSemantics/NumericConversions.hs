{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Semantics.PrimitiveSemantics.NumericConversions
  ( integerWidthTests,
    numericConversionTests,
  )
where

import qualified Data.Text as Text
import Jazz.Compiler.AST (Expr (ELit), ParsedSource (..), Statement (SExpr))
import Jazz.Compiler.Checking (checkResolvedModule)
import Jazz.Compiler.Checking.Result (checkDiagnostics)
import Jazz.Compiler.Diagnostics.Render (renderDiagnostic)
import Jazz.Compiler.Diagnostics.Warnings (defaultWarningSettings)
import Jazz.Compiler.Driver
  ( CompilerOptions (..),
    PreludeSource (..),
    compileErrors,
    compileSource,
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
import Jazz.Compiler.Literal (mkFloatLiteral)
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Modules.Interface (emptyCompileInputs)
import Jazz.Compiler.Parser (parseSourceUnit)
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.Semantics.PrimitiveSemantics.Shared
  ( assertCompileError,
    assertCompileErrorWithBundledPrelude,
    assertCompiles,
    assertCompilesWithBundledPrelude,
  )
import Jazz.Compiler.SourceSpan (pointSpan)
import Jazz.Compiler.TypeRepresentation (NumericType (NumericFloat16))
import Jazz.TestCore (resolveFixture)
import Jazz.TestHarness
  ( NamedTest,
    assertContains,
    assertEqual,
    assertRight,
    assertSingleDiagnosticCode,
    assertSingleDiagnosticContains,
  )

integerWidthTests :: [NamedTest]
integerWidthTests =
  [ ("source pipeline preserves numeric width through left integer literal arithmetic", testSourcePipelinePreservesNumericWidthWithLeftIntegerLiteral),
    ("source pipeline preserves numeric width through left integer literal section", testSourcePipelinePreservesNumericWidthWithLeftIntegerLiteralSection),
    ("source pipeline preserves numeric width through right integer literal section", testSourcePipelinePreservesNumericWidthWithRightIntegerLiteralSection),
    ("source pipeline rejects left arithmetic section with non-numeric operand", testSourcePipelineRejectsLeftArithmeticSectionTypeMismatch),
    ("source pipeline rejects right arithmetic section with non-numeric operand", testSourcePipelineRejectsRightArithmeticSectionTypeMismatch)
  ]

numericConversionTests :: [NamedTest]
numericConversionTests =
  [ ("fractional magnitudes beyond Double survive syntax and fail checking", testUnrepresentableFractionalLiteral),
    ("source pipeline accepts target-named integer conversions", testSourcePipelineAcceptsTargetNamedIntegerConversions),
    ("source pipeline accepts target-named float conversions", testSourcePipelineAcceptsTargetNamedFloatConversions),
    ("source pipeline accepts default prelude conversion aliases", testSourcePipelineAcceptsDefaultPreludeConversionAliases),
    ("source pipeline accepts Float64 fractional literal defaults", testSourcePipelineAcceptsFloat64FractionalLiteralDefaults),
    ("fractional literal widths are independent of expression context", testFractionalLiteralWidthsIgnoreContext),
    ("source pipeline accepts suffixed Float16/Float32/Float64 fractional literal arithmetic", testSourcePipelineAcceptsSuffixedFractionalLiteralArithmetic),
    ("source pipeline accepts same-width Float64 arithmetic", testSourcePipelineAcceptsSameWidthFloat64Arithmetic),
    ("source pipeline accepts same-width Float64 operator values", testSourcePipelineAcceptsSameWidthFloat64OperatorValues),
    ("source pipeline accepts same-width Float16 and Float32 arithmetic", testSourcePipelineAcceptsSameWidthFloat16Float32Arithmetic),
    ("source pipeline accepts targeted Float16 and Float32 arithmetic", testSourcePipelineAcceptsTargetedFloat16Float32Arithmetic),
    ("source pipeline accepts Float16 and Float32 arithmetic boundary values", testSourcePipelineAcceptsFloat16Float32ArithmeticBoundaryValues),
    ("source pipeline accepts same-width Float64 comparison and equality", testSourcePipelineAcceptsSameWidthFloat64ComparisonEquality),
    ("source pipeline accepts same-width Float16 and Float32 comparison and equality", testSourcePipelineAcceptsSameWidthFloat16Float32ComparisonEquality),
    ("source pipeline accepts same-width Float64 comparison/equality operator values", testSourcePipelineAcceptsSameWidthFloat64ComparisonEqualityOperatorValues),
    ("source pipeline accepts same-width Float64 comparison/equality sections", testSourcePipelineAcceptsSameWidthFloat64ComparisonEqualitySections),
    ("source pipeline rejects mixed-width float comparison and equality", testSourcePipelineRejectsMixedWidthFloatComparisonEquality),
    ("source pipeline rejects implicit Float16 and Float32 comparison and equality", testSourcePipelineRejectsImplicitFloat16Float32ComparisonEquality),
    ("source pipeline rejects typed integer to Float16 and Float32 promotion", testSourcePipelineRejectsTypedIntegerNarrowFloatPromotion),
    ("source pipeline rejects non-literal integer result Float64-domain arithmetic", testSourcePipelineRejectsNonLiteralIntegerResultFloat64DomainArithmetic),
    ("source pipeline rejects first-class integer Float64-domain sections", testSourcePipelineRejectsFirstClassIntegerFloat64DomainSections),
    ("source pipeline rejects user-defined operator integer to Float64 promotion", testSourcePipelineRejectsUserDefinedOperatorIntegerFloat64Promotion),
    ("source pipeline rejects mixed-width float arithmetic", testSourcePipelineRejectsMixedWidthFloatArithmetic),
    ("source pipeline rejects mixed-width and implicit Float16/Float32 arithmetic", testSourcePipelineRejectsMixedWidthAndImplicitFloat16Float32Arithmetic),
    ("source pipeline rejects suffixed fractional literal mixed-width/default arithmetic", testSourcePipelineRejectsSuffixedFractionalLiteralMixedWidthArithmetic),
    ("out-of-range conversion values fail at runtime", testSourcePipelineChecksOutOfRangeConversionsAtRuntime),
    ("non-integral conversion values fail at runtime", testSourcePipelineChecksNonIntegralConversionsAtRuntime),
    ("source pipeline converts represented integral fractional literals", testSourcePipelineAcceptsRoundedIntegralFractionalLiteralConversions),
    ("rounded integer conversions fail at runtime", testSourcePipelineChecksRoundedIntegerOverflowAtRuntime),
    ("source pipeline rejects out-of-range float-target literal conversions", testSourcePipelineRejectsOutOfRangeFloatTargetLiteralConversions),
    ("source pipeline rejects source-exact float-target literal overflow", testSourcePipelineRejectsSourceExactFloatTargetLiteralOverflow),
    ("source pipeline rejects suffixed fractional literal target overflow", testSourcePipelineRejectsSuffixedFractionalLiteralTargetOverflow),
    ("Float16 overflow is checked before subtraction and rounding", testNegativeFloat16Overflow),
    ("Float64 literals respect the exact finite boundary", testFloat64LiteralBoundary),
    ("source pipeline types dollar-applied conversions as ordinary calls", testSourcePipelineTypesDollarAppliedConversions),
    ("conversion aliases and unexecuted branches use runtime checks", testSourcePipelineChecksAliasesAndUnexecutedConversions),
    ("source pipeline ignores conversion literal checks for shadowed names", testSourcePipelineIgnoresConversionLiteralChecksForShadowedNames),
    ("source pipeline freshens prelude conversion aliases", testSourcePipelineFreshensPreludeConversionAliases),
    ("source pipeline keeps locally shadowed kernel aliases ordinary", testSourcePipelineKeepsLocallyShadowedKernelAliasesOrdinary),
    ("source pipeline rejects non-numeric conversion source", testSourcePipelineRejectsNonNumericConversionSource)
  ]

assertConversionRuntimeError :: Text.Text -> Text.Text -> IO ()
assertConversionRuntimeError source code = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost source
  assertEqual "conversion source compiles" [] (runCompileErrors result)
  assertSingleDiagnosticContains "conversion value fails at runtime" code (runRuntimeErrors result)

testSourcePipelinePreservesNumericWidthWithLeftIntegerLiteral :: IO ()
testSourcePipelinePreservesNumericWidthWithLeftIntegerLiteral =
  assertCompiles
    """
    y : UInt8.
    y = 2.
    x = 1 + y.
    z : UInt8.
    z = x.
    """

testSourcePipelinePreservesNumericWidthWithLeftIntegerLiteralSection :: IO ()
testSourcePipelinePreservesNumericWidthWithLeftIntegerLiteralSection =
  assertCompiles
    """
    y : UInt8.
    y = 2.
    f : UInt8 -> UInt8.
    f = (1 +).
    z : UInt8.
    z = f y.
    """

testSourcePipelinePreservesNumericWidthWithRightIntegerLiteralSection :: IO ()
testSourcePipelinePreservesNumericWidthWithRightIntegerLiteralSection =
  assertCompiles
    """
    y : UInt8.
    y = 2.
    f : UInt8 -> UInt8.
    f = (+ 1).
    z : UInt8.
    z = f y.
    """

testSourcePipelineRejectsLeftArithmeticSectionTypeMismatch :: IO ()
testSourcePipelineRejectsLeftArithmeticSectionTypeMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "x = (True +) 1."
  assertSingleDiagnosticContains
    "left arithmetic section operand mismatch code"
    "E2006"
    (compileErrors result)
  assertSingleDiagnosticContains
    "left arithmetic section operand mismatch summary"
    "cannot apply function of type Bool -> Bool"
    (compileErrors result)

testSourcePipelineRejectsRightArithmeticSectionTypeMismatch :: IO ()
testSourcePipelineRejectsRightArithmeticSectionTypeMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "x = (+ True) 1."
  assertSingleDiagnosticContains
    "right arithmetic section operand mismatch code"
    "E2006"
    (compileErrors result)
  assertSingleDiagnosticContains
    "right arithmetic section operand mismatch summary"
    "cannot apply function of type Bool -> Bool"
    (compileErrors result)

testSourcePipelineAcceptsTargetNamedIntegerConversions :: IO ()
testSourcePipelineAcceptsTargetNamedIntegerConversions =
  assertCompilesWithBundledPrelude
    """
    x : UInt8.
    x = toUInt8 255.
    y : Int16.
    y = toInt16 x.
    """

testSourcePipelineAcceptsTargetNamedFloatConversions :: IO ()
testSourcePipelineAcceptsTargetNamedFloatConversions =
  assertCompilesWithBundledPrelude
    """
    x : Float64.
    x = toFloat64 1.
    """

testSourcePipelineAcceptsFloat64FractionalLiteralDefaults :: IO ()
testSourcePipelineAcceptsFloat64FractionalLiteralDefaults =
  assertCompiles
    """
    x = 1.5.
    y : Float64.
    y = x.
    """

testFractionalLiteralWidthsIgnoreContext :: IO ()
testFractionalLiteralWidthsIgnoreContext =
  mapM_
    check
    [ "x : Float32. x = 1.5.",
      "x : Float32. x = { 1.5. }.",
      "x : Float32. x = if True then 1.5 else 1.5.",
      "x : Float32. x = case True of { | True -> 1.5. | False -> 1.5. }.",
      "x : [Float32]. x = [1.5, { 1.5. }].",
      "x : (Float32, Float32). x = (1.5, 1.5).",
      "f : Int -> Float32. f = \\(n) -> 1.5.",
      "f : Int -> Float32. f = \\(n) -> { 1.5. }.",
      "f : Int -> Float32. f = { \\(n) -> 1.5. }."
    ]
  where
    check source = do
      result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions (Text.pack source)
      assertContains (Text.pack source) "E2005" (Text.unlines (map renderDiagnostic (compileErrors result)))
      assertCompiles (Text.unpack (Text.replace "1.5" "1.5f32" (Text.pack source)))
      assertCompiles (Text.unpack (Text.replace "Float32" "Float64" (Text.pack source)))

testSourcePipelineAcceptsSuffixedFractionalLiteralArithmetic :: IO ()
testSourcePipelineAcceptsSuffixedFractionalLiteralArithmetic =
  assertCompiles
    """
    x16 = 1.5f16 + 2.5f16.
    x32 = 1.5f32 + 2.5f32.
    x64 = 1.5f64 + 2.5f64.
    """

testSourcePipelineAcceptsSameWidthFloat64Arithmetic :: IO ()
testSourcePipelineAcceptsSameWidthFloat64Arithmetic =
  assertCompilesWithBundledPrelude
    """
    x : Float64.
    x = ((1.5 + 2.25) - toFloat64 1) * (6.0 / 2.0).
    """

testSourcePipelineAcceptsSameWidthFloat64OperatorValues :: IO ()
testSourcePipelineAcceptsSameWidthFloat64OperatorValues =
  assertCompilesWithBundledPrelude
    """
    x : Float64.
    x = (+) (toFloat64 1) (toFloat64 2).
    """

testSourcePipelineAcceptsSameWidthFloat16Float32Arithmetic :: IO ()
testSourcePipelineAcceptsSameWidthFloat16Float32Arithmetic =
  assertCompilesWithBundledPrelude
    """
    a16 : Float16.
    a16 = toFloat16 8.
    b16 : Float16.
    b16 = toFloat16 2.
    add16 : Float16.
    add16 = a16 + b16.
    sub16 : Float16.
    sub16 = a16 - b16.
    mul16 : Float16.
    mul16 = a16 * b16.
    div16 : Float16.
    div16 = a16 / b16.
    a32 : Float32.
    a32 = toFloat32 8.
    b32 : Float32.
    b32 = toFloat32 2.
    add32 : Float32.
    add32 = a32 + b32.
    sub32 : Float32.
    sub32 = a32 - b32.
    mul32 : Float32.
    mul32 = a32 * b32.
    div32 : Float32.
    div32 = a32 / b32.
    """

testSourcePipelineAcceptsTargetedFloat16Float32Arithmetic :: IO ()
testSourcePipelineAcceptsTargetedFloat16Float32Arithmetic =
  assertCompiles
    """
    a16 : Float16.
    a16 = 8.0f16.
    b16 : Float16.
    b16 = 2.0f16.
    add16 : Float16.
    add16 = a16 + b16.
    sub16 : Float16.
    sub16 = a16 - b16.
    mul16 : Float16.
    mul16 = a16 * b16.
    div16 : Float16.
    div16 = a16 / b16.
    a32 : Float32.
    a32 = 8.0f32.
    b32 : Float32.
    b32 = 2.0f32.
    add32 : Float32.
    add32 = a32 + b32.
    sub32 : Float32.
    sub32 = a32 - b32.
    mul32 : Float32.
    mul32 = a32 * b32.
    div32 : Float32.
    div32 = a32 / b32.
    """

testSourcePipelineAcceptsFloat16Float32ArithmeticBoundaryValues :: IO ()
testSourcePipelineAcceptsFloat16Float32ArithmeticBoundaryValues =
  assertCompilesWithBundledPrelude
    """
    max16 : Float16.
    max16 = toFloat16 65504.
    zero16 : Float16.
    zero16 = toFloat16 0.
    staysMax16 : Float16.
    staysMax16 = max16 + zero16.
    minSub16 : Float16.
    minSub16 = toFloat16 0.000000059604644775390625.
    scaled16 : Float16.
    scaled16 = minSub16 * toFloat16 2.
    edge32 : Float32.
    edge32 = toFloat32 65504.
    zero32 : Float32.
    zero32 = toFloat32 0.
    staysEdge32 : Float32.
    staysEdge32 = edge32 + zero32.
    """

testSourcePipelineAcceptsSameWidthFloat64ComparisonEquality :: IO ()
testSourcePipelineAcceptsSameWidthFloat64ComparisonEquality =
  assertCompiles
    """
    lt = 1.5 < 2.0.
    le = 2.0 <= 2.0.
    gt = 3.0 > 2.0.
    ge = 3.0 >= 3.0.
    eq = 2.0 == 2.0.
    ne = 2.0 != 3.0.
    """

testSourcePipelineAcceptsSameWidthFloat16Float32ComparisonEquality :: IO ()
testSourcePipelineAcceptsSameWidthFloat16Float32ComparisonEquality =
  assertCompilesWithBundledPrelude
    """
    a16 : Float16.
    a16 = toFloat16 1.
    b16 : Float16.
    b16 = toFloat16 2.
    lt16 = a16 < b16.
    le16 = a16 <= a16.
    gt16 = b16 > a16.
    ge16 = b16 >= b16.
    eq16 = a16 == a16.
    ne16 = a16 != b16.
    a32 : Float32.
    a32 = toFloat32 1.
    b32 : Float32.
    b32 = toFloat32 2.
    lt32 = a32 < b32.
    le32 = a32 <= a32.
    gt32 = b32 > a32.
    ge32 = b32 >= b32.
    eq32 = a32 == a32.
    ne32 = a32 != b32.
    """

testSourcePipelineAcceptsSameWidthFloat64ComparisonEqualityOperatorValues :: IO ()
testSourcePipelineAcceptsSameWidthFloat64ComparisonEqualityOperatorValues =
  assertCompiles
    """
    lt = (<) 1.5 2.0.
    le = (<=) 2.0 2.0.
    gt = (>) 3.0 2.0.
    ge = (>=) 3.0 3.0.
    eq = (==) 2.0 2.0.
    ne = (!=) 2.0 3.0.
    """

testSourcePipelineAcceptsSameWidthFloat64ComparisonEqualitySections :: IO ()
testSourcePipelineAcceptsSameWidthFloat64ComparisonEqualitySections =
  assertCompiles
    """
    lt = (1.5 <) 2.0.
    le = (2.0 <=) 2.0.
    gt = (> 2.0) 3.0.
    ge = (>= 3.0) 3.0.
    eq = (2.0 ==) 2.0.
    ne = (!= 3.0) 2.0.
    """

testSourcePipelineRejectsMixedWidthFloatComparisonEquality :: IO ()
testSourcePipelineRejectsMixedWidthFloatComparisonEquality = do
  assertCompileErrorWithBundledPrelude
    """
    left : Float16.
    left = toFloat16 1.
    right : Float32.
    right = toFloat32 1.
    x = left == right.
    """
    "mixed Float16/Float32 equality"
    "E2006"
  assertCompileErrorWithBundledPrelude
    """
    left : Float16.
    left = toFloat16 1.
    right : Float32.
    right = toFloat32 2.
    x = left < right.
    """
    "mixed Float16/Float32 comparison"
    "E2006"
  assertCompileErrorWithBundledPrelude
    """
    left : Float16.
    left = toFloat16 1.
    right : Float64.
    right = toFloat64 1.
    x = left < right.
    """
    "mixed Float16/Float64 comparison"
    "E2006"
  assertCompileErrorWithBundledPrelude
    """
    left : Float32.
    left = toFloat32 1.
    right : Float64.
    right = toFloat64 1.
    x = left == right.
    """
    "mixed Float32/Float64 equality"
    "E2006"

testSourcePipelineRejectsImplicitFloat16Float32ComparisonEquality :: IO ()
testSourcePipelineRejectsImplicitFloat16Float32ComparisonEquality = do
  assertCompileErrorWithBundledPrelude
    """
    left : Float16.
    left = toFloat16 1.
    x = left < 1.
    """
    "implicit integer-to-Float16 comparison"
    "E2006"
  assertCompileErrorWithBundledPrelude
    """
    left : Float32.
    left = toFloat32 1.
    x = left == 1.
    """
    "implicit integer-to-Float32 equality"
    "E2006"

testSourcePipelineRejectsTypedIntegerNarrowFloatPromotion :: IO ()
testSourcePipelineRejectsTypedIntegerNarrowFloatPromotion = do
  assertCompileErrorWithBundledPrelude
    """
    integer : Int.
    integer = 1.
    float16 : Float16.
    float16 = toFloat16 1.
    x = integer + float16.
    """
    "typed Int mixed with Float16 arithmetic"
    "E2006"
  assertCompileErrorWithBundledPrelude
    """
    integer : Int64.
    integer = toInt64 1.
    float32 : Float32.
    float32 = toFloat32 1.
    x = float32 * integer.
    """
    "typed Int64 mixed with Float32 arithmetic"
    "E2006"
  assertCompileErrorWithBundledPrelude
    """
    integer : Int8.
    integer = toInt8 1.
    float16 : Float16.
    float16 = toFloat16 1.
    x = integer < float16.
    """
    "typed Int8 mixed with Float16 comparison"
    "E2006"
  assertCompileErrorWithBundledPrelude
    """
    integer : Int16.
    integer = toInt16 1.
    float32 : Float32.
    float32 = toFloat32 1.
    x = float32 == integer.
    """
    "typed Int16 mixed with Float32 equality"
    "E2006"

testSourcePipelineRejectsNonLiteralIntegerResultFloat64DomainArithmetic :: IO ()
testSourcePipelineRejectsNonLiteralIntegerResultFloat64DomainArithmetic =
  assertCompileError
    """
    id = \\(x) -> x.
    x = id 2 + 1.5.
    """
    "non-literal integer result Float64-domain arithmetic"
    "E2006"

testSourcePipelineRejectsFirstClassIntegerFloat64DomainSections :: IO ()
testSourcePipelineRejectsFirstClassIntegerFloat64DomainSections = do
  assertCompileError
    """
    section = (1 +).
    x = section 1.5.
    """
    "integer literal Float64-domain left section binding"
    "E2006"
  assertCompileError
    """
    section = (+ 1.5).
    x = section 1.
    """
    "integer literal Float64-domain right section binding"
    "E2006"
  assertCompileErrorWithBundledPrelude
    """
    integer : Int64.
    integer = toInt64 1.
    floating : Float64.
    floating = toFloat64 2.
    section = (integer +).
    x = section floating.
    """
    "typed integer Float64-domain left section binding"
    "E2006"
  assertCompileErrorWithBundledPrelude
    """
    integer : Int64.
    integer = toInt64 1.
    floating : Float64.
    floating = toFloat64 2.
    section = (+ floating).
    x = section integer.
    """
    "typed integer Float64-domain right section binding"
    "E2006"

testSourcePipelineRejectsUserDefinedOperatorIntegerFloat64Promotion :: IO ()
testSourcePipelineRejectsUserDefinedOperatorIntegerFloat64Promotion =
  assertCompileErrorWithBundledPrelude
    """
    operator %% tier 2.
    (%%) = \\(left, right) -> left + right.
    integer : Int64.
    integer = toInt64 1.
    floating : Float64.
    floating = toFloat64 2.
    x = integer %% floating.
    """
    "user-defined operator integer Float64-domain application"
    "E2006"

testSourcePipelineRejectsMixedWidthFloatArithmetic :: IO ()
testSourcePipelineRejectsMixedWidthFloatArithmetic =
  assertCompileErrorWithBundledPrelude
    """
    left : Float16.
    left = toFloat16 1.
    x : Float64.
    x = left + 2.0.
    """
    "mixed-width float arithmetic"
    "E2005"

testSourcePipelineRejectsMixedWidthAndImplicitFloat16Float32Arithmetic :: IO ()
testSourcePipelineRejectsMixedWidthAndImplicitFloat16Float32Arithmetic = do
  assertCompileErrorWithBundledPrelude
    """
    left : Float16.
    left = toFloat16 1.
    right : Float32.
    right = toFloat32 2.
    x = left + right.
    """
    "mixed Float16/Float32 arithmetic"
    "E2006"
  assertCompileError
    """
    left : Float16.
    left = 1.5f16.
    right : Float32.
    right = 2.25f32.
    x = left + right.
    """
    "mixed targeted Float16/Float32 arithmetic"
    "E2006"
  assertCompileError
    """
    left : Float16.
    left = 1.5f16.
    x = left + 1.25.
    """
    "implicit fractional literal-to-Float16 arithmetic"
    "E2006"
  assertCompileErrorWithBundledPrelude
    """
    left : Float16.
    left = toFloat16 1.
    x = left + 1.
    """
    "implicit integer-to-Float16 arithmetic"
    "E2006"
  assertCompileErrorWithBundledPrelude
    """
    left : Float32.
    left = toFloat32 1.
    x = left + 1.
    """
    "implicit integer-to-Float32 arithmetic"
    "E2006"

testSourcePipelineRejectsSuffixedFractionalLiteralMixedWidthArithmetic :: IO ()
testSourcePipelineRejectsSuffixedFractionalLiteralMixedWidthArithmetic = do
  assertCompileError
    "x = 1.5f16 + 2.5."
    "suffixed Float16/default Float arithmetic"
    "E2006"
  assertCompileError
    "x = 2.5 + 1.5f16."
    "default Float/suffixed Float16 arithmetic in reverse order"
    "E2006"
  assertCompileError
    "x = 1.5f16 + 2.5f32."
    "suffixed Float16/Float32 arithmetic"
    "E2006"

testSourcePipelineChecksOutOfRangeConversionsAtRuntime :: IO ()
testSourcePipelineChecksOutOfRangeConversionsAtRuntime =
  assertConversionRuntimeError "toUInt8 256." "E3024"

testSourcePipelineChecksNonIntegralConversionsAtRuntime :: IO ()
testSourcePipelineChecksNonIntegralConversionsAtRuntime =
  assertConversionRuntimeError "toInt8 1.5." "E3024"

testSourcePipelineAcceptsRoundedIntegralFractionalLiteralConversions :: IO ()
testSourcePipelineAcceptsRoundedIntegralFractionalLiteralConversions =
  assertCompilesWithBundledPrelude "x = toInt8 0.99999999999999999."

testSourcePipelineChecksRoundedIntegerOverflowAtRuntime :: IO ()
testSourcePipelineChecksRoundedIntegerOverflowAtRuntime =
  mapM_
    (`assertConversionRuntimeError` "E3024")
    ["toInt64 9223372036854775807.0.", "toUInt64 18446744073709551615.0."]

testSourcePipelineAcceptsDefaultPreludeConversionAliases :: IO ()
testSourcePipelineAcceptsDefaultPreludeConversionAliases =
  assertCompilesWithBundledPrelude
    """
    integer : Int64.
    integer = toInt 9223372036854775807.
    floating : Float64.
    floating = toFloat 1.
    """

testUnrepresentableFractionalLiteral :: IO ()
testUnrepresentableFractionalLiteral = do
  let source = "1" <> Text.replicate 400 "0" <> ".125."
  assertRight "exact numeric syntax" (parseSourceUnit Nothing source) (const (pure ()))
  assertCompileError (Text.unpack source) "unrepresentable Float64 literal" "E2006"

testSourcePipelineRejectsOutOfRangeFloatTargetLiteralConversions :: IO ()
testSourcePipelineRejectsOutOfRangeFloatTargetLiteralConversions = do
  assertConversionRuntimeError "toFloat16 70000." "E3024"
  assertCompileError
    """
    x : Float16.
    x = 70000.0f16.
    """
    "out-of-range Float16 literal target"
    "E2006"
  assertCompileError
    """
    x : Float32.
    x = 1000000000000000000000000000000000000000.0f32.
    """
    "out-of-range Float32 literal target"
    "E2006"

testSourcePipelineRejectsSourceExactFloatTargetLiteralOverflow :: IO ()
testSourcePipelineRejectsSourceExactFloatTargetLiteralOverflow = do
  mapM_
    (`assertConversionRuntimeError` "E3024")
    [ "toFloat16 65504.5.",
      "convert : Float -> Float16. convert = __kernel_convertFloat64ToFloat16. convert 65504.5.",
      "alias = toFloat16. alias 65504.5."
    ]
  assertCompileError
    """
    x : Float16.
    x = 65504.000000000000000001f16.
    """
    "source-exact Float16 literal target overflow"
    "E2006"

testSourcePipelineRejectsSuffixedFractionalLiteralTargetOverflow :: IO ()
testSourcePipelineRejectsSuffixedFractionalLiteralTargetOverflow =
  assertCompileError
    "x = 65504.000000000000000001f16."
    "suffixed Float16 literal target overflow"
    "E2006"

testNegativeFloat16Overflow :: IO ()
testNegativeFloat16Overflow = do
  assertCompileError
    "0.0f16 - 65504.000000000000000001f16."
    "out-of-range Float16 operand"
    "E2006"
  -- Source spells negatives with subtraction. Start at the parsed tree to
  -- exercise the checker's negative bound with a genuinely signed literal.
  let at = pointSpan 1 1
      exact = fractionalLiteralToRational (mkFractionalLiteralSource (-65504) 1 18)
      expression = ELit at (mkFloatLiteral exact NumericFloat16)
      resolved = resolveFixture (ParsedSource at Nothing [] [SExpr at expression])
      result = checkResolvedModule (emptyCompileInputs defaultWarningSettings) False mempty resolved
  assertSingleDiagnosticCode "negative Float16 literal" "E2006" (checkDiagnostics result)

testFloat64LiteralBoundary :: IO ()
testFloat64LiteralBoundary = do
  let limit = floor (1.7976931348623157e308 :: Double) :: Integer
      source n = show n <> ".0f64."
  assertCompiles (source limit)
  assertCompileError (source (limit + 1)) "one above the Float64 maximum" "E2006"

testSourcePipelineTypesDollarAppliedConversions :: IO ()
testSourcePipelineTypesDollarAppliedConversions =
  assertCompilesWithBundledPrelude "x = toInt8 $ 1.5. y = apply toInt8 1.5."

testSourcePipelineChecksAliasesAndUnexecutedConversions :: IO ()
testSourcePipelineChecksAliasesAndUnexecutedConversions =
  do
    let options =
          defaultCompilerOptions
            { compilerPrelude =
                PreludeExplicit
                  (SourceIdentity.mkSourceFile "<explicit-prelude>")
                  "toFloat16 : Float -> Float16. toFloat16 = __kernel_convertFloat64ToFloat16."
            }
    result <- runSource SourceIdentity.standaloneSourceFile options disabledRuntimeHost "toFloat16 65504.5."
    assertEqual "typed alias compiles" [] (runCompileErrors result)
    assertSingleDiagnosticContains "typed alias checks values at runtime" "E3024" (runRuntimeErrors result)
    skipped <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "if False then toUInt8 256 else toUInt8 1."
    assertEqual "unexecuted conversion compiles" [] (runCompileErrors skipped)
    assertEqual "unexecuted conversion does not fail" [] (runRuntimeErrors skipped)
    assertEqual "executed branch result" (Just "1") (runOutput skipped)

testSourcePipelineIgnoresConversionLiteralChecksForShadowedNames :: IO ()
testSourcePipelineIgnoresConversionLiteralChecksForShadowedNames =
  assertCompiles
    """
    toUInt8 = \\(x) -> x.
    x = toUInt8 256.
    """

testSourcePipelineFreshensPreludeConversionAliases :: IO ()
testSourcePipelineFreshensPreludeConversionAliases =
  assertCompilesWithBundledPrelude
    """
    a : Int16.
    a = toInt16 1.
    b : UInt8.
    b = toUInt8 a.
    c : UInt16.
    c = toUInt16 2.
    d : UInt8.
    d = toUInt8 c.
    """

testSourcePipelineKeepsLocallyShadowedKernelAliasesOrdinary :: IO ()
testSourcePipelineKeepsLocallyShadowedKernelAliasesOrdinary =
  assertCompilesWithBundledPrelude
    """
    x = {
    __kernel_convertInt64ToUInt8 = \\(candidate) -> candidate.
    alias = __kernel_convertInt64ToUInt8.
    alias 256.
    }.
    """

testSourcePipelineRejectsNonNumericConversionSource :: IO ()
testSourcePipelineRejectsNonNumericConversionSource =
  assertCompileErrorWithBundledPrelude
    """
    flag = True.
    x = toInt8 flag.
    """
    "non-numeric conversion argument"
    "E2009"
