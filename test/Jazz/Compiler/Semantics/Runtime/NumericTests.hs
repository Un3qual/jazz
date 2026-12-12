{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Semantics.Runtime.NumericTests
  ( numericTests,
  )
where

import Control.Monad (forM_)
import qualified Data.Text as Text
import Jazz.Compiler.AST
  ( Literal (..),
  )
import Jazz.Compiler.Diagnostics.Render (renderDiagnostic)
import Jazz.Compiler.Driver
  ( defaultCompilerOptions,
    runCompileErrors,
    runOutput,
    runRuntimeErrors,
    runSource,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.Semantics.Runtime.Fixtures
import Jazz.Compiler.Semantics.Runtime.ResolvedFixture
import Jazz.Compiler.Semantics.Runtime.Shared
import Jazz.TestHarness
  ( NamedTest,
    assertContains,
    assertEqual,
    assertSingleDiagnosticContains,
    failTest,
  )

numericTests :: [NamedTest]
numericTests =
  [ ("mixed numeric types are rejected before execution", testMixedNumericTypesRejected),
    ("division by zero produces fatal runtime diagnostic", testDivisionByZeroRuntimeError),
    ("right section differs from ordinary partial application for division", testRightSectionDiffersFromOrdinaryPartialApplication),
    ("target-named integer conversion evaluates at runtime", testIntegerConversionRuntimeSuccess),
    ("float conversion uses the represented value in every expression form", testFloatConversionsUseRepresentedValue),
    ("rounded floating values outside integer bounds fail dynamically", testRoundedFloatBounds),
    ("width-specific integer arithmetic checks preserved result bounds", testWidthSpecificIntegerArithmeticBoundsRuntimeError),
    ("target-named float conversion evaluates at runtime", testFloatConversionRuntimeSuccess),
    ("default float conversion alias evaluates at runtime", testDefaultFloatConversionAliasRuntimeSuccess),
    ("integer source overflow is rejected before conversion", testIntegerSourceOverflowBeforeConversion),
    ("fractional literal evaluates and renders at runtime", testFractionalLiteralRuntimeSuccess),
    ("Float64 arithmetic evaluates at runtime", testFloat64ArithmeticRuntimeSuccess),
    ("Float64 literal arithmetic evaluates at runtime", testFloat64LiteralArithmeticRuntimeSuccess),
    ("explicit integer to Float64 arithmetic evaluates at runtime", testExplicitIntegerFloat64ArithmeticRuntimeSuccess),
    ("Float16 arithmetic preserves target width at runtime", testFloat16ArithmeticPreservesRuntimeWidth),
    ("Float32 arithmetic preserves target width at runtime", testFloat32ArithmeticPreservesRuntimeWidth),
    ("suffixed Float16 and Float32 fractional literals round at runtime", testSuffixedFloat16Float32FractionalLiteralRoundsRuntimeValue),
    ("narrow conversions round the original value once", testNarrowMidpoints),
    ("Float16 arithmetic overflow produces runtime diagnostic", testFloat16ArithmeticOverflowRuntimeError),
    ("Float64 arithmetic overflow produces runtime diagnostic", testFloat64ArithmeticOverflowRuntimeError),
    ("Float64 comparison and equality evaluate at runtime", testFloat64ComparisonEqualityRuntimeSuccess),
    ("explicit integer to Float64 comparison and equality evaluate at runtime", testExplicitIntegerFloat64ComparisonEqualityRuntimeSuccess),
    ("Float16 and Float32 comparison and equality evaluate at runtime", testFloat16Float32ComparisonEqualityRuntimeSuccess),
    ("targeted Float16 and Float32 fractional literals evaluate through comparison and equality", testTargetedFloat16Float32FractionalLiteralComparisonEqualityRuntimeSuccess),
    ("Float16 conversion rounds to target precision", testFloat16ConversionRoundsRuntimeValue),
    ("Float16 underflow and arithmetic preserve negative zero", testFloat16SignedZero),
    ("dynamic integer conversion range failure reports deterministic diagnostic", testDynamicIntegerConversionRangeRuntimeError),
    ("runtime fallback rejects non-numeric conversion values", testRuntimeFallbackRejectsNonNumericConversionValue),
    ("typed numeric sections preserve captured operand flexibility", testTypedNumericSectionPreservesCapturedOperandFlexibility),
    ("defaulted integer literals reject values outside Int64 range", testDefaultedIntegerLiteralRejectsOutsideInt64Range)
  ]

testFloat16SignedZero :: IO ()
testFloat16SignedZero = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      "negativeZero = toFloat16 (0.0 - 0.00000001). (negativeZero, negativeZero - 0.0f16)."
  assertEqual "Float16 signed zero" (Just "(-0.0, -0.0)") (runOutput result)

testDivisionByZeroRuntimeError :: IO ()
testDivisionByZeroRuntimeError = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "1 / 0."
  let runtimeErrors = runRuntimeErrors result
  assertEqual "compile errors" [] (runCompileErrors result)
  assertSingleDiagnosticContains
    "runtime fatal division by zero"
    "E3001"
    runtimeErrors
  case runtimeErrors of
    [] ->
      fail "expected division-by-zero runtime error, but got no runtime errors"
    runtimeError : _ ->
      assertContains
        "runtime fatal mentions division by zero"
        "division by zero"
        (renderDiagnostic runtimeError)
  assertEqual "runtime output is suppressed on runtime failure" Nothing (runOutput result)

testRightSectionDiffersFromOrdinaryPartialApplication :: IO ()
testRightSectionDiffersFromOrdinaryPartialApplication = do
  rightSectionResult <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "(/ 2) 10."
  partialApplicationResult <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "((/) 2) 10."
  assertEqual "right section compile errors" [] (runCompileErrors rightSectionResult)
  assertEqual "right section runtime errors" [] (runRuntimeErrors rightSectionResult)
  assertEqual "right section runtime output" (Just "5") (runOutput rightSectionResult)
  assertEqual "partial application compile errors" [] (runCompileErrors partialApplicationResult)
  assertEqual "partial application runtime errors" [] (runRuntimeErrors partialApplicationResult)
  assertEqual "partial application runtime output" (Just "0") (runOutput partialApplicationResult)

testIntegerConversionRuntimeSuccess :: IO ()
testIntegerConversionRuntimeSuccess = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "toUInt8 255."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "255") (runOutput result)

testFloatConversionsUseRepresentedValue :: IO ()
testFloatConversionsUseRepresentedValue =
  forM_
    [ ("127.01f16", "0.0f16", "Float16", "127"),
      ("1.00000001f32", "0.0f32", "Float32", "1"),
      ("0.99999999999999999", "0.0", "Float64", "1"),
      ("9007199254740993.0", "0.0", "Float64", "9007199254740992")
    ]
    $ \(literal, zero, width, expected) -> do
      let source =
            "id = \\(x) -> x. item : "
              <> width
              <> ". item = "
              <> literal
              <> ". (toInt64 "
              <> literal
              <> ", toInt64 item, toInt64 (id item), "
              <> "toInt64 (item + "
              <> zero
              <> "), toInt item)."
      result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost source
      assertEqual ("compile errors: " <> literal) [] (runCompileErrors result)
      assertEqual ("runtime errors: " <> literal) [] (runRuntimeErrors result)
      assertEqual
        "represented conversion results"
        (Just ("(" <> Text.intercalate ", " (replicate 5 expected) <> ")"))
        (runOutput result)

testRoundedFloatBounds :: IO ()
testRoundedFloatBounds =
  forM_ [("toInt64", "9223372036854775807.0"), ("toUInt64", "18446744073709551615.0")] $
    \(conversion, literal) -> do
      result <-
        runSource
          SourceIdentity.standaloneSourceFile
          defaultCompilerOptions
          disabledRuntimeHost
          ("item = " <> literal <> ". " <> conversion <> " item.")
      assertEqual "dynamic conversion compiles" [] (runCompileErrors result)
      assertSingleDiagnosticContains "rounded integer overflow" "E3024" (runRuntimeErrors result)

testWidthSpecificIntegerArithmeticBoundsRuntimeError :: IO ()
testWidthSpecificIntegerArithmeticBoundsRuntimeError = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      itemValue = toUInt8 255.
      itemValue + 1.
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertSingleDiagnosticContains
    "UInt8 arithmetic overflow runtime code"
    "E3025"
    (runRuntimeErrors result)
  assertSingleDiagnosticContains
    "UInt8 arithmetic overflow runtime text"
    "outside UInt8 range"
    (runRuntimeErrors result)
  assertEqual "runtime output is suppressed on runtime failure" Nothing (runOutput result)

testFloatConversionRuntimeSuccess :: IO ()
testFloatConversionRuntimeSuccess = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "toFloat64 1."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "1.0") (runOutput result)

testDefaultFloatConversionAliasRuntimeSuccess :: IO ()
testDefaultFloatConversionAliasRuntimeSuccess = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "toFloat 1."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "1.0") (runOutput result)

testIntegerSourceOverflowBeforeConversion :: IO ()
testIntegerSourceOverflowBeforeConversion = do
  let justAboveFloat64MaxInteger = show ((floor (1.7976931348623157e308 :: Double) :: Integer) + 1)
      -- Explicit fragments are intentional: this program embeds a generated boundary itemValue.
      source = Text.pack ("id = \\(itemValue) -> itemValue.\ntoFloat64 (id " <> justAboveFloat64MaxInteger <> ").")
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost source
  assertSingleDiagnosticContains "integer source bounds" "outside Int64 range" (runCompileErrors result)
  assertEqual "invalid source is not executed" [] (runRuntimeErrors result)

testFractionalLiteralRuntimeSuccess :: IO ()
testFractionalLiteralRuntimeSuccess = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "1.25."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "1.25") (runOutput result)

testFloat64ArithmeticRuntimeSuccess :: IO ()
testFloat64ArithmeticRuntimeSuccess = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "((7.5 - 1.5) * 2.0) / 3.0 + 0.25."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "4.25") (runOutput result)

testFloat64LiteralArithmeticRuntimeSuccess :: IO ()
testFloat64LiteralArithmeticRuntimeSuccess = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "(1.0 + 1.5, 1.5 + 2.0, 5.0 - 2.5, 2.0 * 1.5, 1.0 / 2.0)."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(2.5, 3.5, 2.5, 3.0, 0.5)") (runOutput result)

testExplicitIntegerFloat64ArithmeticRuntimeSuccess :: IO ()
testExplicitIntegerFloat64ArithmeticRuntimeSuccess = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      integer : Int64.
      integer = toInt64 6.
      narrow : Int8.
      narrow = toInt8 3.
      floating : Float64.
      floating = toFloat64 2.
      defaultInt : Int.
      defaultInt = 4.
      defaultFloat : Float.
      defaultFloat = 1.5.
      ((toFloat64 integer) + floating, floating + (toFloat64 integer), (toFloat64 integer) - floating, floating - (toFloat64 narrow), (toFloat64 integer) * floating, (toFloat64 narrow) * defaultFloat, (toFloat64 integer) / floating, floating / (toFloat64 integer), (toFloat64 defaultInt) + defaultFloat).
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(8.0, 8.0, 4.0, -1.0, 12.0, 4.5, 3.0, 0.3333333333333333, 5.5)") (runOutput result)

testFloat16ArithmeticPreservesRuntimeWidth :: IO ()
testFloat16ArithmeticPreservesRuntimeWidth = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      left : Float16.
      left = 2048.0f16.
      one : Float16.
      one = 1.0f16.
      three : Float16.
      three = 3.0f16.
      mulLeft : Float16.
      mulLeft = 683.0f16.
      add16 : Float16.
      add16 = left + one.
      sub16 : Float16.
      sub16 = add16 - one.
      mul16 : Float16.
      mul16 = mulLeft * three.
      div16 : Float16.
      div16 = add16 / one.
      (add16, sub16, mul16, div16).
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(2048.0, 2047.0, 2048.0, 2048.0)") (runOutput result)

testFloat32ArithmeticPreservesRuntimeWidth :: IO ()
testFloat32ArithmeticPreservesRuntimeWidth = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      one : Float32.
      one = 1.0f32.
      epsilon : Float32.
      epsilon = 0.00000001f32.
      add32 : Float32.
      add32 = one + epsilon.
      sub32 : Float32.
      sub32 = add32 - epsilon.
      mul32 : Float32.
      mul32 = one * add32.
      div32 : Float32.
      div32 = add32 / one.
      (add32, sub32, mul32, div32).
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(1.0, 1.0, 1.0, 1.0)") (runOutput result)

testSuffixedFloat16Float32FractionalLiteralRoundsRuntimeValue :: IO ()
testSuffixedFloat16Float32FractionalLiteralRoundsRuntimeValue = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      x16 : Float16.
      x16 = 2049.0f16.
      x32 = 1.00000001f32.
      x64 = 1.5f64.
      (x16, x32, x64).
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(2048.0, 1.0, 1.5)") (runOutput result)

-- Just above each midpoint, rounding through Double would instead choose
-- the lower, even neighbor. An explicit Float64 conversion keeps that tie.
testNarrowMidpoints :: IO ()
testNarrowMidpoints = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      (1.00048828125f16, 1.00048828125000001f16,
       1.0000000596046447753906251f32, toFloat32 1.0000000596046447753906251,
       toInt64 (toFloat32 9007199791611905),
       0.00000002980232238769531250001f16 == 0.0f16).
      """
  assertEqual "midpoint diagnostics" [] (runCompileErrors result <> runRuntimeErrors result)
  assertEqual
    "direct target rounding including the smallest subnormal"
    (Just "(1.0, 1.0009765625, 1.0000001192092896, 1.0, 9007200328482816, False)")
    (runOutput result)

testFloat16ArithmeticOverflowRuntimeError :: IO ()
testFloat16ArithmeticOverflowRuntimeError = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      left = toFloat16 65504.
      right = toFloat16 65504.
      left + right.
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertSingleDiagnosticContains
    "Float16 arithmetic overflow runtime code"
    "E3025"
    (runRuntimeErrors result)
  assertSingleDiagnosticContains
    "Float16 arithmetic overflow runtime text"
    "finite Float16"
    (runRuntimeErrors result)
  assertEqual "runtime output is suppressed on runtime failure" Nothing (runOutput result)

testFloat64ArithmeticOverflowRuntimeError :: IO ()
testFloat64ArithmeticOverflowRuntimeError = do
  let hugeInteger = "1" <> replicate 200 '0'
      -- Explicit fragments are intentional: this program embeds a generated stress itemValue.
      source =
        Text.pack
          ( "left = "
              <> hugeInteger
              <> ".0.\nright = "
              <> hugeInteger
              <> ".0.\nleft * right."
          )
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost source
  assertEqual "compile errors" [] (runCompileErrors result)
  assertSingleDiagnosticContains
    "Float64 arithmetic overflow runtime code"
    "E3025"
    (runRuntimeErrors result)
  assertSingleDiagnosticContains
    "Float64 arithmetic overflow runtime text"
    "non-finite Float result"
    (runRuntimeErrors result)
  assertEqual "runtime output is suppressed on runtime failure" Nothing (runOutput result)

testFloat64ComparisonEqualityRuntimeSuccess :: IO ()
testFloat64ComparisonEqualityRuntimeSuccess = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      lt = 1.5 < 2.0.
      le = 2.0 <= 2.0.
      gt = 3.0 > 2.0.
      ge = 3.0 >= 3.0.
      eq = 2.0 == 2.0.
      ne = 2.0 != 3.0.
      [lt, le, gt, ge, eq, ne].
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "[True, True, True, True, True, True]") (runOutput result)

testExplicitIntegerFloat64ComparisonEqualityRuntimeSuccess :: IO ()
testExplicitIntegerFloat64ComparisonEqualityRuntimeSuccess = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      integer : Int64.
      integer = toInt64 2.
      narrow : Int8.
      narrow = toInt8 1.
      floating : Float64.
      floating = toFloat64 2.
      defaultFloat : Float.
      defaultFloat = 3.0.
      [(toFloat64 integer) < defaultFloat, (toFloat64 integer) <= floating, defaultFloat > (toFloat64 narrow), floating >= (toFloat64 integer), (toFloat64 integer) == floating, defaultFloat != (toFloat64 integer)].
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "[True, True, True, True, True, True]") (runOutput result)

testFloat16Float32ComparisonEqualityRuntimeSuccess :: IO ()
testFloat16Float32ComparisonEqualityRuntimeSuccess = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      a16 = toFloat16 1.
      b16 = toFloat16 2.
      a32 = toFloat32 1.
      b32 = toFloat32 2.
      lt16 = a16 < b16.
      le16 = a16 <= a16.
      gt16 = b16 > a16.
      ge16 = b16 >= b16.
      eq16 = a16 == a16.
      ne16 = a16 != b16.
      lt32 = a32 < b32.
      le32 = a32 <= a32.
      gt32 = b32 > a32.
      ge32 = b32 >= b32.
      eq32 = a32 == a32.
      ne32 = a32 != b32.
      [lt16, le16, gt16, ge16, eq16, ne16, lt32, le32, gt32, ge32, eq32, ne32].
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "[True, True, True, True, True, True, True, True, True, True, True, True]") (runOutput result)

testTargetedFloat16Float32FractionalLiteralComparisonEqualityRuntimeSuccess :: IO ()
testTargetedFloat16Float32FractionalLiteralComparisonEqualityRuntimeSuccess = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      a16 : Float16.
      a16 = 1.5f16.
      b16 : Float16.
      b16 = 2.25f16.
      a32 : Float32.
      a32 = 1.5f32.
      b32 : Float32.
      b32 = 2.25f32.
      [a16 < b16, a16 <= a16, b16 > a16, b16 >= b16, a16 == a16, a16 != b16, a32 < b32, a32 <= a32, b32 > a32, b32 >= b32, a32 == a32, a32 != b32].
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "[True, True, True, True, True, True, True, True, True, True, True, True]") (runOutput result)

testFloat16ConversionRoundsRuntimeValue :: IO ()
testFloat16ConversionRoundsRuntimeValue = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "toFloat16 2049."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "2048.0") (runOutput result)

testDynamicIntegerConversionRangeRuntimeError :: IO ()
testDynamicIntegerConversionRangeRuntimeError = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      x : Int.
      x = 256.
      toUInt8 x.
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertSingleDiagnosticContains
    "dynamic conversion range runtime code"
    "E3024"
    (runRuntimeErrors result)
  assertSingleDiagnosticContains
    "dynamic conversion range runtime text"
    "outside UInt8 range"
    (runRuntimeErrors result)
  assertEqual "runtime output is suppressed on runtime failure" Nothing (runOutput result)

testRuntimeFallbackRejectsNonNumericConversionValue :: IO ()
testRuntimeFallbackRejectsNonNumericConversionValue = do
  result <- evaluateFixture (runtimeExpr (expressionApply (expressionVariable "__kernel_convertInt64ToInt8") (expressionLiteral (LBool True))))
  assertRuntimeErrorContains "invalid conversion product is internal" "E3020" result

testTypedNumericSectionPreservesCapturedOperandFlexibility :: IO ()
testTypedNumericSectionPreservesCapturedOperandFlexibility = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      ( """
        add8 : UInt8 -> UInt8.
        add8 = (+ 1).
        add8 (toUInt8 2).
        """
      )
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "3") (runOutput result)

testDefaultedIntegerLiteralRejectsOutsideInt64Range :: IO ()
testDefaultedIntegerLiteralRejectsOutsideInt64Range = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      itemValue = 18446744073709551616.
      itemValue.
      """
  assertSingleDiagnosticContains "defaulted literal bounds" "outside Int64 range" (runCompileErrors result)
  assertEqual "invalid literal is not executed" [] (runRuntimeErrors result)
  assertEqual "invalid literal has no output" Nothing (runOutput result)

testMixedNumericTypesRejected :: IO ()
testMixedNumericTypesRejected = forM_
  [ "toFloat16 1 + toFloat64 1.",
    "toFloat64 1 + toFloat32 1.",
    "toInt64 1 + toFloat64 1.",
    "toFloat16 1 < toFloat32 1.",
    "toFloat16 1 == toFloat64 1.",
    "toFloat32 1 != toFloat64 1.",
    "toInt64 1 < toFloat64 2.",
    "toInt64 1 == toFloat64 1.",
    "toInt8 1 == toUInt8 1.",
    "toUInt8 1 > toInt16 1.",
    "toUInt16 1 >= toInt8 1.",
    "toUInt8 1 <= 256."
  ]
  $ \source -> do
    result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost source
    case runCompileErrors result of
      [] -> failTest ("mixed numeric source unexpectedly compiled: " <> source)
      _ -> pure ()
    assertEqual "rejected source never reaches execution" [] (runRuntimeErrors result)
