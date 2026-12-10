{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.Diagnostics
  ( diagnosticCode,
  )
import Jazz.Compiler.Diagnostics.Catalog (diagnosticCodeText)
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Driver
  ( CompilerOptions (..),
    PreludeSource (..),
    compileErrors,
    compileModuleGraph,
    compileSource,
    defaultCompilerOptions,
    runCompileErrors,
    runModuleGraph,
    runOutput,
    runRuntimeErrors,
    runSource,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Modules.Resolver
  ( ModuleResolutionConfig (..),
  )
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.SourceRead (SourceRead (..))
import Jazz.TestHarness
  ( NamedTest,
    assertContains,
    assertEqual,
    assertSingleErrorContains,
    noPreludeOptions,
    runTestSuite,
    testModulePath,
  )

main :: IO ()
main = runTestSuite "PreludeLoading" tests

tests :: [NamedTest]
tests =
  [ ("source text rejects imports without a loader", testStandaloneImportRejected),
    ("Prelude rejects imports without a loader", testPreludeImportRejected),
    ("unit bodies resolve before export failures", testBodyBeforeExport),
    ("standalone exports require real declarations", testStandalonePhantomExport),
    ("Prelude selections retain private implementation dependencies", testPreludeExportSelection),
    ("exported Prelude operators are ambient in source and modules", testPreludeOperatorVisibility),
    ("authored operator fixities take precedence over ambient fixities", testPreludeOperatorShadowing),
    ("Prelude method values remain visible beside alias imports", testPreludeMethodBesideAliasImport),
    ("compile source can reference prelude-defined bindings", testCompileWithPreludeBindingVisibility),
    ("run source can apply prelude-defined section functions", testRunWithPreludeSectionFunction),
    ("explicit type application hints stay source-unit scoped", testExplicitTypeApplicationHintsStaySourceUnitScoped),
    ("bundled default prelude preserves user diagnostic spans", testBundledPreludePreservesUserDiagnosticSpans),
    ("Prelude and entry diagnostics follow resolution and checking boundaries", testPreludeFailurePreservesSourceDiagnostics),
    ("invalid prelude source produces prelude parse diagnostic", testPreludeParseDiagnostic),
    ("kernel names use ordinary Prelude bindings", testPreludeKernelNamesUseOrdinaryBindings),
    ("bundled default prelude exposes capability classes and default impl facts", testBundledPreludeExposesCapabilityClassesAndDefaultImplFacts),
    ("bundled default prelude exposes width-specific numeric impl facts", testBundledPreludeExposesWidthSpecificNumericImplFacts),
    ("prelude exposes numeric conversion aliases", testPreludeExposesNumericConversionAliases),
    ("bundled default prelude exposes default numeric conversion aliases", testBundledPreludeExposesDefaultNumericConversionAliases),
    ("bundled default prelude exposes Equatable Int equals method body", testBundledPreludeExposesEqIntEqualsMethodBody),
    ("bundled default prelude exposes Equatable Float equals method body", testBundledPreludeExposesEqFloatEqualsMethodBody),
    ("bundled default prelude exposes Equatable Float16 equals method body", testBundledPreludeExposesEqFloat16EqualsMethodBody),
    ("bundled default prelude exposes Equatable Float32 equals method body", testBundledPreludeExposesEqFloat32EqualsMethodBody),
    ("bundled default prelude exposes Equatable Float64 equals method body", testBundledPreludeExposesEqFloat64EqualsMethodBody),
    ("bundled default prelude exposes Equatable Bool equals method body", testBundledPreludeExposesEqBoolEqualsMethodBody),
    ("bundled default prelude equals every integer width", testBundledPreludeEqualsEveryIntegerWidth),
    ("bundled default prelude compares primitive ordered values", testBundledPreludeComparesPrimitiveValues),
    ("bundled default prelude exposes Ordering constructors to user expressions", testBundledPreludeExposesOrderingConstructors),
    ("bundled default prelude compares every numeric width", testBundledPreludeComparesEveryNumericWidth),
    ("bundled default prelude shows primitive values deterministically", testBundledPreludeShowsPrimitiveValues),
    ("bundled default prelude supplies explicit primitive defaults", testBundledPreludeSuppliesPrimitiveDefaults),
    ("compile without prelude rejects numeric conversion aliases", testCompileWithoutPreludeRejectsNumericConversionAliases),
    ("compile without prelude does not inherit bundled Equatable equals method bodies", testCompileWithoutPreludeRejectsBundledEqEqualsMethodBodies),
    ("compile without prelude rejects bundled capability facts", testCompileWithoutPreludeRejectsBundledCapabilityFacts),
    ("explicit prelude does not inherit bundled impl facts", testExplicitPreludeDoesNotInheritBundledImplFacts),
    ("explicit prelude does not inherit bundled Equatable equals method bodies", testExplicitPreludeDoesNotInheritBundledEqEqualsMethodBodies),
    ("compile without prelude keeps numeric conversion kernel builtins available", testCompileWithoutPreludeKeepsNumericConversionKernelBuiltinsAvailable),
    ("compile without prelude rejects public prelude aliases", testCompileWithoutPreludeRejectsPreludeAliases),
    ("compile without prelude keeps kernel builtin names available", testCompileWithoutPreludeKeepsKernelNamesAvailable),
    ("compile without prelude keeps missing binding behavior unchanged", testCompileWithoutPreludeStillFailsMissingBinding),
    ("explicit-import library APIs stay outside the bundled prelude", testExplicitImportModulesStayOutsideBundledPrelude)
  ]

testCompileWithPreludeBindingVisibility :: IO ()
testCompileWithPreludeBindingVisibility = do
  result <- compileSource SourceIdentity.standaloneSourceFile (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") "seed = 41."}) "__kernel_addInt64 seed 1."
  assertEqual "compile errors" [] (compileErrors result)

testRunWithPreludeSectionFunction :: IO ()
testRunWithPreludeSectionFunction = do
  result <- runSource SourceIdentity.standaloneSourceFile (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") "add = __kernel_addInt64. inc = (+ 1)."}) disabledRuntimeHost "inc 2."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "3") (runOutput result)

testExplicitTypeApplicationHintsStaySourceUnitScoped :: IO ()
testExplicitTypeApplicationHintsStaySourceUnitScoped = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      ( defaultCompilerOptions
          { compilerPrelude =
              maybe
                PreludeAbsent
                (PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>"))
                ( Just
                    ( """
                      class RuntimeFlag(a) { flag : [a] -> Bool. }.
                      impl RuntimeFlag(Int) { flag = \\(values) -> True. }.
                      impl RuntimeFlag(Bool) { flag = \\(values) -> False. }.
                      empty = [].
                      fromPrelude = RuntimeFlag::flag (empty @Int).
                      """
                    )
                )
          }
      )
      disabledRuntimeHost
      ( """
        # pad
        # pad
        # pad
        # pad
        fromProgram = RuntimeFlag::flag (empty @Bool).
        (fromPrelude, fromProgram).
        """
      )
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "source-unit-specific explicit hints" (Just "(True, False)") (runOutput result)

testBundledPreludePreservesUserDiagnosticSpans :: IO ()
testBundledPreludePreservesUserDiagnosticSpans = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "x : Int. y = 1."
  case map renderDiagnostic (compileErrors result) of
    [rendered] -> do
      assertContains "bundled default prelude keeps signature code" "E1002" rendered
      assertContains "bundled default prelude keeps user spans anchored to user source" "1:1:" rendered
    renderedErrors ->
      assertEqual "single rendered diagnostic" 1 (length renderedErrors)

testPreludeFailurePreservesSourceDiagnostics :: IO ()
testPreludeFailurePreservesSourceDiagnostics = do
  result <- compileSource SourceIdentity.standaloneSourceFile (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") "missingPrelude."}) "missingSource."
  assertEqual
    "independent source-unit diagnostics"
    ["error: E1001 <explicit-prelude>:1:1: unbound variable 'missingPrelude'"]
    (map renderDiagnostic (compileErrors result))
  mixed <- compileSource SourceIdentity.standaloneSourceFile (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") "bad = __kernel_addInt64 True 1."}) "badEntry = 1 True."
  assertEqual
    "a rejected prelude blocks its consumer"
    ["E2006"]
    (map (diagnosticCodeText . diagnosticCode) (compileErrors mixed))
  assertSingleErrorContains "Prelude type error owns the location" "<explicit-prelude>" (compileErrors mixed)
  early <-
    compileSource
      SourceIdentity.standaloneSourceFile
      (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") "bad = __kernel_addInt64 True 1."})
      "missingSource."
  assertSingleErrorContains "entry resolution precedes Prelude type checking" "E1001 <standalone>" (compileErrors early)

testPreludeParseDiagnostic :: IO ()
testPreludeParseDiagnostic = do
  result <- compileSource SourceIdentity.standaloneSourceFile (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") "broken = ."}) "1."
  assertSingleErrorContains
    "prelude parse error code"
    "E0002"
    (compileErrors result)

testPreludeKernelNamesUseOrdinaryBindings :: IO ()
testPreludeKernelNamesUseOrdinaryBindings = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") "add = __kernel_addInt64. __kernel_addInt64 = \\(x, y) -> x. __kernel_ = 7."})
      disabledRuntimeHost
      "(add 2 3, __kernel_addInt64 2 3, __kernel_)."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "scope-wide aliases and shadowing" (Just "(2, 2, 7)") (runOutput result)

testBundledPreludeExposesCapabilityClassesAndDefaultImplFacts :: IO ()
testBundledPreludeExposesCapabilityClassesAndDefaultImplFacts = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      ( """
        eqInt : @{Equatable(Int)}: Int.
        eqInt = 1.
        eqFloat : @{Equatable(Float)}: Float.
        eqFloat = toFloat64 1.
        eqBool : @{Equatable(Bool)}: Bool.
        eqBool = True.
        ordInt : @{Comparable(Int)}: Int.
        ordInt = 1.
        ordFloat : @{Comparable(Float)}: Float.
        ordFloat = toFloat64 1.
        numInt : @{Num(Int)}: Int.
        numInt = 1.
        numFloat : @{Num(Float)}: Float.
        numFloat = toFloat64 1.
        integralInt : @{Integral(Int)}: Int.
        integralInt = 1.
        fractionalFloat : @{Fractional(Float)}: Float.
        fractionalFloat = toFloat64 1.
        defaultInt : @{Default(Int)}: Int.
        defaultInt = 1.
        defaultFloat : @{Default(Float)}: Float.
        defaultFloat = toFloat64 1.
        defaultBool : @{Default(Bool)}: Bool.
        defaultBool = False.
        showableInt : @{Showable(Int)}: Int.
        showableInt = 1.
        showableFloat : @{Showable(Float)}: Float.
        showableFloat = toFloat64 1.
        showableBool : @{Showable(Bool)}: Bool.
        showableBool = True.

        """
      )
  assertEqual "bundled prelude default capability facts" [] (compileErrors result)

testBundledPreludeExposesWidthSpecificNumericImplFacts :: IO ()
testBundledPreludeExposesWidthSpecificNumericImplFacts = do
  -- Explicit list construction is intentional: this program is generated from the target matrix below.
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      (Text.unlines (concatMap widthSpecificNumericImplFactCases widthSpecificNumericImplTargets))
  assertEqual "bundled prelude width-specific numeric capability facts" [] (compileErrors result)
  where
    widthSpecificNumericImplTargets =
      [ ("Int8", "1", ["Equatable", "Comparable", "Num", "Integral", "Default", "Showable"]),
        ("Int16", "1", ["Equatable", "Comparable", "Num", "Integral", "Default", "Showable"]),
        ("Int32", "1", ["Equatable", "Comparable", "Num", "Integral", "Default", "Showable"]),
        ("Int64", "1", ["Equatable", "Comparable", "Num", "Integral", "Default", "Showable"]),
        ("UInt8", "1", ["Equatable", "Comparable", "Num", "Integral", "Default", "Showable"]),
        ("UInt16", "1", ["Equatable", "Comparable", "Num", "Integral", "Default", "Showable"]),
        ("UInt32", "1", ["Equatable", "Comparable", "Num", "Integral", "Default", "Showable"]),
        ("UInt64", "1", ["Equatable", "Comparable", "Num", "Integral", "Default", "Showable"]),
        ("Float16", "toFloat16 1", ["Equatable", "Comparable", "Num", "Fractional", "Default", "Showable"]),
        ("Float32", "toFloat32 1", ["Equatable", "Comparable", "Num", "Fractional", "Default", "Showable"]),
        ("Float64", "toFloat64 1", ["Equatable", "Comparable", "Num", "Fractional", "Default", "Showable"])
      ]

    widthSpecificNumericImplFactCases (targetType, expression, classNames) =
      concatMap (widthSpecificNumericImplFactCase targetType expression) classNames

    widthSpecificNumericImplFactCase targetType expression className =
      let bindingName =
            Text.toLower (className <> targetType)
       in [ bindingName <> " : @{" <> className <> "(" <> targetType <> ")}: " <> targetType <> ".",
            bindingName <> " = " <> expression <> "."
          ]

testPreludeExposesNumericConversionAliases :: IO ()
testPreludeExposesNumericConversionAliases = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      x : UInt8.
      x = toUInt8 1.
      """
  assertEqual "bundled prelude exposes toUInt8" [] (compileErrors result)

testBundledPreludeExposesDefaultNumericConversionAliases :: IO ()
testBundledPreludeExposesDefaultNumericConversionAliases = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      ( """
        integer : Int64.
        integer = toInt 9223372036854775807.
        floating : Float64.
        floating = toFloat 1.

        """
      )
  assertEqual "bundled prelude exposes toInt/toFloat" [] (compileErrors result)

testBundledPreludeExposesEqIntEqualsMethodBody :: IO ()
testBundledPreludeExposesEqIntEqualsMethodBody = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "Equatable::equals 1 1."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "True") (runOutput result)

testBundledPreludeExposesEqFloatEqualsMethodBody :: IO ()
testBundledPreludeExposesEqFloatEqualsMethodBody = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "(Equatable::equals 1.5 1.5, Equatable::equals 1.5 2.25)."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(True, False)") (runOutput result)

testBundledPreludeExposesEqFloat16EqualsMethodBody :: IO ()
testBundledPreludeExposesEqFloat16EqualsMethodBody = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      ( """
        left : Float16.
        left = 1.5f16.
        same : Float16.
        same = 1.5f16.
        different : Float16.
        different = 2.25f16.
        (Equatable::equals left same, Equatable::equals left different).

        """
      )
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(True, False)") (runOutput result)

testBundledPreludeExposesEqFloat32EqualsMethodBody :: IO ()
testBundledPreludeExposesEqFloat32EqualsMethodBody = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      ( """
        left : Float32.
        left = 1.5f32.
        same : Float32.
        same = 1.5f32.
        different : Float32.
        different = 2.25f32.
        (Equatable::equals left same, Equatable::equals left different).

        """
      )
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(True, False)") (runOutput result)

testBundledPreludeExposesEqFloat64EqualsMethodBody :: IO ()
testBundledPreludeExposesEqFloat64EqualsMethodBody = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      ( """
        left : Float64.
        left = toFloat64 1.
        same : Float64.
        same = toFloat64 1.
        different : Float64.
        different = toFloat64 2.
        (Equatable::equals left same, Equatable::equals left different).

        """
      )
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(True, False)") (runOutput result)

testBundledPreludeExposesEqBoolEqualsMethodBody :: IO ()
testBundledPreludeExposesEqBoolEqualsMethodBody = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "(Equatable::equals True True, Equatable::equals True False)."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(True, False)") (runOutput result)

testBundledPreludeEqualsEveryIntegerWidth :: IO ()
testBundledPreludeEqualsEveryIntegerWidth = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      int8Value : Int8.
      int8Value = toInt8 1.
      int16Value : Int16.
      int16Value = toInt16 1.
      int32Value : Int32.
      int32Value = toInt32 1.
      int64Value : Int64.
      int64Value = toInt64 1.
      uint8Value : UInt8.
      uint8Value = toUInt8 1.
      uint16Value : UInt16.
      uint16Value = toUInt16 1.
      uint32Value : UInt32.
      uint32Value = toUInt32 1.
      uint64Value : UInt64.
      uint64Value = toUInt64 1.
      (Equatable::equals int8Value (toInt8 1), Equatable::equals int8Value (toInt8 2),
       Equatable::equals int16Value (toInt16 1), Equatable::equals int16Value (toInt16 2),
       Equatable::equals int32Value (toInt32 1), Equatable::equals int32Value (toInt32 2),
       Equatable::equals int64Value (toInt64 1), Equatable::equals int64Value (toInt64 2),
       Equatable::equals uint8Value (toUInt8 1), Equatable::equals uint8Value (toUInt8 2),
       Equatable::equals uint16Value (toUInt16 1), Equatable::equals uint16Value (toUInt16 2),
       Equatable::equals uint32Value (toUInt32 1), Equatable::equals uint32Value (toUInt32 2),
       Equatable::equals uint64Value (toUInt64 1), Equatable::equals uint64Value (toUInt64 2)).
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual
    "integer-width equality output"
    (Just "(True, False, True, False, True, False, True, False, True, False, True, False, True, False, True, False)")
    (runOutput result)

testBundledPreludeComparesPrimitiveValues :: IO ()
testBundledPreludeComparesPrimitiveValues = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      "(Comparable::compare 1 2, Comparable::compare 2 2, Comparable::compare 3 2, Comparable::compare 'a' 'b', Comparable::compare \"a🙂\" \"aé\")."
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "primitive compare output" (Just "(LT, EQ, GT, LT, GT)") (runOutput result)

testBundledPreludeExposesOrderingConstructors :: IO ()
testBundledPreludeExposesOrderingConstructors = do
  result <-
    runModuleGraph
      defaultCompilerOptions
      disabledRuntimeHost
      ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
      (testModulePath "App::Main")
      lookupSource
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "user Ordering constructor output" (Just "(LT, EQ, GT)") (runOutput result)
  where
    lookupSource sourcePath =
      pure $
        case sourcePath of
          "src/App/Main.jz" ->
            SourceLoaded
              """
              module App::Main {
                compareValues : Int -> Int -> Ordering.
                compareValues = \\(left, right) -> if left < right then LT else if left == right then EQ else GT.
                (compareValues 1 2, compareValues 2 2, compareValues 3 2).
              }
              """
          _ -> SourceMissing

testBundledPreludeComparesEveryNumericWidth :: IO ()
testBundledPreludeComparesEveryNumericWidth = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      intLeft : Int.
      intLeft = 1.
      floatLeft : Float.
      floatLeft = 1.0.
      int8Left : Int8.
      int8Left = 1.
      int16Left : Int16.
      int16Left = 1.
      int32Left : Int32.
      int32Left = 1.
      int64Left : Int64.
      int64Left = 1.
      uint8Left : UInt8.
      uint8Left = 1.
      uint16Left : UInt16.
      uint16Left = 1.
      uint32Left : UInt32.
      uint32Left = 1.
      uint64Left : UInt64.
      uint64Left = 1.
      float16Left : Float16.
      float16Left = 1.0f16.
      float32Left : Float32.
      float32Left = 1.0f32.
      float64Left : Float64.
      float64Left = 1.0.
      (Comparable::compare intLeft 2, Comparable::compare floatLeft 2.0,
       Comparable::compare int8Left (toInt8 2), Comparable::compare int16Left (toInt16 2),
       Comparable::compare int32Left (toInt32 2), Comparable::compare int64Left (toInt64 2),
       Comparable::compare uint8Left (toUInt8 2), Comparable::compare uint16Left (toUInt16 2),
       Comparable::compare uint32Left (toUInt32 2), Comparable::compare uint64Left (toUInt64 2),
       Comparable::compare float16Left (toFloat16 2), Comparable::compare float32Left (toFloat32 2),
       Comparable::compare float64Left (toFloat64 2)).
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual
    "numeric compare output"
    (Just "(LT, LT, LT, LT, LT, LT, LT, LT, LT, LT, LT, LT, LT)")
    (runOutput result)

testBundledPreludeShowsPrimitiveValues :: IO ()
testBundledPreludeShowsPrimitiveValues = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      apostrophe = '\\''.
      backslash = '\\\\'.
      expectedChar = __kernel_textAppendChar (__kernel_textAppendChar (__kernel_textAppendChar (__kernel_textAppendChar "" apostrophe) backslash) 'n') apostrophe.
      quote = '"'.
      expectedText = __kernel_textAppendChar (__kernel_textAppend (__kernel_textAppendChar "" quote) "Jazz") quote.
      (Showable::show 42 == "42",
       Showable::show 1.5 == "1.5",
       Showable::show True == "True",
       Showable::show '\\n' == expectedChar,
       Showable::show "Jazz" == expectedText).
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "primitive show output" (Just "(True, True, True, True, True)") (runOutput result)

testBundledPreludeSuppliesPrimitiveDefaults :: IO ()
testBundledPreludeSuppliesPrimitiveDefaults = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      intDefault : Int.
      intDefault = Default::defaultValue @Int.
      floatDefault : Float.
      floatDefault = Default::defaultValue @Float.
      int8Default : Int8.
      int8Default = Default::defaultValue @Int8.
      int16Default : Int16.
      int16Default = Default::defaultValue @Int16.
      int32Default : Int32.
      int32Default = Default::defaultValue @Int32.
      int64Default : Int64.
      int64Default = Default::defaultValue @Int64.
      uint8Default : UInt8.
      uint8Default = Default::defaultValue @UInt8.
      uint16Default : UInt16.
      uint16Default = Default::defaultValue @UInt16.
      uint32Default : UInt32.
      uint32Default = Default::defaultValue @UInt32.
      uint64Default : UInt64.
      uint64Default = Default::defaultValue @UInt64.
      float16Default : Float16.
      float16Default = Default::defaultValue @Float16.
      float32Default : Float32.
      float32Default = Default::defaultValue @Float32.
      float64Default : Float64.
      float64Default = Default::defaultValue @Float64.
      boolDefault : Bool.
      boolDefault = Default::defaultValue @Bool.
      charDefault : Char.
      charDefault = Default::defaultValue @Char.
      textDefault : Text.
      textDefault = Default::defaultValue @Text.
      (intDefault == 0, floatDefault == 0.0,
       int8Default == 0, int16Default == 0, int32Default == 0, int64Default == 0,
       uint8Default == 0, uint16Default == 0, uint32Default == 0, uint64Default == 0,
       float16Default == toFloat16 0, float32Default == toFloat32 0, float64Default == toFloat64 0,
       boolDefault == False, charDefault == '\\0', textDefault == "").
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual
    "primitive default output"
    (Just "(True, True, True, True, True, True, True, True, True, True, True, True, True, True, True, True)")
    (runOutput result)

testCompileWithoutPreludeRejectsNumericConversionAliases :: IO ()
testCompileWithoutPreludeRejectsNumericConversionAliases = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      ( """
        x = toUInt8 1.
        y = toInt 1.
        z = toFloat 1.

        """
      )
  assertEqual
    "public numeric conversion aliases are unavailable without prelude"
    ["error: E1001 <standalone>:1:5: unbound variable 'toUInt8'"]
    (map renderDiagnostic (compileErrors result))

testCompileWithoutPreludeRejectsBundledEqEqualsMethodBodies :: IO ()
testCompileWithoutPreludeRejectsBundledEqEqualsMethodBodies = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      ( """
        class Equatable(a) {
        equals : a -> a -> Bool.
        }.
        impl Equatable(Int) { }.
        True.

        """
      )
  assertSingleErrorContains
    "no-prelude compile has no bundled Equatable(Int).equals method body"
    "missing impl method body 'Equatable::equals'"
    (compileErrors result)
  boolResult <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      ( """
        class Equatable(a) {
        equals : a -> a -> Bool.
        }.
        impl Equatable(Bool) { }.
        True.

        """
      )
  assertSingleErrorContains
    "no-prelude compile has no bundled Equatable(Bool).equals method body"
    "missing impl method body 'Equatable::equals'"
    (compileErrors boolResult)
  floatResult <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      ( """
        class Equatable(a) {
        equals : a -> a -> Bool.
        }.
        impl Equatable(Float) { }.
        left : Float.
        left = 1.5.
        right : Float.
        right = 1.5.
        True.

        """
      )
  assertSingleErrorContains
    "no-prelude compile has no bundled Equatable(Float).equals method body"
    "missing impl method body 'Equatable::equals'"
    (compileErrors floatResult)
  float16Result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      ( """
        class Equatable(a) {
        equals : a -> a -> Bool.
        }.
        impl Equatable(Float16) { }.
        left : Float16.
        left = 1.5f16.
        right : Float16.
        right = 1.5f16.
        True.

        """
      )
  assertSingleErrorContains
    "no-prelude compile has no bundled Equatable(Float16).equals method body"
    "missing impl method body 'Equatable::equals'"
    (compileErrors float16Result)
  float32Result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      ( """
        class Equatable(a) {
        equals : a -> a -> Bool.
        }.
        impl Equatable(Float32) { }.
        left : Float32.
        left = 1.5f32.
        right : Float32.
        right = 1.5f32.
        True.

        """
      )
  assertSingleErrorContains
    "no-prelude compile has no bundled Equatable(Float32).equals method body"
    "missing impl method body 'Equatable::equals'"
    (compileErrors float32Result)
  float64Result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      ( """
        class Equatable(a) {
        equals : a -> a -> Bool.
        }.
        impl Equatable(Float64) { }.
        left : Float64.
        left = 1.5.
        right : Float64.
        right = 1.5.
        True.

        """
      )
  assertSingleErrorContains
    "no-prelude compile has no bundled Equatable(Float64).equals method body"
    "missing impl method body 'Equatable::equals'"
    (compileErrors float64Result)

testCompileWithoutPreludeRejectsBundledCapabilityFacts :: IO ()
testCompileWithoutPreludeRejectsBundledCapabilityFacts = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      """
      x : @{Equatable(Int)}: Int.
      x = 1.
      """
  assertSingleErrorContains
    "no-prelude compile has no bundled capability facts"
    "missing class declaration 'Equatable'"
    (compileErrors result)
  widthResult <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      """
      x : @{Num(UInt16)}: UInt16.
      x = 1.
      """
  assertSingleErrorContains
    "no-prelude compile has no bundled width-specific capability facts"
    "missing class declaration 'Num'"
    (compileErrors widthResult)

testExplicitPreludeDoesNotInheritBundledImplFacts :: IO ()
testExplicitPreludeDoesNotInheritBundledImplFacts = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") "class Equatable(a) { }."})
      """
      x : @{Equatable(Int)}: Int.
      x = 1.
      """
  assertSingleErrorContains
    "explicit prelude uses only supplied impl facts"
    "missing impl fact 'Equatable(Int64)'"
    (compileErrors result)
  widthResult <-
    compileSource
      SourceIdentity.standaloneSourceFile
      (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") "class Num(a) { }."})
      """
      x : @{Num(UInt16)}: UInt16.
      x = 1.
      """
  assertSingleErrorContains
    "explicit prelude uses only supplied width-specific impl facts"
    "missing impl fact 'Num(UInt16)'"
    (compileErrors widthResult)

testExplicitPreludeDoesNotInheritBundledEqEqualsMethodBodies :: IO ()
testExplicitPreludeDoesNotInheritBundledEqEqualsMethodBodies = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      ( defaultCompilerOptions
          { compilerPrelude =
              maybe
                PreludeAbsent
                (PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>"))
                ( Just
                    ( """
                      class Equatable(a) {
                      equals : a -> a -> Bool.
                      }.
                      impl Equatable(Int) { }.

                      """
                    )
                )
          }
      )
      """
      True.
      """
  assertSingleErrorContains
    "explicit prelude has no bundled Equatable(Int).equals method body"
    "missing impl method body 'Equatable::equals'"
    (compileErrors result)
  boolResult <-
    compileSource
      SourceIdentity.standaloneSourceFile
      ( defaultCompilerOptions
          { compilerPrelude =
              maybe
                PreludeAbsent
                (PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>"))
                ( Just
                    ( """
                      class Equatable(a) {
                      equals : a -> a -> Bool.
                      }.
                      impl Equatable(Bool) { }.

                      """
                    )
                )
          }
      )
      """
      True.
      """
  assertSingleErrorContains
    "explicit prelude has no bundled Equatable(Bool).equals method body"
    "missing impl method body 'Equatable::equals'"
    (compileErrors boolResult)
  floatResult <-
    compileSource
      SourceIdentity.standaloneSourceFile
      ( defaultCompilerOptions
          { compilerPrelude =
              maybe
                PreludeAbsent
                (PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>"))
                ( Just
                    ( """
                      class Equatable(a) {
                      equals : a -> a -> Bool.
                      }.
                      impl Equatable(Float) { }.

                      """
                    )
                )
          }
      )
      ( """
        left : Float.
        left = 1.5.
        right : Float.
        right = 1.5.
        True.

        """
      )
  assertSingleErrorContains
    "explicit prelude has no bundled Equatable(Float).equals method body"
    "missing impl method body 'Equatable::equals'"
    (compileErrors floatResult)
  float16Result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      ( defaultCompilerOptions
          { compilerPrelude =
              maybe
                PreludeAbsent
                (PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>"))
                ( Just
                    ( """
                      class Equatable(a) {
                      equals : a -> a -> Bool.
                      }.
                      impl Equatable(Float16) { }.

                      """
                    )
                )
          }
      )
      ( """
        left : Float16.
        left = 1.5f16.
        right : Float16.
        right = 1.5f16.
        True.

        """
      )
  assertSingleErrorContains
    "explicit prelude has no bundled Equatable(Float16).equals method body"
    "missing impl method body 'Equatable::equals'"
    (compileErrors float16Result)
  float32Result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      ( defaultCompilerOptions
          { compilerPrelude =
              maybe
                PreludeAbsent
                (PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>"))
                ( Just
                    ( """
                      class Equatable(a) {
                      equals : a -> a -> Bool.
                      }.
                      impl Equatable(Float32) { }.

                      """
                    )
                )
          }
      )
      ( """
        left : Float32.
        left = 1.5f32.
        right : Float32.
        right = 1.5f32.
        True.

        """
      )
  assertSingleErrorContains
    "explicit prelude has no bundled Equatable(Float32).equals method body"
    "missing impl method body 'Equatable::equals'"
    (compileErrors float32Result)
  float64Result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      ( defaultCompilerOptions
          { compilerPrelude =
              maybe
                PreludeAbsent
                (PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>"))
                ( Just
                    ( """
                      class Equatable(a) {
                      equals : a -> a -> Bool.
                      }.
                      impl Equatable(Float64) { }.

                      """
                    )
                )
          }
      )
      ( """
        left : Float64.
        left = 1.5.
        right : Float64.
        right = 1.5.
        True.

        """
      )
  assertSingleErrorContains
    "explicit prelude has no bundled Equatable(Float64).equals method body"
    "missing impl method body 'Equatable::equals'"
    (compileErrors float64Result)

testCompileWithoutPreludeKeepsNumericConversionKernelBuiltinsAvailable :: IO ()
testCompileWithoutPreludeKeepsNumericConversionKernelBuiltinsAvailable = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      """
      x : UInt8.
      x = __kernel_convertInt64ToUInt8 1.
      """
  assertEqual
    "numeric conversion kernel builtin names remain available without prelude"
    []
    (compileErrors result)

testCompileWithoutPreludeRejectsPreludeAliases :: IO ()
testCompileWithoutPreludeRejectsPreludeAliases = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions "x = map hd [[1], [2]]."
  assertEqual
    "public aliases are unavailable without prelude"
    ["error: E1001 <standalone>:1:5: unbound variable 'map'"]
    (map renderDiagnostic (compileErrors result))

testCompileWithoutPreludeKeepsKernelNamesAvailable :: IO ()
testCompileWithoutPreludeKeepsKernelNamesAvailable = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions "x = __kernel_map __kernel_hd [[1], [2]]."
  assertEqual
    "kernel builtin names remain available without prelude"
    []
    (compileErrors result)

testCompileWithoutPreludeStillFailsMissingBinding :: IO ()
testCompileWithoutPreludeStillFailsMissingBinding = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions "__kernel_addInt64 seed 1."
  assertSingleErrorContains
    "missing prelude binding still reports unbound variable"
    "E1001"
    (compileErrors result)

testExplicitImportModulesStayOutsideBundledPrelude :: IO ()
testExplicitImportModulesStayOutsideBundledPrelude =
  mapM_ assertBundledPreludeNameUnavailable unavailableCases
  where
    unavailableCases =
      [ ( "Maybe",
          """
          candidate : Maybe(Int).
          candidate = 1.
          """,
          "E2009"
        ),
        ( "Result",
          """
          candidate : Result(Text, Int).
          candidate = 1.
          """,
          "E2009"
        ),
        ("Nothing", "Nothing.", "E1001"),
        ("Just", "Just 1.", "E1001"),
        ("Err", "Err \"failure\".", "E1001"),
        ("Ok", "Ok 1.", "E1001"),
        ("Text::empty", "Text::empty.", "E4013"),
        ("Text::length", "Text::length \"Jazz\".", "E4013"),
        ("Text::isEmpty", "Text::isEmpty \"\".", "E4013"),
        ("Text::uncons", "Text::uncons \"Jazz\".", "E4013"),
        ( "IOErrorCategory",
          """
          candidate : IOErrorCategory.
          candidate = 1.
          """,
          "E2009"
        ),
        ( "IOError",
          """
          candidate : IOError.
          candidate = 1.
          """,
          "E2009"
        ),
        ("NotFound", "NotFound.", "E1001"),
        ("PermissionDenied", "PermissionDenied.", "E1001"),
        ("AlreadyExists", "AlreadyExists.", "E1001"),
        ("InvalidData", "InvalidData.", "E1001"),
        ("ResourceExhausted", "ResourceExhausted.", "E1001"),
        ("Interrupted", "Interrupted.", "E1001"),
        ("Unsupported", "Unsupported.", "E1001"),
        ("Other", "Other.", "E1001"),
        ("IOError", "IOError.", "E1001"),
        ("readText!", "readText! \"path\".", "E1001"),
        ("writeText!", "writeText! \"path\" \"value\".", "E1001"),
        ("readStdin!", "readStdin! ().", "E1001"),
        ("writeStdout!", "writeStdout! \"value\".", "E1001"),
        ("writeStderr!", "writeStderr! \"value\".", "E1001"),
        ("arguments!", "arguments! ().", "E1001"),
        ("exit!", "exit! 0.", "E1001")
      ]

assertBundledPreludeNameUnavailable :: (Text, Text, Text) -> IO ()
assertBundledPreludeNameUnavailable (name, source, expectedCode) = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions source
  case compileErrors result of
    [diagnostic] -> do
      let rendered = renderDiagnostic diagnostic
      assertContains (name <> " diagnostic code") expectedCode rendered
      assertContains (name <> " diagnostic subject") name rendered
    diagnostics ->
      assertEqual (name <> " diagnostic count") 1 (length diagnostics)

testPreludeMethodBesideAliasImport :: IO ()
testPreludeMethodBesideAliasImport = do
  result <- runModuleGraph (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") prelude}) disabledRuntimeHost resolver (testModulePath "Main") source
  assertEqual "Prelude method compile errors" [] (runCompileErrors result)
  assertEqual "Prelude method runtime errors" [] (runRuntimeErrors result)
  assertEqual "ordinary Prelude method wins over hidden alias member" (Just "(True, False)") (runOutput result)
  where
    prelude = "class Inspect(a) { inspect : a -> Bool. }. impl Inspect(Int) { inspect = \\(item) -> True. }."
    resolver = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
    source "src/Main.jz" = pure (SourceLoaded "module Main { import Other as Other. (inspect 1, Other::inspect 1). }")
    source "src/Other.jz" = pure (SourceLoaded "module Other (value inspect) { inspect = \\(item) -> False. }")
    source _ = pure SourceMissing

testStandaloneImportRejected :: IO ()
testStandaloneImportRejected = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions "import Missing. 1."
  assertSingleErrorContains "source import" "module loader" (compileErrors result)

testPreludeImportRejected :: IO ()
testPreludeImportRejected = do
  result <- compileSource SourceIdentity.standaloneSourceFile (noPreludeOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") "import Missing. seed = 1."}) "1."
  assertSingleErrorContains "Prelude import" "module loader" (compileErrors result)

testStandalonePhantomExport :: IO ()
testStandalonePhantomExport = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions "module Main (missing) { 1. }"
  assertSingleErrorContains "missing export" "E4015" (compileErrors result)

testPreludeExportSelection :: IO ()
testPreludeExportSelection = do
  let options =
        noPreludeOptions
          { compilerPrelude =
              PreludeExplicit
                (SourceIdentity.mkSourceFile "<explicit-prelude>")
                "module Prelude (public) { private = 41. public = __kernel_addInt64 private 1. }"
          }
  exposed <- runSource SourceIdentity.standaloneSourceFile options disabledRuntimeHost "public."
  assertEqual "public binding compiles" [] (runCompileErrors exposed)
  assertEqual "private dependency evaluates" [] (runRuntimeErrors exposed)
  assertEqual "public result" (Just "42") (runOutput exposed)
  hidden <- compileSource SourceIdentity.standaloneSourceFile options "private."
  assertSingleErrorContains "private name stays private" "E1001" (compileErrors hidden)

testPreludeOperatorVisibility :: IO ()
testPreludeOperatorVisibility = do
  let options =
        noPreludeOptions
          { compilerPrelude =
              PreludeExplicit
                (SourceIdentity.mkSourceFile "<explicit-prelude>")
                "module Prelude ((%%)) { operator %% tier 2. (%%) = __kernel_addInt64. }"
          }
      resolver = ModuleResolutionConfig {moduleRoots = ["src"], moduleExtension = ".jz"}
      source "src/Main.jz" = pure (SourceLoaded "module Main { 1 %% 2. }")
      source _ = pure SourceMissing
  standalone <- runSource SourceIdentity.standaloneSourceFile options disabledRuntimeHost "1 %% 2."
  loaded <- runModuleGraph options disabledRuntimeHost resolver (testModulePath "Main") source
  mapM_
    ( \result -> do
        assertEqual "ambient operator compiles" [] (runCompileErrors result)
        assertEqual "ambient operator executes" [] (runRuntimeErrors result)
        assertEqual "ambient operator result" (Just "3") (runOutput result)
    )
    [standalone, loaded]
  let privateOptions =
        noPreludeOptions
          { compilerPrelude =
              PreludeExplicit
                (SourceIdentity.mkSourceFile "<explicit-prelude>")
                "module Prelude () { operator %% tier 2. (%%) = __kernel_addInt64. }"
          }
  hidden <- compileSource SourceIdentity.standaloneSourceFile privateOptions "1 %% 2."
  assertSingleErrorContains "private fixity stays private" "not declared" (compileErrors hidden)

testPreludeOperatorShadowing :: IO ()
testPreludeOperatorShadowing = do
  let options =
        noPreludeOptions
          { compilerPrelude =
              PreludeExplicit
                (SourceIdentity.mkSourceFile "<explicit-prelude>")
                "module Prelude ((%%)) { operator %% tier 2 left. (%%) = \\(left, right) -> left. }"
          }
      resolver = ModuleResolutionConfig ["src"] ".jz"
      declaration = "operator %% tier 2 right. (%%) = __kernel_subtractInt64."
      source "src/Main.jz" =
        pure (SourceLoaded "module Main { import RightOp as R. (10 %% 3, 10 R::%% 3 R::%% 1). }")
      source "src/Unqualified.jz" =
        pure (SourceLoaded "module Unqualified { import RightOp. 10 %% 3 %% 1. }")
      source "src/RightOp.jz" =
        pure (SourceLoaded ("module RightOp ((%%)) { " <> declaration <> " }"))
      source _ = pure SourceMissing
  standalone <- runSource SourceIdentity.standaloneSourceFile options disabledRuntimeHost (declaration <> " 10 %% 3 %% 1.")
  assertEqual "standalone operator compiles" [] (runCompileErrors standalone)
  assertEqual "standalone operator output" (Just "8") (runOutput standalone)
  loaded <- runModuleGraph options disabledRuntimeHost resolver (testModulePath "Main") source
  assertEqual "aliased operator compiles" [] (runCompileErrors loaded)
  assertEqual "ambient and aliased operator output" (Just "(10, 8)") (runOutput loaded)
  unqualified <- runModuleGraph options disabledRuntimeHost resolver (testModulePath "Unqualified") source
  assertEqual "unqualified imported operator compiles" [] (runCompileErrors unqualified)
  assertEqual "unqualified import supersedes ambient fixity" (Just "8") (runOutput unqualified)
  early <- compileSource SourceIdentity.standaloneSourceFile options ("10 %% 3. " <> declaration)
  assertSingleErrorContains "local operator cannot borrow the ambient fixity" "not declared" (compileErrors early)
  declarationOnly <- compileSource SourceIdentity.standaloneSourceFile options "operator %% tier 2. 10 %% 3."
  assertSingleErrorContains "local fixity cannot borrow the ambient binding" "unbound variable '%%'" (compileErrors declarationOnly)

testBodyBeforeExport :: IO ()
testBodyBeforeExport = do
  standalone <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      "module Main (missing) { answer = Missing::answer. }"
  prelude <-
    compileSource
      SourceIdentity.standaloneSourceFile
      ( noPreludeOptions
          { compilerPrelude =
              PreludeExplicit
                (SourceIdentity.mkSourceFile "<explicit-prelude>")
                "module Prelude (missing) { answer = Missing::answer. }"
          }
      )
      "1."
  loaded <-
    compileModuleGraph
      noPreludeOptions
      (ModuleResolutionConfig ["src"] ".jz")
      (testModulePath "Main")
      ( \path ->
          pure $
            if path == "src/Main.jz"
              then SourceLoaded "module Main (missing) { answer = Missing::answer. }"
              else SourceMissing
      )
  mapM_
    (\result -> assertSingleErrorContains "body before export" "E4013" (compileErrors result))
    [standalone, prelude, loaded]
