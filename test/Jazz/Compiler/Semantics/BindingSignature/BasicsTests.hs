{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

module Jazz.Compiler.Semantics.BindingSignature.BasicsTests
  ( basicTests,
  )
where

import Jazz.Compiler.Driver
  ( compileErrors,
    compileSource,
    runCompileErrors,
    runOutput,
    runRuntimeErrors,
    runSource,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.Semantics.BindingSignature.Shared
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    assertSingleDiagnosticContains,
    noPreludeOptions,
  )

basicTests :: [NamedTest]
basicTests =
  [ ("expected types reach lambda arguments and branch results before local defaulting", testExpectedTypes),
    ("signature directly above matching binding is accepted", testSignatureDirectlyAboveBinding),
    ("nested scope resolves outer bindings", testNestedScopeResolvesOuterBinding),
    ("source pipeline accepts adjacent signature and binding", withSourceFixture "basics/accepts-signature-adjacency.jz" assertSourceOk),
    ("source pipeline accepts Char and Text signatures", withSourceFixture "basics/accepts-char-text-signatures.jz" assertSourceOk),
    ("source pipeline preserves numeric defaults through final solver phase", withSourceFixture "basics/preserves-numeric-defaults-through-final-solver-phase.jz" assertSourceOk),
    ("source pipeline preserves Float64 width across kernel arithmetic", testSourcePreservesFloatWidthAcrossKernelArithmetic),
    ("source pipeline uses binding signatures to contextualize RHS lambdas", withSourceFixture "basics/uses-binding-signatures-to-contextualize-rhs-lambdas.jz" assertSourceOkWithoutPrelude),
    ("compiler hides alias-only imported capability facts in signatures", testCompilerHidesAliasOnlyImportedCapabilityFactsInSignatures),
    ("source pipeline accepts concrete list signature", withSourceFixture "basics/accepts-concrete-list-signature.jz" assertSourceOk),
    ("source pipeline accepts nested concrete list signature", withSourceFixture "basics/accepts-nested-concrete-list-signature.jz" assertSourceOk),
    ("source pipeline accepts concrete tuple signature", withSourceFixture "basics/accepts-concrete-tuple-signature.jz" assertSourceOk),
    ("source pipeline accepts width-specific integer signatures", testSourceAcceptsWidthSpecificIntegerSignatures),
    ("source pipeline accepts same-width integral operator signatures", testSourceAcceptsSameWidthIntegralOperatorSignatures),
    ("source pipeline accepts same-width float numeric operator signatures", testSourceAcceptsSameWidthFloatNumericOperatorSignatures),
    ("source pipeline accepts float fractional literal signatures", testSourceAcceptsFloatFractionalLiteralSignatures),
    ("source pipeline accepts list to list function signature", withSourceFixture "basics/accepts-list-to-list-function-signature.jz" assertSourceOk),
    ("source pipeline accepts parenthesized function signature", withSourceFixture "basics/accepts-parenthesized-function-signature.jz" assertSourceOk),
    ("source pipeline accepts right-associated chained function signature", withSourceFixture "basics/accepts-chained-function-signature.jz" assertSourceOk),
    ("source pipeline accepts parenthesized function override signature", withSourceFixture "basics/accepts-parenthesized-function-override-signature.jz" assertSourceOk),
    ("source pipeline accepts list of parenthesized function types", withSourceFixture "basics/accepts-function-list-signature.jz" assertSourceOk),
    ("source pipeline accepts empty constrained signature as monomorphic", withSourceFixture "basics/accepts-empty-constrained-signature.jz" assertSourceOk),
    ("source pipeline accepts empty constrained tuple signature as monomorphic", withSourceFixture "basics/accepts-empty-constrained-tuple-signature.jz" assertSourceOk),
    ("source pipeline accepts concrete constrained signature as monomorphic", withSourceFixture "basics/accepts-concrete-constrained-signature.jz" assertSourceOkWithoutPrelude),
    ("source pipeline accepts bundled concrete constrained signature facts", withSourceFixture "basics/accepts-bundled-concrete-constrained-signature-facts.jz" assertSourceOk),
    ("source pipeline accepts bundled width-specific numeric constrained signature facts", testSourceAcceptsBundledWidthSpecificNumericConstrainedSignatureFacts),
    ("source pipeline accepts additional concrete constrained signatures", testSourceAcceptsAdditionalConcreteConstrainedSignatures),
    ("source pipeline accepts concrete tuple constrained signature argument", withSourceFixture "basics/accepts-concrete-tuple-constrained-signature-argument.jz" assertSourceOkWithoutPrelude),
    ("source pipeline accepts ADT application constrained signature argument", withSourceFixture "basics/accepts-adt-application-constrained-signature-argument.jz" assertSourceOkWithoutPrelude),
    ("source pipeline accepts variable constrained signature as monomorphic", withSourceFixture "basics/accepts-variable-constrained-signature-as-monomorphic.jz" assertSourceOk),
    ("source pipeline honors visible facts for variable constrained signatures", withSourceFixture "basics/honors-visible-facts-for-variable-constrained-signatures.jz" assertSourceOkWithoutPrelude),
    ("source pipeline generalizes generic constructor aliases", testSourceGeneralizesGenericConstructorAliases)
  ]

testSignatureDirectlyAboveBinding :: IO ()
testSignatureDirectlyAboveBinding = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions validSignatureProgram
  assertEqual "compile errors" [] (compileErrors result)

testNestedScopeResolvesOuterBinding :: IO ()
testNestedScopeResolvesOuterBinding = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions nestedScopeProgram
  assertEqual "compile errors" [] (compileErrors result)

testSourcePreservesFloatWidthAcrossKernelArithmetic :: IO ()
testSourcePreservesFloatWidthAcrossKernelArithmetic = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      disabledRuntimeHost
      ( """
        class RuntimeFlag(a) {
        flag : a -> Bool.
        }.
        impl RuntimeFlag(Float) {
        flag = \\(candidate) -> True.
        }.
        impl RuntimeFlag(Float32) {
        flag = \\(candidate) -> False.
        }.
        left : Float.
        left = 1.5.
        right : Float.
        right = 2.25.
        result : Bool.
        result = RuntimeFlag::flag (__kernel_addFloat64 left right).
        result.
        """
      )
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "True") (runOutput result)

testCompilerHidesAliasOnlyImportedCapabilityFactsInSignatures :: IO ()
testCompilerHidesAliasOnlyImportedCapabilityFactsInSignatures = do
  result <-
    compileModuleSources
      [ ("src/Lib.jz", "module Lib { class RemoteEq(a) { }. impl RemoteEq(Int) { }. }"),
        ("src/App.jz", "module App { import Lib as Lib. x : @{RemoteEq(Int)}: Int. x = 1. }")
      ]
  assertSingleDiagnosticContains
    "alias-only capability fact isolation"
    "import symbol 'RemoteEq' is not visible unqualified"
    (compileErrors result)

testSourceAcceptsWidthSpecificIntegerSignatures :: IO ()
testSourceAcceptsWidthSpecificIntegerSignatures = do
  assertSourceOk
    """
    x : Int8.
    x = 1.
    """
  assertSourceOk
    """
    x : Int8.
    x = 127.
    """
  assertSourceOk
    """
    x : UInt8.
    x = 255.
    """
  assertSourceOk
    """
    x : UInt64.
    x = 1.
    """
  assertSourceOk
    """
    x : UInt64.
    x = 18446744073709551615.
    """
  assertSourceOk
    """
    xs : [Int32].
    xs = [1, 2, 3].
    """
  assertSourceOkWithoutPrelude
    """
    class Num(a) { }.
    impl Num(UInt16) { }.
    x : @{Num(UInt16)}: UInt16.
    x = 1.
    """

testSourceAcceptsSameWidthIntegralOperatorSignatures :: IO ()
testSourceAcceptsSameWidthIntegralOperatorSignatures = do
  assertSourceOk
    """
    sumValues : Int8 -> Int8 -> Int8.
    sumValues = (+).
    """
  assertSourceOk
    """
    lt : UInt32 -> UInt32 -> Bool.
    lt = (<).
    """

testSourceAcceptsSameWidthFloatNumericOperatorSignatures :: IO ()
testSourceAcceptsSameWidthFloatNumericOperatorSignatures = do
  assertSourceOk
    """
    fadd : Float -> Float -> Float.
    fadd = (+).
    """
  assertSourceOk
    """
    fadd64 : Float64 -> Float64 -> Float64.
    fadd64 = (+).
    """

testSourceAcceptsFloatFractionalLiteralSignatures :: IO ()
testSourceAcceptsFloatFractionalLiteralSignatures = do
  assertSourceOk
    """
    x : Float.
    x = 1.5.
    """
  assertSourceOk
    """
    x : Float16.
    x = 1.5f16.
    """
  assertSourceOk
    """
    x : Float32.
    x = 1.5f32.
    """
  assertSourceOk
    """
    x : Float64.
    x = 1.5.
    """
  assertSourceOk
    """
    xs : [Float64].
    xs = [1.5, 2.25].
    """

testSourceAcceptsBundledWidthSpecificNumericConstrainedSignatureFacts :: IO ()
testSourceAcceptsBundledWidthSpecificNumericConstrainedSignatureFacts = do
  assertSourceOk
    """
    x : @{Num(UInt16)}: UInt16.
    x = 1.
    """
  assertSourceOk
    """
    x : @{Integral(Int32)}: Int32.
    x = 1.
    """
  assertSourceOk
    """
    x : @{Fractional(Float32)}: Float32.
    x = toFloat32 1.
    """
  assertSourceOk
    """
    x : @{Showable(Float64)}: Float64.
    x = toFloat64 1.
    """

testSourceAcceptsAdditionalConcreteConstrainedSignatures :: IO ()
testSourceAcceptsAdditionalConcreteConstrainedSignatures = do
  assertSourceOkWithoutPrelude
    """
    class Default(a) { }.
    impl Default(Bool) { }.
    x : @{Default(Bool)}: Bool.
    x = True.
    """
  assertSourceOkWithoutPrelude
    """
    class Fractional(a) { }.
    impl Fractional(Int) { }.
    x : @{Fractional(Int)}: Int.
    x = 1.
    """
  assertSourceOkWithoutPrelude
    """
    class Integral(a) { }.
    impl Integral(Int) { }.
    x : @{Integral(Int)}: Int.
    x = 1.
    """
  assertSourceOkWithoutPrelude
    """
    class Num(a) { }.
    impl Num(Int) { }.
    x : @{Num(Int)}: Int.
    x = 1.
    """
  assertSourceOkWithoutPrelude
    """
    class Comparable(a) { }.
    impl Comparable(Int) { }.
    x : @{Comparable(Int)}: Int.
    x = 1.
    """
  assertSourceOkWithoutPrelude
    """
    class Showable(a) { }.
    impl Showable([[Bool]]) { }.
    x : @{Showable([[Bool]])}: [[Bool]].
    x = [[True], [False]].
    """

testSourceGeneralizesGenericConstructorAliases :: IO ()
testSourceGeneralizesGenericConstructorAliases =
  assertSourceOkWithoutPrelude "data Box a = Box a. make = Box. first = make 1. second = make True."

testExpectedTypes :: IO ()
testExpectedTypes = do
  mapM_
    assertSourceOk
    [ "apply : (Int8 -> Int8) -> Int8. apply = \\(f) -> f 1. apply (\\(x) -> { y = x + 1. y. }).",
      "f : Int8 -> Int8. f = if True then \\(x) -> { y = x + 1. y. } else \\(x) -> x.",
      "f : Int8 -> Int8. f = case True of { | True -> \\(x) -> { y = x + 1. y. }. | False -> \\(x) -> x. }.",
      "x : Int8. x = { 1. }.",
      "x : Int8. x = { ignored = True. 1. }.",
      "x : Int8. x = { y : Int8. y = 1. y. }."
    ]
  assertSourceErrorContains "x : Int8. x = { y = 1. y. }." "Int64"
  assertSourceErrorContains "x : Int8. x = if True then 1 else 300." "Int8"
