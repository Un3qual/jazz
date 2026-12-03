{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Semantics.BindingSignature.GeneralizationTests
  ( generalizationTests,
  )
where

import qualified Data.Text as Text
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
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
    assertContains,
    assertEqual,
    assertSingleDiagnosticCode,
    noPreludeOptions,
  )

generalizationTests :: [NamedTest]
generalizationTests =
  [ ("universal local signatures cannot capture an outer monotype", testUniversalSignatureEscape),
    ("universal local signatures retain independent quantifiers", testUniversalSignatureControl),
    ("aliases and returned functions retain ordinary schemes", testAliasAndReturnedFunctionSchemes),
    ("constraints still reject invalid uses and discarded values", testInvalidAliasAndReturnedConstraints),
    ("explicit type arguments follow function-type order through methods and aliases", testMethodTypeArgumentOrder),
    ("source pipeline instantiates ordinary binding schemes per use", withSourceFixture "generalization/instantiates-ordinary-binding-schemes-per-use.jz" assertSourceOk),
    ("source pipeline instantiates signed generic schemes per use", withSourceFixture "generalization/instantiates-signed-generic-schemes-per-use.jz" assertSourceOkWithoutPrelude),
    ("source pipeline instantiates signed generic ADT schemes per use", withSourceFixture "generalization/instantiates-signed-generic-adt-schemes-per-use.jz" assertSourceOkWithoutPrelude),
    ("source pipeline instantiates signed generic constructor aliases per use", withSourceFixture "generalization/instantiates-signed-generic-constructor-aliases-per-use.jz" assertSourceOkWithoutPrelude),
    ("source pipeline instantiates variable constrained signatures per use", withSourceFixture "generalization/instantiates-variable-constrained-signature-per-use.jz" assertSourceOk),
    ("source pipeline instantiates ordinary numeric classes per use", withSourceFixture "generalization/instantiates-ordinary-numeric-class-per-use.jz" assertSourceOkWithoutPrelude),
    ("source pipeline applies explicit type application to generalized signatures", withSourceFixture "generalization/applies-explicit-type-application-to-generalized-signature.jz" assertSourceOkWithoutPrelude),
    ("source pipeline applies explicit named type applications", withSourceFixture "generalization/applies-explicit-named-type-application.jz" assertSourceOkWithoutPrelude),
    ("source pipeline applies nested explicit named type applications", withSourceFixture "generalization/applies-nested-explicit-named-type-application.jz" assertSourceOkWithoutPrelude),
    ("source pipeline applies explicit type application to first source variable", withSourceFixture "generalization/applies-explicit-type-application-to-first-source-variable.jz" assertSourceOkWithoutPrelude),
    ("source pipeline applies explicit type application to inferred type order", testSourceAppliesExplicitTypeApplicationToInferredTypeOrder),
    ("source pipeline rejects missing instances on explicit type application", withSourceFixture "generalization/rejects-missing-instance-on-explicit-type-application.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "missing impl fact 'Num(Bool)'")),
    ("source pipeline rejects explicit type application on monomorphic bindings", withSourceFixture "generalization/rejects-explicit-type-application-on-monomorphic-binding.jz" (`assertSourceSingleErrorContains` "explicit type application target must be a generalized binding")),
    ("source pipeline rejects extra explicit type application arguments", withSourceFixture "generalization/rejects-extra-explicit-type-application-argument.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "explicit type application target must be a generalized binding")),
    ("signature failure stops the module; successful allocations preserve diagnostic names", testSignatureFailureBoundary),
    ("source pipeline retains shared outer variables after rebinding", withSourceFixture "generalization/retains-shared-outer-variable-after-rebinding.jz" (`assertSourceErrorContains` "if condition must have type Bool")),
    ("source pipeline removes shadowed outer variables from generalization env", testSourceRemovesShadowedOuterVariableFromGeneralizationEnv),
    ("source pipeline keeps constructor bindings out of generalization env", withSourceFixture "generalization/keeps-constructor-bindings-out-of-generalization-env.jz" assertSourceOkWithoutPrelude)
  ]

testSourceAppliesExplicitTypeApplicationToInferredTypeOrder :: IO ()
testSourceAppliesExplicitTypeApplicationToInferredTypeOrder = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      disabledRuntimeHost
      ( """
        flip = \\(f, x, y) -> f y x.
        candidate = flip @(Int) (\\(left, right) -> __kernel_addInt64 left 1) True 2.
        candidate.
        """
      )
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "3") (runOutput result)

testSignatureFailureBoundary :: IO ()
testSignatureFailureBoundary = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      """
      bad : @{Equatable(f), Comparable(a)}: f(a) -> a.
      bad = \\(x) -> x.
      """
  assertSingleDiagnosticCode "failed signature stops the module" "E2009" (compileErrors result)
  independent <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      "identity = \\(x) -> x. use = identity [] 1."
  assertContains
    "variable names are independent of preceding successful allocations"
    "cannot apply function of type [t0] to argument of type Int64"
    (Text.unlines (map renderDiagnostic (compileErrors independent)))

testSourceRemovesShadowedOuterVariableFromGeneralizationEnv :: IO ()
testSourceRemovesShadowedOuterVariableFromGeneralizationEnv = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      disabledRuntimeHost
      """
      outer = \\(x) -> {
        captured = \\(ignored) -> x.
        x = 1.
        identity = \\(candidate) -> candidate.
        (identity True, identity 2).
      }.
      outer 7.
      """
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(True, 2)") (runOutput result)

-- These compare observable behavior across the syntactic forms that previously
-- selected different typing rules; they do not inspect inference identifiers.
testAliasAndReturnedFunctionSchemes :: IO ()
testAliasAndReturnedFunctionSchemes =
  mapM_
    check
    [ (numeric <> "double = \\(x) -> Num::add x x. (double 1, double 1.5).", "(2, 3.0)"),
      (numeric <> "saved = { Num::add. }. (saved 1 2, saved 1.5 2.5).", "(3, 4.0)"),
      ("prepend : a -> [a] -> [a]. prepend = __kernel_listPrependRaw. prepend @Int 1 [].", "[1]"),
      ("(__kernel_listPrependRaw @Int 1 [], __kernel_hd @Bool [True]).", "([1], True)"),
      (methods <> "pick = { C::same. }. pick 1 2.", "True"),
      (methods <> "pick = { local = C::same. local. }. pick 1 2.", "True"),
      (methods <> "f : Int -> Bool. f = { \\(x) -> C::same x x. }. f 1.", "True"),
      (methods <> "class D(a) { check : a -> Bool. }. impl D(Int) { check = { \\(x) -> C::same x x. }. }. D::check 1.", "True")
    ]
  where
    numeric = "class Num(a) { add : a -> a -> a. }. impl Num(Int) { add = __kernel_addInt64. }. impl Num(Float) { add = __kernel_addFloat64. }. "
    methods = "class C(a) { same : a -> a -> Bool. }. impl C(Int) { same = \\(x,y) -> True. }. "
    check (source, expected) = do
      result <- runSource SourceIdentity.standaloneSourceFile noPreludeOptions disabledRuntimeHost source
      assertEqual source [] (runCompileErrors result)
      assertEqual source [] (runRuntimeErrors result)
      assertEqual source (Just expected) (runOutput result)

testInvalidAliasAndReturnedConstraints :: IO ()
testInvalidAliasAndReturnedConstraints =
  mapM_
    check
    [ ("prepend : Int -> [Int] -> [Int]. prepend = __kernel_listPrependRaw. prepend True [].", "E2006"),
      ("add : Int -> Int -> Int. add = __kernel_addInt64. add 1.5 2.5.", "E2006"),
      ("double = \\(x) -> __kernel_addInt64 x x. double True.", "E2006"),
      ("class C(a) { same : a -> a -> Bool. }. impl C(Int) { same = \\(x,y) -> True. }. { C::same. 1. }.", "E2009"),
      ("class C(a) { same : a -> a -> Bool. }. impl C(Int) { same = \\(x,y) -> True. }. { C::same. }.", "E2009")
    ]
  where
    check (source, code) = do
      result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions source
      assertSingleDiagnosticCode source code (compileErrors result)

testMethodTypeArgumentOrder :: IO ()
testMethodTypeArgumentOrder =
  mapM_
    check
    [ "C::choose",
      "if True then C::choose else C::choose",
      "\\(x, y) -> C::choose x y"
    ]
  where
    declarations = "class C(a) { choose : b -> a -> b. }. impl C(Int) { choose = \\(x, y) -> x. }. "
    check initializer = do
      let bindings = "pick = " <> initializer <> ". other = pick. "
          call = "(C::choose @Bool True 1, pick @Bool True 1, other @Bool True 1)."
      result <- runSource SourceIdentity.standaloneSourceFile noPreludeOptions disabledRuntimeHost (declarations <> bindings <> call)
      assertEqual initializer [] (runCompileErrors result)
      assertEqual initializer [] (runRuntimeErrors result)
      assertEqual initializer (Just "(True, True, True)") (runOutput result)
      rejected <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions (declarations <> bindings <> "other @Int True 1.")
      assertSingleDiagnosticCode initializer "E2006" (compileErrors rejected)

-- A universal annotation promises every a independently of the enclosing x.
-- The unsigned version may infer a shared monotype; the annotation may not.
testUniversalSignatureEscape :: IO ()
testUniversalSignatureEscape =
  mapM_
    (\source -> assertSourceSingleErrorContainsWithoutPrelude source "universal signature")
    [ "outer = \\(x) -> { f : a -> a. f = \\(v) -> if True then v else g (). g = \\() -> { f x. x. }. f. }.",
      "f = \\(x) -> { g : a -> a. g = \\(y) -> x. g. }. f True.",
      "f = \\(x) -> { g : a -> a. g = \\(y) -> { x y. y. }. g. }.",
      "f = \\(x) -> { g : a -> a. g = \\(y) -> if True then y else x. g. }."
    ]

testUniversalSignatureControl :: IO ()
testUniversalSignatureControl =
  mapM_
    assertSourceOkWithoutPrelude
    [ "f = \\(x) -> { g : a -> a. g = \\(y) -> y. (g True, g 1, x). }. f True.",
      "f : a -> a. f = \\(x) -> { g : a -> a. g = \\(y) -> y. g x. }.",
      "f = \\(x) -> { g = \\(y) -> x. g. }. f True."
    ]
