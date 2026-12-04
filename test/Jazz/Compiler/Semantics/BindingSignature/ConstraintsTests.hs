{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

module Jazz.Compiler.Semantics.BindingSignature.ConstraintsTests
  ( constraintTests,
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
import Jazz.Compiler.SourceSpan (pointSpan, qualifySourceSpan)
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    assertSingleDiagnosticCode,
    assertSingleDiagnosticContains,
    assertSingleDiagnosticPrimaryStart,
    noPreludeOptions,
  )

constraintTests :: [NamedTest]
constraintTests =
  [ ("superclass normalization preserves dictionary projections and method arguments", testSuperclassNormalization),
    ("module declarations are visible throughout the body", testModuleWideDeclarations),
    ("generic declarations reject invalid superclass, head, and primitive promises", testGenericDeclarationPromises),
    ("generic method definitions preserve independently quantified variables", testGenericMethodRigidity),
    ("generic instances check recursive element and container method calls", withSourceFixture "constraints/generic-instances.jz" assertSourceOkWithoutPrelude),
    ("constructor parameters accept List and variable application", withSourceFixture "constraints/constructor-parameters.jz" assertSourceOkWithoutPrelude),
    ("builtin and imported type heads keep their constructor kinds", testBuiltinAndImportedTypeHeads),
    ("constructor kinds reject invalid applications", testInvalidConstructorKinds),
    ("higher-kinded schemes preserve their binder kinds through aliases and imports", testStoredSchemeKinds),
    ("class prerequisites share the class parameter kind", testClassPrerequisiteKinds),
    ("class kinds are fixed before checking dependents", testClassKindBoundary),
    ("header prerequisites accept parameter syntax only", testHeaderPrerequisiteSyntax),
    ("header prerequisites retain grouped parameter syntax", testGroupedHeaderParameters),
    ("source pipeline accepts inert class and impl declarations", withSourceFixture "constraints/accepts-capability-declarations.jz" assertSourceOkWithoutPrelude),
    ("source pipeline accepts class method signature metadata", withSourceFixture "constraints/accepts-class-method-signature-metadata.jz" assertSourceOkWithoutPrelude),
    ("source pipeline accepts method-local class signature variables", withSourceFixture "constraints/accepts-method-local-class-signature-variables.jz" assertSourceOkWithoutPrelude),
    ("source pipeline accepts constrained class method signatures", withSourceFixture "constraints/accepts-constrained-class-method-signatures.jz" assertSourceOkWithoutPrelude),
    ("source pipeline rejects unknown named class method signatures", withSourceFixture "constraints/rejects-unknown-named-class-method-signatures.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "unknown named type 'Unknown'")),
    ("source pipeline rejects duplicate class method signatures", withSourceFixture "constraints/rejects-duplicate-class-method-signatures.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "duplicate value declaration 'equals'")),
    ("source pipeline analyzes impl method binding metadata", testSourceAnalyzesImplMethodBindingMetadata),
    ("source pipeline rejects variable-target impl method bindings", withSourceFixture "constraints/rejects-variable-target-impl-method-bindings.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "constructor-headed target")),
    ("source pipeline rejects variable-target empty impl declarations", withSourceFixture "constraints/rejects-variable-target-empty-impl-declarations.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "constructor-headed target")),
    ("source pipeline rejects unknown named impl targets", withSourceFixture "constraints/rejects-unknown-named-impl-targets.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "unknown named type 'Unknown'")),
    ("source pipeline rejects wrong-arity named impl targets", withSourceFixture "constraints/rejects-wrong-arity-named-impl-targets.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "kind mismatch: a complete type and a type constructor are not interchangeable")),
    ("source pipeline instantiates unconstrained variables beside numeric constraints per use", withSourceFixture "constraints/instantiates-unconstrained-numeric-binding-variables-per-use.jz" assertSourceOk),
    ("source pipeline instantiates unconstrained variables beside equality constraints per use", withSourceFixture "constraints/instantiates-unconstrained-equality-binding-variables-per-use.jz" assertSourceOk),
    ("source pipeline infers equality class constraints for ordinary binding schemes", withSourceFixture "constraints/infers-equality-class-constraints-for-ordinary-binding-schemes.jz" assertSourceOkWithoutPrelude),
    ("source pipeline rejects missing inferred equality facts at use sites", withSourceFixture "constraints/rejects-missing-inferred-equality-fact-at-use-site.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "missing impl fact 'Equatable(Bool)'")),
    ("source pipeline rejects missing inferred equality facts through operator values", withSourceFixture "constraints/rejects-missing-inferred-equality-fact-through-operator-value.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "missing impl fact 'Equatable(Bool)'")),
    ("source pipeline rejects missing inferred equality facts through sections", withSourceFixture "constraints/rejects-missing-inferred-equality-fact-through-section.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "missing impl fact 'Equatable(Bool)'")),
    ("source pipeline accepts primitive equality helpers without visible Equatable", withSourceFixture "constraints/accepts-primitive-equality-helper-without-visible-equatable.jz" assertSourceOkWithoutPrelude),
    ("source pipeline rejects ambiguous inferred equality binding use", withSourceFixture "constraints/rejects-ambiguous-inferred-equality-binding-use.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "ambiguous constraint 'Equatable")),
    ("source pipeline infers qualified method class constraints for ordinary binding schemes", withSourceFixture "constraints/infers-qualified-method-class-constraints-for-ordinary-binding-schemes.jz" assertSourceOkWithoutPrelude),
    ("source pipeline resolves inferred method facts through aliases", withSourceFixture "constraints/resolves-inferred-method-facts-through-aliases.jz" assertSourceOkWithoutPrelude),
    ("source pipeline accepts expected-result method inference", withSourceFixture "constraints/accepts-expected-result-method-inference.jz" assertSourceOkWithoutPrelude),
    ("source pipeline rejects unpreserved higher-order qualified method inference", withSourceFixture "constraints/rejects-unpreserved-higher-order-qualified-method-inference.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "ambiguous constraint")),
    ("source pipeline preserves inferred method constraints on signed bindings", withSourceFixture "constraints/preserves-inferred-method-constraints-on-signed-bindings.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "missing impl fact 'C(Int64)'")),
    ("source pipeline rejects undeclared equality constraints on signed bindings", withSourceFixture "constraints/rejects-undeclared-equality-constraints-on-signed-bindings.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "does not declare required constraint 'Equatable")),
    ("source pipeline resolves concrete inferred method obligations before dropping them", withSourceFixture "constraints/resolves-concrete-inferred-method-obligations-before-dropping-them.jz" assertSourceOkWithoutPrelude),
    ("source pipeline resolves literal-range inferred method obligations before dropping them", withSourceFixture "constraints/resolves-contextually-typed-method-obligations.jz" assertSourceOkWithoutPrelude),
    ("source pipeline rejects ambiguous dropped literal-range method obligations", withSourceFixture "constraints/does-not-guess-literal-types-from-instances.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "missing impl fact 'C(Int64)'")),
    ("source pipeline preserves literal-range deferred method constraints", withSourceFixture "constraints/preserves-contextually-typed-deferred-constraints.jz" assertSourceOkWithoutPrelude),
    ("source pipeline rejects ambiguous literal-range deferred method constraints", withSourceFixture "constraints/does-not-guess-deferred-literal-types-from-instances.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "missing impl fact 'C(Int64)'")),
    ("source pipeline keeps nested helper inferred method obligations scoped", withSourceFixture "constraints/keeps-nested-helper-inferred-method-obligations-scoped.jz" assertSourceOkWithoutPrelude),
    ("source pipeline preserves outer-scope local inferred method obligations", withSourceFixture "constraints/preserves-outer-scope-local-inferred-method-obligations.jz" assertSourceOkWithoutPrelude),
    ("source pipeline resolves concrete inferred equality obligations before dropping them", withSourceFixture "constraints/resolves-concrete-inferred-equality-obligations-before-dropping-them.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "missing impl fact 'Equatable(Bool)'")),
    ("source pipeline checks inferred method obligations on expression statements", withSourceFixture "constraints/checks-inferred-method-obligations-on-expression-statements.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "missing impl fact 'C(Int64)'")),
    ("source pipeline checks inferred equality obligations on expression statements", withSourceFixture "constraints/checks-inferred-equality-obligations-on-expression-statements.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "missing impl fact 'Equatable(Bool)'")),
    ("source pipeline rejects ambiguous inferred equality obligations on expression statements", withSourceFixture "constraints/rejects-ambiguous-inferred-equality-obligations-on-expression-statements.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "ambiguous constraint 'Equatable(")),
    ("source pipeline checks inferred method obligations on monomorphic signed bindings", withSourceFixture "constraints/checks-inferred-method-obligations-on-monomorphic-signed-bindings.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "missing impl fact 'C(Int64)'")),
    ("source pipeline rejects exact matches from non-target qualified method arguments", withSourceFixture "constraints/rejects-non-target-qualified-method-exact-match.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "ambiguous constraint")),
    ("source pipeline rejects callable equality before inferred class obligations", withSourceFixture "constraints/rejects-callable-equality-before-inferred-class-obligations.jz" (`assertSourceSingleErrorContains` "missing impl fact 'Equatable(Int64 -> Int64)'")),
    ("source pipeline rejects duplicate impl method bindings", withSourceFixture "constraints/rejects-duplicate-impl-method-bindings.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "duplicate implementation method 'equals'")),
    ("source pipeline rejects non-binding impl body items", withSourceFixture "constraints/rejects-non-binding-impl-body-item.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "expected '='")),
    ("source pipeline accepts single-target qualified method dispatch", testSourceAcceptsSingleTargetQualifiedMethodDispatch),
    ("source pipeline selects qualified method body by argument types", testSourceSelectsQualifiedMethodBodyByArgumentTypes),
    ("source pipeline uses static types for nested empty-list method selection", withSourceFixture "constraints/accepts-nested-empty-list-exact-qualified-method-selection.jz" assertSourceOkWithoutPrelude),
    ("source pipeline uses static types for constructor-wrapped nested empty-list method selection", withSourceFixture "constraints/accepts-constructor-wrapped-nested-empty-list-exact-qualified-method-selection.jz" assertSourceOkWithoutPrelude),
    ("source pipeline uses static types for opaque nested empty-list method selection", withSourceFixture "constraints/accepts-opaque-nested-empty-list-exact-qualified-method-selection.jz" assertSourceOkWithoutPrelude),
    ("source pipeline uses static types for opaque list application method selection", withSourceFixture "constraints/accepts-opaque-list-application-exact-qualified-method-selection.jz" assertSourceOkWithoutPrelude),
    ("source pipeline uses static types for block-produced nested empty-list method selection", withSourceFixture "constraints/accepts-block-produced-nested-empty-list-exact-qualified-method-selection.jz" assertSourceOkWithoutPrelude),
    ("source pipeline uses static types for control-flow nested empty-list method selection", withSourceFixture "constraints/accepts-control-flow-nested-empty-list-exact-qualified-method-selection.jz" assertSourceOkWithoutPrelude),
    ("source pipeline selects qualified Float method body by argument types", withSourceFixture "constraints/selects-qualified-float-method-body-by-argument-types.jz" assertSourceOkWithoutPrelude),
    ("source pipeline selects qualified Float16 method body by argument types", withSourceFixture "constraints/selects-qualified-float16-method-body-by-argument-types.jz" assertSourceOkWithoutPrelude),
    ("source pipeline selects qualified Float32 method body by argument types", withSourceFixture "constraints/selects-qualified-float32-method-body-by-argument-types.jz" assertSourceOkWithoutPrelude),
    ("source pipeline selects qualified Float64 method body by argument types", withSourceFixture "constraints/selects-qualified-float64-method-body-by-argument-types.jz" assertSourceOkWithoutPrelude),
    ("source pipeline selects qualified method body through prefix dollar", withSourceFixture "constraints/selects-qualified-method-body-through-prefix-dollar.jz" assertSourceOk),
    ("source pipeline accepts same-impl qualified method body references", withSourceFixture "constraints/accepts-same-impl-qualified-method-body-references.jz" assertSourceOkWithoutPrelude),
    ("source pipeline uses impl signatures while checking method bodies", withSourceFixture "constraints/uses-impl-signatures-while-checking-method-bodies.jz" assertSourceOkWithoutPrelude),
    ("source pipeline uses impl signatures to contextualize method body lambdas", withSourceFixture "constraints/uses-impl-signatures-to-contextualize-method-body-lambdas.jz" assertSourceOkWithoutPrelude),
    ("source pipeline accepts higher-order qualified method signature", withSourceFixture "constraints/accepts-higher-order-qualified-method-signature.jz" assertSourceOkWithoutPrelude),
    ("source pipeline applies substituted qualified method signature", testSourceRejectsQualifiedMethodSignatureMismatch),
    ("source pipeline rejects qualified method dispatch with no typed candidate", testSourceRejectsQualifiedMethodDispatchWithNoTypedCandidate),
    ("source pipeline rejects qualified impl method body mismatch", withSourceFixture "constraints/rejects-qualified-impl-method-body-mismatch.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "method 'Equatable::equals' declared as Int64 -> Int64 -> Bool but inferred as Int64")),
    ("forward class metadata checks implementation body types", testSourceRejectsImplMethodBeforeClassMethodMetadata),
    ("source pipeline rejects qualified dispatch without class method metadata", withSourceFixture "constraints/rejects-qualified-method-missing-class-method.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "unknown implementation method 'equals'")),
    ("source pipeline rejects qualified dispatch without impl method body", withSourceFixture "constraints/rejects-qualified-method-missing-impl-body.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "missing impl method body 'Equatable::equals'")),
    ("source pipeline rejects deferred qualified method requirement without impl method body", withSourceFixture "constraints/rejects-deferred-qualified-method-requirement-missing-impl-body.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "missing impl fact 'Equatable(Int64)'")),
    ("source pipeline rejects ambiguous qualified method bodies", withSourceFixture "constraints/rejects-ambiguous-qualified-method-bodies.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "ambiguous constraint 'Classify(")),
    ("source pipeline rejects duplicate class declarations", withSourceFixture "constraints/rejects-duplicate-class-declarations.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "E1004")),
    ("source pipeline rejects duplicate concrete impl declarations", testSourceRejectsDuplicateConcreteImplDeclarations),
    ("source pipeline rejects duplicate ADT impl declarations", testSourceRejectsDuplicateAdtImplDeclarations),
    ("compiler exposes imported qualified method bodies", testCompilerExposesImportedQualifiedMethodBodies),
    ("source pipeline accepts simple function signature", withSourceFixture "constraints/accepts-simple-function-signature.jz" assertSourceOk),
    ("source pipeline rejects concrete constrained signature without impl fact", withSourceFixture "constraints/rejects-concrete-constrained-signature-without-impl-fact.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "missing impl fact 'Equatable(Int64)'")),
    ("source pipeline rejects unknown constrained signature constraint", withSourceFixture "constraints/rejects-unknown-constrained-signature-constraint.jz" (`assertSourceSingleErrorContains` "E2009")),
    ( "source pipeline rejects multiple constraint targets as syntax",
      withSourceFixture "constraints/rejects-wrong-arity-constrained-signature-constraint.jz" $ \source -> do
        result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions source
        assertSingleDiagnosticCode "constraint target count" "E0001" (compileErrors result)
    ),
    ("duplicate constraints normalize after validation", testDuplicateConstraints),
    ("source pipeline instantiates equality constrained signatures per use", withSourceFixture "constraints/instantiates-equality-constrained-signature-per-use.jz" assertSourceOkWithoutPrelude),
    ("source pipeline accepts unconstrained variables beside explicit constraints", withSourceFixture "constraints/accepts-unconstrained-variables-beside-explicit-constraints.jz" assertSourceOk),
    ("source pipeline rejects concrete kernels in generic class signatures", withSourceFixture "constraints/rejects-concrete-kernels-in-generic-class-signatures.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "universal signature")),
    ("source pipeline rejects concrete kernels in universal signatures", withSourceFixture "constraints/rejects-concrete-kernels-in-universal-signatures.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "universal signature")),
    ("source pipeline rejects undeclared class constraints on signed bindings", withSourceFixture "constraints/rejects-undeclared-class-constraints-on-signed-bindings.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "does not declare required constraint 'Show")),
    ("source pipeline preserves explicit constraints when primitive RHS has no quantified variables", withSourceFixture "constraints/preserves-explicit-constraints-when-primitive-rhs-has-no-quantified-variables.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "missing impl fact 'Num(Int64)'")),
    ("source pipeline preserves explicit Equatable impl checks for structural constraints", withSourceFixture "constraints/preserves-explicit-eq-impl-checks-for-structural-constraints.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "missing impl fact 'Equatable([Int64])'")),
    ("source pipeline resolves deferred constraints in impl method bodies", withSourceFixture "constraints/resolves-deferred-constraints-in-impl-method-bodies.jz" (`assertSourceSingleErrorContainsWithoutPrelude` "missing impl fact 'Equatable(Bool)'")),
    ("source pipeline discards failed application argument constraints", testSourceDiscardsFailedApplicationArgumentConstraints),
    ("source pipeline discards failed application function constraints", testSourceDiscardsFailedApplicationFunctionConstraints),
    ("source pipeline accepts explicit constraint-only type parameters", withSourceFixture "constraints/accepts-constraint-only-type-parameter.jz" assertSourceOkWithoutPrelude)
  ]

testBuiltinAndImportedTypeHeads :: IO ()
testBuiltinAndImportedTypeHeads =
  mapM_ check ["List", "L::Sequence"]
  where
    check headType = do
      let value = if headType == "List" then "[1]" else "L::Wrap 1"
      result <-
        compileModuleSources
          [ ("src/Lib.jz", "module Lib { data Sequence a = Wrap a. }"),
            ( "src/App.jz",
              "module App { import Lib. import Lib as L. "
                <> "class C(f) { measure : f(a) -> Int. }. "
                <> "impl C("
                <> headType
                <> ") { measure = \\(x) -> 42. }. "
                <> "sample : "
                <> headType
                <> "(Int). sample = "
                <> value
                <> ". "
                <> "C::measure sample. }"
            )
          ]
      assertEqual "bare and applied type heads select the same constructor" [] (compileErrors result)

testInvalidConstructorKinds :: IO ()
testInvalidConstructorKinds =
  mapM_
    (`assertSourceSingleErrorContainsWithoutPrelude` "kind mismatch")
    [ "data Wrapped f a = Wrapped f(a). bad : Wrapped(Int, Int). bad = 1.",
      "data Wrapped f a = Wrapped f(a). Wrapped @Int [1].",
      "bad : Int(Bool). bad = 1.",
      "data Infinite f = Infinite f(f).",
      "data Inconsistent f = Inconsistent f(Int) f(Int, Int).",
      "data Phantom f = Phantom. bad : Phantom(List). bad = Phantom."
    ]

testStoredSchemeKinds :: IO ()
testStoredSchemeKinds = do
  result <-
    compileModuleSources
      [ ( "src/Lib.jz",
          """
          module Lib {
            class C(f) { keep : f(a) -> f(a). }.
            impl C(List) { keep = \\(x) -> x. }.
            identity : f(a) -> f(a).
            identity = \\(x) -> x.
            copy = identity.
            method = C::keep.
          }
          """
        ),
        ( "src/App.jz",
          """
          module App {
            import Lib.
            importedCopy = copy.
            importedMethod = method.
            (importedCopy @List [True], importedMethod @List [1]).
          }
          """
        )
      ]
  assertEqual "ordinary and method aliases retain checked higher kinds across imports" [] (compileErrors result)

testClassPrerequisiteKinds :: IO ()
testClassPrerequisiteKinds = do
  mapM_
    (`assertSourceSingleErrorContainsWithoutPrelude` "kind mismatch")
    [ "class C(f) { pick : @{C(Int)}: f(a) -> Int. }.",
      "class C(f) { pick : @{C(f(Int))}: f(a) -> Int. }.",
      "class C(f) { pick : @{C(List)}: f -> Int. }."
    ]
  assertSourceOkWithoutPrelude
    """
    class C(f) { pick : @{C(List)}: Int. }.
    impl C(List) { pick = 7. }.
    pick @List.
    """

testClassKindBoundary :: IO ()
testClassKindBoundary = do
  let marker = "class Marker(f) {}. "
      dependents =
        [ "class Uses(f) { use : @{Marker(f)}: f(a) -> Bool. }.",
          "class @{Marker(f)}: Uses(f) { use : f(a) -> Bool. }."
        ]
  mapM_
    (`assertSourceSingleErrorContainsWithoutPrelude` "kind mismatch")
    [source | dependent <- dependents, source <- [marker <> dependent, dependent <> marker]]
  assertSourceOkWithoutPrelude
    """
    class C(f) { c : @{D(f)}: f(a) -> f(a). }.
    class D(f) { d : @{C(f)}: Bool. }.
    """

testSourceAnalyzesImplMethodBindingMetadata :: IO ()
testSourceAnalyzesImplMethodBindingMetadata = do
  assertSourceOkWithoutPrelude
    """
    class Equatable(a) {
    equals : a -> a -> Bool.
    }.
    impl Equatable(Int) {
    equals = __kernel_equalsInt64.
    }.
    x : Int.
    x = 1.
    x.
    """
  assertSourceSingleErrorContainsWithoutPrelude
    """
    class Equatable(a) {
    equals : a -> a -> Bool.
    }.
    impl Equatable(Int) {
    equals = missingImplRuntime.
    }.
    x : Int.
    x = 1.
    x.
    """
    "unbound variable 'missingImplRuntime'"

testSourceAcceptsSingleTargetQualifiedMethodDispatch :: IO ()
testSourceAcceptsSingleTargetQualifiedMethodDispatch =
  assertSourceOkWithoutPrelude
    ( qualifiedEqSource
        <> """
           result : Bool.
           result = Equatable::equals 1 1.
           result.
           """
    )

testSourceSelectsQualifiedMethodBodyByArgumentTypes :: IO ()
testSourceSelectsQualifiedMethodBodyByArgumentTypes =
  assertSourceOkWithoutPrelude
    ( qualifiedEqSource
        <> """
           impl Equatable(Bool) {
           equals = __kernel_equalsBool.
           }.
           result : Bool.
           result = Equatable::equals True False.
           result.
           """
    )

testSourceRejectsQualifiedMethodSignatureMismatch :: IO ()
testSourceRejectsQualifiedMethodSignatureMismatch =
  assertSourceSingleErrorContainsWithoutPrelude
    ( qualifiedEqSource
        <> """
           result = Equatable::equals 1 True.
           result.
           """
    )
    "cannot apply function of type Int64 -> Bool to argument of type Bool"

testSourceRejectsQualifiedMethodDispatchWithNoTypedCandidate :: IO ()
testSourceRejectsQualifiedMethodDispatchWithNoTypedCandidate =
  assertSourceSingleErrorContainsWithoutPrelude
    ( qualifiedEqSource
        <> """
           impl Equatable(Bool) {
           equals = __kernel_equalsBool.
           }.
           result = Equatable::equals 1 False.
           result.
           """
    )
    "cannot apply function of type Int64 -> Bool to argument of type Bool"

testSourceRejectsImplMethodBeforeClassMethodMetadata :: IO ()
testSourceRejectsImplMethodBeforeClassMethodMetadata = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      """
      impl Equatable(Int) {
      equals = 1.
      }.
      class Equatable(a) {
      equals : a -> a -> Bool.
      }.
      """
  assertSingleDiagnosticContains
    "impl-before-class method metadata"
    "declared as Int64 -> Int64 -> Bool but inferred as Int64"
    (compileErrors result)
  assertSingleDiagnosticPrimaryStart
    "impl-before-class method metadata span"
    ((qualifySourceSpan "<standalone>" (pointSpan 2 10)))
    (compileErrors result)

testSourceRejectsDuplicateConcreteImplDeclarations :: IO ()
testSourceRejectsDuplicateConcreteImplDeclarations = do
  assertSourceSingleErrorContainsWithoutPrelude
    """
    class Equatable(a) { }.
    impl Equatable(Int) { }.
    impl Equatable(Int) { }.
    x = 1.
    """
    "E2009"
  assertSourceSingleErrorContainsWithoutPrelude
    """
    class Equatable(a) { }.
    impl Equatable(Float) { }.
    impl Equatable(Float) { }.
    x = 1.
    """
    "E2009"
  assertSourceSingleErrorContainsWithoutPrelude
    """
    class Equatable(a) { }.
    impl Equatable(Float64) { }.
    impl Equatable(Float64) { }.
    x = 1.
    """
    "E2009"

testSourceRejectsDuplicateAdtImplDeclarations :: IO ()
testSourceRejectsDuplicateAdtImplDeclarations = do
  assertSourceSingleErrorContainsWithoutPrelude
    """
    data Color = Red.
    class Equatable(a) { }.
    impl Equatable(Color) { }.
    impl Equatable(Color) { }.
    x = 1.
    """
    "E2009"
  assertSourceSingleErrorContainsWithoutPrelude
    """
    data Box a = Box a.
    class Equatable(a) { }.
    impl Equatable(Box(Int)) { }.
    impl Equatable(Box(Int)) { }.
    x = 1.
    """
    "E2009"

testCompilerExposesImportedQualifiedMethodBodies :: IO ()
testCompilerExposesImportedQualifiedMethodBodies = do
  result <-
    compileModuleSources
      [ ("src/Lib.jz", "module Lib { class RemoteEq(a) { equals : a -> a -> Bool. }. impl RemoteEq(Int) { equals = __kernel_equalsInt64. }. }"),
        ("src/App.jz", "module App { import Lib. RemoteEq::equals 1 1. }")
      ]
  assertEqual "imported qualified method compile errors" [] (compileErrors result)

testDuplicateConstraints :: IO ()
testDuplicateConstraints = do
  mapM_
    assertSourceOkWithoutPrelude
    [ "class C(a) {}. f : @{C(a), C(a)}: a -> a. f = \\(x) -> x.",
      "class C(a) {}. class D(a) { f : @{C(a), C(a)}: a -> a. }.",
      "class C(a) {}. impl C(Int) {}. f : @{C(a), C(a)}: a -> a. f = \\(x) -> x. f 1."
    ]
  assertSourceSingleErrorContainsWithoutPrelude
    "f : @{Missing(a), Missing(a)}: a -> a. f = \\(x) -> x."
    "missing class declaration"

testSourceDiscardsFailedApplicationArgumentConstraints :: IO ()
testSourceDiscardsFailedApplicationArgumentConstraints = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      """
      class Need(a) { need : a -> a. }.
      bad = 1 (\\(x) -> Need::need x).
      """
  assertSingleDiagnosticCode
    "failed application only reports E2006"
    "E2006"
    (compileErrors result)

testSourceDiscardsFailedApplicationFunctionConstraints :: IO ()
testSourceDiscardsFailedApplicationFunctionConstraints = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      """
      class Need(a) { need : a -> a. }.
      bad = (\\(x) -> Need::need x) (1 True).
      """
  assertSingleDiagnosticCode
    "failed function operand only reports E2006"
    "E2006"
    (compileErrors result)

testGenericMethodRigidity :: IO ()
testGenericMethodRigidity = do
  assertSourceSingleErrorContainsWithoutPrelude
    """
    class Transforming(f) { transform : (a -> b) -> f(a) -> f(b). }.
    impl Transforming(List) { transform = \\(change, xs) -> xs. }.
    """
    "method"
  assertSourceSingleErrorContainsWithoutPrelude
    """
    class Keeping(t) { keep : t -> t. }.
    impl Keeping([a]) { keep = \\(xs) -> [True]. }.
    """
    "method"

testHeaderPrerequisiteSyntax :: IO ()
testHeaderPrerequisiteSyntax =
  mapM_
    check
    [ "class C(a) {}. class @{C([a])}: D(a) {}.",
      "class C(a) {}. impl @{C([a])}: C([a]) {}."
    ]
  where
    check source = do
      result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions source
      assertSingleDiagnosticCode "header prerequisite syntax" "E0001" (compileErrors result)

testGroupedHeaderParameters :: IO ()
testGroupedHeaderParameters =
  assertSourceOkWithoutPrelude
    """
    class C(a) {}.
    class @{C(((a)))}: D(a) {}.
    impl C(Bool) {}.
    impl @{C((a))}: C([a]) {}.
    True.
    """

testGenericDeclarationPromises :: IO ()
testGenericDeclarationPromises = do
  assertSourceSingleErrorContainsWithoutPrelude
    """
    class Parent(a) { parent : a -> Bool. }.
    class @{Parent(a)}: Child(a) { child : a -> Bool. }.
    impl Child(Int) { child = \\(x) -> True. }.
    """
    "missing impl fact 'Parent(Int64)'"
  assertSourceSingleErrorContainsWithoutPrelude
    """
    class @{Loop(a)}: Loop(a) { loop : a -> Bool. }.
    """
    "cyclic superclass"
  assertSourceSingleErrorContainsWithoutPrelude
    """
    class Keeping(a) { keep : a -> a. keep = \\(x) -> True. }.
    """
    "method"
  assertSourceSingleErrorContainsWithoutPrelude
    """
    data Box a = Box a.
    class Adding(a) { add : a -> a. }.
    impl Adding(Box(a)) { add = \\(Box x) -> Box (__kernel_addInt64 x x). }.
    """
    "universal signature"
  assertSourceSingleErrorContainsWithoutPrelude
    """
    class Testing(a) { test : a -> Bool. test = \\(x) -> __kernel_equalsInt64 x x. }.
    """
    "universal signature"

testModuleWideDeclarations :: IO ()
testModuleWideDeclarations = do
  mapM_
    assertSourceOkWithoutPrelude
    [ "f : Box -> Box. f = \\(x) -> x. box = Box 1. data Box = Box Int. f box.",
      "f : @{C(a)}: a -> a. f = \\(x) -> c x. impl C(Int) { c = \\(x) -> x. }. class C(a) { c : a -> a. }. f 1.",
      "class @{Parent(a)}: Child(a) {}. impl Child(Int) {}. class Parent(a) {}. impl Parent(Int) {}.",
      "class C(f) { c : @{D(f)}: f(a) -> f(a). }. class D(f) { d : f(a) -> f(a). }.",
      "class C(a) { c : @{D(a)}: a -> a. }. class D(a) { d : @{C(a)}: a -> a. }."
    ]
  assertSourceSingleErrorContainsWithoutPrelude
    "class @{D(a)}: C(a) {}. class @{C(a)}: D(a) {}."
    "cyclic superclass"

testSuperclassNormalization :: IO ()
testSuperclassNormalization =
  mapM_
    check
    [ """
      class Parent(a) { parent : a -> Bool. }.
      class @{Parent(a)}: Child(a) { child : a -> Bool. }.
      impl Parent(Int) { parent = \\(x) -> True. }.
      impl Child(Int) { child = \\(x) -> Parent::parent x. }.
      f : @{Parent(a), Child(a), Parent(a)}: a -> Bool.
      f = \\(x) -> Parent::parent x.
      g = \\(x) -> if Child::child x then Parent::parent x else False.
      alias = f.
      data Box a = Box a.
      class Check(t) { check : t -> Bool. }.
      impl @{Parent(a), Child(a)}: Check(Box(a)) { check = \\(Box x) -> Parent::parent x. }.
      if f 1 then if g 1 then if alias 1 then Check::check (Box 1) else False else False else False.
      """,
      """
      class Base(a) { base : @{Derived(a)}: a -> Bool. }.
      class @{Base(a)}: Derived(a) { derived : a -> Bool. }.
      impl Base(Int) { base = \\(x) -> True. }.
      impl Derived(Int) { derived = \\(x) -> True. }.
      Base::base 1.
      """
    ]
  where
    check source = do
      result <- runSource SourceIdentity.standaloneSourceFile noPreludeOptions disabledRuntimeHost source
      assertEqual "normalized constraint source errors" [] (runCompileErrors result)
      assertEqual "normalized dictionary runtime errors" [] (runRuntimeErrors result)
      assertEqual "normalized dictionary result" (Just "True") (runOutput result)
