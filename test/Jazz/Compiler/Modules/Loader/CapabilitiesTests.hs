{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Modules.Loader.CapabilitiesTests
  ( capabilitiesTests,
  )
where

import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Driver
  ( compileErrors,
    compileModuleGraph,
    compileWarnings,
    defaultCompilerOptions,
    runCompileErrors,
    runModuleGraph,
    runOutput,
    runRuntimeErrors,
  )
import Jazz.Compiler.Modules.Loader.Shared
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.SourceRead (SourceRead (..))
import Jazz.TestHarness
  ( NamedTest,
    assertContains,
    assertEqual,
    failTest,
    noPreludeOptions,
    testModulePath,
  )

capabilitiesTests :: [NamedTest]
capabilitiesTests =
  [ ("generic instance overlap is rejected independently of import order", testGenericInstanceOverlap),
    ("empty and aliased imports transport generic instances and lexical defaults", testGenericInstanceImports),
    ("compile module graph default helper exposes bundled capability facts in modules", testCompileModuleGraphDefaultExposesBundledCapabilityFactsInModules),
    ("compile module graph hides capability facts excluded by explicit import list", testCompileModuleGraphExplicitImportListHidesCapabilityFacts),
    ("compile module graph keeps alias-qualified ADT equality distinct from local ADT", testCompileModuleGraphKeepsAliasQualifiedAdtEqualityDistinct),
    ("compile module graph resolves alias-qualified impl method references", testCompileModuleGraphResolvesAliasQualifiedImplMethodReferences),
    ("compile module graph rewrites hidden impl method references", testCompileModuleGraphRewritesHiddenImplMethodReferences),
    ("compile module graph keeps module ADT impl facts distinct", testCompileModuleGraphKeepsModuleAdtImplFactsDistinct),
    ("compile module graph preserves constrained schemes through export bridges", testCompileModuleGraphPreservesConstrainedSchemesThroughExportBridges),
    ("run module graph retains local capabilities needed by inferred equality export", testRunModuleGraphRetainsLocalCapabilitiesNeededByInferredEqualityExport),
    ("run module graph uses explicit list equality through hidden inferred equality export", testRunModuleGraphUsesExplicitEqualityThroughHiddenInferredEqualityExport),
    ("run module graph keeps inferred equality export facts scoped to hidden capability", testRunModuleGraphKeepsInferredEqualityExportFactsScopedToHiddenCapability),
    ("run module graph keeps helper-only inferred equality hidden despite direct sibling import", testRunModuleGraphKeepsHelperOnlyInferredEqualityHiddenDespiteDirectSiblingImport),
    ("compile module graph keeps inferred equality export facts scoped to hidden capability", testCompileModuleGraphKeepsInferredEqualityExportFactsScopedToHiddenCapability),
    ("run module graph retains imported capability facts referenced by inferred export", testCompileModuleGraphRetainsImportedCapabilityFactsReferencedByInferredExport),
    ("run module graph keeps imported-class impl visible when helper is selected", testRunModuleGraphKeepsImportedClassImplVisibleWhenHelperIsSelected),
    ("compile module graph keeps sibling capability facts isolated", testCompileModuleGraphKeepsSiblingCapabilityFactsIsolated),
    ("compile module graph exposes capability facts through visible imports", testCompileModuleGraphExposesCapabilityFactsThroughVisibleImports),
    ("run module graph allows bundled class-qualified method lookup", testRunModuleGraphAllowsBundledClassQualifiedMethodLookup),
    ("run module graph keeps Char and Text primitive impl targets unqualified", testRunModuleGraphKeepsCharAndTextPrimitiveImplTargetsUnqualified),
    ("run module graph allows imported class-qualified method lookup", testRunModuleGraphAllowsImportedClassQualifiedMethodLookup),
    ("compile module graph rejects alias-only imported class-qualified method lookup", testCompileModuleGraphRejectsAliasOnlyImportedClassQualifiedMethodLookup),
    ("run module graph allows imported pre-module class-qualified method lookup", testRunModuleGraphAllowsImportedPreModuleClassQualifiedMethodLookup),
    ("run module graph keeps hidden impls out of runtime dispatch", testRunModuleGraphKeepsHiddenImplsOutOfRuntimeDispatch),
    ("run module graph retains local capabilities needed by exported bindings", testRunModuleGraphRetainsLocalCapabilitiesNeededByExportedBindings),
    ("run module graph retains local capabilities needed by imported capability bodies", testRunModuleGraphRetainsLocalCapabilitiesNeededByImportedCapabilityBodies),
    ("run module graph namespaces capabilities needed by directly imported capability bodies", testRunModuleGraphNamespacesCapabilitiesNeededByDirectlyImportedCapabilityBodies),
    ("run module graph retains value dependencies needed by imported capability bodies", testRunModuleGraphRetainsValueDependenciesNeededByImportedCapabilityBodies),
    ("run module graph keeps analyzed runtime facts module scoped", testRunModuleGraphKeepsInferredRuntimeFactsModuleScoped),
    ("run module graph keeps nested analyzed runtime facts module scoped", testRunModuleGraphKeepsNestedInferredRuntimeFactsModuleScoped),
    ("run module graph keeps pre-module analyzed runtime facts module scoped", testRunModuleGraphKeepsPreModuleInferredRuntimeFactsModuleScoped),
    ("run module graph rebases explicit generic ADT application hints", testRunModuleGraphRebasesExplicitGenericAdtApplicationHints),
    ("run module graph rebases fallback explicit generic ADT hints", testRunModuleGraphRebasesFallbackExplicitGenericAdtHints),
    ("run module graph rebases class method argument signatures", testRunModuleGraphRebasesClassMethodArgumentSignatures),
    ("run module graph retains local capabilities needed by imported signatures", testRunModuleGraphRetainsLocalCapabilitiesNeededByImportedSignatures),
    ("run module graph namespaces hidden retained local capabilities", testRunModuleGraphNamespacesHiddenRetainedLocalCapabilities),
    ("run module graph namespaces alias-retained local capabilities", testRunModuleGraphNamespacesAliasRetainedLocalCapabilities),
    ("run module graph rewrites hidden capability references despite value shadowing", testRunModuleGraphRewritesHiddenCapabilityReferencesDespiteValueShadowing),
    ("run module graph exposes data referenced by imported class methods", testRunModuleGraphExposesDataReferencedByImportedClassMethods),
    ("run module graph preserves imported generic constructor payload dispatch", testRunModuleGraphPreservesImportedGenericConstructorPayloadDispatch),
    ("run module graph keeps imported ADT names in type positions", testRunModuleGraphKeepsImportedAdtNamesInTypePositions),
    ("run module graph rebases dependency class method result hints", testRunModuleGraphRebasesDependencyClassMethodResultHints),
    ("run module graph rebases imported class method result hints from the class origin", testRunModuleGraphRebasesImportedClassMethodResultHintsFromClassOrigin),
    ("run module graph rebases punctuated concrete impl facts", testRunModuleGraphRebasesPunctuatedConcreteImplFacts),
    ("compile module graph rejects classes that collide with the ambient prelude", testCompileModuleGraphRejectsAmbientClassCollision),
    ("compile module graph rejects classes that collide with visible imported classes", testCompileModuleGraphRejectsImportedClassCollision),
    ("compile module graph does not re-export imported classes", testCompileModuleGraphDoesNotReexportImportedClasses),
    ("run module graph publishes explicitly exported class", testRunModuleGraphPublishesExplicitlyExportedClass),
    ("compile module graph rejects private explicit class import", testCompileModuleGraphRejectsPrivateExplicitClassImport),
    ("compile module graph allows local class matching private dependency class", testCompileModuleGraphAllowsLocalClassMatchingPrivateDependencyClass)
  ]

testRunModuleGraphRebasesPunctuatedConcreteImplFacts :: IO ()
testRunModuleGraphRebasesPunctuatedConcreteImplFacts = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "Tagged'") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Marked (Tagged', markedIdentity).
            markedIdentity Tagged'.
            }
            """
          ),
          ( "src/Lib/Marked.jz",
            """
            module Lib::Marked {
            data Tagged' = Tagged'.
            class Marked!(a) { }.
            impl Marked!(Tagged') { }.
            markedIdentity : @{Marked!(a)}: a -> a.
            markedIdentity = \\(candidate) -> candidate.
            }
            """
          )
        ]

testCompileModuleGraphDefaultExposesBundledCapabilityFactsInModules :: IO ()
testCompileModuleGraphDefaultExposesBundledCapabilityFactsInModules = do
  result <- compileModuleSources defaultCompilerOptions sourceMap
  assertEqual "warnings" [] (compileWarnings result)
  assertEqual "compile errors" [] (compileErrors result)
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            x : @{Equatable(Int)}: Int.
            x = 1.
            }
            """
          )
        ]

testCompileModuleGraphExplicitImportListHidesCapabilityFacts :: IO ()
testCompileModuleGraphExplicitImportListHidesCapabilityFacts = do
  result <- compileModuleSources defaultCompilerOptions sourceMap
  case compileErrors result of
    [err] ->
      assertContains
        "explicit import capability fact isolation"
        "import symbol 'Hidden' is not visible"
        (renderDiagnostic err)
    errors ->
      failTest
        ( "expected exactly one hidden capability fact error, got "
            <> Text.pack (show (map renderDiagnostic errors))
        )
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Facts (facts).
            use : @{Hidden(Int)}: Int.
            use = 1.
            }
            """
          ),
          ( "src/Lib/Facts.jz",
            """
            module Lib::Facts {
            facts = 0.
            class Hidden(a) { }.
            impl Hidden(Int) { }.
            }
            """
          )
        ]

testCompileModuleGraphKeepsAliasQualifiedAdtEqualityDistinct :: IO ()
testCompileModuleGraphKeepsAliasQualifiedAdtEqualityDistinct = do
  result <- compileModuleSources noPreludeOptions sourceMap
  case compileErrors result of
    [err] ->
      assertContains
        "alias-qualified ADT equality mismatch"
        "E2006"
        (renderDiagnostic err)
    _ -> failTest "expected exactly one alias-qualified ADT equality mismatch"
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Box as L.
            data Box a = Box a.
            left = L::Box 1.
            right = Box 1.
            equals : L::Box(Int) -> L::Box(Int) -> Bool.
            equals = \\(left, right) -> True.
            same = left == right.
            }
            """
          ),
          ("src/Lib/Box.jz", "module Lib::Box {\ndata Box a = Box a.\n}")
        ]

testCompileModuleGraphResolvesAliasQualifiedImplMethodReferences :: IO ()
testCompileModuleGraphResolvesAliasQualifiedImplMethodReferences = do
  result <- compileModuleSources defaultCompilerOptions sourceMap
  assertEqual "compile errors" [] (compileErrors result)
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Math as Math.
            class Sample(a) {
            method : Int.
            }.
            impl Sample(Int) {
            method = Math::one.
            }.
            x = 1.
            }
            """
          ),
          ("src/Lib/Math.jz", "module Lib::Math {\none = 1.\n}")
        ]

testCompileModuleGraphRewritesHiddenImplMethodReferences :: IO ()
testCompileModuleGraphRewritesHiddenImplMethodReferences = do
  result <- compileModuleSources defaultCompilerOptions sourceMap
  assertEqual "compile errors" [] (compileErrors result)
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Thing as Thing.
            x = 0.
            }
            """
          ),
          ( "src/Lib/Thing.jz",
            """
            module Lib::Thing {
            helper = 1.
            class Sample(a) {
            method : Int.
            }.
            impl Sample(Int) {
            method = helper.
            }.
            }
            """
          )
        ]

testCompileModuleGraphKeepsModuleAdtImplFactsDistinct :: IO ()
testCompileModuleGraphKeepsModuleAdtImplFactsDistinct = do
  result <- compileModuleSources noPreludeOptions sourceMap
  case compileErrors result of
    [err] ->
      assertContains
        "module ADT impl fact isolation"
        "missing impl fact 'Equatable(Box(Int64))'"
        (renderDiagnostic err)
    errors ->
      failTest
        ( "expected exactly one missing local ADT impl fact, got "
            <> Text.pack (show (map renderDiagnostic errors))
        )
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Box (Box).
            data Box a = Box a.
            class Equatable(a) { }.
            use : @{Equatable(Box(Int))}: Int.
            use = 1.
            }
            """
          ),
          ( "src/Lib/Box.jz",
            """
            module Lib::Box {
            data Box a = Box a.
            class Equatable(a) { }.
            impl Equatable(Box(Int)) { }.
            }
            """
          )
        ]

testCompileModuleGraphPreservesConstrainedSchemesThroughExportBridges :: IO ()
testCompileModuleGraphPreservesConstrainedSchemesThroughExportBridges = do
  result <- compileModuleSources noPreludeOptions sourceMap
  assertEqual "compile errors" [] (compileErrors result)
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Poly.
            intValue : Int.
            intValue = id 1.
            boolValue : Bool.
            boolValue = id True.
            boolValue.
            }
            """
          ),
          ( "src/Lib/Poly.jz",
            """
            module Lib::Poly {
            class Equatable(a) { }.
            impl Equatable(Int) { }.
            impl Equatable(Bool) { }.
            id : @{Equatable(a)}: a -> a.
            id = \\(x) -> x.
            }
            """
          )
        ]

testRunModuleGraphRetainsLocalCapabilitiesNeededByInferredEqualityExport :: IO ()
testRunModuleGraphRetainsLocalCapabilitiesNeededByInferredEqualityExport = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "True") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Poly (same).
            result = same 1.
            result.
            }
            """
          ),
          ( "src/Lib/Poly.jz",
            """
            module Lib::Poly {
            class Equatable(a) { equals : a -> a -> Bool. }.
            impl Equatable(Int) { equals = __kernel_equalsInt64. }.
            same = \\(x) -> x == x.
            }
            """
          )
        ]

testRunModuleGraphUsesExplicitEqualityThroughHiddenInferredEqualityExport :: IO ()
testRunModuleGraphUsesExplicitEqualityThroughHiddenInferredEqualityExport = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "True") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Poly (same).
            result = same [1].
            result.
            }
            """
          ),
          ( "src/Lib/Poly.jz",
            """
            module Lib::Poly {
            class Equatable(a) { equals : a -> a -> Bool. }.
            impl Equatable([Int]) {
              equals = \\(left, right) -> case (left, right) of {
                | ([], []) -> True.
                | ([x | xs], [y | ys]) -> if __kernel_equalsInt64 x y then equals xs ys else False.
                | _ -> False.
              }.
            }.
            same = \\(xs) -> xs == xs.
            }
            """
          )
        ]

testRunModuleGraphKeepsInferredEqualityExportFactsScopedToHiddenCapability :: IO ()
testRunModuleGraphKeepsInferredEqualityExportFactsScopedToHiddenCapability =
  mapM_
    assertHiddenEqualityScope
    [ ( "direct equality",
        "result = same True.",
        "same = \\(x) -> x == x."
      ),
      ( "operator equality",
        "result = same True False.",
        "same = (==)."
      ),
      ( "section equality",
        "result = same True False.",
        "same = \\(right) -> (== right)."
      )
    ]
  where
    assertHiddenEqualityScope (label, appUse, sameDefinition) = do
      result <-
        runModuleGraph
          noPreludeOptions
          disabledRuntimeHost
          resolverConfig
          (testModulePath "App::Main")
          (lookupSource sameDefinition appUse)
      case runCompileErrors result of
        [err] -> do
          assertContains
            (label <> " hidden Equatable impl error")
            "missing impl fact"
            (renderDiagnostic err)
          assertContains
            (label <> " hidden Equatable fact name")
            "Lib::Poly::Equatable(Bool)"
            (renderDiagnostic err)
        _ -> failTest (label <> ": expected exactly one hidden Equatable compile error")

    lookupSource sameDefinition appUse path =
      pure (maybe SourceMissing SourceLoaded $ Map.lookup path (sourceMap sameDefinition appUse))

    sourceMap sameDefinition appUse =
      -- Explicit fragments are intentional: these programs embed test-specific declarations.
      Map.fromList
        [ ( "src/App/Main.jz",
            "module App::Main {\nimport Lib::Poly (same).\nclass Equatable(a) { equals : a -> a -> Bool. }.\nimpl Equatable(Bool) { equals = __kernel_equalsBool. }.\n" <> appUse <> "\n}"
          ),
          ( "src/Lib/Poly.jz",
            "module Lib::Poly {\nclass Equatable(a) { equals : a -> a -> Bool. }.\nimpl Equatable(Int) { equals = __kernel_equalsInt64. }.\n" <> sameDefinition <> "\n}"
          )
        ]

testRunModuleGraphKeepsHelperOnlyInferredEqualityHiddenDespiteDirectSiblingImport :: IO ()
testRunModuleGraphKeepsHelperOnlyInferredEqualityHiddenDespiteDirectSiblingImport = do
  result <- runModuleSources noPreludeOptions sourceMap
  case runCompileErrors result of
    [err] -> do
      assertContains
        "helper-only import hidden Equatable impl error"
        "missing impl fact"
        (renderDiagnostic err)
      assertContains
        "helper-only import hidden Equatable fact name"
        "Lib::Poly::Equatable(Bool)"
        (renderDiagnostic err)
    errors ->
      failTest
        ( "expected exactly one hidden Equatable compile error, got "
            <> Text.pack (show (map renderDiagnostic errors))
        )
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import App::Direct.
            import App::HelperOnly.
            result = helperResult.
            result.
            }
            """
          ),
          ( "src/App/Direct.jz",
            """
            module App::Direct {
            import Lib::Poly (Equatable).
            direct = 0.
            }
            """
          ),
          ( "src/App/HelperOnly.jz",
            """
            module App::HelperOnly {
            import Lib::Poly (same).
            class Equatable(a) { equals : a -> a -> Bool. }.
            impl Equatable(Bool) { equals = __kernel_equalsBool. }.
            helperResult = same True.
            }
            """
          ),
          ( "src/Lib/Poly.jz",
            """
            module Lib::Poly {
            class Equatable(a) { equals : a -> a -> Bool. }.
            impl Equatable(Int) { equals = __kernel_equalsInt64. }.
            same = \\(x) -> x == x.
            }
            """
          )
        ]

testCompileModuleGraphKeepsInferredEqualityExportFactsScopedToHiddenCapability :: IO ()
testCompileModuleGraphKeepsInferredEqualityExportFactsScopedToHiddenCapability = do
  result <- compileModuleSources noPreludeOptions sourceMap
  case compileErrors result of
    [err] -> do
      assertContains
        "compile hidden Equatable impl error"
        "missing impl fact"
        (renderDiagnostic err)
      assertContains
        "compile hidden Equatable fact name"
        "Lib::Poly::Equatable(Bool)"
        (renderDiagnostic err)
    _ -> failTest "expected exactly one compile-time hidden Equatable error"
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Poly (same).
            class Equatable(a) { equals : a -> a -> Bool. }.
            impl Equatable(Bool) { equals = __kernel_equalsBool. }.
            result = same True.
            }
            """
          ),
          ( "src/Lib/Poly.jz",
            """
            module Lib::Poly {
            class Equatable(a) { equals : a -> a -> Bool. }.
            impl Equatable(Int) { equals = __kernel_equalsInt64. }.
            same = \\(x) -> x == x.
            }
            """
          )
        ]

testCompileModuleGraphRetainsImportedCapabilityFactsReferencedByInferredExport :: IO ()
testCompileModuleGraphRetainsImportedCapabilityFactsReferencedByInferredExport = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "True") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Wrapper (same).
            result = same 1.
            result.
            }
            """
          ),
          ( "src/Lib/Facts.jz",
            """
            module Lib::Facts {
            class Equatable(a) { equals : a -> a -> Bool. }.
            impl Equatable(Int) { equals = __kernel_equalsInt64. }.
            }
            """
          ),
          ( "src/Lib/Wrapper.jz",
            """
            module Lib::Wrapper {
            import Lib::Facts.
            same = \\(x) -> x == x.
            }
            """
          )
        ]

testRunModuleGraphKeepsImportedClassImplVisibleWhenHelperIsSelected :: IO ()
testRunModuleGraphKeepsImportedClassImplVisibleWhenHelperIsSelected = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "True") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Wrapper (same).
            result = same 1.
            result.
            }
            """
          ),
          ( "src/Lib/Facts.jz",
            """
            module Lib::Facts {
            class Equatable(a) { equals : a -> a -> Bool. }.
            }
            """
          ),
          ( "src/Lib/Wrapper.jz",
            """
            module Lib::Wrapper {
            import Lib::Facts (Equatable).
            impl Equatable(Int) { equals = __kernel_equalsInt64. }.
            same = \\(x) -> x == x.
            }
            """
          )
        ]

testCompileModuleGraphKeepsSiblingCapabilityFactsIsolated :: IO ()
testCompileModuleGraphKeepsSiblingCapabilityFactsIsolated = do
  result <- compileModuleSources noPreludeOptions sourceMap
  case compileErrors result of
    [err] ->
      assertContains
        "sibling capability fact isolation error"
        "missing class declaration 'Equatable'"
        (renderDiagnostic err)
    _ -> failTest "expected exactly one sibling capability fact isolation error"
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Facts.
            import Lib::UsesEq.
            uses.
            }
            """
          ),
          ( "src/Lib/Facts.jz",
            """
            module Lib::Facts {
            class Equatable(a) { }.
            impl Equatable(Int) { }.
            facts = 0.
            }
            """
          ),
          ( "src/Lib/UsesEq.jz",
            """
            module Lib::UsesEq {
            uses : @{Equatable(Int)}: Int.
            uses = 1.
            }
            """
          )
        ]

testCompileModuleGraphExposesCapabilityFactsThroughVisibleImports :: IO ()
testCompileModuleGraphExposesCapabilityFactsThroughVisibleImports = do
  result <- compileModuleSources noPreludeOptions sourceMap
  assertEqual "compile errors" [] (compileErrors result)
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Facts.
            use : @{Equatable(Int)}: Int.
            use = 1.
            }
            """
          ),
          ( "src/Lib/Facts.jz",
            """
            module Lib::Facts {
            class Equatable(a) { }.
            impl Equatable(Int) { }.
            facts = 0.
            }
            """
          )
        ]

testRunModuleGraphAllowsBundledClassQualifiedMethodLookup :: IO ()
testRunModuleGraphAllowsBundledClassQualifiedMethodLookup = do
  result <- runModuleSources defaultCompilerOptions sourceMap
  assertModuleOutput (Just "True") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            Equatable::equals 1 1.
            }
            """
          )
        ]

testRunModuleGraphKeepsCharAndTextPrimitiveImplTargetsUnqualified :: IO ()
testRunModuleGraphKeepsCharAndTextPrimitiveImplTargetsUnqualified = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "(True, False)") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            class RuntimeEq(a) {
            equals : a -> a -> Bool.
            }.
            impl RuntimeEq(Char) {
            equals = \\(left, right) -> True.
            }.
            impl RuntimeEq(Text) {
            equals = \\(left, right) -> False.
            }.
            (RuntimeEq::equals 'a' 'b', RuntimeEq::equals \"a\" \"b\").
            }
            """
          )
        ]

testRunModuleGraphAllowsImportedClassQualifiedMethodLookup :: IO ()
testRunModuleGraphAllowsImportedClassQualifiedMethodLookup = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "True") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Facts.
            Equatable::equals 1 1.
            }
            """
          ),
          ( "src/Lib/Facts.jz",
            """
            module Lib::Facts {
            class Equatable(a) {
            equals : a -> a -> Bool.
            }.
            impl Equatable(Int) {
            equals = __kernel_equalsInt64.
            }.
            }
            """
          )
        ]

testCompileModuleGraphRejectsAliasOnlyImportedClassQualifiedMethodLookup :: IO ()
testCompileModuleGraphRejectsAliasOnlyImportedClassQualifiedMethodLookup = do
  result <- compileModuleSources noPreludeOptions sourceMap
  case compileErrors result of
    [err] -> do
      let rendered = renderDiagnostic err
      assertContains "alias-only class-qualified import code" "E4013" rendered
      assertContains "hidden capability class name" "Equatable" rendered
      assertContains "method name" "equals" rendered
    _ -> failTest "expected exactly one alias-only class-qualified import error"
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Facts as Facts.
            Equatable::equals 1 1.
            }
            """
          ),
          ( "src/Lib/Facts.jz",
            """
            module Lib::Facts {
            class Equatable(a) {
            equals : a -> a -> Bool.
            }.
            impl Equatable(Int) {
            equals = __kernel_equalsInt64.
            }.
            }
            """
          )
        ]

testRunModuleGraphAllowsImportedPreModuleClassQualifiedMethodLookup :: IO ()
testRunModuleGraphAllowsImportedPreModuleClassQualifiedMethodLookup = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "True") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Facts.
            Equatable::equals 1 1.
            }
            """
          ),
          ( "src/Lib/Facts.jz",
            """
            module Lib::Facts {
            class Equatable(a) {
            equals : a -> a -> Bool.
            }.
            impl Equatable(Int) {
            equals = __kernel_equalsInt64.
            }.
            }
            """
          )
        ]

testRunModuleGraphKeepsHiddenImplsOutOfRuntimeDispatch :: IO ()
testRunModuleGraphKeepsHiddenImplsOutOfRuntimeDispatch = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "True") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Api (Choice).
            import Lib::Hidden (val).
            Choice::pick 1.
            }
            """
          ),
          ( "src/Lib/Api.jz",
            """
            module Lib::Api {
            class Choice(a) {
            pick : a -> Bool.
            }.
            impl Choice(Int) {
            pick = \\(candidate) -> True.
            }.
            }
            """
          ),
          ( "src/Lib/Hidden.jz",
            """
            module Lib::Hidden {
            import Lib::Api (Choice).
            val = 0.
            impl Choice(UInt8) {
            pick = \\(candidate) -> False.
            }.
            }
            """
          )
        ]

testRunModuleGraphRetainsLocalCapabilitiesNeededByExportedBindings :: IO ()
testRunModuleGraphRetainsLocalCapabilitiesNeededByExportedBindings = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "True") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Api (foo).
            foo.
            }
            """
          ),
          ( "src/Lib/Api.jz",
            """
            module Lib::Api {
            class Choice(a) {
            pick : a -> Bool.
            }.
            impl Choice(Int) {
            pick = \\(candidate) -> True.
            }.
            foo = Choice::pick 1.
            }
            """
          )
        ]

testRunModuleGraphRetainsLocalCapabilitiesNeededByImportedCapabilityBodies :: IO ()
testRunModuleGraphRetainsLocalCapabilitiesNeededByImportedCapabilityBodies = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "True") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Api (Choice).
            Choice::pick 1.
            }
            """
          ),
          ( "src/Lib/Api.jz",
            """
            module Lib::Api {
            class Flag(a) {
            enabled : Bool.
            }.
            impl Flag(Int) {
            enabled = True.
            }.
            class Choice(a) {
            pick : a -> Bool.
            }.
            impl Choice(Int) {
            pick = \\(candidate) -> Flag::enabled @Int.
            }.
            }
            """
          )
        ]

testRunModuleGraphNamespacesCapabilitiesNeededByDirectlyImportedCapabilityBodies :: IO ()
testRunModuleGraphNamespacesCapabilitiesNeededByDirectlyImportedCapabilityBodies = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "(True, False)") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Api (Choice).
            class Flag(a) {
            enabled : Bool.
            }.
            impl Flag(Int) {
            enabled = False.
            }.
            (Choice::pick 1, Flag::enabled @Int).
            }
            """
          ),
          ( "src/Lib/Api.jz",
            """
            module Lib::Api {
            class Flag(a) {
            enabled : Bool.
            }.
            impl Flag(Int) {
            enabled = True.
            }.
            class Choice(a) {
            pick : a -> Bool.
            }.
            impl Choice(Int) {
            pick = \\(candidate) -> Flag::enabled @Int.
            }.
            }
            """
          )
        ]

testRunModuleGraphRetainsValueDependenciesNeededByImportedCapabilityBodies :: IO ()
testRunModuleGraphRetainsValueDependenciesNeededByImportedCapabilityBodies = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "True") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Api (Choice).
            Choice::pick 1.
            }
            """
          ),
          ( "src/Lib/Api.jz",
            """
            module Lib::Api {
            helper = True.
            class Choice(a) {
            pick : a -> Bool.
            }.
            impl Choice(Int) {
            pick = \\(candidate) -> helper.
            }.
            }
            """
          )
        ]

testRunModuleGraphKeepsInferredRuntimeFactsModuleScoped :: IO ()
testRunModuleGraphKeepsInferredRuntimeFactsModuleScoped = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "(True, False)") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::A as A.
            import Lib::B as B.
            result = (A::picked, B::picked).
            result.
            }
            """
          ),
          ( "src/Lib/A.jz",
            """
            module Lib::A {
            data Box a = Box a.
            class RuntimePick(a) {
            pick : a -> Bool.
            }.
            impl RuntimePick(Box(Int)) {
            pick = \\(box) -> True.
            }.
            impl RuntimePick(Box(UInt8)) {
            pick = \\(box) -> False.
            }.
            box = Box 1.
            picked = RuntimePick::pick box.
            }
            """
          ),
          ( "src/Lib/B.jz",
            """
            module Lib::B {
            data Box a = Box a.
            class RuntimePick(a) {
            pick : a -> Bool.
            }.
            impl RuntimePick(Box(Int)) {
            pick = \\(box) -> True.
            }.
            impl RuntimePick(Box(UInt8)) {
            pick = \\(box) -> False.
            }.
            box = Box (__kernel_convertInt64ToUInt8 1).
            picked = RuntimePick::pick box.
            }
            """
          )
        ]

testRunModuleGraphKeepsNestedInferredRuntimeFactsModuleScoped :: IO ()
testRunModuleGraphKeepsNestedInferredRuntimeFactsModuleScoped = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "False") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Pick (picked).
            picked.
            }
            """
          ),
          ( "src/Lib/Pick.jz",
            """
            module Lib::Pick {
            class RuntimePick(a) {
            pick : a -> Bool.
            }.
            impl RuntimePick(Int) {
            pick = \\(candidate) -> True.
            }.
            impl RuntimePick(UInt8) {
            pick = \\(candidate) -> False.
            }.
            picked = {
            x = if True then 1 else __kernel_convertInt64ToUInt8 2.
            RuntimePick::pick x.
            }.
            }
            """
          )
        ]

testRunModuleGraphKeepsPreModuleInferredRuntimeFactsModuleScoped :: IO ()
testRunModuleGraphKeepsPreModuleInferredRuntimeFactsModuleScoped = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "(False, True)") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::A as A.
            import Lib::B as B.
            (A::picked, B::picked).
            }
            """
          ),
          ( "src/Lib/A.jz",
            """
            module Lib::A {
            class RuntimePick(a) {
            pick : a -> Bool.
            }.
            impl RuntimePick(Int) {
            pick = \\(candidate) -> True.
            }.
            impl RuntimePick(UInt8) {
            pick = \\(candidate) -> False.
            }.
            picked = {
            x = if True then 1 else __kernel_convertInt64ToUInt8 2.
            RuntimePick::pick x.
            }.
            }
            """
          ),
          ( "src/Lib/B.jz",
            """
            module Lib::B {
            class RuntimePick(a) {
            pick : a -> Bool.
            }.
            impl RuntimePick(Int) {
            pick = \\(candidate) -> True.
            }.
            impl RuntimePick(UInt8) {
            pick = \\(candidate) -> False.
            }.
            picked = {
            x = 1.
            RuntimePick::pick x.
            }.
            }
            """
          )
        ]

testRunModuleGraphRebasesExplicitGenericAdtApplicationHints :: IO ()
testRunModuleGraphRebasesExplicitGenericAdtApplicationHints = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "True") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            data Box a = Box a.
            class RuntimeFlag(a) {
            flag : a -> Bool.
            }.
            impl RuntimeFlag(Box([Int])) {
            flag = \\(box) -> True.
            }.
            impl RuntimeFlag(Box([Bool])) {
            flag = \\(box) -> False.
            }.
            identity = \\(candidate) -> candidate.
            result = RuntimeFlag::flag (identity @Box([Int]) (Box [])).
            result.
            }
            """
          )
        ]

testRunModuleGraphRebasesFallbackExplicitGenericAdtHints :: IO ()
testRunModuleGraphRebasesFallbackExplicitGenericAdtHints = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "True") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            data Box a = Box a.
            class Flag(a) {
            flag : a -> Bool.
            }.
            impl Flag(Box([Int])) {
            flag = \\(box) -> True.
            }.
            impl Flag(Box([Bool])) {
            flag = \\(box) -> False.
            }.
            use : a -> b -> a.
            use = \\(candidate, ignored) -> candidate.
            result = Flag::flag (use @Box([Int]) (Box []) True).
            result.
            }
            """
          )
        ]

testRunModuleGraphRebasesClassMethodArgumentSignatures :: IO ()
testRunModuleGraphRebasesClassMethodArgumentSignatures = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "True") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            data Token a = Token a.
            class Check(a) {
            check : Token(Int) -> a -> Bool.
            }.
            impl Check(Int) {
            check = \\(token, candidate) -> True.
            }.
            result = Check::check (Token 1) 1.
            result.
            }
            """
          )
        ]

testRunModuleGraphRetainsLocalCapabilitiesNeededByImportedSignatures :: IO ()
testRunModuleGraphRetainsLocalCapabilitiesNeededByImportedSignatures = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "1") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Api (foo).
            foo.
            }
            """
          ),
          ( "src/Lib/Api.jz",
            """
            module Lib::Api {
            class Need(a) {
            }.
            impl Need(Int) {
            }.
            foo : @{Need(Int)}: Int.
            foo = 1.
            }
            """
          )
        ]

testRunModuleGraphNamespacesHiddenRetainedLocalCapabilities :: IO ()
testRunModuleGraphNamespacesHiddenRetainedLocalCapabilities = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "(True, False)") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::A (pickedA).
            import Lib::B (pickedB).
            (pickedA, pickedB).
            }
            """
          ),
          ( "src/Lib/A.jz",
            """
            module Lib::A {
            class Choice(a) {
            pick : a -> Bool.
            }.
            impl Choice(Int) {
            pick = \\(candidate) -> True.
            }.
            pickedA = Choice::pick 1.
            }
            """
          ),
          ( "src/Lib/B.jz",
            """
            module Lib::B {
            class Choice(a) {
            pick : a -> Bool.
            }.
            impl Choice(Int) {
            pick = \\(candidate) -> False.
            }.
            pickedB = Choice::pick 1.
            }
            """
          )
        ]

testRunModuleGraphNamespacesAliasRetainedLocalCapabilities :: IO ()
testRunModuleGraphNamespacesAliasRetainedLocalCapabilities = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "(True, False)") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::A as A.
            import Lib::B as B.
            (A::pickedA, B::pickedB).
            }
            """
          ),
          ( "src/Lib/A.jz",
            """
            module Lib::A {
            class Choice(a) {
            pick : a -> Bool.
            }.
            impl Choice(Int) {
            pick = \\(candidate) -> True.
            }.
            pickedA = Choice::pick 1.
            }
            """
          ),
          ( "src/Lib/B.jz",
            """
            module Lib::B {
            class Choice(a) {
            pick : a -> Bool.
            }.
            impl Choice(Int) {
            pick = \\(candidate) -> False.
            }.
            pickedB = Choice::pick 1.
            }
            """
          )
        ]

testRunModuleGraphRewritesHiddenCapabilityReferencesDespiteValueShadowing :: IO ()
testRunModuleGraphRewritesHiddenCapabilityReferencesDespiteValueShadowing = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "True") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::A as A.
            A::picked.
            }
            """
          ),
          ( "src/Lib/A.jz",
            """
            module Lib::A {
            data Marker = Choice.
            class Choice(a) {
            flag : a -> Bool.
            pick : a -> Bool.
            }.
            impl Choice(Int) {
            flag = \\(candidate) -> True.
            pick = \\(candidate) -> Choice::flag candidate.
            }.
            picked = Choice::pick 1.
            }
            """
          )
        ]

testRunModuleGraphExposesDataReferencedByImportedClassMethods :: IO ()
testRunModuleGraphExposesDataReferencedByImportedClassMethods = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "Box") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Api (Make).
            (Make::make @Int).
            }
            """
          ),
          ( "src/Lib/Api.jz",
            """
            module Lib::Api {
            data Box = Box.
            class Make(a) {
            make : Box.
            }.
            impl Make(Int) {
            make = Box.
            }.
            }
            """
          )
        ]

testRunModuleGraphPreservesImportedGenericConstructorPayloadDispatch :: IO ()
testRunModuleGraphPreservesImportedGenericConstructorPayloadDispatch = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "(True, False)") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Box.
            (Pick::pick intBox, Pick::pick byteBox).
            }
            """
          ),
          ( "src/Lib/Box.jz",
            """
            module Lib::Box {
            data Box a = Box a.
            class Pick(a) {
            pick : a -> Bool.
            }.
            impl Pick(Box(Int)) {
            pick = \\(box) -> True.
            }.
            impl Pick(Box(UInt8)) {
            pick = \\(box) -> False.
            }.
            intBox = Box 1.
            byteBox = Box (__kernel_convertInt64ToUInt8 1).
            }
            """
          )
        ]

testRunModuleGraphKeepsImportedAdtNamesInTypePositions :: IO ()
testRunModuleGraphKeepsImportedAdtNamesInTypePositions = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "True") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Box.
            class Pick(a) {
            pick : a -> Bool.
            }.
            impl Pick(Box(UInt8)) {
            pick = \\(box) -> True.
            }.
            box = Box (__kernel_convertInt64ToUInt8 1).
            Pick::pick box.
            }
            """
          ),
          ( "src/Lib/Box.jz",
            """
            module Lib::Box {
            data Box a = Box a.
            }
            """
          )
        ]

testRunModuleGraphRebasesDependencyClassMethodResultHints :: IO ()
testRunModuleGraphRebasesDependencyClassMethodResultHints = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertEqual "compile errors" [] (runCompileErrors result)
  case runRuntimeErrors result of
    [diagnostic] -> do
      assertContains "rebased result hint overflow code" "E3025" (renderDiagnostic diagnostic)
      assertContains "rebased result hint overflow target" "outside UInt8 range" (renderDiagnostic diagnostic)
    diagnostics ->
      failTest
        ( "expected one UInt8 overflow after applying the method result hint, got "
            <> Text.pack (show (map renderDiagnostic diagnostics))
        )
  assertEqual "runtime output" Nothing (runOutput result)
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Factory.
            (\\(Box item) -> __kernel_addUInt8 item 255) (Make::make 0).
            }
            """
          ),
          ( "src/Lib/Factory.jz",
            """
            module Lib::Factory {
            data Box = Box UInt8.
            class Make(a) {
            make : a -> Box.
            }.
            impl Make(Int) {
            make = \\(candidate) -> Box 1.
            }.
            }
            """
          )
        ]

testRunModuleGraphRebasesImportedClassMethodResultHintsFromClassOrigin :: IO ()
testRunModuleGraphRebasesImportedClassMethodResultHintsFromClassOrigin = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertEqual "compile errors" [] (runCompileErrors result)
  case runRuntimeErrors result of
    [diagnostic] -> do
      assertContains "imported class result hint overflow code" "E3025" (renderDiagnostic diagnostic)
      assertContains "imported class result hint overflow target" "outside UInt8 range" (renderDiagnostic diagnostic)
    diagnostics ->
      failTest
        ( "expected one UInt8 overflow after applying the imported class method result hint, got "
            <> Text.pack (show (map renderDiagnostic diagnostics))
        )
  assertEqual "runtime output" Nothing (runOutput result)
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Api.
            impl Make(Int) {
            make = \\(candidate) -> Box 1.
            }.
            (\\(Box item) -> __kernel_addUInt8 item 255) (Make::make 0).
            }
            """
          ),
          ( "src/Lib/Api.jz",
            """
            module Lib::Api {
            data Box = Box UInt8.
            class Make(a) {
            make : a -> Box.
            }.
            }
            """
          )
        ]

testCompileModuleGraphRejectsAmbientClassCollision :: IO ()
testCompileModuleGraphRejectsAmbientClassCollision = do
  result <- compileModuleSources defaultCompilerOptions sourceMap
  case compileErrors result of
    [diagnostic] ->
      let rendered = renderDiagnostic diagnostic
       in do
            assertContains "ambient class collision code" "E1004" rendered
            assertContains "ambient class collision summary" "duplicate class declaration 'Equatable'" rendered
    diagnostics ->
      failTest
        ( "expected one ambient class collision, got "
            <> Text.pack (show (map renderDiagnostic diagnostics))
        )
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            class Equatable(a) {
            equals : a -> a -> Bool.
            }.
            }
            """
          )
        ]

testCompileModuleGraphRejectsImportedClassCollision :: IO ()
testCompileModuleGraphRejectsImportedClassCollision = do
  result <- compileModuleSources noPreludeOptions sourceMap
  case compileErrors result of
    [diagnostic] ->
      let rendered = renderDiagnostic diagnostic
       in do
            assertContains "imported class collision code" "E1004" rendered
            assertContains "imported class collision summary" "duplicate class declaration 'Equatable'" rendered
    diagnostics ->
      failTest
        ( "expected one imported class collision, got "
            <> Text.pack (show (map renderDiagnostic diagnostics))
        )
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Facts (Equatable).
            class Equatable(a) {
            equals : a -> a -> Bool.
            }.
            }
            """
          ),
          ( "src/Lib/Facts.jz",
            """
            module Lib::Facts {
            class Equatable(a) {
            equals : a -> a -> Bool.
            }.
            }
            """
          )
        ]

testCompileModuleGraphDoesNotReexportImportedClasses :: IO ()
testCompileModuleGraphDoesNotReexportImportedClasses = do
  result <- compileModuleSources noPreludeOptions sourceMap
  case compileErrors result of
    [diagnostic] -> do
      assertContains "non-transitive class code" "E4007" (renderDiagnostic diagnostic)
      assertContains
        "non-transitive class export"
        "import symbol 'Equatable' is not exported by module 'Lib::Wrapper'"
        (renderDiagnostic diagnostic)
    diagnostics ->
      failTest
        ( "expected one non-transitive class export diagnostic, got "
            <> Text.pack (show (map renderDiagnostic diagnostics))
        )
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Wrapper (Equatable).
            x = 1.
            }
            """
          ),
          ( "src/Lib/Wrapper.jz",
            """
            module Lib::Wrapper {
            import Lib::Facts (Equatable).
            wrapper = 0.
            }
            """
          ),
          ( "src/Lib/Facts.jz",
            """
            module Lib::Facts {
            class Equatable(a) { }.
            }
            """
          )
        ]

testRunModuleGraphPublishesExplicitlyExportedClass :: IO ()
testRunModuleGraphPublishesExplicitlyExportedClass = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "True") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Facts (Equatable).
            Equatable::equals 1 1.
            }
            """
          ),
          ( "src/Lib/Facts.jz",
            """
            module Lib::Facts (Equatable) {
            class Equatable(a) {
            equals : a -> a -> Bool.
            }.
            class Hidden(a) { }.
            impl Equatable(Int) {
            equals = __kernel_equalsInt64.
            }.
            }
            """
          )
        ]

testCompileModuleGraphRejectsPrivateExplicitClassImport :: IO ()
testCompileModuleGraphRejectsPrivateExplicitClassImport = do
  result <- compileModuleGraph noPreludeOptions resolverConfig (testModulePath "App::Main") (lookupSourceIn sourceMap)
  case compileErrors result of
    [diagnostic] -> do
      assertContains "private class import code" "E4007" (renderDiagnostic diagnostic)
      assertContains "private class import name" "Hidden" (renderDiagnostic diagnostic)
    diagnostics -> failTest ("expected one E4007 diagnostic, got " <> Text.pack (show diagnostics))
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Facts (Hidden).
            0.
            }
            """
          ),
          ( "src/Lib/Facts.jz",
            """
            module Lib::Facts (Equatable) {
            class Equatable(a) {
            equals : a -> a -> Bool.
            }.
            class Hidden(a) { }.
            impl Equatable(Int) {
            equals = __kernel_equalsInt64.
            }.
            }
            """
          )
        ]

testCompileModuleGraphAllowsLocalClassMatchingPrivateDependencyClass :: IO ()
testCompileModuleGraphAllowsLocalClassMatchingPrivateDependencyClass = do
  result <- compileModuleGraph noPreludeOptions resolverConfig (testModulePath "App::Main") (lookupSourceIn sourceMap)
  assertEqual "private dependency class collision errors" [] (compileErrors result)
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Facts.
            class Hidden(a) { }.
            0.
            }
            """
          ),
          ( "src/Lib/Facts.jz",
            """
            module Lib::Facts (Equatable) {
            class Equatable(a) { }.
            class Hidden(a) { }.
            }
            """
          )
        ]

testGenericInstanceImports :: IO ()
testGenericInstanceImports = mapM_ check ["import Lib::Instances.", "import Lib::Instances as Instances.", "import Lib::Instances as First. import Lib::Instances as Second."]
  where
    check instanceImport = do
      let sources =
            Map.fromList
              [ ("src/App/Main.jz", "module App::Main { import Lib::Class (different). " <> instanceImport <> " different [1] [2]. }"),
                ( "src/Lib/Class.jz",
                  """
                  module Lib::Class (class Same) {
                    helper = \\(answer) -> if answer then False else True.
                    class Same(a) {
                      same : a -> a -> Bool.
                      different : a -> a -> Bool.
                      different = \\(left, right) -> helper (same left right).
                    }.
                  }
                  """
                ),
                ( "src/Lib/Instances.jz",
                  """
                  module Lib::Instances () {
                    import Lib::Class.
                    helper = \\(answer) -> False.
                    impl Same(Int) { same = __kernel_equalsInt64. }.
                    impl @{Same(a)}: Same([a]) {
                      same = \\(left, right) -> case (left, right) of {
                        | ([], []) -> True.
                        | ([x | xs], [y | ys]) -> if same x y then same xs ys else False.
                        | _ -> False.
                      }.
                    }.
                  }
                  """
                )
              ]
      result <- runModuleSources noPreludeOptions sources
      assertModuleOutput (Just "True") result

testGenericInstanceOverlap :: IO ()
testGenericInstanceOverlap =
  mapM_
    check
    ["import Lib::Generic. import Lib::Concrete.", "import Lib::Concrete as Concrete. import Lib::Generic as Generic."]
  where
    check imports = do
      let sources =
            Map.fromList
              [ ("src/App/Main.jz", "module App::Main { " <> imports <> " 1. }"),
                ("src/Lib/Class.jz", "module Lib::Class { class Same(a) { same : a -> Bool. }. }"),
                ("src/Lib/Generic.jz", "module Lib::Generic () { import Lib::Class. impl Same([a]) { same = \\(xs) -> True. }. }"),
                ("src/Lib/Concrete.jz", "module Lib::Concrete () { import Lib::Class. impl Same([Int]) { same = \\(xs) -> False. }. }")
              ]
      result <- compileModuleGraph noPreludeOptions resolverConfig (testModulePath "App::Main") (lookupSourceIn sources)
      assertEqual "one overlap diagnostic" 1 (length (compileErrors result))
      assertContains "overlap does not depend on source-visible names" "overlapping impl declarations" (Text.unlines (map renderDiagnostic (compileErrors result)))
