{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Modules.Loader.OperatorsTests
  ( operatorTests,
  )
where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.BundledPrelude (bundledPreludeSource)
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Driver
  ( CompilerOptions (..),
    PreludeSource (..),
    defaultCompilerOptions,
    runCompileErrors,
    runOutput,
    runRuntimeErrors,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Modules.Loader.Shared
import Jazz.Compiler.SourceSpan (pointSpan, qualifySourceSpan)
import Jazz.TestHarness
  ( NamedTest,
    assertContains,
    assertEqual,
    assertSingleDiagnosticCode,
    assertSingleDiagnosticRelatedStart,
    failTest,
    noPreludeOptions,
  )

operatorTests :: [NamedTest]
operatorTests =
  [ ("facade operator sections capture their operands on creation", testFacadeSectionCapture),
    ("operator imports retain fixity, visibility and generic aliases", testOperatorImportCases),
    ("operator imports reject conflicting declarations and visibility", testOperatorImportFailures),
    ("facades transport all operator forms and defining fixity", testFacadeOperators),
    ("operator notation retains imported function dependencies", testImportedOperatorFunction),
    ("run module graph retains local operator binding needed by exported binding", testRunModuleGraphRetainsLocalOperatorBindingNeededByExportedBinding),
    ("run module graph retains local operator signature needed by exported binding", testRunModuleGraphRetainsLocalOperatorSignatureNeededByExportedBinding),
    ("run module graph retains local operator binding needed by explicit imported export", testRunModuleGraphRetainsLocalOperatorBindingNeededByExplicitImportedExport),
    ("run module graph does not leak retained operator binding into importer", testRunModuleGraphDoesNotLeakRetainedOperatorBindingIntoImporter),
    ("run module graph imported right operator section captures right operand", testRunModuleGraphImportedRightOperatorSectionCapturesRightOperand),
    ("run module graph ignores hidden operator binding collisions", testRunModuleGraphIgnoresHiddenOperatorBindingCollisions)
  ]

testRunModuleGraphRetainsLocalOperatorBindingNeededByExportedBinding :: IO ()
testRunModuleGraphRetainsLocalOperatorBindingNeededByExportedBinding = do
  result <-
    runModuleSources
      (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") bundledPreludeSource})
      sourceMap
  assertModuleOutput (Just "3") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Ops.
            plus.
            }
            """
          ),
          ( "src/Lib/Ops.jz",
            """
            module Lib::Ops {
            operator %% tier 2.
            (%%) = \\(left, right) -> left + right.
            plus = 1 %% 2.
            }
            """
          )
        ]

testRunModuleGraphRetainsLocalOperatorSignatureNeededByExportedBinding :: IO ()
testRunModuleGraphRetainsLocalOperatorSignatureNeededByExportedBinding = do
  result <-
    runModuleSources
      (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") bundledPreludeSource})
      sourceMap
  assertModuleOutput (Just "3") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Ops.
            plus.
            }
            """
          ),
          ( "src/Lib/Ops.jz",
            """
            module Lib::Ops {
            operator %% tier 2.
            (%%) : Int -> Int -> Int.
            (%%) = \\(left, right) -> left + right.
            plus = 1 %% 2.
            }
            """
          )
        ]

testRunModuleGraphRetainsLocalOperatorBindingNeededByExplicitImportedExport :: IO ()
testRunModuleGraphRetainsLocalOperatorBindingNeededByExplicitImportedExport = do
  result <-
    runModuleSources
      (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") bundledPreludeSource})
      sourceMap
  assertModuleOutput (Just "3") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Ops (plus).
            plus.
            }
            """
          ),
          ( "src/Lib/Ops.jz",
            """
            module Lib::Ops {
            operator %% tier 2.
            (%%) = \\(left, right) -> left + right.
            plus = 1 %% 2.
            }
            """
          )
        ]

testRunModuleGraphDoesNotLeakRetainedOperatorBindingIntoImporter :: IO ()
testRunModuleGraphDoesNotLeakRetainedOperatorBindingIntoImporter = do
  result <-
    runModuleSources
      (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") bundledPreludeSource})
      sourceMap
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" Nothing (runOutput result)
  case runCompileErrors result of
    [err] -> do
      let rendered = renderDiagnostic err
      assertContains "missing binding code" "E1001" rendered
      assertContains "missing binding operator" "unbound variable '%%'" rendered
    _ -> failTest "expected exactly one missing operator binding error"
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Ops (plus).
            operator %% tier 2.
            result = (10 %% 3) + plus.
            result.
            }
            """
          ),
          ( "src/Lib/Ops.jz",
            """
            module Lib::Ops {
            operator %% tier 2.
            (%%) = \\(left, right) -> left + right.
            plus = 1 %% 2.
            }
            """
          )
        ]

testRunModuleGraphImportedRightOperatorSectionCapturesRightOperand :: IO ()
testRunModuleGraphImportedRightOperatorSectionCapturesRightOperand = do
  result <-
    runModuleSources
      (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") bundledPreludeSource})
      sourceMap
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime output is suppressed on right operand failure" Nothing (runOutput result)
  case runRuntimeErrors result of
    [err] -> do
      let rendered = renderDiagnostic err
      assertContains "right section capture runtime code" "E3001" rendered
      assertContains "right section capture runtime text" "division by zero" rendered
    _ -> failTest "expected exactly one imported right section runtime error"
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Ops (section).
            section.
            }
            """
          ),
          ( "src/Lib/Ops.jz",
            """
            module Lib::Ops {
            operator %% tier 2.
            (%%) = \\(left, right) -> left - right.
            section = (%% (1 / 0)).
            }
            """
          )
        ]

testRunModuleGraphIgnoresHiddenOperatorBindingCollisions :: IO ()
testRunModuleGraphIgnoresHiddenOperatorBindingCollisions = do
  result <-
    runModuleSources
      (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") bundledPreludeSource})
      sourceMap
  assertModuleOutput (Just "(3, 7)") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::A.
            import Lib::B.
            (a, b).
            }
            """
          ),
          ( "src/Lib/A.jz",
            """
            module Lib::A {
            operator %% tier 2.
            (%%) = \\(left, right) -> left + right.
            a = 1 %% 2.
            }
            """
          ),
          ( "src/Lib/B.jz",
            """
            module Lib::B {
            operator %% tier 2.
            (%%) = \\(left, right) -> left * right.
            b = 1 %% 7.
            }
            """
          )
        ]

-- The wrapper exports only its callers, so retaining add depends on the
-- operator reference inventory, including first-class values and sections.
testImportedOperatorFunction :: IO ()
testImportedOperatorFunction = do
  result <- runModuleSources noPreludeOptions sources
  assertModuleOutput (Just "(5, 5, 5, 5)") result
  where
    sources =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
              import Lib::Wrapper (direct, aliased, left, right).
              (direct 9 4, aliased 9 4, left 4, right 9).
            }
            """
          ),
          ( "src/Lib/Wrapper.jz",
            """
            module Lib::Wrapper (direct, aliased, left, right) {
              import Lib::Operations (add).
              direct = \\(a, b) -> a + b.
              aliased = (+).
              left = (9 +).
              right = (+ 4).
            }
            """
          ),
          ("src/Lib/Operations.jz", "module Lib::Operations (add) { add = __kernel_subtractInt64. }")
        ]

testFacadeOperators :: IO ()
testFacadeOperators = do
  result <- runModuleSources (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") bundledPreludeSource}) sources
  assertModuleOutput (Just "(7, 7, 7, 7, 7, 7, 7, 7, 14, 42)") result
  where
    sources =
      Map.fromList
        [ ("src/Lib/Operations.jz", "module Lib::Operations (value (%%), value answer) { operator %% precedence 6 left. (%%) : Int -> Int -> Int. (%%) = \\(left, right) -> left - right. answer = 42. }"),
          ("src/Lib/API.jz", "module Lib::API (value (Ops::%%), value Ops::answer) { import Lib::Operations as Ops. }"),
          ("src/App/Main.jz", "module App::Main { import Lib::API ((%%), answer). import Lib::API as API. (10 %% 3, (%%) 10 3, (10 %%) 3, (%% 3) 10, 10 API::%% 3, (API::%%) 10 3, (10 API::%%) 3, (API::%% 3) 10, 2 * 10 %% 3, answer). }")
        ]

testOperatorImportCases :: IO ()
testOperatorImportCases =
  mapM_
    check
    [ ("import Lib::Left as L. import Lib::Right as R. (10 L::%% 3 L::%% 1, 10 R::%% 3 R::%% 1).", "(6, 8)"),
      ("import Lib::Left as L. seed = 10. seed L::%% 3.", "7"),
      ("import Lib::Left. import Lib::Left ((%%)). first = 10 %% 3. (first, 10 %% 3).", "(7, 7)"),
      ("import Lib::Left as L. operator %% precedence 6 left. (%%) = __kernel_addInt64. (10 L::%% 3, 10 %% 3).", "(7, 13)"),
      ("import Lib::Generic as G. ((G::%%) @Int 7 True, (7 G::%%) False).", "(7, 7)"),
      ("import Lib::PrivateAPI as P. 1 P::%% 1.", "True"),
      ("import Lib::Constrained as C. (1 C::%% 1, (C::%%) @Int 1 2).", "(True, False)")
    ]
  where
    check (body, expected) = do
      result <- runModuleSources noPreludeOptions (Map.insert "src/App/Main.jz" ("module App::Main { " <> body <> " }") operatorImportSources)
      assertEqual "imported operator compile errors" [] (runCompileErrors result)
      assertEqual "imported operator runtime errors" [] (runRuntimeErrors result)
      assertEqual body (Just expected) (runOutput result)

testOperatorImportFailures :: IO ()
testOperatorImportFailures = do
  mapM_
    check
    [ ("import Lib::Left. import Lib::Right.", "E4008"),
      ("10 L::%% 3. import Lib::Left as L.", "E4004"),
      ("import Lib::Left as L. 1 %% 2.", "E1011"),
      ("import Lib::NonAssoc. 1 %% 2 %% 3.", "E1011"),
      ("import Lib::DeclarationOnly.", "E4015"),
      ("import Lib::Left.\n(%%) = __kernel_addInt64.", "E1011"),
      ("import Lib::Left.\n(%%) : Int -> Int -> Int. (%%) = __kernel_addInt64.", "E1011"),
      ("import Lib::Left.\noperator %% precedence 7 right.", "E1011")
    ]
  result <-
    runModuleSources
      noPreludeOptions
      (Map.insert "src/App/Main.jz" "module App::Main {\nimport Lib::Left.\n(%%) = __kernel_addInt64.\n}" operatorImportSources)
  assertSingleDiagnosticRelatedStart "imported operator original import" ((qualifySourceSpan "src/App/Main.jz" (pointSpan 2 1))) (runCompileErrors result)
  where
    check (body, code) = do
      result <- runModuleSources noPreludeOptions (Map.insert "src/App/Main.jz" ("module App::Main { " <> body <> " }") operatorImportSources)
      assertSingleDiagnosticCode body code (runCompileErrors result)
      mapM_ (\diagnostic -> assertEqual "operator diagnostics avoid storage names" False ("$operator:" `Text.isInfixOf` renderDiagnostic diagnostic)) (runCompileErrors result)

operatorImportSources :: Map.Map FilePath Text
operatorImportSources =
  Map.fromList
    [ ("src/Lib/Private.jz", "module Lib::Private (value (%%)) { operator %% precedence 6 left. data Hidden = Hidden Int. class Same(a) { same : a -> a -> Bool. }. impl Same(Hidden) { same = \\(x, y) -> case (x, y) of { | (Hidden(a), Hidden(b)) -> __kernel_equalsInt64 a b. }. }. helper = \\(x) -> Hidden x. (%%) = \\(x, y) -> same (helper x) (helper y). }"),
      ("src/Lib/PrivateAPI.jz", "module Lib::PrivateAPI (value (P::%%)) { import Lib::Private as P. }"),
      ("src/Lib/Left.jz", "module Lib::Left (value (%%)) { operator %% precedence 6 left. (%%) = __kernel_subtractInt64. }"),
      ("src/Lib/Right.jz", "module Lib::Right (value (%%)) { operator %% precedence 6 right. (%%) = __kernel_subtractInt64. }"),
      ("src/Lib/NonAssoc.jz", "module Lib::NonAssoc (value (%%)) { operator %% precedence 6 nonassoc. (%%) = __kernel_subtractInt64. }"),
      ("src/Lib/DeclarationOnly.jz", "module Lib::DeclarationOnly (value (%%)) { operator %% precedence 6 left. }"),
      ("src/Lib/Generic.jz", "module Lib::Generic (value (%%)) { operator %% precedence 6 left. (%%) : a -> b -> a. (%%) = \\(left, right) -> left. }"),
      ("src/Lib/Constrained.jz", "module Lib::Constrained (value (%%)) { operator %% precedence 6 left. class Match(a) { match : a -> a -> Bool. }. impl Match(Int) { match = __kernel_equalsInt64. }. (%%) : @{Match(a)}: a -> a -> Bool. (%%) = match. }")
    ]

testFacadeSectionCapture :: IO ()
testFacadeSectionCapture = mapM_ check ["(API::%% (__kernel_divideInt64 1 0))", "((__kernel_divideInt64 1 0) API::%%)"]
  where
    check section = do
      let sources =
            Map.insert "src/Lib/API.jz" "module Lib::API (value (L::%%)) { import Lib::Left as L. }" $
              Map.insert "src/App/Main.jz" ("module App::Main { import Lib::API as API. " <> section <> ". }") operatorImportSources
      result <- runModuleSources noPreludeOptions sources
      assertEqual "section compile errors" [] (runCompileErrors result)
      assertEqual "failed section has no output" Nothing (runOutput result)
      assertSingleDiagnosticCode "operand fails before section invocation" "E3001" (runRuntimeErrors result)
