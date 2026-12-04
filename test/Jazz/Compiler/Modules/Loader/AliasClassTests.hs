{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Modules.Loader.AliasClassTests (aliasClassTests) where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Jazz.Compiler.Diagnostics (diagnosticCode)
import Jazz.Compiler.Diagnostics.Catalog (diagnosticCodeText)
import Jazz.Compiler.Driver
  ( RunResult,
    runCompileErrors,
  )
import Jazz.Compiler.Modules.Loader.Shared (assertModuleOutput, runModuleSources)
import Jazz.Compiler.SourceSpan (pointSpan, qualifySourceSpan)
import Jazz.TestHarness
  ( NamedTest,
    assertSingleDiagnosticCode,
    assertSingleDiagnosticContains,
    assertSingleDiagnosticPrimaryStart,
    noPreludeOptions,
  )

aliasClassTests :: [NamedTest]
aliasClassTests =
  [ (label, assertProgram body expected)
  | (label, body, expected) <-
      [ ( "aliased classes dispatch through the original implementation",
          "Facts::Equatable::equals 1 1.",
          "True"
        ),
        ( "aliased class methods remain first-class values",
          "equal = Facts::Equatable::equals. equal 1 2.",
          "False"
        ),
        ( "aliased class methods retain partial application evidence",
          "equalOne = Facts::Equatable::equals 1. equalOne 1.",
          "True"
        ),
        ( "aliased class methods support explicit instantiation",
          "Facts::Equatable::equals @Int 1 1.",
          "True"
        ),
        ( "qualified class constraints select the aliased class",
          "same : @{Facts::Equatable(a)}: a -> a -> Bool. same = \\(left, right) -> Facts::Equatable::equals left right. same 1 1.",
          "True"
        ),
        ( "qualified impl heads connect a local type to the imported class",
          "data Local = Local. impl Facts::Equatable(Local) { equals = \\(left, right) -> True. }. Facts::Equatable::equals Local Local.",
          "True"
        ),
        ( "two aliases share one implementation identity",
          "import Lib::Facts as Other. (Facts::Equatable::equals 1 1, Other::Equatable::equals 1 2).",
          "(True, False)"
        ),
        ( "aliased and unqualified imports share implementation identity",
          "import Lib::Facts. (Facts::Equatable::equals 1 1, Equatable::equals 1 2).",
          "(True, False)"
        ),
        ( "a local same-spelled class remains distinct from an aliased class",
          "class Equatable(a) { equals : a -> a -> Bool. }. impl Equatable(Int) { equals = \\(x, y) -> False. }. (Facts::Equatable::equals 1 1, Equatable::equals 1 1).",
          "(True, False)"
        )
      ]
  ]
    ++ [ (label, assertRejected body code)
       | (label, body, code) <-
           [ ("qualified class lookup rejects unknown aliases", "Missing::Equatable::equals 1 1.", "E4013"),
             ("qualified class lookup rejects missing public classes", "Facts::Missing::equals 1 1.", "E4014"),
             ("qualified class lookup rejects private classes", "Facts::Hidden::hidden 1.", "E4014"),
             ("qualified method lookup diagnoses an absent method", "Facts::Equatable::absent 1 1.", "E2015"),
             ("locally visible classes diagnose an absent qualified method", "import Lib::Facts. Equatable::absent 1 1.", "E2015"),
             ("a same-spelled exported type cannot satisfy class lookup", "Facts::OnlyType::equals 1 1.", "E4014"),
             ("aliased imports do not expose unqualified classes", "Equatable::equals 1 1.", "E4013"),
             ("qualified constraint lookup rejects private classes", "same : @{Facts::Hidden(Int)}: Int. same = 1.", "E4014"),
             ("qualified impl lookup rejects private classes", "impl Facts::Hidden(Int) { hidden = \\(x) -> x. }.", "E4014")
           ]
       ]
    ++ [ ("builtin type names cannot be redeclared by imported modules", testPrimitiveTypeNames),
         ("imported type constructors preserve inferred parameter kinds", testImportedConstructorKinds),
         ("qualified class diagnostics identify the failing source component", testDiagnosticComponents),
         ("qualified method argument errors retain the argument location", testArgumentDiagnostic),
         ("qualified class constraints accept spaced qualification", assertProgram "same : @{Facts :: Equatable(Int)}: Int. same = 1. same." "1"),
         ("qualified result types accept spacing before the separator", assertProgram "same : Facts::OnlyType -> Facts ::OnlyType. same = \\(x) -> x. 1." "1"),
         ("qualified result types accept spacing after the separator", assertProgram "same : Facts::OnlyType -> Facts:: OnlyType. same = \\(x) -> x. 1." "1"),
         ("qualified type arguments accept internal spacing", assertProgram "same : Facts :: OnlyType -> Facts::OnlyType. same = \\(x) -> x. 1." "1"),
         ("unfinished signatures reject their terminator", assertRejected "broken : @{Equatable(Int. missing = Facts::Hidden::hidden 1." "E4004"),
         ("parenthesized class constraints accept spaced qualification", assertProgram "same : @{((Facts :: Equatable(Int)))}: Int. same = 1. same." "1"),
         ("parenthesized class constraints reject overlong qualification", assertRejected "same : @{(Facts::Equatable::Extra(Int))}: Int. same = 1." "E4004"),
         ("spaced duplicate constraints normalize", assertProgram "same : @{((Facts::Equatable(Int))), (Facts :: Equatable(Int))}: Int. same = 1. same." "1"),
         ("parenthesized class constraints preserve valid qualification", assertProgram "same : @{((Facts::Equatable(Int)))}: Int. same = 1. same." "1"),
         ("qualified class constraints reject overlong qualification", assertRejected "same : @{Facts::Equatable::Extra(Int)}: Int. same = 1." "E4004")
       ]
    ++ [ ( "qualified method lookup diagnoses a missing method",
           assertFailure "Facts::Equatable::absent 1 1." "missing class method 'Facts::Equatable::absent'"
         ),
         ( "qualified impl heads retain duplicate implementation rejection",
           assertFailure "data Local = Local. impl Facts::Equatable(Local) { equals = \\(x, y) -> True. }. impl Facts::Equatable(Local) { equals = \\(x, y) -> True. }." "overlapping"
         ),
         ("imported constrained values retain private evidence under aliased import", testHiddenEvidence),
         ("same-spelled classes from different modules remain distinct", testDifferentOrigins)
       ]

runProgram :: Text -> [(FilePath, Text)] -> IO RunResult
runProgram body additional =
  runModuleSources
    noPreludeOptions
    (Map.fromList sources)
  where
    sources =
      [ ("src/App/Main.jz", "module App::Main { import Lib::Facts as Facts. " <> body <> " }"),
        ( "src/Lib/Facts.jz",
          """
          module Lib::Facts (class Equatable, type OnlyType) {
            class Equatable(a) { equals : a -> a -> Bool. }.
            impl Equatable(Int) { equals = __kernel_equalsInt64. }.
            class Hidden(a) { hidden : a -> a. }.
            impl Hidden(Int) { hidden = \\(item) -> item. }.
            data OnlyType = OnlyType.
          }
          """
        )
      ]
        ++ additional

assertProgram :: Text -> Text -> IO ()
assertProgram body expected = runProgram body [] >>= assertModuleOutput (Just expected)

assertRejected :: Text -> Text -> IO ()
assertRejected body code = do
  result <- runProgram body []
  assertSingleDiagnosticCode "compile failure" code (runCompileErrors result)

assertFailure :: Text -> Text -> IO ()
assertFailure body message = do
  result <- runProgram body []
  assertSingleDiagnosticContains "compile failure" message (runCompileErrors result)

testImportedConstructorKinds :: IO ()
testImportedConstructorKinds = do
  let definitions = [("src/Lib/Kinds.jz", "module Lib::Kinds {\ndata Wrapped f a = Wrapped f(a). unwrap = \\(wrapped) -> case wrapped of { | Wrapped xs -> xs. }.\n}")]
  accepted <-
    runProgram
      "import Lib::Kinds as K. keep : K::Wrapped(List, Int) -> K::Wrapped(List, Int). keep = \\(x) -> x. K::unwrap (keep (K::Wrapped [1, 2]))."
      definitions
  assertModuleOutput (Just "[1, 2]") accepted
  rejected <-
    runProgram
      "import Lib::Kinds as K. keep : K::Wrapped(Int, Int) -> K::Wrapped(Int, Int). keep = \\(x) -> x."
      definitions
  assertSingleDiagnosticContains "imported kind mismatch" "kind mismatch" (runCompileErrors rejected)

testPrimitiveTypeNames :: IO ()
testPrimitiveTypeNames = do
  result <-
    runProgram
      "import Lib::Primitives. 1."
      [("src/Lib/Primitives.jz", "module Lib::Primitives { data Int = Custom. }")]
  assertSingleDiagnosticCode "builtin declaration reservation" "E1011" (runCompileErrors result)

testDifferentOrigins :: IO ()
testDifferentOrigins = do
  result <-
    runProgram
      "import Lib::Other as Other. (Facts::Equatable::equals 1 1, Other::Equatable::equals 1 1)."
      [("src/Lib/Other.jz", "module Lib::Other {\nclass Equatable(a) { equals : a -> a -> Bool. }. impl Equatable(Int) { equals = \\(x, y) -> False. }.\n}")]
  assertModuleOutput (Just "(True, False)") result

testHiddenEvidence :: IO ()
testHiddenEvidence = do
  result <-
    runProgram
      "import Lib::Wrapped as Wrapped. Wrapped::same 1 1."
      [ ( "src/Lib/Wrapped.jz",
          """
          module Lib::Wrapped (value same) {
            import Lib::Facts as Facts.
            same : @{Facts::Equatable(a)}: a -> a -> Bool.
            same = \\(x, y) -> Facts::Equatable::equals x y.
          }
          """
        )
      ]
  assertModuleOutput (Just "True") result

testDiagnosticComponents :: IO ()
testDiagnosticComponents =
  mapM_
    check
    [ ("Missing::Equatable::equals 1 1.", 1),
      ("Facts::Hidden::hidden 1.", 8),
      ("Facts::Equatable::absent 1 1.", 19),
      ("stored = Facts::Equatable::absent.", 28),
      ("stored = Facts::Equatable::absent @Int.", 28),
      ("Facts::Equatable::absent @Int 1 1.", 19),
      ("same : @{Facts::Hidden(Int)}: Int. same = 1.", 17),
      ("same : @{Facts::Equatable(Facts::OnlyType), Facts::OnlyType(Int)}: Int. same = 1.", 52),
      ("same : @{Facts::Equatable(Facts::OnlyType), ((Facts::OnlyType(Int)))}: Int. same = 1.", 54),
      ("impl Facts::Hidden(Int) { }.", 13)
    ]
  where
    check (body, column) = do
      result <- runProgram ("\n" <> body) []
      assertSingleDiagnosticPrimaryStart
        "qualified reference location"
        ((qualifySourceSpan "src/App/Main.jz" (pointSpan 2 column)))
        (runCompileErrors result)

testArgumentDiagnostic :: IO ()
testArgumentDiagnostic = do
  result <- runProgram "\nFacts::Equatable::equals [1, \"a\"] 1." []
  assertSingleDiagnosticPrimaryStart
    "mismatched list element location"
    ((qualifySourceSpan "src/App/Main.jz" (pointSpan 2 30)))
    (filter ((== "E2007") . diagnosticCodeText . diagnosticCode) (runCompileErrors result))
