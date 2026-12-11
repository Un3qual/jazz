{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Text
  ( Text,
  )
import Jazz.Compiler.Driver
  ( RunResult,
    defaultCompilerOptions,
    runCompileErrors,
    runOutput,
    runRuntimeErrors,
    runSource,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    assertSingleDiagnosticCode,
    assertSingleDiagnosticContains,
    runTestSuite,
  )

main :: IO ()
main = runTestSuite "AdtPatternRuntime" tests

tests :: [NamedTest]
tests =
  [ evaluates
      "runtime selects the first matching literal arm"
      "case 1 of { | 0 -> 10. | 1 -> 20. | _ -> 30. }."
      "20",
    evaluates
      "runtime binds variable patterns in the selected arm"
      "case 2 of { | item -> item + 1. }."
      "3",
    evaluates
      "runtime uses wildcard fallback when literals do not match"
      "case 2 of { | 1 -> 10. | _ -> 20. }."
      "20",
    evaluates
      "runtime binds nullary data constructor values"
      "data Maybe = Nothing. x = Nothing. x."
      "Nothing",
    evaluates
      "runtime applies data constructors"
      "data Maybe a = Just a. x = Just 1. x."
      "Just(1)",
    ("runtime preserves recursive generic constructor field hints", testRuntimePreservesRecursiveGenericConstructorFieldHints),
    evaluates
      "runtime matches constructor patterns"
      "data Maybe a = Nothing | Just a. subject = Just 41. case subject of { | Just item -> item + 1. | Nothing -> 0. }."
      "42",
    evaluates
      "runtime matches nullary constructor patterns"
      "data Maybe a = Nothing | Just a. subject = Nothing. case subject of { | Just item -> item. | Nothing -> 7. }."
      "7",
    evaluates
      "runtime matches list patterns"
      "values = [1]. case values of { | [head] -> head + 1. | [] -> 0. | _ -> 0. }."
      "2",
    evaluates
      "runtime requires exact list pattern length"
      "values = [1, 2]. case values of { | [head] -> head. | _ -> 9. }."
      "9",
    evaluates
      "runtime matches cons-like list patterns"
      "values = [1, 2, 3]. case values of { | [head | tail] -> head + hd tail. | [] -> 0. }."
      "3",
    evaluates
      "runtime falls back when cons-like list pattern tail does not match"
      "values = [1, 2, 3]. case values of { | [head | [second]] -> head + second. | _ -> 9. }."
      "9",
    evaluates
      "runtime falls back when cons-like list pattern sees an empty list"
      "values = []. case values of { | [head | tail] -> head. | [] -> 9. }."
      "9",
    evaluates
      "runtime matches tuple patterns"
      "pair = (41, True). case pair of { | (item, True) -> item + 1. | _ -> 0. }."
      "42",
    evaluates
      "runtime falls back when tuple element patterns do not match"
      "pair = (1, 2). case pair of { | (1, 3) -> 10. | _ -> 9. }."
      "9",
    evaluates
      "runtime binds as-patterns after inner matches"
      "data Maybe a = Nothing | Just a. subject = Just 41. case subject of { | whole @ Just item -> case whole of { | Just nested -> item + nested. | Nothing -> 0. }. | Nothing -> 0. }."
      "82",
    evaluates
      "runtime falls back when as-pattern inner pattern does not match"
      "values = [1, 2]. case values of { | whole @ [only] -> hd whole. | _ -> 9. }."
      "9",
    evaluates
      "runtime supports as-pattern lambda parameters"
      "f = \\{ | (whole @ [head | tail]) -> head + hd tail. | (_) -> 0. }. f [1, 2]."
      "3",
    evaluates
      "runtime compares constructor values inside pattern arms"
      "data Maybe a = Nothing | Just a. impl Equatable(Maybe(Int)) { equals = \\(left, right) -> case (left, right) of { | (Nothing, Nothing) -> True. | (Just x, Just y) -> x == y. | _ -> False. }. }. subject = Just 41. case subject of { | whole @ Just item -> whole == Just item. | Nothing -> False. }."
      "True",
    evaluates
      "runtime selects the first matching or-pattern alternative"
      "data Maybe a = Nothing | Just a | Also a. subject = Also 41. case subject of { | Just item | Also item -> item + 1. | Nothing -> 0. }."
      "42",
    evaluates
      "runtime uses bindings from the first matching or-pattern alternative"
      "pair = (1, 2). case pair of { | (item, _) | (_, item) -> item. }."
      "1",
    evaluates
      "runtime uses bindings from the first matching lambda or-pattern alternative"
      "pick = \\((item, _) | (_, item)) -> item. pick (1, 2)."
      "1",
    evaluates
      "runtime falls back when all or-pattern alternatives fail"
      "case 3 of { | 1 | 2 -> 10. | _ -> 20. }."
      "20",
    evaluates
      "runtime selects mixed literal-led later or-pattern arm after guarded fallback"
      "case 2 of { | _ if False -> 0. | 2 | _ -> 10. }."
      "10",
    evaluates
      "runtime selects variable-led mixed later or-pattern arm after prior body"
      "case 1 of { | 0 -> 0. | item | item @ _ -> item. }."
      "1",
    evaluates
      "runtime falls through when or-pattern guard is False"
      "data Maybe a = Nothing | Just a | Also a. subject = Also 2. case subject of { | Just item | Also item if item > 3 -> 1. | _ -> 0. }."
      "0",
    ("compiler rejects a non-exhaustive or-pattern match", testCompilerRejectsNonExhaustiveOrPattern),
    evaluates
      "runtime falls through when pattern guard is False"
      "data Maybe a = Nothing | Just a. subject = Just 1. case subject of { | Just item if item > 1 -> item. | Just item -> item + 1. | Nothing -> 0. }."
      "2",
    evaluates
      "runtime skips pattern guard when pattern fails"
      "values = [1, 2]. case values of { | [only] if only == hd [] -> only. | [head | tail] -> head. | [] -> 0. }."
      "1",
    ("compiler rejects a match covered only by a guard", testCompilerRejectsGuardOnlyCoverage),
    ("compiler rejects a non-exhaustive literal match", testCompilerRejectsNonExhaustiveLiteralMatch)
  ]

testRuntimePreservesRecursiveGenericConstructorFieldHints :: IO ()
testRuntimePreservesRecursiveGenericConstructorFieldHints = do
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      disabledRuntimeHost
      """
      data Tree a
        = Leaf a
        | Branch Tree(a) Tree(a).
      leftmost : Tree(Bool) -> Bool.
      leftmost = \\(tree) ->
        case tree of {
          | Leaf item -> item.
          | Branch left _ -> leftmost left.
        }.
      answer = leftmost (Branch (Leaf True) (Leaf False)).
      answer.
      """
  assertSuccessfulRuntime "recursive generic constructor runtime hints" (Just "True") result

testCompilerRejectsNonExhaustiveOrPattern :: IO ()
testCompilerRejectsNonExhaustiveOrPattern = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "case 3 of { | 1 | 2 -> 10. }."
  assertSingleDiagnosticCode
    "or-pattern coverage code"
    "E2018"
    (runCompileErrors result)
  assertSingleDiagnosticContains
    "or-pattern coverage text"
    "non-exhaustive pattern match"
    (runCompileErrors result)
  assertEqual "or-pattern coverage runtime errors" [] (runRuntimeErrors result)
  assertEqual "or-pattern coverage runtime output" Nothing (runOutput result)

testCompilerRejectsGuardOnlyCoverage :: IO ()
testCompilerRejectsGuardOnlyCoverage = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "case 1 of { | item if item > 1 -> item. }."
  assertSingleDiagnosticCode
    "guard-only coverage code"
    "E2018"
    (runCompileErrors result)
  assertSingleDiagnosticContains
    "guard-only coverage text"
    "non-exhaustive pattern match"
    (runCompileErrors result)
  assertEqual "guard-only coverage runtime errors" [] (runRuntimeErrors result)
  assertEqual "guard-only coverage runtime output" Nothing (runOutput result)

testCompilerRejectsNonExhaustiveLiteralMatch :: IO ()
testCompilerRejectsNonExhaustiveLiteralMatch = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "case 2 of { | 1 -> 10. }."
  assertSingleDiagnosticCode
    "literal coverage code"
    "E2018"
    (runCompileErrors result)
  assertSingleDiagnosticContains
    "literal coverage text"
    "non-exhaustive pattern match"
    (runCompileErrors result)
  assertEqual "literal coverage runtime errors" [] (runRuntimeErrors result)
  assertEqual "literal coverage runtime output" Nothing (runOutput result)

evaluates :: Text -> Text -> Text -> NamedTest
evaluates label source expected = (label, check)
  where
    check = do
      result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost source
      assertSuccessfulRuntime label (Just expected) result

assertSuccessfulRuntime :: Text -> Maybe Text -> RunResult -> IO ()
assertSuccessfulRuntime label expectedOutput result = do
  assertEqual (label <> " compile errors") [] (runCompileErrors result)
  assertEqual (label <> " runtime errors") [] (runRuntimeErrors result)
  assertEqual (label <> " runtime output") expectedOutput (runOutput result)
