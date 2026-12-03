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
  [ ("runtime selects the first matching literal arm", testRuntimeSelectsLiteralArm),
    ("runtime binds variable patterns in the selected arm", testRuntimeBindsVariablePattern),
    ("runtime uses wildcard fallback when literals do not match", testRuntimeUsesWildcardFallback),
    ("runtime binds nullary data constructor values", testRuntimeBindsNullaryDataConstructor),
    ("runtime applies data constructors", testRuntimeAppliesDataConstructor),
    ("runtime preserves recursive generic constructor field hints", testRuntimePreservesRecursiveGenericConstructorFieldHints),
    ("runtime matches constructor patterns", testRuntimeMatchesConstructorPatterns),
    ("runtime matches nullary constructor patterns", testRuntimeMatchesNullaryConstructorPatterns),
    ("runtime matches list patterns", testRuntimeMatchesListPatterns),
    ("runtime requires exact list pattern length", testRuntimeRequiresExactListPatternLength),
    ("runtime matches cons-like list patterns", testRuntimeMatchesConsLikeListPatterns),
    ("runtime falls back when cons-like list pattern tail does not match", testRuntimeFallsBackWhenConsLikeTailDoesNotMatch),
    ("runtime falls back when cons-like list pattern sees an empty list", testRuntimeFallsBackWhenConsLikeListSeesEmptyList),
    ("runtime matches tuple patterns", testRuntimeMatchesTuplePatterns),
    ("runtime falls back when tuple element patterns do not match", testRuntimeFallsBackWhenTupleElementPatternsDoNotMatch),
    ("runtime binds as-patterns after inner matches", testRuntimeBindsAsPatternAfterInnerMatch),
    ("runtime falls back when as-pattern inner pattern does not match", testRuntimeFallsBackWhenAsPatternInnerDoesNotMatch),
    ("runtime supports as-pattern lambda parameters", testRuntimeSupportsAsPatternLambdaParameters),
    ("runtime compares constructor values inside pattern arms", testRuntimeComparesConstructorValuesInsidePatternArms),
    ("runtime selects the first matching or-pattern alternative", testRuntimeSelectsFirstMatchingOrPatternAlternative),
    ("runtime uses bindings from the first matching or-pattern alternative", testRuntimeUsesFirstMatchingOrPatternAlternativeBindings),
    ("runtime uses bindings from the first matching lambda or-pattern alternative", testRuntimeUsesFirstMatchingLambdaOrPatternAlternativeBindings),
    ("runtime falls back when all or-pattern alternatives fail", testRuntimeFallsBackWhenAllOrPatternAlternativesFail),
    ("runtime selects mixed literal-led later or-pattern arm after guarded fallback", testRuntimeSelectsMixedLiteralLedLaterOrPatternArmAfterGuardedFallback),
    ("runtime selects variable-led mixed later or-pattern arm after prior body", testRuntimeSelectsVariableLedMixedLaterOrPatternArmAfterPriorBody),
    ("runtime falls through when or-pattern guard is False", testRuntimeFallsThroughWhenOrPatternGuardIsFalse),
    ("compiler rejects a non-exhaustive or-pattern match", testCompilerRejectsNonExhaustiveOrPattern),
    ("runtime falls through when pattern guard is False", testRuntimeFallsThroughWhenPatternGuardIsFalse),
    ("runtime skips pattern guard when pattern fails", testRuntimeSkipsPatternGuardWhenPatternFails),
    ("compiler rejects a match covered only by a guard", testCompilerRejectsGuardOnlyCoverage),
    ("compiler rejects a non-exhaustive literal match", testCompilerRejectsNonExhaustiveLiteralMatch)
  ]

testRuntimeSelectsLiteralArm :: IO ()
testRuntimeSelectsLiteralArm = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "case 1 of { | 0 -> 10. | 1 -> 20. | _ -> 30. }."
  assertSuccessfulRuntime "literal arm" (Just "20") result

testRuntimeBindsVariablePattern :: IO ()
testRuntimeBindsVariablePattern = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "case 2 of { | item -> item + 1. }."
  assertSuccessfulRuntime "variable binder" (Just "3") result

testRuntimeUsesWildcardFallback :: IO ()
testRuntimeUsesWildcardFallback = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "case 2 of { | 1 -> 10. | _ -> 20. }."
  assertSuccessfulRuntime "wildcard fallback" (Just "20") result

testRuntimeBindsNullaryDataConstructor :: IO ()
testRuntimeBindsNullaryDataConstructor = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "data Maybe = Nothing. x = Nothing. x."
  assertSuccessfulRuntime "nullary constructor binding" (Just "Nothing") result

testRuntimeAppliesDataConstructor :: IO ()
testRuntimeAppliesDataConstructor = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "data Maybe a = Just a. x = Just 1. x."
  assertSuccessfulRuntime "constructor application" (Just "Just(1)") result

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

testRuntimeMatchesConstructorPatterns :: IO ()
testRuntimeMatchesConstructorPatterns = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "data Maybe a = Nothing | Just a. subject = Just 41. case subject of { | Just item -> item + 1. | Nothing -> 0. }."
  assertSuccessfulRuntime "constructor pattern match" (Just "42") result

testRuntimeMatchesNullaryConstructorPatterns :: IO ()
testRuntimeMatchesNullaryConstructorPatterns = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "data Maybe a = Nothing | Just a. subject = Nothing. case subject of { | Just item -> item. | Nothing -> 7. }."
  assertSuccessfulRuntime "nullary constructor pattern match" (Just "7") result

testRuntimeMatchesListPatterns :: IO ()
testRuntimeMatchesListPatterns = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "values = [1]. case values of { | [head] -> head + 1. | [] -> 0. | _ -> 0. }."
  assertSuccessfulRuntime "list pattern match" (Just "2") result

testRuntimeRequiresExactListPatternLength :: IO ()
testRuntimeRequiresExactListPatternLength = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "values = [1, 2]. case values of { | [head] -> head. | _ -> 9. }."
  assertSuccessfulRuntime "list pattern length mismatch" (Just "9") result

testRuntimeMatchesConsLikeListPatterns :: IO ()
testRuntimeMatchesConsLikeListPatterns = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "values = [1, 2, 3]. case values of { | [head | tail] -> head + hd tail. | [] -> 0. }."
  assertSuccessfulRuntime "cons-like list pattern match" (Just "3") result

testRuntimeFallsBackWhenConsLikeTailDoesNotMatch :: IO ()
testRuntimeFallsBackWhenConsLikeTailDoesNotMatch = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "values = [1, 2, 3]. case values of { | [head | [second]] -> head + second. | _ -> 9. }."
  assertSuccessfulRuntime "cons-like tail pattern mismatch" (Just "9") result

testRuntimeFallsBackWhenConsLikeListSeesEmptyList :: IO ()
testRuntimeFallsBackWhenConsLikeListSeesEmptyList = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "values = []. case values of { | [head | tail] -> head. | [] -> 9. }."
  assertSuccessfulRuntime "cons-like empty-list mismatch" (Just "9") result

testRuntimeMatchesTuplePatterns :: IO ()
testRuntimeMatchesTuplePatterns = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "pair = (41, True). case pair of { | (item, True) -> item + 1. | _ -> 0. }."
  assertSuccessfulRuntime "tuple pattern match" (Just "42") result

testRuntimeFallsBackWhenTupleElementPatternsDoNotMatch :: IO ()
testRuntimeFallsBackWhenTupleElementPatternsDoNotMatch = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "pair = (1, 2). case pair of { | (1, 3) -> 10. | _ -> 9. }."
  assertSuccessfulRuntime "tuple pattern element mismatch" (Just "9") result

testRuntimeBindsAsPatternAfterInnerMatch :: IO ()
testRuntimeBindsAsPatternAfterInnerMatch = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "data Maybe a = Nothing | Just a. subject = Just 41. case subject of { | whole @ Just item -> case whole of { | Just nested -> item + nested. | Nothing -> 0. }. | Nothing -> 0. }."
  assertSuccessfulRuntime "as-pattern whole binding" (Just "82") result

testRuntimeFallsBackWhenAsPatternInnerDoesNotMatch :: IO ()
testRuntimeFallsBackWhenAsPatternInnerDoesNotMatch = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "values = [1, 2]. case values of { | whole @ [only] -> hd whole. | _ -> 9. }."
  assertSuccessfulRuntime "as-pattern inner mismatch fallback" (Just "9") result

testRuntimeSupportsAsPatternLambdaParameters :: IO ()
testRuntimeSupportsAsPatternLambdaParameters = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "f = \\{ | (whole @ [head | tail]) -> head + hd tail. | (_) -> 0. }. f [1, 2]."
  assertSuccessfulRuntime "as-pattern lambda parameter" (Just "3") result

testRuntimeComparesConstructorValuesInsidePatternArms :: IO ()
testRuntimeComparesConstructorValuesInsidePatternArms = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "data Maybe a = Nothing | Just a. impl Equatable(Maybe(Int)) { equals = \\(left, right) -> case (left, right) of { | (Nothing, Nothing) -> True. | (Just x, Just y) -> x == y. | _ -> False. }. }. subject = Just 41. case subject of { | whole @ Just item -> whole == Just item. | Nothing -> False. }."
  assertSuccessfulRuntime "constructor equality in pattern arm" (Just "True") result

testRuntimeSelectsFirstMatchingOrPatternAlternative :: IO ()
testRuntimeSelectsFirstMatchingOrPatternAlternative = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "data Maybe a = Nothing | Just a | Also a. subject = Also 41. case subject of { | Just item | Also item -> item + 1. | Nothing -> 0. }."
  assertSuccessfulRuntime "or-pattern alternative match" (Just "42") result

testRuntimeUsesFirstMatchingOrPatternAlternativeBindings :: IO ()
testRuntimeUsesFirstMatchingOrPatternAlternativeBindings = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "pair = (1, 2). case pair of { | (item, _) | (_, item) -> item. }."
  assertSuccessfulRuntime "or-pattern alternative binding order" (Just "1") result

testRuntimeUsesFirstMatchingLambdaOrPatternAlternativeBindings :: IO ()
testRuntimeUsesFirstMatchingLambdaOrPatternAlternativeBindings = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "pick = \\((item, _) | (_, item)) -> item. pick (1, 2)."
  assertSuccessfulRuntime "lambda or-pattern alternative binding order" (Just "1") result

testRuntimeFallsBackWhenAllOrPatternAlternativesFail :: IO ()
testRuntimeFallsBackWhenAllOrPatternAlternativesFail = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "case 3 of { | 1 | 2 -> 10. | _ -> 20. }."
  assertSuccessfulRuntime "or-pattern fallback" (Just "20") result

testRuntimeSelectsMixedLiteralLedLaterOrPatternArmAfterGuardedFallback :: IO ()
testRuntimeSelectsMixedLiteralLedLaterOrPatternArmAfterGuardedFallback = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "case 2 of { | _ if False -> 0. | 2 | _ -> 10. }."
  assertSuccessfulRuntime "mixed literal-led later or-pattern guarded fallback" (Just "10") result

testRuntimeSelectsVariableLedMixedLaterOrPatternArmAfterPriorBody :: IO ()
testRuntimeSelectsVariableLedMixedLaterOrPatternArmAfterPriorBody = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "case 1 of { | 0 -> 0. | item | item @ _ -> item. }."
  assertSuccessfulRuntime "variable-led mixed later or-pattern" (Just "1") result

testRuntimeFallsThroughWhenOrPatternGuardIsFalse :: IO ()
testRuntimeFallsThroughWhenOrPatternGuardIsFalse = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "data Maybe a = Nothing | Just a | Also a. subject = Also 2. case subject of { | Just item | Also item if item > 3 -> 1. | _ -> 0. }."
  assertSuccessfulRuntime "or-pattern false guard fallback" (Just "0") result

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

testRuntimeFallsThroughWhenPatternGuardIsFalse :: IO ()
testRuntimeFallsThroughWhenPatternGuardIsFalse = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "data Maybe a = Nothing | Just a. subject = Just 1. case subject of { | Just item if item > 1 -> item. | Just item -> item + 1. | Nothing -> 0. }."
  assertSuccessfulRuntime "pattern guard false fallback" (Just "2") result

testRuntimeSkipsPatternGuardWhenPatternFails :: IO ()
testRuntimeSkipsPatternGuardWhenPatternFails = do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost "values = [1, 2]. case values of { | [only] if only == hd [] -> only. | [head | tail] -> head. | [] -> 0. }."
  assertSuccessfulRuntime "pattern guard skipped after pattern failure" (Just "1") result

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

assertSuccessfulRuntime :: Text -> Maybe Text -> RunResult -> IO ()
assertSuccessfulRuntime label expectedOutput result = do
  assertEqual (label <> " compile errors") [] (runCompileErrors result)
  assertEqual (label <> " runtime errors") [] (runRuntimeErrors result)
  assertEqual (label <> " runtime output") expectedOutput (runOutput result)
