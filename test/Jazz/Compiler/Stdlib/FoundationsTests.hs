{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Stdlib.FoundationsTests
  ( foundationTests,
    foundationPerformanceTests,
  )
where

import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.Driver
  ( runRuntimeObservation,
  )
import Jazz.Compiler.Runtime.Observation
  ( RuntimeObservationReport (runtimeObservationStatistics),
    RuntimeObservationRequest (RuntimeObservationStatistics),
    RuntimeStatistics (runtimeListCellsConstructed),
  )
import Jazz.Compiler.Stdlib.Shared
  ( assertSuccessfulStdlibOutput,
    runStdlibFixtureExpecting,
    runStdlibSource,
    runStdlibSourceObserved,
  )
import Jazz.TestHarness
  ( NamedTest,
    failTest,
  )

foundationTests :: [NamedTest]
foundationTests =
  [ ("Boolean not is an ordinary function", testBooleanNot),
    ("list shape and slicing operations are total", runStdlibFixtureExpecting ["Stdlib", "Foundations", "ListShape"] "stdlib/foundations/ListShape.jz" expectedListShape),
    ("list transformations and folds preserve order", runStdlibFixtureExpecting ["Stdlib", "Foundations", "ListTransform"] "stdlib/foundations/ListTransform.jz" expectedListTransform),
    ("list operations define empty and clamped boundaries", runStdlibFixtureExpecting ["Stdlib", "Foundations", "ListBoundaries"] "stdlib/foundations/ListBoundaries.jz" expectedListBoundaries),
    ("list equality and ordering operations are deterministic", runStdlibFixtureExpecting ["Stdlib", "Foundations", "ListNormalize"] "stdlib/foundations/ListNormalize.jz" expectedListNormalize),
    ("list partial applications and stable sorting stay generic", runStdlibFixtureExpecting ["Stdlib", "Foundations", "ListPartialStable"] "stdlib/foundations/ListPartialStable.jz" expectedListPartialStable),
    ("Maybe and Result helpers preserve branch semantics", runStdlibFixtureExpecting ["Stdlib", "Foundations", "MaybeResult"] "stdlib/foundations/MaybeResult.jz" expectedMaybeResult),
    ("Maybe and Result helpers preserve alternate branches", runStdlibFixtureExpecting ["Stdlib", "Foundations", "MaybeResultBranches"] "stdlib/foundations/MaybeResultBranches.jz" expectedMaybeResultBranches),
    ("NonEmpty keeps its head-tail invariant", runStdlibFixtureExpecting ["Stdlib", "Foundations", "NonEmpty"] "stdlib/foundations/NonEmpty.jz" expectedNonEmpty)
  ]

testBooleanNot :: IO ()
testBooleanNot = do
  result <-
    runStdlibSource
      ["Stdlib", "Foundations", "BooleanNot"]
      """
      module Stdlib::Foundations::BooleanNot {
        flipped = map not [True, False].
        (not True, not False, not (not True), flipped).
      }
      """
  assertSuccessfulStdlibOutput "(False, True, True, [False, True])" result

foundationPerformanceTests :: [NamedTest]
foundationPerformanceTests =
  [ ("large Jazz-written list traversals stay stack safe", testLargeListTraversal),
    ("stable list sorting stays within its logarithmic work bound", testStableSortWorkBound),
    ("list combination stays within a linear allocation bound", testListCombinationWorkBound)
  ]

testLargeListTraversal :: IO ()
testLargeListTraversal = do
  result <-
    runStdlibSource
      ["Stdlib", "Foundations", "LargeTraversal"]
      """
      module Stdlib::Foundations::LargeTraversal {
        import List as List.
        build = \\(remaining, values) -> case remaining of {
          | 0 -> values.
          | _ -> build (remaining - 1) (List::prepend remaining values).
        }.
        values = build 50000 [].
        List::length (List::map (\\(item) -> item + 1) values).
      }
      """
  assertSuccessfulStdlibOutput "50000" result

testStableSortWorkBound :: IO ()
testStableSortWorkBound = do
  result <-
    runStdlibSourceObserved
      RuntimeObservationStatistics
      ["Stdlib", "Foundations", "SortWorkBound"]
      """
      module Stdlib::Foundations::SortWorkBound {
        import List as List.
        import Maybe as Maybe. import Maybe (Nothing, Just).
        build = \\(remaining, values) -> case remaining of {
          | 0 -> values.
          | _ -> build (remaining - 1) (List::prepend remaining values).
        }.
        sorted = List::sort (build 512 []).
        (List::length sorted, List::head sorted, List::last sorted).
      }
      """
  assertSuccessfulStdlibOutput "(512, Just(1), Just(512))" result
  case runRuntimeObservation result of
    Nothing -> failTest "sorting work-bound run did not produce runtime statistics"
    Just report ->
      let constructedCells = runtimeListCellsConstructed (runtimeObservationStatistics report)
       in if constructedCells <= 25000
            then pure ()
            else failTest ("sorting constructed too many list cells: " <> Text.pack (show constructedCells))

testListCombinationWorkBound :: IO ()
testListCombinationWorkBound = do
  result <-
    runStdlibSourceObserved
      RuntimeObservationStatistics
      ["Stdlib", "Foundations", "ListCombinationWorkBound"]
      """
      module Stdlib::Foundations::ListCombinationWorkBound {
        import List as List.
        build = \\(remaining, values) -> case remaining of {
          | 0 -> values.
          | _ -> build (remaining - 1) (List::prepend [remaining] values).
        }.
        nested = build 256 [].
        combined = List::concat nested.
        separated = List::intercalate [0] nested.
        (List::length combined, List::length separated).
      }
      """
  assertSuccessfulStdlibOutput "(256, 511)" result
  case runRuntimeObservation result of
    Nothing -> failTest "list-combination work-bound run did not produce runtime statistics"
    Just report ->
      let constructedCells = runtimeListCellsConstructed (runtimeObservationStatistics report)
       in if constructedCells <= 10000
            then pure ()
            else failTest ("list combination constructed too many list cells: " <> Text.pack (show constructedCells))

expectedListShape, expectedListTransform, expectedListBoundaries, expectedListNormalize, expectedListPartialStable, expectedMaybeResult, expectedMaybeResultBranches, expectedNonEmpty :: Text
expectedListShape = "(True, False, Nothing, Just(1), Nothing, Just([2, 3]), Nothing, Just(3), Nothing, Just([1, 2]), Nothing, Just(2), Nothing, [1, 2], [1, 2, 3], [1, 2, 3], [3], [], ([1, 2], [3]))"
expectedListTransform = "([1, 2, 3, 4], [1, 2, 3, 4], [1, 1, 1], [1, 0, 2, 0, 3], [1, 2, 0, 3, 4], [2, 4, 6], [2, 3], [10, 30], ([2], [1, 3]), 10, 10, [0, 1, 3, 6], True, True, True, Just(3), Just(2), [(1, \"a\"), (2, \"b\")], ([1, 2], [\"a\", \"b\"]), [(0, \"a\"), (1, \"b\")])"
expectedListBoundaries = "([0, 1, 2, 3], [3, 2, 1], 3, Just(1), Just([]), [], [1, 2, 3], ([], [1, 2, 3]), [1, 2, 3], [], [], [], [], [1], [], [1, 2], [], [], [], ([], []), 7, 7, [7], False, True, False, Nothing, Nothing, [], ([], []), [], [], [], [], [])"
expectedListNormalize = "([1, 2], [[1, 1], [2, 2], [1]], [[1, 3], [2, 4], [5]], Just(1), Just(3), Nothing, Nothing, [1, 1, 2, 3], [3, 2, 1, 1])"
expectedListPartialStable = "([2, 4, 6], [1, 2], True, [(1, \"b\"), (1, \"d\"), (2, \"a\"), (2, \"c\")], [\"Jazz!\", \"list!\"])"
expectedMaybeResult = "(Just(2), Just(3), 9, Just(4), Just(2), Nothing, True, True, [2], Just(4), Ok(2), Err(\"bad!\"), Ok(3), Ok(4), 9, True, True, Just(2), Just(\"bad\"), Err(\"missing\"), Ok(5))"
expectedMaybeResultBranches = "(Nothing, Nothing, 2, Just(2), Nothing, False, False, [], Nothing, Err(\"bad\"), Ok(2), Err(\"bad\"), Ok(2), 2, False, False, Nothing, Nothing)"
expectedNonEmpty = "([7], 7, Just(NonEmpty(1, [2, 3])), Nothing, [1, 2, 3], 1, [2, 3], 3, [0, 1, 2, 3], [1, 2, 3, 4], [2, 4, 6], 3, 6, 6)"
