{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Jazz.Compiler.Parser.Contract (syntaxCases, syntaxFailures)
import Jazz.TestHarness (runTestSuite)

main :: IO ()
main =
  runTestSuite "PatternParser" $
    syntaxCases
      [ "case x of { | Outer whole@Inner -> whole. }.",
        "case x of { | whole@(Some y) -> y. }.",
        "case x of { | xs@[h | t] -> xs. }.",
        "case x of { | [Some x, (Pair a b)] -> x. }."
      ]
      <> syntaxFailures
        [ "case x of { | _@x -> x. }.",
          "case x of { | [a,b|t] -> a. }.",
          "case x of { | [|t] -> t. }.",
          "case x of { | (A|B) -> 1. }."
        ]
