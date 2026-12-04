{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Jazz.Compiler.Parser.Contract (semanticFailures, syntaxCases, syntaxFailures)
import Jazz.TestHarness (runTestSuite)

main :: IO ()
main =
  runTestSuite "LambdaParser" $
    syntaxCases
      [ "\\(x) -> x.",
        "\\(x,y) -> x y.",
        "\\() -> 1.",
        "\\(Just x, [h | t], whole@(a,b)) -> x.",
        "\\(x | y) -> x.",
        "\\{ | (x) -> x. | (y) -> y. }.",
        "\\{ | () -> 1. }.",
        "\\(x) -> case x of { | Just y -> y. | Nothing -> 0. }.",
        "(\\(x) -> x) 1."
      ]
      <> syntaxFailures
        [ "\\x -> x.",
          "\\(x,) -> x.",
          "\\(x) x.",
          "\\(x) -> .",
          "\\{}.",
          "\\{ | (x) x. }.",
          "\\{ | (x) -> x }.",
          "\\(1.0) -> 1."
        ]
      <> semanticFailures
        [ "\\{ | (x) -> x. | (x,y) -> x. }.",
          "\\{ | ((x,y)) -> x. | (x,y) -> x. }."
        ]
