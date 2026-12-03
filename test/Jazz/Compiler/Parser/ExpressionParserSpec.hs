{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Jazz.Compiler.Parser.Contract (semanticFailures, syntaxCases, syntaxFailures)
import Jazz.TestHarness (runTestSuite)

main :: IO ()
main =
  runTestSuite "ExpressionParser" $
    syntaxCases
      [ "42. 3.14f16. 2.0f32. 1.0f64.",
        "f x (g y) [a,b] { c. }.",
        "a ??? b + c.",
        "(A :: %%).",
        "(A :: %% x).",
        "f @(Maybe(a)) [1].",
        "x @(a -> b).",
        "{ x = 1. x. }.",
        "x @((Int, Bool))."
      ]
      <> syntaxFailures
        [ "A :: %% x.",
          ".",
          "f @.",
          "f @(T.",
          "1 + .",
          "f [x,].",
          "f { x. ",
          "f @T(,).",
          "@T.",
          "(\\(x) -> x +)."
        ]
      <> semanticFailures
        [ "a ??? b.",
          "(%%).",
          "(a %%).",
          "(%% b)."
        ]
