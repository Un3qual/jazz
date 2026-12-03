{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Jazz.Compiler.Parser.Contract (semanticFailures, syntaxCases, syntaxFailures)
import Jazz.TestHarness (runTestSuite)

main :: IO ()
main =
  runTestSuite "OperatorSection" $
    syntaxCases
      [ "(+).",
        "(1 +).",
        "(+ 1).",
        "(1 + 2 *).",
        "(A :: %%).",
        "(1 A :: %%).",
        "(A :: %% 1).",
        "[(+), (1 +), (+ 1)].",
        "(f x +).",
        "((\\(x) -> x) +).",
        "(\\(x) -> x +).",
        "(if x then y else z +).",
        "(1 + if x then y else z * 2 A::%%).",
        "(A::%% if x then y else z * 2).",
        "(if x then y else z) + w."
      ]
      <> syntaxFailures
        [ "(1 +,).",
          "(+). +.",
          "\\(x) -> x +.",
          "if x then y else z +.",
          "(if x then y + else z *).",
          "(+ if x then y else z *).",
          "(1, if x then y else z +).",
          "(case x of { | a -> a +).",
          "(+ 1, 2)."
        ]
      <> semanticFailures
        [ "(%%).",
          "(1 %%).",
          "(%% 1)."
        ]
