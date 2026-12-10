{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Jazz.Compiler.Parser.Contract (semanticFailures, syntaxCases, syntaxFailures)
import Jazz.TestHarness (runTestSuite)

main :: IO ()
main =
  runTestSuite "OperatorInvalidSyntax" $
    syntaxCases
      [ "operator %% tier 100.",
        "operator %% precedence 0.",
        "operator -> tier 2.",
        "operator <=+ precedence 20.",
        "operator ==+ tier 3.",
        "operator $+ tier 2."
      ]
      <> syntaxFailures
        [ "operator %% 2.",
          "operator %% tier .",
          "operator %% precedence -1.",
          "operator %% tier 2 sideways.",
          "operator %% tier 2",
          "operator (%%) tier 2."
        ]
      <> semanticFailures
        [ "operator %% tier 100.",
          "operator %% precedence 0.",
          "operator %% precedence 100.",
          "operator -> tier 2.",
          "operator => tier 2.",
          "operator = tier 2.",
          "operator // tier 2.",
          "operator + tier 2.",
          "operator %% tier 1. operator %% tier 2.",
          "(%%) = f.",
          "(%%) : Int. (%%) = f.",
          "1 %% 2. operator %% tier 2."
        ]
