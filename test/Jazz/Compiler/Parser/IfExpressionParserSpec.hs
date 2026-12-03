{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Jazz.Compiler.Parser.Contract (syntaxCases, syntaxFailures)
import Jazz.TestHarness (runTestSuite)

main :: IO ()
main =
  runTestSuite "IfExpressionParser" $
    syntaxCases
      [ "if True then 1 else 2.",
        "if f x then g y else h z.",
        "if if x then y else z then a else b.",
        "if a then if b then c else d else e.",
        "if a then b else if c then d else e.",
        "case if a then b else c of { | x -> x. }.",
        "if a then { x = 1. x. } else { 0. }.",
        "(if a then b else c) + d.",
        "f (if a then b else c)."
      ]
      <> syntaxFailures
        [ "if a then b.",
          "if then a else b.",
          "if a b else c.",
          "if a then else c.",
          "if a then b else .",
          "(if a then b else c +)."
        ]
