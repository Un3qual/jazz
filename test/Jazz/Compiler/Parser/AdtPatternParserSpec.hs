{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Jazz.Compiler.Parser.Contract (syntaxCases, syntaxFailures)
import Jazz.TestHarness (runTestSuite)

main :: IO ()
main =
  runTestSuite "AdtPatternParser" $
    syntaxCases
      [ "case x of { | C a b -> a. | D -> 0. }.",
        "case x of { | Outer (Inner y) -> y. }.",
        "case x of { | Outer Inner y -> y. }.",
        "case x of { | [h | t] -> h. | [] -> 0. }.",
        "case x of { | [1,2,3] -> 1. }.",
        "case x of { | (a,b) -> a. | () -> 0. }.",
        "case x of { | whole@(Some y) if valid y -> whole. }.",
        "case x of { | _ if valid @Int -> True. }.",
        "case x of { | _ if if x then valid @(Bool -> Bool) else valid @Int -> True. }.",
        "case x of { | A | B -> 1. | C -> 2. }.",
        "case x of { | \"text\" -> 1. | 'x' -> 2. | True -> 3. | _ -> 0. }.",
        "case case x of { | y -> y. } of { | z -> z. }.",
        "case f { g x. } of { | y -> y. }."
      ]
      <> syntaxFailures
        [ "case x of { x -> x. }.",
          "case x of { | x x. }.",
          "case x of { | x -> x }.",
          "case x of { | x if -> x. }.",
          "case x of { | [a,b | t] -> a. }.",
          "case x of { | [a,] -> a. }.",
          "case x of { | x@ -> x. }.",
          "case x of { | (a,b,) -> a. }.",
          "case x of { | 0.5 -> 1. }."
        ]
