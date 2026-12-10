{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Jazz.Compiler.Parser.Contract (semanticFailures, syntaxCases, syntaxFailures)
import Jazz.TestHarness (runTestSuite)

main :: IO ()
main =
  runTestSuite "ParserFoundation" $
    syntaxCases
      [ "",
        "1. True. 'x'. \"text\".",
        "f x y.",
        "[1, 2, f 3].",
        "(). (1, 2, 3).",
        "x : Int. x = 1.",
        "x:Int.x=1.",
        "x : (Int -> Bool) -> [Text]. x = f.",
        "x : @{Eq(a), (Show(a))}: a -> Text. x = f.",
        "f @(T) (x).",
        "f @T(a).",
        "f @T (a).",
        "A::member.",
        "A :: member.",
        "A :: Class :: method.",
        "case f { 1. } of { | x -> x. }.",
        "class Eq(a) { eq : a -> a -> Bool. }.",
        "impl Eq(Int) { eq = f. }.",
        "import M as True."
      ]
      <> syntaxFailures
        [ "x : Int. import M. x = 1.",
          "{ import M. 1. }.",
          "x :: [Int].",
          "x : .",
          "x : @{C()}: Int. x = 1.",
          "x = .",
          "x : Int x = 1.",
          "[1,].",
          "(1,).",
          "f @T ().",
          "f @T (.",
          "case x { | y -> y. }.",
          "case x of {}.",
          "A :: .",
          "A :: B :: c :: d.",
          "class Eq((a)) {}.",
          "class Eq(a,b) {}.",
          "class Eq {}.",
          "of = 1.",
          "type = 1.",
          "constructor = 1.",
          "operator = 1."
        ]
      <> semanticFailures
        [ "True = 1.",
          "False : Bool.",
          "x : Int.",
          "x : Int. y = 1.",
          "{ data X = X. 1. }.",
          "{ class Eq(a) {}. 1. }.",
          "{ impl Eq(Int) {}. 1. }."
        ]
