{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Jazz.Compiler.Parser.Contract (semanticFailures, syntaxCases, syntaxFailures)
import Jazz.TestHarness (runTestSuite)

main :: IO ()
main =
  runTestSuite "DeclarationParser" $
    syntaxCases
      [ "data Option a = None | Some a.",
        "data Pair a b = Pair a b.",
        "data Tree a = Leaf a | Branch (Tree(a)) (Tree(a)).",
        "class Eq(a) { eq : a -> a -> Bool. eq = f. }.",
        "class @{Eq(a)}: Ord(a) { cmp : a -> a -> Int. }.",
        "impl @{Eq(a)}: M :: Eq (List(a)) { eq = f. }.",
        "f : a -> a. f = \\(x) -> g x. g = \\(x) -> f x.",
        "data T a a = C | C.",
        "class C(a) { f : a. f : a. }.",
        "impl C(Int) { f = 1. f = 2. }.",
        "impl C(Result(Text, Int)) {}.",
        "impl C((Int, Text)) {}.",
        "f : @{C(Result(Text, Int))}: Int.",
        "data T = C missing."
      ]
      <> syntaxFailures
        [ "data T = .",
          "data lower = C.",
          "data T Upper = C.",
          "class C() {}.",
          "class C((a)) {}.",
          "class C([a]) {}.",
          "class C(a,b) {}.",
          "class C(a) { f x = x. }.",
          "impl C(Int) { f : Int. }.",
          "impl C {}.",
          "impl C() {}.",
          "impl C(Int, Text) {}.",
          "f : @{C}: Int.",
          "f : @{C()}: Int.",
          "f : @{C(Int, Text)}: Int.",
          "rec { f = 1. }",
          "class x = 1.",
          "impl x = 1."
        ]
      <> semanticFailures
        [ "data T a a = C.",
          "data T = C | C.",
          "class C(a) { f : a. f : a. }.",
          "class C(a) { f = 1. f = 2. }.",
          "impl C(Int) { f = 1. f = 2. }.",
          "f = 1. f = 2.",
          "f : Int. g = 1.",
          "{ operator %% tier 1. 1. }.",
          "(+) = f.",
          "(+) : Int. (+) = f."
        ]
