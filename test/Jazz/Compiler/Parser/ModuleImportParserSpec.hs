{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Jazz.Compiler.Parser.Contract (syntaxCases, syntaxFailures)
import Jazz.TestHarness (runTestSuite)

main :: IO ()
main =
  runTestSuite "ModuleImportParser" $
    syntaxCases
      [ "module A::B { x = 1. }",
        "module A :: B () {}",
        "module A (value x, type T(..), class C, constructor K, M :: y, (M :: %%)) { import M as Alias. import N (x, (%%)). }",
        "module M (x,x) {}",
        "module M (type T(A,A)) {}",
        "import M (x,x)."
      ]
      <> syntaxFailures
        [ "x = 1. import M. x.",
          "module M { x = 1. import N as A. A :: x. }",
          "{ import M. 1. }.",
          "module M {} 1.",
          "x = 1. module M {}",
          "module M { module N {} }",
          "import M ().",
          "import M as A (x).",
          "import M (x) as A.",
          "module M (type) {}",
          "module M (class) {}",
          "module M (constructor) {}",
          "module M (value) {}",
          "module M (type T()) {}",
          "module M (type T(...)) {}",
          "import M (A :: x).",
          "import M ((A :: %%)).",
          "import M::."
        ]
