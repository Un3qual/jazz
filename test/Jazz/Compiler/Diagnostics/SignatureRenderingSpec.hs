{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Text (Text)
import qualified Jazz.Compiler.AST as AST
import Jazz.Compiler.Diagnostics.TypeRendering
  ( renderSemanticTypeUsing,
  )
import Jazz.Compiler.Name (identifierText)
import Jazz.Compiler.SourceSpan (pointSpan)
import Jazz.Compiler.TypeRepresentation
  ( NumericType (..),
    SemanticType (..),
  )
import qualified Jazz.Compiler.TypeRepresentation as TypeRep
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    runTestSuite,
  )

main :: IO ()
main = runTestSuite "SignatureRendering" tests

tests :: [NamedTest]
tests =
  [ ("renders primitive and numeric types", testPrimitiveAndNumericTypes),
    ("renders named applications and nested containers", testNamedApplicationsAndContainers),
    ("renders function types right-associatively with required parentheses", testFunctionAssociativity)
  ]

renderLoweredSignatureType :: AST.SourceType -> Text
renderLoweredSignatureType = renderSemanticTypeUsing identifierText identifierText

testPrimitiveAndNumericTypes :: IO ()
testPrimitiveAndNumericTypes = do
  assertEqual "Int64" "Int64" (renderLoweredSignatureType (TypeRep.SemanticNumeric TypeRep.NumericInt64))
  assertEqual "Float64" "Float64" (renderLoweredSignatureType (TypeRep.SemanticNumeric TypeRep.NumericFloat64))
  assertEqual "UInt8" "UInt8" (renderLoweredSignatureType (SemanticNumeric NumericUInt8))
  assertEqual "Bool" "Bool" (renderLoweredSignatureType SemanticBool)
  assertEqual "Char" "Char" (renderLoweredSignatureType SemanticChar)
  assertEqual "Text" "Text" (renderLoweredSignatureType SemanticText)
  assertEqual "named type" "Point" (renderLoweredSignatureType (SemanticNamedConstructor (AST.QualifiedName "Point" (pointSpan 1 1) [])))
  assertEqual "type variable" "value" (renderLoweredSignatureType (SemanticVariable "value"))

testNamedApplicationsAndContainers :: IO ()
testNamedApplicationsAndContainers = do
  assertEqual
    "named application"
    "Result([Int64], (Bool, Text))"
    ( renderLoweredSignatureType
        ( SemanticData
            (AST.QualifiedName "Result" (pointSpan 1 1) [])
            [SemanticList (TypeRep.SemanticNumeric TypeRep.NumericInt64), SemanticTuple [SemanticBool, SemanticText]]
        )
    )
  assertEqual
    "list containing a function"
    "[(Int64 -> Bool)]"
    ( renderLoweredSignatureType
        (SemanticList (SemanticFunction (TypeRep.SemanticNumeric TypeRep.NumericInt64) SemanticBool))
    )
  assertEqual
    "nested tuple"
    "(Int64, (Bool, Text))"
    ( renderLoweredSignatureType
        (SemanticTuple [TypeRep.SemanticNumeric TypeRep.NumericInt64, SemanticTuple [SemanticBool, SemanticText]])
    )

testFunctionAssociativity :: IO ()
testFunctionAssociativity = do
  assertEqual
    "right-associated result"
    "Int64 -> Bool -> Text"
    ( renderLoweredSignatureType
        (SemanticFunction (TypeRep.SemanticNumeric TypeRep.NumericInt64) (SemanticFunction SemanticBool SemanticText))
    )
  assertEqual
    "function argument"
    "(Int64 -> Bool) -> Text"
    ( renderLoweredSignatureType
        (SemanticFunction (SemanticFunction (TypeRep.SemanticNumeric TypeRep.NumericInt64) SemanticBool) SemanticText)
    )
