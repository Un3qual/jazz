{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Jazz.Compiler.Driver
  ( compileErrors,
    compileSource,
    defaultCompilerOptions,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.SourceSpan (pointSpan, qualifySourceSpan)
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    assertSingleDiagnosticCode,
    assertSingleDiagnosticContains,
    assertSingleDiagnosticPrimaryStart,
    noPreludeOptions,
    runTestSuite,
  )

main :: IO ()
main = runTestSuite "IfExpressionType" tests

tests :: [NamedTest]
tests =
  [ ("if condition must be Bool", testRejectsNonBoolCondition),
    ("if condition accepts int equality as Bool", testAcceptsEqualityCondition),
    ("if condition rejects mismatched strict equality operands", testRejectsInvalidEqualityCondition),
    ("if branches must have matching types", testRejectsMismatchedBranchTypes),
    ("if with Bool condition and aligned branches compiles", testAcceptsWellTypedIf),
    ("binary operator rejects mismatched operand types", testRejectsBinaryTypeMismatch),
    ("source pipeline compiles well-typed if expression", testSourcePipelineAcceptsWellTypedIf),
    ("source pipeline reports if condition type errors", testSourcePipelineRejectsNonBoolCondition)
  ]

testRejectsNonBoolCondition :: IO ()
testRejectsNonBoolCondition = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions "if 1 then 2 else 3."
  assertSingleDiagnosticCode
    "condition type error code"
    "E2001"
    (compileErrors result)
  assertSingleDiagnosticContains
    "condition type error"
    "if condition must have type Bool"
    (compileErrors result)
  assertSingleDiagnosticPrimaryStart
    "condition type error primary span"
    ((qualifySourceSpan "<standalone>" (pointSpan 1 4)))
    (compileErrors result)

testAcceptsEqualityCondition :: IO ()
testAcceptsEqualityCondition = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "if 1 == 1 then 2 else 3."
  assertEqual "compile errors" [] (compileErrors result)

testRejectsInvalidEqualityCondition :: IO ()
testRejectsInvalidEqualityCondition = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "if 1 == True then 2 else 3."
  assertSingleDiagnosticContains
    "strict equality condition type error"
    "E2006"
    (compileErrors result)

testRejectsMismatchedBranchTypes :: IO ()
testRejectsMismatchedBranchTypes = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions "if True then 1 else False."
  assertSingleDiagnosticContains
    "branch type mismatch"
    "if branches must have matching types"
    (compileErrors result)

testAcceptsWellTypedIf :: IO ()
testAcceptsWellTypedIf = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions "if True then 1 else 2."
  assertEqual "compile errors" [] (compileErrors result)

testRejectsBinaryTypeMismatch :: IO ()
testRejectsBinaryTypeMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "1 + True."
  assertSingleDiagnosticContains
    "binary type error"
    "cannot apply function"
    (compileErrors result)

testSourcePipelineAcceptsWellTypedIf :: IO ()
testSourcePipelineAcceptsWellTypedIf = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "x = if True then 1 else 2."
  assertEqual "compile errors" [] (compileErrors result)

testSourcePipelineRejectsNonBoolCondition :: IO ()
testSourcePipelineRejectsNonBoolCondition = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "x = if 1 then 2 else 3."
  assertSingleDiagnosticPrimaryStart
    "source condition type error primary span"
    ((qualifySourceSpan "<standalone>" (pointSpan 1 8)))
    (compileErrors result)
  assertSingleDiagnosticContains
    "source condition type error"
    "E2001"
    (compileErrors result)
