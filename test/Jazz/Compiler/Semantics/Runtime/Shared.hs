{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Semantics.Runtime.Shared
  ( patternCaseNoMatchExpr,
    overAppliedConstructorExpr,
    qualifiedMethodStructuralEqualityExpr,
    ambiguousQualifiedMethodRuntimeExpr,
    runtimeEqSource,
    runtimeExpr,
    closureValue,
    builtinValue,
    assertRuntimeBool,
    assertCallableRuntimeEqualityRejected,
    assertRuntimeErrorContains,
  )
where

import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.AST
  ( Literal (..),
  )
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
  )
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Runtime
  ( RuntimeValue (..),
  )
import Jazz.Compiler.Semantics.Runtime.Fixtures
import Jazz.Compiler.Semantics.Runtime.ResolvedFixture
import Jazz.Compiler.SourceSpan (pointSpan)
import qualified Jazz.Compiler.TypeRepresentation as TypeRep
import Jazz.TestHarness
  ( assertContains,
    assertEqual,
    failTest,
  )

patternCaseNoMatchExpr :: FixtureExpr
patternCaseNoMatchExpr =
  expressionPatternCase
    (expressionLiteral (LInt 1))
    [ caseArm
        (patternLiteral (LInt 0))
        Nothing
        (expressionLiteral (LInt 2))
    ]

overAppliedConstructorExpr :: FixtureExpr
overAppliedConstructorExpr =
  expressionBlock
    [ statementData
        (pointSpan 1 1)
        "Maybe"
        []
        [dataConstructor "Just" [TypeRep.SemanticNumeric TypeRep.NumericInt64]],
      statementExpression
        (pointSpan 1 20)
        (expressionApply (expressionApply (expressionConstructor "Just") (expressionLiteral (LInt 1))) (expressionLiteral (LInt 2)))
    ]

qualifiedMethodStructuralEqualityExpr :: FixtureExpr
qualifiedMethodStructuralEqualityExpr =
  expressionKernelBinary "==" (expressionList [expressionUnselectedMethod]) (expressionList [expressionUnselectedMethod])

ambiguousQualifiedMethodRuntimeExpr :: FixtureExpr
ambiguousQualifiedMethodRuntimeExpr = expressionApply expressionUnselectedMethod (expressionLiteral (LInt 1))

runtimeEqSource :: Text
runtimeEqSource =
  """
  class RuntimeEq(a) {
  equals : a -> a -> Bool.
  }.
  impl RuntimeEq(Int) {
  equals = __kernel_equalsInt64.
  }.

  """

runtimeExpr :: FixtureExpr -> FixtureExpr
runtimeExpr expr =
  expressionBlock
    [ statementExpression
        (pointSpan 1 1)
        expr
    ]

closureValue :: FixtureExpr
closureValue =
  expressionLambda "itemValue" (expressionVariable "itemValue")

builtinValue :: FixtureExpr
builtinValue =
  expressionVariable "__kernel_hd"

assertRuntimeBool :: Text -> Bool -> Either Diagnostic (Maybe RuntimeValue) -> IO ()
assertRuntimeBool label expected result =
  case result of
    Right (Just (VBool actual)) ->
      assertEqual label expected actual
    Right otherValue ->
      failTest ("expected " <> label <> " to produce Bool, got " <> Text.pack (show otherValue))
    Left runtimeError ->
      failTest ("expected " <> label <> " to succeed, got " <> renderDiagnostic runtimeError)

assertCallableRuntimeEqualityRejected :: Text -> FixtureExpr -> IO ()
assertCallableRuntimeEqualityRejected label expr = do
  result <- evaluateFixture (runtimeExpr expr)
  assertRuntimeErrorContains (label <> " code") "E3020" result

assertRuntimeErrorContains :: Text -> Text -> Either Diagnostic (Maybe a) -> IO ()
assertRuntimeErrorContains label expectedCode result =
  case result of
    Left runtimeError ->
      assertContains label expectedCode (renderDiagnostic runtimeError)
    Right _ ->
      failTest ("expected runtime error containing " <> expectedCode <> ", but evaluation succeeded")
