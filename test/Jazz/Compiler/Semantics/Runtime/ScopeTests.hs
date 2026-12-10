{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Semantics.Runtime.ScopeTests
  ( scopeTests,
  )
where

import Control.Exception
  ( SomeException,
    evaluate,
    try,
  )
import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.AST
  ( Literal (..),
  )
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Driver (runCompileErrors, runOutput, runRuntimeErrors, runSource)
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Name
  ( Identifier,
    mkIdentifier,
  )
import Jazz.Compiler.Runtime
  ( renderRuntimeValue,
  )
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.Semantics.Runtime.Fixtures
import Jazz.Compiler.Semantics.Runtime.ResolvedFixture
import Jazz.Compiler.SourceSpan (pointSpan)
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    assertSingleDiagnosticCode,
    failTest,
    noPreludeOptions,
  )
import Jazz.TestRuntime (prepareExpressionScope)
import System.Timeout (timeout)

scopeTests :: [NamedTest]
scopeTests =
  [ ( "bindings and closures see later constructors",
      assertSourceResult
        "item = Token. wrap = \\(x) -> Box x. data Token = Token. data Box = Box Bool. (item, wrap True)."
        "(Token, Box(True))"
    ),
    ( "implementations see later class defaults",
      assertSourceResult
        "impl Flag(Bool) { }. class Flag(a) { flag : a -> Bool. flag = \\(x) -> True. }. Flag::flag False."
        "True"
    ),
    ( "monomorphic closures see later implementations",
      assertSourceResult
        "class Flag(a) { flag : a -> Bool. }. f : Bool -> Bool. f = \\(x) -> Flag::flag x. impl Flag(Bool) { flag = \\(x) -> x. }. f True."
        "True"
    ),
    ( "implementation bodies see later implementations",
      assertSourceResult
        "class F(a) { f : a -> Bool. }. class G(a) { g : a -> Bool. }. impl F(Bool) { f = \\(x) -> G::g x. }. impl G(Bool) { g = \\(x) -> x. }. F::f True."
        "True"
    ),
    ("preparation distinguishes empty modules from expression blocks", testPreparedScopeTerminal),
    ("large expression scopes complete with a bounded host stack", testLargeExpressionScopeCompletes),
    ("large flat binding scopes complete within the runtime budget", testLargeFlatBindingScopeCompletes),
    ("large nested block alias scopes complete within the runtime budget", testLargeNestedBlockAliasScopeCompletes)
  ]

testPreparedScopeTerminal :: IO ()
testPreparedScopeTerminal = do
  moduleScope <- prepareExpressionScope (fixtureScope . resolveRuntimeFixture $ (expressionBlock []))
  case moduleScope of
    Right _ -> pure ()
    Left diagnostic -> failTest ("empty module preparation failed: " <> renderDiagnostic diagnostic)
  let nested = expressionBlock [statementExpression (pointSpan 1 1) (expressionBlock [])]
  nestedScope <- prepareExpressionScope (fixtureScope . resolveRuntimeFixture $ nested)
  case nestedScope of
    Left diagnostic -> assertSingleDiagnosticCode "nested block requires a result" "E3020" [diagnostic]
    Right _ -> failTest "nested empty block was accepted during preparation"

assertSourceResult :: Text -> Text -> IO ()
assertSourceResult source expected = do
  result <- runSource SourceIdentity.standaloneSourceFile noPreludeOptions disabledRuntimeHost source
  assertEqual "source compiles" [] (runCompileErrors result)
  assertEqual "source executes" [] (runRuntimeErrors result)
  assertEqual "result" (Just expected) (runOutput result)

testLargeExpressionScopeCompletes :: IO ()
testLargeExpressionScopeCompletes =
  assertRuntimeCompletesWithin
    10000000
    "100,000-expression scope"
    ( expressionBlock
        ( replicate 100000 (statementExpression (pointSpan 1 1) (expressionLiteral (LInt 1)))
            <> [statementExpression (pointSpan 2 1) (expressionLiteral (LInt 7))]
        )
    )
    "7"

testLargeFlatBindingScopeCompletes :: IO ()
testLargeFlatBindingScopeCompletes = do
  let bindingCount = 100000
      binding index =
        statementLet
          (indexedBindingName index)
          (pointSpan index 1)
          (expressionLiteral (LInt (fromIntegral index)))
      expression =
        expressionBlock
          ( map binding [1 .. bindingCount]
              <> [statementExpression (pointSpan (bindingCount + 1) 1) (expressionVariable (indexedBindingName bindingCount))]
          )
  assertRuntimeCompletesWithin
    10000000
    "100,000-binding flat scope"
    expression
    (Text.pack (show bindingCount))

testLargeNestedBlockAliasScopeCompletes :: IO ()
testLargeNestedBlockAliasScopeCompletes =
  assertRuntimeCompletesWithin
    10000000
    "50,000-binding nested block alias scope"
    (nestedBlockAliasScope 50000)
    "True"

nestedBlockAliasScope :: Int -> FixtureExpr
nestedBlockAliasScope bindingCount =
  expressionBlock
    [ statementLet "on" (pointSpan 1 1) (expressionLiteral (LBool True)),
      statementLet "off" (pointSpan 2 1) (expressionLiteral (LBool False)),
      statementLet "enabled" (pointSpan 3 1) enabledBody,
      statementExpression (pointSpan 4 1) (expressionVariable "enabled")
    ]
  where
    enabledBody =
      expressionBlock
        ( firstAlias
            : remainingAliases
              <> [ statementLet
                     "target"
                     (pointSpan (bindingCount + 1) 3)
                     ( expressionIf
                         (expressionVariable (indexedBindingName bindingCount))
                         (expressionVariable "on")
                         (expressionVariable "off")
                     ),
                   statementExpression (pointSpan (bindingCount + 2) 3) (expressionVariable "target")
                 ]
        )
    firstAlias = statementLet (indexedBindingName 1) (pointSpan 1 3) (expressionLiteral (LBool True))
    remainingAliases =
      [ statementLet
          (indexedBindingName index)
          (pointSpan index 3)
          (expressionVariable (indexedBindingName (index - 1)))
      | index <- [2 .. bindingCount]
      ]

indexedBindingName :: Int -> Identifier
indexedBindingName index =
  mkIdentifier ("binding" <> Text.pack (show index))

assertRuntimeCompletesWithin :: Int -> Text -> FixtureExpr -> Text -> IO ()
assertRuntimeCompletesWithin timeoutMicros label expression expectedRendering = do
  outcome <-
    try
      ( timeout
          timeoutMicros
          ( evaluateFixture expression >>= \case
              Left diagnostic ->
                failTest (label <> " failed: " <> renderDiagnostic diagnostic)
              Right Nothing ->
                failTest (label <> " produced no result")
              Right (Just runtimeValue) -> do
                let rendered = renderRuntimeValue runtimeValue
                _ <- evaluate (Text.length rendered)
                pure rendered
          )
      ) ::
      IO (Either SomeException (Maybe Text))
  case outcome of
    Right Nothing ->
      failTest (label <> " timed out")
    Left err ->
      failTest (label <> " leaked host exception: " <> Text.pack (show err))
    Right (Just rendered) ->
      assertEqual (label <> " result") expectedRendering rendered
