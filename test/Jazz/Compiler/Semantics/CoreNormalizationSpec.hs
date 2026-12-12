{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Functor.Identity (Identity (..))
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import Jazz.Compiler.AST
import Jazz.Compiler.Diagnostics (SourceSpan (..), diagnosticPrimarySpan, sourceSpanEnd)
import Jazz.Compiler.Identity
import Jazz.Compiler.Modules.Resolved (ResolvedModule, resolvedModuleRoot, resolvedModuleScope)
import Jazz.Compiler.Name
import Jazz.Compiler.Parser (parseSourceUnit)
import Jazz.Compiler.SourceSpan (pointSpan)
import Jazz.TestCore
import Jazz.TestHarness

main :: IO ()
main =
  runTestSuite
    "CoreNormalization"
    [ ("normalization retains source functions and cases", sourceRows),
      ("dollar and operators normalize to ordinary references", operatorReferences),
      ("sections reserve hygienic selected binders", sectionBindings),
      ("normalization assigns deterministic distinct binder identities", identities),
      ("normalization gives every node a complete source span", spans),
      ("root lens updates leave children undemanded", lazyRoot),
      ("module normalization retains useful diagnostic locations", moduleDiagnostics)
    ]

resolve :: Text -> IO ResolvedModule
resolve source = case parseSourceUnit Nothing source of
  Left diagnostic -> fail (show diagnostic)
  Right surface -> pure (resolveFixture surface)

sourceRows :: IO ()
sourceRows = do
  resolved <- resolve "f = \\(x, (y, z)) -> if x then y else z. case True of { | x -> f x (1, 2). }."
  case sourceEntries (resolvedModuleScope resolved) of
    [ SourceBinding (ResolvedBinding _ _ _ (EFunction _ _ (MatchRow _ (_ :| [_]) Nothing EIf {} :| []))),
      SourceExpression ECase {}
      ] -> pure ()
    _ -> fail "source rows were lowered before inference"

operatorReferences :: IO ()
operatorReferences = do
  resolved <- resolve "apply = \\(f, x) -> f x. f = \\(item) -> item. x = 1. add = __kernel_addInt64. f $ x. (+)."
  case drop 4 (sourceEntries (resolvedModuleScope resolved)) of
    [ SourceExpression (EApply _ (EApply _ (EVar _ apply) (EVar _ function)) (EVar _ argument)),
      SourceExpression (EVar _ addition)
      ] ->
        assertEqual "ordinary function names" ["apply", "f", "x", "add"] (map (identifierText . selectedName) [apply, function, argument, addition])
    _ -> fail "operators did not normalize to ordinary calls"

sectionBindings :: IO ()
sectionBindings = do
  resolved <- resolve "add = __kernel_addInt64. operator %% tier 2. (%%) = \\(left, right) -> left. ((1 %%), (%% 2), (1 +), (+ (2 + 3)))."
  let binders = Set.fromList (moduleBinders resolved)
      lexical = [binder | (_, LexicalReference binder) <- moduleReferences resolved]
  assertEqual "section references select declared binders" True (all (`Set.member` binders) lexical)
  assertEqual "section references exist" True (length lexical >= 8)

identities :: IO ()
identities = do
  first <- resolve nestedSource
  second <- resolve nestedSource
  let ids = moduleBinders
  assertEqual "repeat resolution" (ids first) (ids second)
  assertEqual
    "repeat complete scopes and facts"
    (resolvedModuleRoot first, resolvedModuleScope first)
    (resolvedModuleRoot second, resolvedModuleScope second)
  assertEqual "distinct binder IDs" (length (ids first)) (length (nub (ids first)))

spans :: IO ()
spans = do
  resolved <- resolve nestedSource
  assertEqual
    "complete normalized spans"
    True
    (all (\at -> spanLine at > 0 && spanColumn at > 0 && isJust (sourceSpanEnd at)) (moduleSpans resolved))

nestedSource :: Text
nestedSource = "f = \\(item) -> case item of { | True -> if item then 1 else f item. }. x = f True."

lazyRoot :: IO ()
lazyRoot = do
  let at = pointSpan 1 1
      updated = pointSpan 2 1
      update = const (Identity updated)
      expression :: Expr 'Resolved
      expression = EApply at (error "unused function") (error "unused argument")
      pattern :: Pattern 'Resolved
      pattern = PConsList at (error "unused head") (error "unused tail")
      statement :: Statement
      statement = SNominal at (error "unused declaration")
  assertEqual "expression lens" updated (expressionNode (runIdentity (exprNodeL update expression)))
  assertEqual "pattern lens" updated (patternNode (runIdentity (patternNodeL update pattern)))
  assertEqual "statement lens" updated (statementNode (runIdentity (statementNodeL update statement)))

moduleDiagnostics :: IO ()
moduleDiagnostics =
  mapM_
    check
    [ "data Choice = Same | Same Int.",
      "class Probe(a) { method : a. method : a. }.",
      "f = \\(x, x) -> x."
    ]
  where
    check source = case resolveSourceFixture source of
      Left diagnostic -> assertEqual "located normalization error" True (isJust (diagnosticPrimarySpan diagnostic))
      Right _ -> fail "invalid declaration was accepted"
