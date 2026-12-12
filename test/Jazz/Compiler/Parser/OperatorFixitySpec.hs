{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

module Main (main) where

import Control.Monad (forM_)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.AST
import Jazz.Compiler.Diagnostics (Diagnostic, diagnosticPrimarySpan, diagnosticSummary)
import Jazz.Compiler.Identity
import Jazz.Compiler.Modules.Exports
import Jazz.Compiler.Modules.Identity
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Modules.Resolved (ModuleEntry (..), ModuleNames, moduleOperators, preludeNames)
import Jazz.Compiler.Modules.Resolver.Imports (emptyImportScope, validateImportBindings)
import Jazz.Compiler.Modules.Resolver.Names
import Jazz.Compiler.Name (Identifier, NameNamespace (ValueNamespace), identifierText, resolvedImportedName, resolvedNameMemberText)
import Jazz.Compiler.Operator (Associativity (..), OperatorInfo (..))
import Jazz.Compiler.Parser (parseSourceUnit)
import Jazz.Compiler.Prelude (PreludeSource (PreludeExplicit), preparePrelude)
import Jazz.Compiler.SourceSpan (rangeSpan)
import Jazz.Compiler.SourceUnit
import Jazz.TestCore (SourceEntry (..), inventoryFixture, sourceEntries)
import Jazz.TestHarness (assertContains, assertEqual, assertRight, failTest, firstSecondarySpan, runTestSuite)

main :: IO ()
main =
  runTestSuite
    "OperatorFixity"
    [ ("syntax retains unresolved located chains and grouping", unresolved),
      ("reducer preserves builtin and mixed equal-precedence association", association),
      ("non-associative conflicts retain both operator locations", nonAssociative),
      ("incoming associativity conflicts precede following operand errors", conflictBeforeOperand),
      ("fixity visibility advances at declarations and imports", visibility),
      ("authored fixities exclude imported and builtin operators", authoredFixities),
      ("long chains are reduced without reparsing", longChain)
    ]

unresolved :: IO ()
unresolved = assertRight "parse" (parseSourceUnit Nothing "a M :: %% b + (c * d).") $ \case
  ParsedSource _ _ _ [SExpr _ (EChain _ _ ((first, _) :| [(second, grouped)]))] -> do
    assertEqual "symbols" ["M::%%", "+"] (map identifierText [first, second])
    assertEqual "member range" (rangeSpan 1 8 1 10) (nameLocation first)
    assertEqual "qualifier range" [rangeSpan 1 3 1 4] (map snd (namePrefix first))
    case grouped of
      EGrouped _ EChain {} -> pure ()
      _ -> failTest "grouping was erased before fixity resolution"
  _ -> failTest "parser assigned precedence or lost the chain"

association :: IO ()
association = forM_ cases $ \(declarations, source, expected) ->
  assertRight "parse" (parseSourceUnit Nothing (declarations <> source <> ".")) $ \surface ->
    assertRight "elaborate" (normalizeSource surface) $ \(prepared, _) ->
      assertEqual source [expected] (expressionShapes (prepared))
  where
    left = "operator %% precedence 4 left. (%%) = \\(left, right) -> left. "
    right = "operator ^^ precedence 4 right. (^^) = \\(left, right) -> left. "
    cases =
      [ ("", "a + b * c", "(a+(b*c))"),
        ("", "a * b + c", "((a*b)+c)"),
        ("", "a - b - c", "((a-b)-c)"),
        ("", "a $ b $ c", "(a$(b$c))"),
        ("", "(a + b) * c", "((a+b)*c)"),
        (left, "a %% b %% c", "((a%%b)%%c)"),
        (right, "a ^^ b ^^ c", "(a^^(b^^c))"),
        (left <> right, "a %% b ^^ c", "((a%%b)^^c)"),
        (left <> right, "a ^^ b %% c", "(a^^(b%%c))"),
        (left <> right, "a ^^ b * c %% d", "(a^^((b*c)%%d))"),
        ("operator %% precedence 99. (%%) = \\(left, right) -> left. ", "a + b %% c * d", "(a+((b%%c)*d))"),
        ("operator %% tier 5. (%%) = \\(left, right) -> left. ", "a %% b %% c", "(a%%(b%%c))")
      ]

nonAssociative :: IO ()
nonAssociative = do
  let declaration = "operator %% precedence 4 nonassoc. (%%) = \\(left, right) -> left.\n"
  forM_ ["a %% b %% c.", "a %% b + c.", "a + b %% c.", "a %% b * c %% d."] $ \source ->
    assertRight "parse chain" (parseSourceUnit Nothing (declaration <> source)) $ \surface ->
      case normalizeSource surface of
        Left diagnostic -> case (diagnosticPrimarySpan diagnostic, firstSecondarySpan diagnostic) of
          (Just _, Just _) -> pure ()
          _ -> failTest "non-associative conflict lost its locations"
        Right _ -> failTest "non-associative chain was accepted"
  forM_ ["(a %% b) %% c.", "a %% (b %% c)."] $ \source ->
    assertRight "grouped chain" (parseSourceUnit Nothing (declaration <> source)) $ \surface ->
      assertRight "explicit grouping" (normalizeSource surface) (const (pure ()))

visibility :: IO ()
visibility = do
  let imported = OperatorInfo "%%" 4 AssocLeft
  assertRight "early import" (parseSourceUnit Nothing "import Ops as M. a M::%% b.") $ \surface ->
    assertRight "imported chain" (normalizeImported "%%" imported surface) (const (pure ()))
  case parseSourceUnit Nothing "a M::%% b.\nimport Ops as M." of
    Left _ -> pure ()
    Right _ -> failTest "a later import was accepted"
  assertRight "later declaration" (parseSourceUnit Nothing "a %% b. operator %% tier 2.") $ \surface ->
    case normalizeSource surface of
      Left _ -> pure ()
      Right _ -> failTest "a later declaration was visible too early"

authoredFixities :: IO ()
authoredFixities =
  let source = "import Ops as M. operator %% tier 2. (%%) = \\(x, y) -> x. a M::^^ b %% c."
   in assertRight "parse" (parseSourceUnit Nothing source) $ \surface ->
        assertRight "elaborate" (normalizeImported "^^" (OperatorInfo "^^" 2 AssocRight) surface) $ \(_, authored) ->
          assertEqual "authored fixities" [OperatorInfo "%%" 4 AssocLeft] authored

longChain :: IO ()
longChain =
  let source = (Text.intercalate " + " (replicate 5000 "x") <> ".")
   in assertRight "parse long chain" (parseSourceUnit Nothing source) $ \surface ->
        assertRight "reduce long chain" (normalizeSource surface) $ \(prepared, _) ->
          case prepared of
            (sourceEntries -> [SourceExpression value]) -> assertEqual "operator count" 4999 (count value)
            _ -> failTest "lost long expression"
  where
    count (EApply _ (EApply _ (EVar _ _) left) right) = 1 + count left + count right
    count _ = 0 :: Int

expressionShapes :: ResolvedScope -> [Text]
expressionShapes scope = [shape expression | SourceExpression expression <- sourceEntries scope]

shape :: Expr 'Resolved -> Text
shape expression = case expression of
  EApply _ (EApply _ (EVar _ symbol) left) right -> "(" <> shape left <> operatorSpelling symbol <> shape right <> ")"
  EVar _ name -> resolvedNameMemberText (selectedName name)
  _ -> Text.pack (show expression)

operatorSpelling :: SelectedOccurrence -> Text
operatorSpelling symbol =
  fromMaybe
    ( case resolvedNameMemberText (selectedName symbol) of
        "add" -> "+"
        "multiply" -> "*"
        "subtract" -> "-"
        "apply" -> "$"
        other -> other
    )
    (selectedOperatorSpelling symbol)

normalizeSource :: ParsedSource -> Either Diagnostic (ResolvedScope, [OperatorInfo])
normalizeSource surface = do
  unit <- prepareStandaloneUnit surface
  ambient <- fixtureAmbient
  let context = ResolutionContext (StandaloneSourceUnit standaloneModulePath) ambient emptyImportScope
  (_, body, _, local, _) <- resolveSourceUnitBody context Seq.empty unit
  pure (body, Map.elems (moduleOperators local))

normalizeImported :: Identifier -> OperatorInfo -> ParsedSource -> Either Diagnostic (ResolvedScope, [OperatorInfo])
normalizeImported symbol info surface = do
  unit <- prepareStandaloneUnit surface
  ambient <- fixtureAmbient
  let path = SourceIdentity.mkModulePath ("Ops" :| [])
      selected = resolvedImportedName path ValueNamespace symbol
      reference = LexicalReference (BinderId (NamedSourceUnit path, NodeId 0))
      exports = selected <$ inventoryFixture [ModuleExport ValueNamespace (identifierText symbol)]
      facts = (ModuleTerm (Declaration reference selected) (Just info) <$ exports)
  scope <- validateImportBindings "<standalone>" standaloneModulePath (sourceUnitImports unit) (Map.singleton path facts)
  let context = ResolutionContext (StandaloneSourceUnit standaloneModulePath) ambient scope
  let operators =
        Seq.fromList
          [(moduleImportSpan declaration, QualifiedName symbol () [("M", ())], info) | declaration <- sourceUnitImports unit]
  (_, body, _, local, _) <- resolveSourceUnitBody context operators unit
  pure (body, Map.elems (moduleOperators local))

-- Real declarations isolate association from unrelated name errors.
fixtureAmbient :: Either Diagnostic ModuleNames
fixtureAmbient =
  preludeNames
    <$> preparePrelude
      ( PreludeExplicit
          (mkSourceFile "<operator-fixture>")
          "a = 1. b = 2. c = 3. d = 4. x = 1. y = 2. add = __kernel_addInt64. subtract = __kernel_subtractInt64. multiply = __kernel_multiplyInt64. apply = \\(f, x) -> f x."
      )

conflictBeforeOperand :: IO ()
conflictBeforeOperand =
  let source = "operator %% precedence 4 nonassoc. (%%) = \\(left, right) -> left. a %% b %% (x ^^ y)."
   in assertRight "parse" (parseSourceUnit Nothing source) $ \surface ->
        case normalizeSource surface of
          Left diagnostic -> assertContains "first error" "non-associative" (diagnosticSummary diagnostic)
          Right _ -> failTest "invalid chain was accepted"
