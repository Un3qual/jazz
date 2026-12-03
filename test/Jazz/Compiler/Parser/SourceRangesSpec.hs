{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (evaluate)
import Control.Monad.Trans.State.Strict (evalState)
import Data.Char (chr)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.AST
  ( Expr (..),
    FrontendPhase (..),
    MatchRow (..),
    NominalDeclaration (..),
    ParsedSource (..),
    Pattern (..),
    Statement (..),
    expressionNode,
    patternNode,
  )
import Jazz.Compiler.Checking.Result (CheckResult (..))
import Jazz.Compiler.Diagnostics (SourceSpan (..), diagnosticPrimarySpan, qualifySourceSpan, sourceSpanEnd, sourceSpanStart)
import Jazz.Compiler.Diagnostics.Render (renderDiagnostic)
import Jazz.Compiler.Diagnostics.Warnings (defaultWarningSettings)
import Jazz.Compiler.Driver (CompilerOptions (..), compileErrors, compileSource, defaultCompilerOptions)
import Jazz.Compiler.Identity (selectedName)
import Jazz.Compiler.Lowering (initialLoweringState, loweredScopeCode)
import Jazz.Compiler.Modules.Compiler (CompiledModule (..), compileResolvedModule)
import Jazz.Compiler.Modules.Identity (mkSourceFile, moduleIdentity, standaloneModulePath)
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Modules.Interface (emptyCompileInputs)
import Jazz.Compiler.Modules.Resolved (importedModule, resolvedModuleDeclarations, resolvedModuleScope)
import Jazz.Compiler.Modules.Resolver.Imports (validateImportBindings)
import Jazz.Compiler.Name (renderName)
import Jazz.Compiler.Parser (parseSourceUnit)
import Jazz.Compiler.Parser.Lexer (LexedSource (..), Token (..), tokenizeDetailed)
import Jazz.Compiler.Parser.TestSupport (parsePatternTokens, tokenize)
import Jazz.Compiler.Prelude (PreludeSource (..))
import qualified Jazz.Compiler.Runtime.Executable as Code
import Jazz.Compiler.SourceSpan (mkSourcePath, pointSpan, rangeSpan, sourcePathFilePath, sourceSpanSortKey)
import Jazz.Compiler.SourceUnit (prepareSourceUnit, sourceUnitImports)
import Jazz.TestCore (SourceEntry (..), resolveFixture, resolveParsedModule, resolveSourceFixture, sourceEntries)
import Jazz.TestHarness (assertContains, assertEqual, assertRight, failTest, firstSecondarySpan, noPreludeOptions, runTestSuite)

main :: IO ()
main =
  runTestSuite
    "SourceRanges"
    [ ("lexemes include Unicode and original escape spellings", lexemeExtent),
      ("token columns preserve Unicode display widths and physical tab stops", tokenColumns),
      ("multiline expressions retain nested delimiters and exclude trivia", nestedExtents),
      ("application and infix intermediate nodes have complete extents", applicationExtents),
      ("explicit type argument range survives lowering", typeApplicationExtent),
      ("nested patterns retain delimiters and constructor extents", patternExtents),
      ("or-pattern roots cover every alternative without changing child ranges", orPatternExtents),
      ("qualified constructor roots cover arguments while preserving member anchors", qualifiedPatternExtents),
      ("or-pattern extents survive lowering analysis and coverage diagnostics", patternRangePropagation),
      ("lambda unit parameters and pattern clauses retain ranges", lambdaExtents),
      ("lowering reindexing and analysis preserve expression ranges", lowerAndAnalyze),
      ("parser diagnostics expose the offending token range", parserDiagnosticRange),
      ("EOF and literal errors preserve the offending source position", failureLocations),
      ("prelude resolution retains the declaration range", preludeDiagnosticRanges),
      ("import alias collision diagnostics retain both ranges", importDiagnosticRanges),
      ("qualification preserves endpoints and point projection is explicit", qualifyRanges),
      ("shared source paths preserve characters ordering and unused location demand", sharedSourcePaths)
    ]

lexemeExtent :: IO ()
lexemeExtent = assertRight "tokenize" (tokenize "αβ \"😀\\n\"\n\t42") $ \tokens ->
  assertEqual
    "lexeme ranges"
    [rangeSpan 1 1 1 3, rangeSpan 1 4 1 10, rangeSpan 2 9 2 11]
    (map tokenSpan tokens)

tokenColumns :: IO ()
tokenColumns =
  assertRight "tokenize columns" (tokenizeDetailed "𐐀x\t+\t\"a\t😀\" 1.25f32\r\n\t'\t'::变量x # tail\r\n\t") $ \source -> do
    assertEqual
      "exclusive token endpoints"
      [ rangeSpan 1 1 1 3,
        rangeSpan 1 9 1 10,
        rangeSpan 1 17 1 28,
        rangeSpan 1 29 1 36,
        rangeSpan 2 9 2 18,
        rangeSpan 2 18 2 20,
        rangeSpan 2 20 2 25
      ]
      (map tokenSpan (lexedTokens source))
    assertEqual "EOF after ignored CRLF and tab" (pointSpan 3 9) (lexedEnd source)

expression :: Text -> (Expr 'Parsed -> IO ()) -> IO ()
expression source check = assertRight "parse" (parseSourceUnit source) $ \program ->
  case parsedSourceBody program of
    [SExpr _ value] -> check value
    _ -> failTest ("expected single expression for " <> source <> ": " <> Text.pack (show program))

nestedExtents :: IO ()
nestedExtents = expression "[1,\n (2, 3)]   # ignored\n." $ \value -> do
  assertEqual "list range" (rangeSpan 1 1 2 9) (expressionNode value)
  case value of
    EList _ [one, tuple] -> do
      assertEqual "first element" (rangeSpan 1 2 1 3) (expressionNode one)
      assertEqual "tuple includes delimiters" (rangeSpan 2 2 2 8) (expressionNode tuple)
      case tuple of
        ETuple _ [two, three] ->
          assertEqual
            "tuple children"
            [rangeSpan 2 3 2 4, rangeSpan 2 6 2 7]
            (map expressionNode [two, three])
        _ -> failTest "expected pair"
    _ -> failTest "expected list"

applicationExtents :: IO ()
applicationExtents = do
  expression "f x y." $ \value -> case value of
    EApply _ partial argument -> do
      assertEqual "whole application" (rangeSpan 1 1 1 6) (expressionNode value)
      assertEqual "partial application" (rangeSpan 1 1 1 4) (expressionNode partial)
      assertEqual "last argument" (rangeSpan 1 5 1 6) (expressionNode argument)
    _ -> failTest "expected nested application"
  expression "1 + 2 * 3." $ \value -> case value of
    EChain _ _ ((_, two) :| [(_, three)]) -> do
      assertEqual "sum" (rangeSpan 1 1 1 10) (expressionNode value)
      assertEqual
        "unassociated operands"
        [rangeSpan 1 5 1 6, rangeSpan 1 9 1 10]
        (map expressionNode [two, three])
      assertRight
        "parse closed operator source"
        (parseSourceUnit "add = __kernel_addInt64. multiply = __kernel_multiplyInt64.\n1 + 2 * 3.")
        $ \closed -> case sourceEntries (resolvedModuleScope (resolveFixture closed)) of
          [_, _, SourceExpression (EApply _ (EApply _ (EVar _ symbol) _) productExpr)]
            | renderName (selectedName symbol) == "add" ->
                assertEqual "product after association" (rangeSpan 2 5 2 10) (expressionNode productExpr)
          _ -> failTest "expected associated sum"
    _ -> failTest "expected chain"
  expression "f (x) y." $ \value -> case value of
    EApply _ partial _ -> do
      assertEqual "grouped partial application" (rangeSpan 1 1 1 6) (expressionNode partial)
      assertEqual "whole grouped application" (rangeSpan 1 1 1 8) (expressionNode value)
    _ -> failTest "expected grouped application"
  expression "1 + (2)." $ \value -> case value of
    EChain _ _ ((_, right) :| []) -> do
      assertEqual "infix includes consumed grouping" (rangeSpan 1 1 1 8) (expressionNode value)
      assertEqual "grouped operand retains delimiters" (rangeSpan 1 5 1 8) (expressionNode right)
    _ -> failTest "expected grouped infix"
  assertRight
    "parse a grouped infix operand"
    (parseSourceUnit "add = __kernel_addInt64. multiply = __kernel_multiplyInt64.\n1 + (2) * 3.")
    $ \closed -> case sourceEntries (resolvedModuleScope (resolveFixture closed)) of
      [_, _, SourceExpression (EApply _ _ (EApply productAt (EApply _ _ literal) _))] -> do
        assertEqual "associated application includes grouping" (rangeSpan 2 5 2 12) productAt
        assertEqual "grouped operand keeps its token span" (rangeSpan 2 6 2 7) (expressionNode literal)
      _ -> failTest "expected associated sum with grouped literal"
  expression "[漢::thing]." $ \case
    EList _ [member] -> assertEqual "adjacent wide identifier qualification" (rangeSpan 1 2 1 11) (expressionNode member)
    _ -> failTest "expected qualified list member"
  expression "(123)." $ \value ->
    assertEqual "explicit grouping retains delimiters" (rangeSpan 1 1 1 6) (expressionNode value)

orPatternExtents :: IO ()
orPatternExtents =
  mapM_
    (\(source, root, children) -> assertPatternRanges source root children)
    [ ("Left x | Right x -> body", rangeSpan 1 1 1 17, [rangeSpan 1 1 1 7, rangeSpan 1 10 1 17]),
      ("(Left x) | (Right x) -> body", rangeSpan 1 2 1 21, [rangeSpan 1 2 1 8, rangeSpan 1 13 1 20]),
      ("x@Left a |\n x@Right a -> body", rangeSpan 1 1 2 11, [rangeSpan 1 1 1 9, rangeSpan 2 2 2 11]),
      ("Alias::Left x |\n Alias::Right x -> body", rangeSpan 1 8 2 16, [rangeSpan 1 8 1 14, rangeSpan 2 9 2 16]),
      ("True | False # ignored\n -> body", rangeSpan 1 1 1 13, [rangeSpan 1 1 1 5, rangeSpan 1 8 1 13])
    ]

qualifiedPatternExtents :: IO ()
qualifiedPatternExtents = do
  mapM_
    (\(source, root, children) -> assertPatternRanges source root children)
    [ ("Alias::Pair a b -> body", rangeSpan 1 8 1 16, [rangeSpan 1 13 1 14, rangeSpan 1 15 1 16]),
      ("Alias::Pair (a, b)\n [x] -> body", rangeSpan 1 8 2 5, [rangeSpan 1 13 1 19, rangeSpan 2 2 2 5]),
      ("alias@Alias::Pair a b -> body", rangeSpan 1 1 1 22, [rangeSpan 1 14 1 22]),
      ("Alias::None -> body", rangeSpan 1 8 1 12, []),
      ("(Alias::None) -> body", rangeSpan 1 9 1 13, []),
      ("Pair Alias::None x -> body", rangeSpan 1 1 1 19, [rangeSpan 1 13 1 17, rangeSpan 1 18 1 19])
    ]
  expression "case pair of { | Alias::Pair a b -> a. }." $ \case
    ECase _ _ _ (MatchRow _ (value@PConstructor {} :| []) _ _ :| []) ->
      assertEqual
        "qualified constructor range after lowering"
        (rangeSpan 1 25 1 33)
        (patternNode value)
    _ -> failTest "expected qualified constructor pattern"

assertPatternRanges :: Text -> SourceSpan -> [SourceSpan] -> IO ()
assertPatternRanges source expectedRoot expectedChildren =
  assertRight "lex pattern range" (tokenize source) $ \tokens ->
    assertRight "parse pattern range" (parsePatternTokens tokens) $ \(value, _) -> do
      assertEqual source expectedRoot (patternNode value)
      let children = case value of
            POr _ alternatives -> alternatives
            PConstructor _ _ arguments -> arguments
            PAs _ _ nested -> [nested]
            _ -> []
      assertEqual "child ranges" expectedChildren (map patternNode children)

patternRangePropagation :: IO ()
patternRangePropagation = do
  let source = "data Choice = Left Int | Right Int.\ncase Left 1 of {\n | Left x |\n   Right x -> x.\n}."
      expected = map (qualifySourceSpan "<standalone>") [rangeSpan 3 4 4 11, rangeSpan 3 4 3 10, rangeSpan 4 4 4 11]
      spans core = case (resolvedModuleDeclarations core, sourceEntries (resolvedModuleScope core)) of
        ( [(_, NominalData {})],
          [SourceExpression (ECase _ _ _ (MatchRow _ (patternValue :| []) _ _ :| []))]
          ) -> case patternValue of
            POr node alternatives -> node : map patternNode alternatives
            _ -> []
        _ -> []
  assertRight "resolve alternative ranges" (resolveSourceFixture source) $ \resolved -> do
    assertEqual "resolved pattern ranges" expected (spans resolved)
    case evalState (compileResolvedModule (emptyCompileInputs defaultWarningSettings) False mempty resolved) initialLoweringState of
      CheckComplete _ _ -> pure ()
      CheckRejected diagnostics -> fail (show diagnostics)
  let unreachable =
        "data Choice = Left Int | Right Int.\ncase Left 1 of {\n | _ -> 1.\n | Left x |\n   Right x -> x.\n}."
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions unreachable
  assertEqual
    "unreachable alternative diagnostic range"
    [Just (qualifySourceSpan "<standalone>" (rangeSpan 4 2 5 17))]
    (map diagnosticPrimarySpan (compileErrors result))

patternExtents :: IO ()
patternExtents = assertRight "lex pattern" (tokenize "Pair (a, b) [x] -> body") $ \tokens ->
  assertRight "parse pattern" (parsePatternTokens tokens) $ \(value, _) -> do
    assertEqual "constructor" (rangeSpan 1 1 1 16) (patternNode value)
    case value of
      PConstructor _ _ [tuple, list] ->
        assertEqual
          "nested patterns"
          [rangeSpan 1 6 1 12, rangeSpan 1 13 1 16]
          (map patternNode [tuple, list])
      _ -> failTest "expected constructor pattern"

lowerAndAnalyze :: IO ()
lowerAndAnalyze = assertRight "parse" (parseSourceUnit "[1,\n 2].") $ \surface -> do
  let expected = [rangeSpan 1 1 2 4, rangeSpan 1 2 1 3, rangeSpan 2 2 2 3]
      spans core = case sourceEntries (resolvedModuleScope core) of
        [SourceExpression (EList node [ELit firstNode _, ELit secondNode _])] ->
          [node, firstNode, secondNode]
        _ -> []
      executableSpans artifact = case Code.scopeFinal (loweredScopeCode (compiledModuleScope artifact)) of
        Just (Code.Code at (Code.List [Code.Code first _, Code.Code second _])) -> [at, first, second]
        _ -> []
      check locations resolved = do
        assertEqual "resolved ranges" locations (spans resolved)
        case evalState (compileResolvedModule (emptyCompileInputs defaultWarningSettings) False mempty resolved) initialLoweringState of
          CheckComplete _ artifact -> assertEqual "executable ranges" locations (executableSpans artifact)
          CheckRejected diagnostics -> fail (show diagnostics)
  check expected (resolveFixture surface)
  let identity = moduleIdentity standaloneModulePath (mkSourceFile "Main.jz")
  assertRight "resolve qualified module" (resolveParsedModule identity surface) $ \resolved ->
    check (map (qualifySourceSpan "Main.jz") expected) resolved

qualifyRanges :: IO ()
qualifyRanges = do
  let range = rangeSpan 2 3 4 5
  assertEqual "qualified range" ((qualifySourceSpan "Main.jz" (rangeSpan 2 3 4 5))) (qualifySourceSpan "Main.jz" range)
  assertEqual "total endpoint" (Just (4, 5)) (sourceSpanEnd range)
  assertEqual "legacy point" Nothing (sourceSpanEnd (pointSpan 2 3))
  assertEqual "explicit projection" ((qualifySourceSpan "Main.jz" (pointSpan 2 3))) (sourceSpanStart (qualifySourceSpan "Main.jz" range))
  assertEqual "structural equality retains extent" False (range == pointSpan 2 3)

sharedSourcePaths :: IO ()
sharedSourcePaths = do
  let paths =
        ["", "Main.jz", "a\NULb", "a\n\tb", "a\\b", "src/λ漢😀.jz"]
          <> map (pure . chr) [0xd7ff, 0xd800, 0xdfff, 0xe000, 0x10000, 0x10ffff]
      locate path = qualifySourceSpan (mkSourcePath path) (pointSpan 1 2)
  mapM_
    ( \path -> do
        assertEqual "path round trip" path (sourcePathFilePath (mkSourcePath path))
        assertEqual "path rendering" (show (Just path)) (show (spanSourcePath (locate path)))
    )
    paths
  mapM_
    ( \(left, right) -> do
        assertEqual "span ordering" (compare left right) (compare (locate left) (locate right))
        assertEqual
          "location ordering"
          (compare left right)
          (compare (sourceSpanSortKey (locate left)) (sourceSpanSortKey (locate right)))
    )
    [(left, right) | left <- paths, right <- paths]
  line <- evaluate (spanLine (qualifySourceSpan (mkSourcePath (error "unused source path")) (pointSpan 7 9)))
  assertEqual "unused path remains lazy" 7 line

lambdaExtents :: IO ()
lambdaExtents = do
  expression "\\() -> 1." $ \value -> case value of
    EFunction _ () () (MatchRow _ (unit :| []) Nothing body :| []) -> do
      assertEqual "lambda" (rangeSpan 1 1 1 9) (expressionNode value)
      assertEqual "unit parameter" (rangeSpan 1 2 1 4) (patternNode unit)
      assertEqual "body" (rangeSpan 1 8 1 9) (expressionNode body)
    _ -> failTest "expected unit lambda"
  expression "\\{ | (True) -> (1). | (False) -> 2. }." $ \value -> case value of
    EFunction _ () () (MatchRow firstSpan _ _ _ :| [MatchRow secondSpan _ _ _]) -> do
      assertEqual "pattern lambda" (rangeSpan 1 1 1 38) (expressionNode value)
      assertEqual "clause extents" [rangeSpan 1 4 1 20, rangeSpan 1 21 1 36] [firstSpan, secondSpan]
    _ -> failTest "expected pattern lambda"

parserDiagnosticRange :: IO ()
parserDiagnosticRange = do
  case parseSourceUnit "[1,\n ] ." of
    Left diagnostic -> assertEqual "offending delimiter" (Just (rangeSpan 2 2 2 3)) (diagnosticPrimarySpan diagnostic)
    Right _ -> failTest "expected missing list element diagnostic"
  case parseSourceUnit "case 0.5 of {\n  | 0.5 -> 1.\n}.\n10." of
    Left diagnostic -> do
      assertEqual "fractional pattern range" (Just (rangeSpan 2 5 2 8)) (diagnosticPrimarySpan diagnostic)
      assertContains "fractional pattern reason" "fractional literal patterns are not supported" (renderDiagnostic diagnostic)
    Right _ -> failTest "expected fractional pattern diagnostic"
  case resolveSourceFixture "data Choice = Same |\n  Same Int." of
    Left diagnostic -> assertEqual "duplicate constructor declaration" (Just ((qualifySourceSpan "<standalone>" (rangeSpan 2 3 2 7)))) (diagnosticPrimarySpan diagnostic)
    Right _ -> failTest "expected duplicate constructor diagnostic"
  case resolveSourceFixture "data Pair a\n  a = Pair a." of
    Left diagnostic -> do
      let located = Just . qualifySourceSpan "<standalone>"
      assertEqual "repeated type parameter" (located (rangeSpan 2 3 2 4)) (diagnosticPrimarySpan diagnostic)
      assertEqual "first type parameter" (located (rangeSpan 1 11 1 12)) (firstSecondarySpan diagnostic)
    Right _ -> failTest "expected duplicate type parameter diagnostic"

typeApplicationExtent :: IO ()
typeApplicationExtent = expression "f @Bool." $ \value -> do
  assertEqual "type application expression" (rangeSpan 1 1 1 8) (expressionNode value)
  case value of
    ETypeApplication _ _ surfaceArgument _ ->
      assertEqual "type argument includes introducer" (rangeSpan 1 3 1 8) surfaceArgument
    _ -> failTest "expected explicit type application"
  assertRight
    "parse closed type application"
    (parseSourceUnit "f = \\(item) -> item.\nf @Bool.")
    $ \closed -> case sourceEntries (resolvedModuleScope (resolveFixture closed)) of
      [_, SourceExpression (ETypeApplication _ _ argument _)] ->
        assertEqual "resolved type argument range" (rangeSpan 2 3 2 8) argument
      _ -> failTest "expected resolved type application"

preludeDiagnosticRanges :: IO ()
preludeDiagnosticRanges = do
  result <- compileSource SourceIdentity.standaloneSourceFile (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") "data Choice = Same |\n  Same Int."}) "1."
  case compileErrors result of
    [diagnostic] -> assertEqual "prelude resolution range" (Just ((qualifySourceSpan "<explicit-prelude>" (rangeSpan 2 3 2 7)))) (diagnosticPrimarySpan diagnostic)
    _ -> failTest "expected duplicate constructor diagnostic"

importDiagnosticRanges :: IO ()
importDiagnosticRanges =
  assertRight "parse imports" (parseSourceUnit "import Lib::One as Same.\nimport Lib::Two as Same.") $ \surface ->
    assertRight "prepare imports" (prepareSourceUnit (moduleIdentity standaloneModulePath (mkSourceFile "Main.jz")) surface) $ \coreModule ->
      case validateImportBindings
        "Main.jz"
        standaloneModulePath
        (sourceUnitImports coreModule)
        (Map.fromList [(importedModule declaration, mempty) | declaration <- sourceUnitImports coreModule]) of
        Left diagnostic -> do
          assertEqual "import primary" (Just ((qualifySourceSpan "Main.jz" (rangeSpan 2 1 2 7)))) (diagnosticPrimarySpan diagnostic)
          assertEqual "import related" (Just ((qualifySourceSpan "Main.jz" (rangeSpan 1 1 1 7)))) (firstSecondarySpan diagnostic)
        Right _ -> failTest "expected duplicate import alias diagnostic"

failureLocations :: IO ()
failureLocations = do
  case parseSourceUnit "x = [1,\n# trailing comment\n\t" of
    Left diagnostic -> assertEqual "EOF includes ignored source" (Just (pointSpan 3 9)) (diagnosticPrimarySpan diagnostic)
    Right _ -> failTest "expected EOF error"
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions "x = [99999.0f16]."
  case compileErrors result of
    [diagnostic] ->
      assertEqual
        "literal retains its own extent"
        (Just (qualifySourceSpan "<standalone>" (rangeSpan 1 6 1 16)))
        (diagnosticPrimarySpan diagnostic)
    diagnostics -> failTest ("expected one literal error, got " <> Text.pack (show diagnostics))
  grouped <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions "x : Int8.\nx = ((\n  128\n))."
  assertEqual
    "grouped integer range error retains its token extent"
    [Just (qualifySourceSpan "<standalone>" (rangeSpan 3 3 3 6))]
    (map diagnosticPrimarySpan (compileErrors grouped))
