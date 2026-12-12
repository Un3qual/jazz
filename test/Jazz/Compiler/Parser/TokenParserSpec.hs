{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Applicative ((<|>))
import qualified Data.Text as Text
import Jazz.Compiler.Diagnostics
  ( diagnosticPrimarySpan,
    diagnosticSummary,
  )
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.FractionalLiteral (mkFractionalLiteralSource)
import Jazz.Compiler.Keywords (Keyword (..))
import Jazz.Compiler.Parser.Failure
  ( ParserEncountered (..),
    ParserFailure (..),
    ParserFailureReason (..),
    parserFailureDiagnostic,
  )
import Jazz.Compiler.Parser.Lexer
  ( LexedSource (..),
    Token (..),
    TokenKind (..),
    tokenizeDetailed,
  )
import Jazz.Compiler.Parser.TestSupport
  ( lexSource,
    runTokenParserPrefix,
    runTokenStreamParserPrefixDetailed,
    tokenStreamToList,
    tokenize,
  )
import Jazz.Compiler.Parser.TokenParser
  ( Parser,
    parseToken,
    runTokenParserDetailed,
    withConsumedSpan,
    withParsedSpan,
  )
import Jazz.Compiler.Parser.TokenStream
  ( TokenStream,
    tokenStreamFromList,
  )
import Jazz.Compiler.SourceSpan (SourceSpan (..), pointSpan, rangeSpan)
import Jazz.Compiler.TypeRepresentation (NumericType (NumericFloat32))
import Jazz.TestHarness
  ( NamedTest,
    assertContains,
    assertEqual,
    failTest,
    runTestSuite,
  )
import Text.Megaparsec (Stream (takeN_))

main :: IO ()
main = runTestSuite "TokenParser" tests

tests :: [NamedTest]
tests =
  [ ("reserves declaration and export keywords", testReservedKeywords),
    ("takes maximal operator runs", testMaximalOperators),
    ("keeps complete numeric lexemes", testCompleteNumbers),
    ("runs a Megaparsec token parser over lexer tokens", testRunTokenParser),
    ("parsed spans use a lazy fallback only for empty consumption", testParsedSpanFallback),
    ("range adapters preserve unused metadata and payload demand", testRangeAdapterDemand),
    ("prefix parser returns the unconsumed token stream", testRunTokenParserPrefixReturnsRemainder),
    ("indexed prefix parser returns an exact shared remainder", testIndexedPrefixParserReturnsRemainder),
    ("nonpositive token requests produce an empty chunk without demanding input", testEmptyTokenChunk),
    ("detailed token failures preserve expected and found syntax", testDetailedTokenFailure),
    ("detailed end-of-input failures have no token span", testDetailedEndOfInputFailure),
    ("detailed trailing-token failures preserve the offending token", testDetailedTrailingTokenFailure),
    ("token alternatives preserve consumption and exact error ranges", testTokenAlternativeConsumption),
    ("trailing-token diagnostics preserve the offending token", testTrailingTokenDiagnostic),
    ("tokenizes then as a reserved keyword", testTokenizesThenKeyword),
    ("tokenizes value as a reserved keyword", testTokenizesValueKeyword),
    ("tokenizes Char and Text literals", testTokenizesCharAndTextLiterals),
    ("decodes Char and Text escapes", testDecodesCharAndTextEscapes),
    ("preserves derived and zero-padded lexemes", testPreservesDerivedAndZeroPaddedLexemes),
    ("preserves quoted literal lexemes and spans", testPreservesQuotedLiteralLexemesAndSpans),
    ("preserves quoted chunk boundaries and Unicode positions", testQuotedChunkBoundaries),
    ("preserves first-character lexer dispatch contracts", testFirstCharacterLexerDispatch),
    ("preserves standalone and signed-looking minus adjacency", testMinusAdjacency),
    ("accepts ignored input terminated by end of input", testIgnoredInputAtEndOfInput),
    ("preserves lexer dispatch failure diagnostics", testLexerDispatchFailureDiagnostics),
    ("rejects malformed Char and Text literals", testRejectsMalformedCharAndTextLiterals),
    ("renders token parser diagnostics with token spans", testTokenParserDiagnostic),
    ("renders expected Char and Text tokens in diagnostics", testLiteralTokenParserDiagnostics),
    ("renders invalid character lexer diagnostics", testInvalidCharacterLexerDiagnostic)
  ]

testEmptyTokenChunk :: IO ()
testEmptyTokenChunk = mapM_ check [-1, 0]
  where
    check requested = case takeN_ requested (error "empty chunk demanded input" :: TokenStream) of
      Just (chunk, _) -> assertEqual "empty token chunk" [] (tokenStreamToList chunk)
      Nothing -> failTest "nonpositive token request returned Nothing"

testReservedKeywords :: IO ()
testReservedKeywords = do
  tokens <- lexSource "class impl operator of value type constructor"
  assertEqual "reserved keywords" (replicate 7 False) (map ordinaryIdentifier tokens)
  where
    ordinaryIdentifier token = case tokenKind token of
      TIdentifier _ -> True
      _ -> False

testMaximalOperators :: IO ()
testMaximalOperators = do
  tokens <- lexSource "<=+ ==+ $+ -> => = :: : @"
  assertEqual
    "maximal operators"
    ["<=+", "==+", "$+", "->", "=>", "=", "::", ":", "@"]
    (map tokenLexeme tokens)

testCompleteNumbers :: IO ()
testCompleteNumbers = do
  tokens <- lexSource "001.020f32 3.0f16 4.0f64 1. 2 . 3 4.0 f32"
  assertEqual
    "complete numeric lexemes"
    ["001.020f32", "3.0f16", "4.0f64", "1", ".", "2", ".", "3", "4.0", "f32"]
    (map tokenLexeme tokens)

testRunTokenParser :: IO ()
testRunTokenParser = do
  tokens <- lexSource "entry = 42."
  assertEqual
    "parsed token stream"
    (Right ("entry", TEquals, 42, TDot))
    ( runTokenParserDetailed
        "token parser spec"
        ((,,,) <$> parseEntry <*> parseTokenKind TEquals <*> parseInteger <*> parseTokenKind TDot)
        tokens
    )

testParsedSpanFallback :: IO ()
testParsedSpanFallback = do
  assertEqual
    "empty consumption uses the fallback"
    (Right (pointSpan 3 7, ()))
    (runTokenParserDetailed "empty span" (withParsedSpan (pointSpan 3 7) (pure ())) [])
  tokens <- either (failTest . renderDiagnostic) pure (tokenize "\n  module")
  assertEqual
    "consumed range does not demand the fallback"
    (Right (rangeSpan 2 3 2 9, TKeyword KeywordModule))
    ( runTokenParserDetailed
        "consumed span"
        ( withParsedSpan
            (error "consumed parser demanded the fallback")
            (tokenKind <$> parseToken (TKeyword KeywordModule))
        )
        tokens
    )

testRangeAdapterDemand :: IO ()
testRangeAdapterDemand = do
  let at = SourceSpan 3 7 (error "unused endpoint") (error "unused source path")
      tokens = [Token TDot (error "unused lexeme") at]
      value = 17 <$ parseToken TDot :: Parser Int
      run parser = runTokenParserDetailed "range demand" parser tokens
  assertEqual
    "unused consumed span fields"
    (Right 17)
    (run (withConsumedSpan (\_ result -> result) value))
  assertEqual
    "unused parsed span and fallback"
    (Right 17)
    (run (snd <$> withParsedSpan (error "unused fallback") value))
  assertEqual
    "empty consumption skips locate"
    (Right 17)
    ( runTokenParserDetailed
        "empty range"
        (withConsumedSpan (error "empty locate") (pure (17 :: Int)))
        []
    )
  assertEqual
    "empty range leaves its payload deferred"
    (Right (pointSpan 3 7))
    ( runTokenParserDetailed
        "empty payload"
        (fst <$> withParsedSpan (pointSpan 3 7) (pure (error "unused payload" :: Int)))
        []
    )

testRunTokenParserPrefixReturnsRemainder :: IO ()
testRunTokenParserPrefixReturnsRemainder = do
  tokens <- lexSource "entry."
  assertEqual
    "prefix result"
    (Right ("entry", [TDot]))
    (fmap (fmap (map tokenKind)) (runTokenParserPrefix "identifier prefix" parseEntry tokens))

testIndexedPrefixParserReturnsRemainder :: IO ()
testIndexedPrefixParserReturnsRemainder = do
  tokens <- lexSource "entry. trailing."
  assertEqual
    "indexed prefix result"
    (Right ("entry", [TDot, TIdentifier "trailing", TDot]))
    ( fmap
        (fmap (map tokenKind . tokenStreamToList))
        ( runTokenStreamParserPrefixDetailed
            "indexed identifier prefix"
            parseEntry
            (tokenStreamFromList tokens)
        )
    )

testDetailedTokenFailure :: IO ()
testDetailedTokenFailure = do
  tokens <- lexSource "entry 42."
  assertEqual
    "detailed token failure"
    ( Left
        ParserFailure
          { parserFailureSpan = Just (pointSpan 1 7),
            parserFailureReason =
              ExpectedSyntax
                ["'='"]
                (ParserFoundToken "42")
          }
    )
    (runTokenParserDetailed "token parser spec" (parseEntry *> parseTokenKind TEquals) tokens)

testDetailedEndOfInputFailure :: IO ()
testDetailedEndOfInputFailure = do
  tokens <- lexSource "entry"
  assertEqual
    "detailed end-of-input failure"
    ( Left
        ParserFailure
          { parserFailureSpan = Nothing,
            parserFailureReason = ExpectedSyntax ["'='"] ParserEndOfInput
          }
    )
    (runTokenParserDetailed "token parser spec" (parseEntry *> parseTokenKind TEquals) tokens)

testDetailedTrailingTokenFailure :: IO ()
testDetailedTrailingTokenFailure = do
  tokens <- lexSource "entry 42."
  assertEqual
    "detailed trailing-token failure"
    ( Left
        ParserFailure
          { parserFailureSpan = Just (pointSpan 1 7),
            parserFailureReason =
              ExpectedSyntax
                ["end of input"]
                (ParserFoundToken "42")
          }
    )
    (runTokenParserDetailed "token parser spec" parseEntry tokens)

testTokenAlternativeConsumption :: IO ()
testTokenAlternativeConsumption =
  case tokenize "entry 42" of
    Left diagnostic -> failTest (renderDiagnostic diagnostic)
    Right tokens -> do
      assertEqual
        "non-consuming mismatch permits the next alternative"
        (Right (TInt 42))
        (runTokenParserDetailed "alternative" ((parseTokenKind TEquals <|> (TEquals <$ parseEntry)) *> parseTokenKind (TInt 42)) tokens)
      assertEqual
        "consumed identifier commits the failure and retains its range"
        (Left (ParserFailure (Just (rangeSpan 1 7 1 9)) (ExpectedSyntax ["'='"] (ParserFoundToken "42"))))
        (runTokenParserDetailed "committed alternative" ((parseEntry *> parseTokenKind TEquals) <|> (TEquals <$ parseEntry <* parseTokenKind (TInt 42))) tokens)
      assertEqual
        "tied alternatives keep a useful expected/found diagnostic and range"
        (Left (ParserFailure (Just (rangeSpan 1 7 1 9)) (ExpectedSyntax ["'('", "'='"] (ParserFoundToken "42"))))
        (runTokenParserDetailed "tied alternatives" (parseEntry *> (parseTokenKind TEquals <|> parseTokenKind TLParen)) tokens)

testTrailingTokenDiagnostic :: IO ()
testTrailingTokenDiagnostic = do
  tokens <- lexSource "entry 42."
  case runTokenParserDetailed "token parser spec" parseEntry tokens of
    Left failure -> do
      let diagnostic = parserFailureDiagnostic failure
      assertEqual "trailing-token diagnostic span" (Just (pointSpan 1 7)) (diagnosticPrimarySpan diagnostic)
      assertContains "trailing-token diagnostic summary" "expected end of input, found '42'" (diagnosticSummary diagnostic)
    Right value ->
      failTest ("expected trailing-token diagnostic, got " <> value)

testTokenizesThenKeyword :: IO ()
testTokenizesThenKeyword = do
  tokens <- lexSource "if condition then yes else no"
  assertEqual
    "conditional keyword token kinds"
    [(TKeyword KeywordIf), TIdentifier "condition", (TKeyword KeywordThen), TIdentifier "yes", (TKeyword KeywordElse), TIdentifier "no"]
    (map tokenKind tokens)

testTokenizesValueKeyword :: IO ()
testTokenizesValueKeyword = do
  tokens <- lexSource "value answer"
  assertEqual
    "value keyword token kinds"
    [(TKeyword KeywordValue), TIdentifier "answer"]
    (map tokenKind tokens)

testTokenizesCharAndTextLiterals :: IO ()
testTokenizesCharAndTextLiterals = do
  tokens <- lexSource "'a' \"Jazz\"."
  assertEqual
    "Char/Text token kinds"
    [TChar 'a', TText "Jazz", TDot]
    (map tokenKind tokens)

testDecodesCharAndTextEscapes :: IO ()
testDecodesCharAndTextEscapes = do
  tokens <- lexSource "'\\n' \"quote: \\\"; scalar: \\u{1F3B7}\"."
  assertEqual
    "decoded escapes"
    [TChar '\n', TText "quote: \"; scalar: 🎷", TDot]
    (map tokenKind tokens)

testPreservesDerivedAndZeroPaddedLexemes :: IO ()
testPreservesDerivedAndZeroPaddedLexemes = do
  tokens <- lexSource "value 00042 -> =="
  assertEqual
    "derived and zero-padded lexemes"
    ["value", "00042", "->", "=="]
    (map tokenLexeme tokens)
  large <- lexSource "000123456789012345678901234567890"
  assertEqual "decimal has arbitrary precision" [TInt 123456789012345678901234567890] (map tokenKind large)
  assertEqual "decimal preserves all leading zeros" ["000123456789012345678901234567890"] (map tokenLexeme large)

  let wide = "1" <> Text.replicate 255 "0" <> "7"
      value = 10 ^ (256 :: Int) + 7
  exact <- lexSource (wide <> " 0.000" <> wide <> "f32")
  assertEqual
    "long decimal chunks preserve internal zeros and the original fractional scale"
    [TInt value, TFloat (mkFractionalLiteralSource 0 value 260) NumericFloat32]
    (map tokenKind exact)

testPreservesQuotedLiteralLexemesAndSpans :: IO ()
testPreservesQuotedLiteralLexemesAndSpans = do
  tokens <- lexSource "'\\u{41}' \"a\\n\""
  assertEqual
    "literal lexemes and spans"
    [("'\\u{41}'", pointSpan 1 1), ("\"a\\n\"", pointSpan 1 10)]
    [(tokenLexeme token, tokenSpan token) | token <- tokens]

testQuotedChunkBoundaries :: IO ()
testQuotedChunkBoundaries = do
  let run = Text.replicate 256 "λ漢🎷"
      raw = "\"" <> run <> "\\n\\u{1F3B7}\\t" <> run <> "\""
      -- λ occupies one source column; 漢 and 🎷 occupy two each.
      endColumn = 9 + 2 * 256 * 5 + Text.length "\"\\n\\u{1F3B7}\\t\""
      source = "\t" <> raw <> " '🎷' next"
  case tokenizeDetailed Nothing source of
    Left failure -> failTest (Text.pack (show failure))
    Right lexed -> do
      assertEqual
        "decoded chunks, original lexemes and complete spans"
        [ (TText (run <> "\n🎷\t" <> run), raw, rangeSpan 1 9 1 endColumn),
          (TChar '🎷', "'🎷'", rangeSpan 1 (endColumn + 1) 1 (endColumn + 5)),
          (TIdentifier "next", "next", rangeSpan 1 (endColumn + 6) 1 (endColumn + 10))
        ]
        [(tokenKind token, tokenLexeme token, tokenSpan token) | token <- lexedTokens lexed]
      assertEqual "EOF position after quoted chunks" (pointSpan 1 (endColumn + 10)) (lexedEnd lexed)

testFirstCharacterLexerDispatch :: IO ()
testFirstCharacterLexerDispatch = do
  let source =
        Text.unlines
          [ "# leading comment",
            "  'a'",
            "\"text\"",
            "007",
            "alpha_2 _private # trailing comment",
            ":: : @ = \\ . { } ( ) [ ] ,",
            "== => != !~ <= << >= >> +++ -> -- ** // || %% && ?? ^^ ~~ $",
            "# final comment"
          ]
  tokens <- lexSource source
  assertEqual
    "ordered lexer dispatch tokens"
    [ (TChar 'a', "'a'", pointSpan 2 3),
      (TText "text", "\"text\"", pointSpan 3 1),
      (TInt 7, "007", pointSpan 4 1),
      (TIdentifier "alpha_2", "alpha_2", pointSpan 5 1),
      (TIdentifier "_private", "_private", pointSpan 5 9),
      (TColonColon, "::", pointSpan 6 1),
      (TColon, ":", pointSpan 6 4),
      (TAt, "@", pointSpan 6 6),
      (TEquals, "=", pointSpan 6 8),
      (TLambda, "\\", pointSpan 6 10),
      (TDot, ".", pointSpan 6 12),
      (TLBrace, "{", pointSpan 6 14),
      (TRBrace, "}", pointSpan 6 16),
      (TLParen, "(", pointSpan 6 18),
      (TRParen, ")", pointSpan 6 20),
      (TLBracket, "[", pointSpan 6 22),
      (TRBracket, "]", pointSpan 6 24),
      (TComma, ",", pointSpan 6 26),
      (TOperator "==", "==", pointSpan 7 1),
      (TOperator "=>", "=>", pointSpan 7 4),
      (TOperator "!=", "!=", pointSpan 7 7),
      (TOperator "!~", "!~", pointSpan 7 10),
      (TOperator "<=", "<=", pointSpan 7 13),
      (TOperator "<<", "<<", pointSpan 7 16),
      (TOperator ">=", ">=", pointSpan 7 19),
      (TOperator ">>", ">>", pointSpan 7 22),
      (TOperator "+++", "+++", pointSpan 7 25),
      (TArrow, "->", pointSpan 7 29),
      (TOperator "--", "--", pointSpan 7 32),
      (TOperator "**", "**", pointSpan 7 35),
      (TOperator "//", "//", pointSpan 7 38),
      (TOperator "||", "||", pointSpan 7 41),
      (TOperator "%%", "%%", pointSpan 7 44),
      (TOperator "&&", "&&", pointSpan 7 47),
      (TOperator "??", "??", pointSpan 7 50),
      (TOperator "^^", "^^", pointSpan 7 53),
      (TOperator "~~", "~~", pointSpan 7 56),
      (TOperator "$", "$", pointSpan 7 59)
    ]
    [(tokenKind token, tokenLexeme token, tokenSpan token) | token <- tokens]

testMinusAdjacency :: IO ()
testMinusAdjacency = do
  tokens <- lexSource "- -1 - 1"
  assertEqual
    "minus token kinds, lexemes, and spans"
    [ (TOperator "-", "-", pointSpan 1 1),
      (TOperator "-", "-", pointSpan 1 3),
      (TInt 1, "1", pointSpan 1 4),
      (TOperator "-", "-", pointSpan 1 6),
      (TInt 1, "1", pointSpan 1 8)
    ]
    [(tokenKind token, tokenLexeme token, tokenSpan token) | token <- tokens]

testIgnoredInputAtEndOfInput :: IO ()
testIgnoredInputAtEndOfInput =
  mapM_
    ( \(label, source) ->
        case tokenize source of
          Left diagnostic ->
            failTest (label <> ": expected no tokens, got " <> renderDiagnostic diagnostic)
          Right tokens -> assertEqual label [] tokens
    )
    [ ("empty input", ""),
      ("whitespace-only input", " \t\n  "),
      ("Unicode whitespace and consecutive comments", "\x2003# one\r\n\xA0# two\n\t"),
      ("final comment without newline", "# final comment")
    ]

testLexerDispatchFailureDiagnostics :: IO ()
testLexerDispatchFailureDiagnostics =
  mapM_
    ( \(label, source, expectedSpan, expectedSummary) ->
        case tokenize source of
          Left diagnostic -> do
            assertEqual (label <> " span") (Just expectedSpan) (diagnosticPrimarySpan diagnostic)
            assertEqual (label <> " summary") expectedSummary (diagnosticSummary diagnostic)
          Right tokens ->
            failTest (label <> ": expected failure, got " <> Text.pack (show tokens))
    )
    [ ( "malformed character literal",
        "'ab'",
        pointSpan 1 1,
        "character literal must contain exactly one Unicode scalar"
      ),
      ( "unterminated text literal",
        "  \"text",
        pointSpan 1 3,
        "unterminated text literal"
      ),
      ( "unexpected character after ignored input",
        "# ignored\n  `",
        pointSpan 2 3,
        "unexpected character '`'"
      )
    ]

testRejectsMalformedCharAndTextLiterals :: IO ()
testRejectsMalformedCharAndTextLiterals = do
  let cases =
        [ ("empty Char", "''", "character literal must contain exactly one Unicode scalar"),
          ("multi-scalar Char", "'ab'", "character literal must contain exactly one Unicode scalar"),
          ("unterminated Char", "'a", "unterminated character literal"),
          ("unterminated Text", "\"abc", "unterminated text literal"),
          ("unterminated Char escape", Text.pack ['\'', '\\'], "unterminated character literal"),
          ("unterminated Text escape", Text.pack ['\"', '\\'], "unterminated text literal"),
          ("unterminated Char Unicode escape", Text.pack ['\'', '\\', 'u'], "unterminated Unicode escape"),
          ("unterminated Text Unicode escape", Text.pack ['\"', '\\', 'u'], "unterminated Unicode escape"),
          ("Unicode escape stops at a Char delimiter", "'\\u{12'. '}'.", "unterminated Unicode escape"),
          ("Unicode escape stops at a Text delimiter", "\"\\u{12\". \"}\".", "unterminated Unicode escape"),
          ("Unicode escape stops at a newline", "\"\\u{12\n}\"", "unterminated Unicode escape"),
          ("invalid escape", "'\\x'", "invalid escape '\\x'"),
          ("empty scalar escape", "'\\u{}'", "Unicode escape must contain 1-6 hexadecimal digits"),
          ("surrogate scalar", "'\\u{D800}'", "Unicode escape is not a scalar value"),
          ("large scalar", "'\\u{110000}'", "Unicode escape is not a scalar value"),
          ("raw newline", "\"a\nb\"", "raw newline is not allowed in a text literal"),
          ("raw carriage return", "\"a\rb\"", "raw newline is not allowed in a text literal"),
          ("Haskell named escapes remain invalid", "'\\NUL'", "invalid escape '\\N'"),
          ("Haskell numeric escapes remain invalid", "'\\65'", "invalid escape '\\6'")
        ]
  mapM_
    ( \(label, source, expected) ->
        case tokenize source of
          Left diagnostic -> do
            assertContains (label <> " code") "E0001" (renderDiagnostic diagnostic)
            assertContains label expected (renderDiagnostic diagnostic)
          Right tokens -> failTest (label <> ": expected failure, got " <> Text.pack (show tokens))
    )
    cases

testTokenParserDiagnostic :: IO ()
testTokenParserDiagnostic = do
  tokens <- lexSource "entry 42."
  let result = runTokenParserDetailed "token parser spec" (parseEntry *> parseTokenKind TEquals) tokens
  case result of
    Left failure -> do
      let diagnostic = parserFailureDiagnostic failure
      assertContains "diagnostic" "expected '='" (renderDiagnostic diagnostic)
      assertEqual "diagnostic primary span" (Just (pointSpan 1 7)) (diagnosticPrimarySpan diagnostic)
      assertEqual "diagnostic summary excludes rendered coordinates" False ("1:7" `Text.isInfixOf` diagnosticSummary diagnostic)
    Right value ->
      fail ("expected diagnostic, got " <> show value)

testLiteralTokenParserDiagnostics :: IO ()
testLiteralTokenParserDiagnostics = do
  tokens <- lexSource "42."
  let cases =
        [ ("Char", TChar 'a', "expected 'a'"),
          ("Text", TText "Jazz", "expected \"Jazz\"")
        ]
  mapM_
    ( \(label, expectedKind, expectedMessage) ->
        case runTokenParserDetailed "literal token diagnostic" (parseTokenKind expectedKind) tokens of
          Left failure ->
            assertContains label expectedMessage (renderDiagnostic (parserFailureDiagnostic failure))
          Right value ->
            failTest (label <> ": expected diagnostic, got " <> Text.pack (show value))
    )
    cases

testInvalidCharacterLexerDiagnostic :: IO ()
testInvalidCharacterLexerDiagnostic =
  case tokenize "entry ` 42." of
    Left diagnostic -> do
      assertContains "lexer diagnostic" "unexpected character '`'" (renderDiagnostic diagnostic)
      assertEqual "lexer diagnostic primary span" (Just (pointSpan 1 7)) (diagnosticPrimarySpan diagnostic)
      assertEqual "lexer summary excludes rendered coordinates" False ("1:7" `Text.isInfixOf` diagnosticSummary diagnostic)
    Right tokens ->
      failTest ("expected invalid character diagnostic, got tokens " <> Text.pack (show tokens))

parseTokenKind :: TokenKind -> Parser TokenKind
parseTokenKind expected = tokenKind <$> parseToken expected

parseInteger :: Parser Integer
parseInteger = do
  token <- parseTokenKind (TInt 42)
  case token of
    TInt value -> pure value
    _ -> fail "expected integer token"

parseEntry :: Parser Text.Text
parseEntry = tokenLexeme <$> parseToken (TIdentifier "entry")
