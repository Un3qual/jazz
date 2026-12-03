{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | Megaparsec adapter for parsing the lexer token stream.
module Jazz.Compiler.Parser.TokenParser
  ( Parser,
    failSyntaxAt,
    withConsumedSpan,
    withParsedSpan,
    parseToken,
    parseTokenWith,
    parseTokenValue,
    runTokenParserDetailed,
    runTokenStreamParserDetailed,
  )
where

import Data.Bifunctor (first)
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Set as Set
import Data.Text
  ( Text,
  )
import qualified Data.Text as Text
import Jazz.Compiler.Diagnostics
  ( SourceSpan,
  )
import Jazz.Compiler.Keywords (keywordSpelling)
import Jazz.Compiler.Parser.Failure
  ( ParserEncountered (..),
    ParserFailure (..),
    ParserFailureReason (..),
    parserFailure,
    parserFailureAt,
  )
import Jazz.Compiler.Parser.Lexer
  ( Token (..),
    TokenKind (..),
  )
import Jazz.Compiler.Parser.TokenStream
  ( TokenStream,
    tokenStreamAt,
    tokenStreamFromList,
  )
import Jazz.Compiler.SourceSpan (spanThrough)
import Text.Megaparsec
  ( Parsec,
  )
import qualified Text.Megaparsec as MP
import Text.Megaparsec.Error (ErrorFancy (ErrorCustom), ErrorItem (..), ParseError (..))

data LocatedSyntax = LocatedSyntax SourceSpan ParserFailureReason
  deriving (Eq, Ord, Show)

type Parser = Parsec LocatedSyntax TokenStream

failSyntaxAt :: SourceSpan -> ParserFailureReason -> Parser a
failSyntaxAt at reason = MP.customFailure (LocatedSyntax at reason)

-- | Measure a parser's consumed tokens with constant-time endpoint indexing.
-- This excludes trailing whitespace and includes consumed closing delimiters.
withConsumedSpan :: (SourceSpan -> a -> a) -> Parser a -> Parser a
withConsumedSpan = withTokenRange id

-- | Return the consumed range, or a fallback when no token was consumed.
withParsedSpan :: SourceSpan -> Parser a -> Parser (SourceSpan, a)
withParsedSpan fallback = withTokenRange (fallback,) (,)

-- Extract span owners at success without demanding their fields or the value.
{-# INLINE withTokenRange #-}
withTokenRange :: (a -> b) -> (SourceSpan -> a -> b) -> Parser a -> Parser b
withTokenRange empty locate parser = do
  input <- MP.getInput
  startOffset <- MP.getOffset
  value <- parser
  endOffset <- MP.getOffset
  if endOffset <= startOffset
    then pure (empty value)
    else case (tokenStreamAt 0 input, tokenStreamAt (endOffset - startOffset - 1) input) of
      (Just Token {tokenSpan = start}, Just Token {tokenSpan = end}) ->
        start `seq` end `seq` pure (locate (spanThrough start end) value)
      _ -> pure (empty value)

runTokenParserDetailed :: Text -> Parser a -> [Token] -> Either ParserFailure a
runTokenParserDetailed label parser tokens =
  runTokenStreamParserDetailed label parser (tokenStreamFromList tokens)

runTokenStreamParserDetailed :: Text -> Parser a -> TokenStream -> Either ParserFailure a
runTokenStreamParserDetailed label parser tokens =
  first tokenParserFailure (MP.runParser (parser <* requireEndOfInput) (Text.unpack label) tokens)

requireEndOfInput :: Parser ()
requireEndOfInput = expectedSyntax "end of input" MP.eof

parseToken :: TokenKind -> Parser Token
parseToken expectedKind =
  expectedSyntax (renderExpectedTokenKind expectedKind) $
    MP.satisfy ((== expectedKind) . tokenKind)

parseTokenWith :: (Token -> Maybe a) -> Text -> Parser a
parseTokenWith project description =
  expectedSyntax description (MP.token project mempty)

parseTokenValue :: (TokenKind -> Maybe a) -> Text -> Parser a
parseTokenValue project = parseTokenWith (project . tokenKind)

-- Labels participate in native expectation merging; adapt the selected failure
-- only after parsing has established its location and commitment.
expectedSyntax :: Text -> Parser a -> Parser a
expectedSyntax = MP.label . Text.unpack

foundToken :: Token -> ParserEncountered
foundToken token = ParserFoundToken (Text.copy (tokenLexeme token))

tokenParserFailure :: MP.ParseErrorBundle TokenStream LocatedSyntax -> ParserFailure
tokenParserFailure bundle =
  case NonEmpty.head (MP.bundleErrors bundle) of
    TrivialError _ encountered expected
      | not (Set.null expected) ->
          let descriptions = Set.toAscList (Set.map expectation expected)
           in case encountered of
                Just (Tokens (token NonEmpty.:| _)) ->
                  parserFailureAt (tokenSpan token) (ExpectedSyntax descriptions (foundToken token))
                _ -> parserFailure (ExpectedSyntax descriptions ParserEndOfInput)
    FancyError _ errors
      | LocatedSyntax at reason : _ <- [failure | ErrorCustom failure <- Set.toAscList errors] ->
          parserFailureAt at reason
    _ -> parserFailure TokenStreamParseFailure
  where
    expectation item = case item of
      Label label -> Text.pack (NonEmpty.toList label)
      Tokens tokens -> "'" <> Text.concat (map tokenLexeme (NonEmpty.toList tokens)) <> "'"
      EndOfInput -> "end of input"

renderExpectedTokenKind :: TokenKind -> Text
renderExpectedTokenKind expectedKind =
  case expectedKind of
    TIdentifier name -> "'" <> name <> "'"
    TKeyword keyword -> "'" <> keywordSpelling keyword <> "'"
    TLambda -> "'\\'"
    TArrow -> "'->'"
    TAt -> "'@'"
    TInt value -> Text.pack (show value)
    TFloat {} -> "fractional literal"
    TChar value -> Text.pack (show value)
    TText value -> Text.pack (show value)
    TEquals -> "'='"
    TOperator symbol -> "'" <> symbol <> "'"
    TColon -> "':'"
    TColonColon -> "'::'"
    TDot -> "'.'"
    TLBrace -> "'{'"
    TRBrace -> "'}'"
    TLParen -> "'('"
    TRParen -> "')'"
    TLBracket -> "'['"
    TRBracket -> "']'"
    TComma -> "','"
