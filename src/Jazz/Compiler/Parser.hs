{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | The surface parser depends only on syntax, never on imports or fixities.
module Jazz.Compiler.Parser
  ( parseSourceUnit,
    parseSourceUnitTokens,
    parseSourceUnitTokensDetailed,
  )
where

import Control.Applicative ((<|>))
import Data.Bifunctor (first)
import Data.Text (Text)
import Jazz.Compiler.AST
import Jazz.Compiler.Diagnostics (Diagnostic)
import Jazz.Compiler.Parser.Declaration (parseStatementParser)
import Jazz.Compiler.Parser.Expression (parseExpressionParser)
import Jazz.Compiler.Parser.Failure (ParserFailure (..), parserFailureDiagnostic)
import Jazz.Compiler.Parser.Lexer (LexedSource (..), tokenize)
import Jazz.Compiler.Parser.ModuleDeclaration (parseImport, parseModule)
import Jazz.Compiler.Parser.TokenParser (runTokenParserDetailed, withConsumedSpan)
import Jazz.Compiler.SourceSpan (pointSpan)
import qualified Text.Megaparsec as MP

parseSourceUnit :: Text -> Either Diagnostic ParsedSource
parseSourceUnit source = tokenize source >>= parseSourceUnitTokens

parseSourceUnitTokens :: LexedSource -> Either Diagnostic ParsedSource
parseSourceUnitTokens = first parserFailureDiagnostic . parseSourceUnitTokensDetailed

parseSourceUnitTokensDetailed :: LexedSource -> Either ParserFailure ParsedSource
parseSourceUnitTokensDetailed source =
  {-# SCC "jazz-stage:parsing" #-}
  first locateEof $ runTokenParserDetailed "program" parser (lexedTokens source)
  where
    locateEof failure = case parserFailureSpan failure of
      Just _ -> failure
      Nothing -> failure {parserFailureSpan = Just (lexedEnd source)}
    parser =
      withConsumedSpan (\at unit -> unit {parsedSourceSpan = at}) $
        build <$> (withHeader <|> ((Nothing,) <$> body))
    withHeader = first Just <$> parseModule body
    build (header, (imports, statements)) = ParsedSource (pointSpan 1 1) header imports statements
    body = (,) <$> MP.many parseImport <*> block
    expression = parseExpressionParser block
    statement = parseStatementParser expression
    block = MP.many statement
