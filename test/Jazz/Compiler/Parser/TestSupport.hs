{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Parser.TestSupport
  ( lexSource,
    tokenize,
    parsePatternTokens,
    runTokenParserPrefix,
    runTokenStreamParserPrefixDetailed,
    tokenStreamToList,
  )
where

import Data.Bifunctor (first)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Jazz.Compiler.AST (FrontendPhase (Parsed), Pattern)
import Jazz.Compiler.Diagnostics (Diagnostic)
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Parser.Failure (ParserFailure, parserFailureDiagnostic)
import Jazz.Compiler.Parser.Lexer
  ( Token (..),
  )
import qualified Jazz.Compiler.Parser.Lexer as Lexer
import Jazz.Compiler.Parser.Pattern (parsePattern)
import Jazz.Compiler.Parser.TokenParser (Parser, runTokenStreamParserDetailed)
import Jazz.Compiler.Parser.TokenStream (TokenStream, tokenStreamFromList)
import Jazz.Compiler.SourceSpan (sourceSpanStart)
import Jazz.TestHarness
  ( failTest,
  )
import qualified Text.Megaparsec as MP

tokenize :: Text -> Either Diagnostic [Token]
tokenize = fmap Lexer.lexedTokens . Lexer.tokenize Nothing

tokenStreamToList :: TokenStream -> [Token]
tokenStreamToList = MP.chunkToTokens (Proxy :: Proxy TokenStream)

lexSource :: Text -> IO [Token]
lexSource source =
  case tokenize source of
    -- These legacy syntax fixtures assert point-only ASTs. Range contracts use
    -- the production lexer directly in SourceRangesSpec.
    Right tokens -> pure [token {tokenSpan = sourceSpanStart (tokenSpan token)} | token <- tokens]
    Left diagnostic -> failTest ("tokenize: expected Right, got " <> renderDiagnostic diagnostic)

parsePatternTokens :: [Token] -> Either Diagnostic (Pattern 'Parsed, [Token])
parsePatternTokens = runTokenParserPrefix "case arm pattern" parsePattern

runTokenParserPrefix :: Text -> Parser a -> [Token] -> Either Diagnostic (a, [Token])
runTokenParserPrefix label parser =
  first parserFailureDiagnostic
    . fmap (fmap tokenStreamToList)
    . runTokenStreamParserPrefixDetailed label parser
    . tokenStreamFromList

runTokenStreamParserPrefixDetailed :: Text -> Parser a -> TokenStream -> Either ParserFailure (a, TokenStream)
runTokenStreamParserPrefixDetailed label parser =
  runTokenStreamParserDetailed label ((,) <$> parser <*> MP.takeRest)
