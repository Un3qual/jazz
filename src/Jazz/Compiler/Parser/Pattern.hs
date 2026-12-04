{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Source patterns use the same restricted literals before and after resolution.
module Jazz.Compiler.Parser.Pattern (parsePattern, parsePatternHead) where

import Control.Applicative (optional, (<|>))
import Control.Lens.Setter (set)
import Jazz.Compiler.AST
import Jazz.Compiler.Name (identifierText)
import Jazz.Compiler.Parser.Failure (ParserFailureReason (FractionalLiteralPattern))
import Jazz.Compiler.Parser.Lexer (TokenKind (..))
import Jazz.Compiler.Parser.Literal (booleanLiteral, literal)
import Jazz.Compiler.Parser.Syntax
import Jazz.Compiler.Parser.TokenParser (Parser, failSyntaxAt, parseToken, withConsumedSpan, withParsedSpan)
import Jazz.Compiler.SourceSpan (SourceSpan (..), pointSpan, spanThrough)
import qualified Text.Megaparsec as MP

parsePattern :: Parser (Pattern 'Parsed)
parsePattern = do
  first <- parsePatternHead
  ( do
      _ <- parseToken (TOperator "|")
      withConsumedSpan locatePatternRange $ do
        next <- parsePatternHead
        rest <- MP.many (parseToken (TOperator "|") *> parsePatternHead)
        pure (POr (patternNode first) (first : next : rest))
    )
    <|> pure first

data PatternPosition = PatternHead | ConstructorArgument

parsePatternHead :: Parser (Pattern 'Parsed)
parsePatternHead = parsePatternAt PatternHead

parsePatternAt :: PatternPosition -> Parser (Pattern 'Parsed)
parsePatternAt position =
  rangedLiteral
    <|> withConsumedSpan locatePatternRange identifierPattern
    <|> tuplePattern
    <|> listPattern
  where
    rangedLiteral = do
      (at, value) <- withParsedSpan (pointSpan 1 1) literal
      literalPattern at value
    identifierPattern = do
      ref@(QualifiedName ident at qualifier) <- name
      case identifierText ref of
        _ | Just value <- booleanLiteral ref -> literalPattern at value
        "_" -> pure (PWildcard at)
        text | isConstructorIdentifierText text || not (null qualifier) -> do
          arguments <- case position of
            PatternHead -> MP.many (parsePatternAt ConstructorArgument)
            ConstructorArgument -> pure []
          pure (PConstructor at ref arguments)
        _ -> do
          nested <- optional (parseToken TAt *> parsePatternAt position)
          pure (maybe (PVariable at ident) (PAs at ident) nested)
    tuplePattern = do
      (at, elements) <- withParsedSpan (pointSpan 1 1) (parens (parsePatternHead `MP.sepBy` comma))
      pure $ case elements of
        [single] -> single
        _ -> PTuple at elements
    listPattern = do
      (at, build) <- withParsedSpan (pointSpan 1 1) $ do
        _ <- parseToken TLBracket
        (flip PList [] <$ parseToken TRBracket) <|> do
          first <- parsePatternHead
          build <-
            ((\rest at -> PConsList at first rest) <$> (parseToken (TOperator "|") *> parsePatternHead))
              <|> (flip PList . (first :) <$> MP.many (comma *> parsePatternHead))
          build <$ parseToken TRBracket
      pure (build at)

literalPattern :: SourceSpan -> Literal -> Parser (Pattern 'Parsed)
literalPattern at value = case value of
  LFloat {} -> failSyntaxAt at FractionalLiteralPattern
  LBool boolean -> pure (PLiteral at (Left boolean))
  LAtom atom -> pure (PLiteral at (Right atom))

locatePatternRange :: SourceSpan -> Pattern 'Parsed -> Pattern 'Parsed
locatePatternRange spanValue patternValue =
  set
    patternNodeL
    ( if (spanLine spanValue, spanColumn spanValue) == (spanLine original, spanColumn original)
        then spanValue
        else spanThrough original spanValue
    )
    patternValue
  where
    original = patternNode patternValue
