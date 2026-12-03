{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Statement parsing commits at the declaration keyword or binder delimiter.
module Jazz.Compiler.Parser.Declaration (parseStatementParser, parseDataStatementParser) where

import Control.Applicative (optional, (<|>))
import Data.Either (partitionEithers)
import Data.Maybe (fromMaybe)
import qualified Data.Text as Text
import Jazz.Compiler.AST
import Jazz.Compiler.Keywords (Keyword (..))
import Jazz.Compiler.Name (identifierText, mkIdentifier, mkOperatorIdentifier)
import Jazz.Compiler.Operator (Associativity (..))
import Jazz.Compiler.Parser.Lexer (Token (..), TokenKind (..))
import Jazz.Compiler.Parser.Signature
  ( parameterConstraintPrefixParser,
    parseSignatureTypeParser,
    signaturePayloadParser,
  )
import Jazz.Compiler.Parser.Syntax
import Jazz.Compiler.Parser.TokenParser (Parser, parseToken, parseTokenValue, parseTokenWith, withParsedSpan)
import qualified Text.Megaparsec as MP

parseStatementParser :: Parser (Expr 'Parsed) -> Parser (Statement)
parseStatementParser expression =
  parseDataStatementParser
    <|> parseClass expression
    <|> parseImpl expression
    <|> operatorDeclaration
    <|> binding
    <|> ( do
            value <- expression <* dot
            pure (SExpr (expressionNode value) value)
        )
  where
    -- The only shared statement/expression prefix is a single binder (ordinary
    -- name or parenthesized operator) followed by ':' or '='. Commit at that
    -- delimiter; never speculate through a signature or an expression body.
    binding = do
      (QualifiedName ident spanValue _, delimiter) <-
        MP.try $
          (,)
            <$> (identifier <|> operatorBinder)
            <*> (parseToken TColon <|> parseToken TEquals)
      case tokenKind delimiter of
        TColon -> SSignature spanValue ident <$> signaturePayloadParser <* dot
        _ -> SLet spanValue ident Nothing <$> expression <* dot
    operatorBinder = do
      ref <- parens operator
      pure ref {nameMember = mkOperatorIdentifier (identifierText ref)}

parseClass :: Parser (Expr 'Parsed) -> Parser (Statement)
parseClass expression = do
  Token _ _ keywordSpan <- parseToken (TKeyword KeywordClass)
  constraints <- fromMaybe [] <$> optional parameterConstraintPrefixParser
  QualifiedName classIdent _ _ <- constructor
  QualifiedName parameterIdent _ _ <- parens typeParameter
  members <- braces (MP.many member)
  _ <- dot
  let (signatures, defaults) = partitionEithers members
  pure
    ((SNominal keywordSpan (NominalClass classIdent parameterIdent signatures constraints defaults)))
  where
    member = do
      method@(QualifiedName ident at _) <- identifier
      ( Left . ClassMethodSignature at ident
          <$> (parseToken TColon *> signaturePayloadParser <* dot)
        )
        <|> (Right <$> methodBody expression method)

parseImpl :: Parser (Expr 'Parsed) -> Parser (Statement)
parseImpl expression = do
  Token _ _ keywordSpan <- parseToken (TKeyword KeywordImpl)
  constraints <- fromMaybe [] <$> optional parameterConstraintPrefixParser
  className <- name
  target <- parens parseSignatureTypeParser
  methods <- braces (MP.many (identifier >>= methodBody expression))
  (SNominal keywordSpan (NominalImplementation className (target, constraints) methods)) <$ dot

methodBody :: Parser (Expr 'Parsed) -> SurfaceName -> Parser (Method 'Parsed)
methodBody expression (QualifiedName ident at _) =
  Method at ident
    <$> (parseToken TEquals *> expression <* dot)

parseDataStatementParser :: Parser (Statement)
parseDataStatementParser = do
  Token _ _ keywordSpan <- parseToken (TKeyword KeywordData)
  QualifiedName typeIdent _ _ <- constructor
  parameters <- MP.many typeParameter
  _ <- parseToken TEquals
  constructors <- dataConstructor `MP.sepBy1` parseToken (TOperator "|")
  (SNominal keywordSpan (NominalData typeIdent (map nameMember parameters) constructors)) <$ dot
  where
    dataConstructor = do
      selected <- constructor
      fields <- MP.many parseSignatureTypeParser
      pure (DataConstructor (nameLocation selected) (selected, fields))

operatorDeclaration :: Parser (Statement)
operatorDeclaration = do
  Token _ _ keywordSpan <- parseToken (TKeyword KeywordOperator)
  ref <- parseTokenWith symbolName "operator symbol"
  fixity <-
    (SurfaceTier <$ parseToken (TIdentifier "tier"))
      <|> (SurfacePrecedence <$ parseToken (TIdentifier "precedence"))
  (valueAt, value) <-
    withParsedSpan keywordSpan $
      parseTokenValue
        ( \case
            TInt n -> Just n
            _ -> Nothing
        )
        "integer fixity"
  association <-
    optional $
      (AssocLeft <$ parseToken (TIdentifier "left"))
        <|> (AssocRight <$ parseToken (TIdentifier "right"))
        <|> (AssocNonAssoc <$ parseToken (TIdentifier "nonassoc"))
  SOperator keywordSpan ref (fixity (value, valueAt) association) <$ dot
  where
    symbolName (Token kind raw at) =
      case kind of
        TOperator text -> named text
        TArrow -> named raw
        TEquals -> named raw
        _ -> Nothing
      where
        named text = Just (QualifiedName (mkIdentifier (Text.copy text)) at [])
