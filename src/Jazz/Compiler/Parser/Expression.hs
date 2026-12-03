{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The grammar records operators and source rows for normalizing resolution.
module Jazz.Compiler.Parser.Expression (parseExpressionParser) where

import Control.Applicative (optional, (<|>))
import Control.Lens.Setter (set)
import qualified Control.Monad.Combinators.NonEmpty as NE
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (fromMaybe)
import Jazz.Compiler.AST
import Jazz.Compiler.Keywords (Keyword (..))
import Jazz.Compiler.Parser.Lexer (Token (..), TokenKind (..))
import Jazz.Compiler.Parser.Literal (booleanLiteral, literal)
import Jazz.Compiler.Parser.Pattern (parsePattern)
import Jazz.Compiler.Parser.Signature (parseSignatureTypeAtom, parseSignatureTypeParser)
import Jazz.Compiler.Parser.Syntax
import Jazz.Compiler.Parser.TokenParser (Parser, parseToken, withConsumedSpan, withParsedSpan)
import Jazz.Compiler.SourceSpan (SourceSpan, pointSpan, spanThrough)
import qualified Text.Megaparsec as MP

parseExpressionParser :: Parser [Statement] -> Parser (Expr 'Parsed)
parseExpressionParser block = expression
  where
    expression = infixExpression operator (application expression)
    application tailExpression = parseApplication parseSignatureTypeParser (primary tailExpression)
    -- A top-level arrow after a guard belongs to the case arm.
    guardExpression =
      infixExpression operator (parseApplication parseSignatureTypeAtom (primary guardExpression))
    -- An undelimited operand tail must leave the closing section operator for its parent.
    sectionApplication = application sectionTail
    sectionTail =
      infixExpression (MP.notFollowedBy (operatorFollowedBy TRParen) *> operator) sectionApplication
    infixExpression infixOperator next = do
      first <- next
      rest <- MP.many ((,) <$> infixOperator <*> next)
      pure (chain first rest)
    primary tailExpression =
      parsePrimary block expression guardExpression tailExpression (parseParenthesized expression sectionApplication)

parseApplication :: Parser SourceType -> Parser (Expr 'Parsed) -> Parser (Expr 'Parsed)
parseApplication typeArgument primary = primary >>= applicationTail
  where
    applicationTail function =
      ( do
          Token _ _ at <- parseToken TAt
          (argumentSpan, argument) <- withParsedSpan at typeArgument
          applicationTail
            ( ETypeApplication
                (spanThrough (expressionNode function) argumentSpan)
                function
                (spanThrough at argumentSpan)
                argument
            )
      )
        <|> ( do
                MP.notFollowedBy operatorPrefix
                argument <- primary
                applicationTail (EApply (spanThrough (expressionNode function) (expressionNode argument)) function argument)
            )
        <|> pure function

parsePrimary ::
  Parser [Statement] ->
  Parser (Expr 'Parsed) ->
  Parser (Expr 'Parsed) ->
  Parser (Expr 'Parsed) ->
  Parser (SourceSpan -> Expr 'Parsed) ->
  Parser (Expr 'Parsed)
parsePrimary block expression guardExpression tailExpression parenthesized =
  ranged $
    (flip ELit <$> literal)
      <|> identifierExpression
      <|> ( parseToken (TKeyword KeywordIf)
              *> ( (\condition yes no at -> EIf at condition yes no)
                     <$> expression
                     <* parseToken (TKeyword KeywordThen)
                     <*> expression
                     <* parseToken (TKeyword KeywordElse)
                     <*> tailExpression
                 )
          )
      <|> ( parseToken (TKeyword KeywordCase)
              *> ( (\scrutinee rows at -> ECase at () scrutinee rows)
                     <$> expression
                     <* parseToken (TKeyword KeywordOf)
                     <*> braces (NE.some caseArm)
                 )
          )
      <|> (parseToken TLambda *> lambda)
      <|> ((\statements at -> EBlock at (ParsedBlock statements)) <$> braces block)
      <|> (flip EList <$> brackets (expression `MP.sepBy` comma))
      <|> parenthesized
  where
    caseArm = withConsumedSpan (\at row -> row {rowNode = at}) $ do
      _ <- parseToken (TOperator "|")
      patternValue <- parsePattern
      guard <- optional (parseToken (TKeyword KeywordIf) *> guardExpression)
      body <- parseToken TArrow *> expression <* dot
      pure (MatchRow (patternNode patternValue) (patternValue :| []) guard body)
    lambda =
      ((\rows at -> EFunction at () () rows) <$> braces (NE.some clause))
        <|> ( do
                patterns <- parameters
                body <- parseToken TArrow *> tailExpression
                let row = MatchRow (spanThrough (patternNode (NonEmpty.head patterns)) (expressionNode body)) patterns Nothing body
                pure (\at -> EFunction at () () (row :| []))
            )
    clause = withConsumedSpan (\at row -> row {rowNode = at}) $ do
      Token _ _ start <- parseToken (TOperator "|")
      patterns <- parameters
      body <- parseToken TArrow *> expression <* dot
      pure (MatchRow start patterns Nothing body)
    parameters = do
      (at, patterns) <- withParsedSpan (pointSpan 1 1) (parens (parsePattern `MP.sepBy` comma))
      pure (fromMaybe (PTuple at [] :| []) (NonEmpty.nonEmpty patterns))

parseParenthesized ::
  Parser (Expr 'Parsed) -> Parser (Expr 'Parsed) -> Parser (SourceSpan -> Expr 'Parsed)
parseParenthesized expression application =
  parseToken TLParen
    *> ( (flip ETuple [] <$ parseToken TRParen)
           <|> ( do
                   symbol <- operator
                   (flip EOperatorValue symbol <$ parseToken TRParen)
                     <|> ((\operand at -> ESectionRight at symbol operand) <$> expression <* parseToken TRParen)
               )
           <|> (application >>= parenthesizedTail [])
       )
  where
    parenthesizedTail reversed first =
      ( do
          symbol <- operator
          ((\at -> ESectionLeft at (chain first (reverse reversed)) symbol) <$ parseToken TRParen)
            <|> ( do
                    operand <- application
                    parenthesizedTail ((symbol, operand) : reversed) first
                )
      )
        <|> ( do
                _ <- comma
                rest <- expression `MP.sepBy1` comma
                flip ETuple (chain first (reverse reversed) : rest) <$ parseToken TRParen
            )
        <|> (flip EGrouped (chain first (reverse reversed)) <$ parseToken TRParen)

identifierExpression :: Parser (SourceSpan -> Expr 'Parsed)
identifierExpression = do
  reference <- expressionName
  pure (maybe (`EVar` reference) (flip ELit) (booleanLiteral reference))

chain :: Expr 'Parsed -> [(SurfaceName, Expr 'Parsed)] -> Expr 'Parsed
chain first rest = case NonEmpty.nonEmpty rest of
  Nothing -> first
  Just pairs ->
    EChain
      (spanThrough (expressionNode first) (expressionNode (snd (NonEmpty.last pairs))))
      first
      pairs

ranged :: Parser (SourceSpan -> Expr 'Parsed) -> Parser (Expr 'Parsed)
ranged = withConsumedSpan (set exprNodeL) . fmap ($ pointSpan 1 1)
