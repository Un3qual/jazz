{-# LANGUAGE OverloadedStrings #-}

-- | Shared consuming productions for names and delimiters.
module Jazz.Compiler.Parser.Syntax
  ( identifier,
    constructor,
    typeParameter,
    isConstructorIdentifierText,
    isTypeParameterIdentifierText,
    name,
    expressionName,
    operator,
    operatorPrefix,
    operatorFollowedBy,
    operatorSymbol,
    parens,
    brackets,
    braces,
    comma,
    dot,
  )
where

import Control.Applicative (empty, optional, (<|>))
import Control.Monad (guard, void)
import Data.Char (isLower, isUpper)
import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.AST (QualifiedName (..), SurfaceName)
import Jazz.Compiler.Name (mkIdentifier, mkOperatorIdentifier)
import Jazz.Compiler.Parser.Lexer (Token (..), TokenKind (..))
import Jazz.Compiler.Parser.TokenParser (Parser, parseToken, parseTokenWith)
import Jazz.Compiler.Parser.TokenStream (TokenStream, tokenStreamAt)
import qualified Text.Megaparsec as MP

isConstructorIdentifierText :: Text -> Bool
isConstructorIdentifierText = maybe False (isUpper . fst) . Text.uncons

isTypeParameterIdentifierText :: Text -> Bool
isTypeParameterIdentifierText = maybe False (isLower . fst) . Text.uncons

identifier :: Parser SurfaceName
identifier = identifierMatching (const True) "identifier"

constructor :: Parser SurfaceName
constructor = identifierMatching isConstructorIdentifierText "constructor name"

typeParameter :: Parser SurfaceName
typeParameter = identifierMatching isTypeParameterIdentifierText "lowercase type parameter"

identifierMatching :: (Text -> Bool) -> Text -> Parser SurfaceName
identifierMatching accepts = parseTokenWith project
  where
    project (Token (TIdentifier text) _ at)
      | accepts text = Just (QualifiedName (mkIdentifier (Text.copy text)) at [])
    project _ = Nothing

name :: Parser SurfaceName
name = do
  first <- identifier
  member <- optional (parseToken TColonColon *> identifier)
  pure (maybe first (qualify first) member)

-- Expressions alone admit module/class/member qualification.
expressionName :: Parser SurfaceName
expressionName = do
  first <- name
  member <- optional (parseToken TColonColon *> identifier)
  pure (maybe first (qualify first) member)

operatorSymbol :: Parser SurfaceName
operatorSymbol = parseTokenWith project "operator symbol"
  where
    project (Token (TOperator text) _ at) = Just (QualifiedName (mkOperatorIdentifier (Text.copy text)) at [])
    project _ = Nothing

operator :: Parser SurfaceName
operator = operatorSymbol <|> MP.try qualifiedOperator
  where
    -- An identifier can start either a value or a qualified operator. Only this
    -- three-token prefix is speculative; expression bodies never backtrack.
    qualifiedOperator = qualify <$> (identifier <* parseToken TColonColon) <*> operatorSymbol

-- Recognize the same prefixes as operator without constructing a name.
operatorPrefix :: Parser ()
operatorPrefix = void (MP.getInput >>= operatorPrefixWidth)

operatorFollowedBy :: TokenKind -> Parser ()
operatorFollowedBy delimiter = do
  input <- MP.getInput
  width <- operatorPrefixWidth input
  guard (fmap tokenKind (tokenStreamAt width input) == Just delimiter)

operatorPrefixWidth :: TokenStream -> Parser Int
operatorPrefixWidth input = case tokenStreamAt 0 input of
  Just Token {tokenKind = TOperator _} -> pure 1
  Just Token {tokenKind = TIdentifier _}
    | Just Token {tokenKind = TColonColon} <- tokenStreamAt 1 input,
      Just Token {tokenKind = TOperator _} <- tokenStreamAt 2 input ->
        pure 3
  _ -> empty

qualify :: SurfaceName -> SurfaceName -> SurfaceName
qualify prefix member =
  member {namePrefix = namePrefix prefix <> [(nameMember prefix, nameLocation prefix)]}

parens, brackets, braces :: Parser a -> Parser a
parens = MP.between (parseToken TLParen) (parseToken TRParen)
brackets = MP.between (parseToken TLBracket) (parseToken TRBracket)
braces = MP.between (parseToken TLBrace) (parseToken TRBrace)

comma, dot :: Parser Token
comma = parseToken TComma
dot = parseToken TDot
