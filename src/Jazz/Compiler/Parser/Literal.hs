{-# LANGUAGE OverloadedStrings #-}

-- | One literal production for expressions and patterns. Representability is
-- reported by type inference using the compact fact constructed here.
module Jazz.Compiler.Parser.Literal (literal, booleanLiteral) where

import Jazz.Compiler.AST (QualifiedName (..), SurfaceName)
import Jazz.Compiler.FractionalLiteral (fractionalLiteralToRational)
import Jazz.Compiler.Literal (Literal (..), mkFloatLiteral)
import Jazz.Compiler.Name (identifierText)
import Jazz.Compiler.Parser.Lexer (TokenKind (..))
import Jazz.Compiler.Parser.TokenParser (Parser, parseTokenValue)

literal :: Parser Literal
literal = parseTokenValue fromToken "literal"
  where
    fromToken kind = case kind of
      TInt value -> Just (LInt value)
      TFloat source width ->
        let exact = fractionalLiteralToRational source
         in Just (mkFloatLiteral (fromRational exact) exact width)
      TChar value -> Just (LChar value)
      TText value -> Just (LText value)
      _ -> Nothing

-- Qualification belongs to the name parser: True::member is an ordinary qualified
-- name, while an unqualified True denotes the builtin boolean value.
booleanLiteral :: SurfaceName -> Maybe Literal
booleanLiteral name = case (namePrefix name, identifierText name) of
  ([], "True") -> Just (LBool True)
  ([], "False") -> Just (LBool False)
  _ -> Nothing
