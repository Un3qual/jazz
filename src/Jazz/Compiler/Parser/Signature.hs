-- | Signature syntax retains names for semantic type and class resolution.
module Jazz.Compiler.Parser.Signature
  ( parameterConstraintPrefixParser,
    parseSignatureTypeAtom,
    parseSignatureTypeParser,
    signaturePayloadParser,
  )
where

import Control.Applicative (optional, (<|>))
import Jazz.Compiler.AST
import Jazz.Compiler.Name (identifierText)
import Jazz.Compiler.Parser.Lexer (TokenKind (..))
import Jazz.Compiler.Parser.Syntax
  ( braces,
    brackets,
    comma,
    isTypeParameterIdentifierText,
    name,
    parens,
    typeParameter,
  )
import Jazz.Compiler.Parser.TokenParser (Parser, parseToken)
import qualified Jazz.Compiler.TypeRepresentation as Type
import qualified Text.Megaparsec as MP

signaturePayloadParser :: Parser SourceSignature
signaturePayloadParser =
  (Type.ConstrainedSignature <$> constraintPrefixParser parseSignatureTypeParser <*> parseSignatureTypeParser)
    <|> (Type.SignatureType <$> parseSignatureTypeParser)

parameterConstraintPrefixParser :: Parser [SourceParameterConstraint]
parameterConstraintPrefixParser = constraintPrefixParser parameter
  where
    parameter = nameMember <$> typeParameter <|> parens parameter

constraintPrefixParser :: Parser argument -> Parser [Type.Constraint SurfaceName argument]
constraintPrefixParser argument =
  parseToken TAt *> braces (constraint `MP.sepBy` comma) <* parseToken TColon
  where
    constraint =
      parens constraint <|> do
        className <- name
        Type.Constraint className <$> parens argument

parseSignatureTypeParser :: Parser SourceType
parseSignatureTypeParser = do
  argument <- parseSignatureTypeAtom
  result <- optional (parseToken TArrow *> parseSignatureTypeParser)
  pure (maybe argument (Type.SemanticFunction argument) result)

parseSignatureTypeAtom :: Parser SourceType
parseSignatureTypeAtom =
  namedType <|> (Type.SemanticList <$> brackets parseSignatureTypeParser) <|> groupedType
  where
    groupedType = do
      elements <- parens (parseSignatureTypeParser `MP.sepBy` comma)
      pure $ case elements of
        [single] -> single
        _ -> Type.SemanticTuple elements

namedType :: Parser SourceType
namedType = do
  typeName@(QualifiedName ident _ qualifier) <- name
  arguments <- optional (parens (parseSignatureTypeParser `MP.sepBy1` comma))
  let constructor
        | [] <- qualifier,
          isTypeParameterIdentifierText (identifierText ident) =
            Type.SemanticVariable ident
        | otherwise = Type.SemanticNamedConstructor typeName
  pure (maybe constructor (foldl Type.SemanticApplication constructor) arguments)
