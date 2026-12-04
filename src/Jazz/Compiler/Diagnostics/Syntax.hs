{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Native lexical, parsing, and surface-validation failures. Producers retain
-- semantic fields; this family owns codes and wording.
module Jazz.Compiler.Diagnostics.Syntax
  ( SyntaxErrorCause (..),
    DeclarationKind (..),
    ParserEncountered (..),
    ParserFailureReason (..),
    LexicalFailureReason (..),
    LexicalLiteralKind (..),
    syntaxErrorCode,
    renderSyntaxError,
  )
where

import Control.DeepSeq (NFData)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Jazz.Compiler.Diagnostics.Catalog (ErrorCode (..))

data ParserEncountered = ParserEndOfInput | ParserFoundToken Text
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

data ParserFailureReason
  = ExpectedSyntax [Text] ParserEncountered
  | FractionalLiteralPattern
  | TokenStreamParseFailure
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

data LexicalLiteralKind
  = CharacterLiteral
  | TextLiteral
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

data LexicalFailureReason
  = UnexpectedCharacter Char
  | UnexpectedEndOfInput
  | InvalidCharacterLength Int
  | UnterminatedLiteral LexicalLiteralKind
  | RawNewline LexicalLiteralKind
  | InvalidEscape Char
  | UnterminatedUnicodeEscape
  | MalformedUnicodeEscape Text
  | NonScalarUnicodeEscape Text
  | InvalidLiteralCharacter LexicalLiteralKind Char
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

data DeclarationKind
  = DataDeclaration
  | ClassDeclaration
  | ImplementationDeclaration
  | OperatorDeclaration
  | OperatorBinding
  | OperatorSignature
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

data SyntaxErrorCause
  = ParsedSyntax ParserFailureReason
  | LexicalError LexicalFailureReason
  | DuplicateOperatorDeclaration Text
  | UndeclaredOperatorUse Text
  | NonAssociativeOperatorChain
  | PatternLambdaArity Int
  | DuplicatePatternBinder Text
  | OrPatternBindersMismatch
  | DeclarationRequiresModuleScope DeclarationKind
  | SignatureWithoutDeclarationScope
  | OperatorWithoutSourceUnit
  | HeaderWithoutSourceUnit
  | InvalidImplPrerequisite
  | ReservedBuiltinName Text
  | InvalidOperatorSymbol Text
  | InvalidOperatorTier
  | InvalidOperatorPrecedence
  | OperatorBindingBeforeDeclaration Text
  | BuiltinOperatorBinding Text
  | ImportedOperatorBinding Text
  | ClassDefaultWithoutSignature Text
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

syntaxErrorCode :: SyntaxErrorCause -> ErrorCode
syntaxErrorCode cause = case cause of
  ParsedSyntax {} -> E0001
  LexicalError {} -> E0001
  DuplicatePatternBinder {} -> E2011
  OrPatternBindersMismatch -> E2011
  InvalidImplPrerequisite -> E2009
  ClassDefaultWithoutSignature {} -> E2009
  _ -> E1011

renderSyntaxError :: SyntaxErrorCause -> Text
renderSyntaxError cause = case cause of
  ParsedSyntax (ExpectedSyntax expected encountered) ->
    "expected " <> Text.intercalate " or " expected <> case encountered of
      ParserEndOfInput -> " before end of input"
      ParserFoundToken lexeme -> ", found '" <> lexeme <> "'"
  ParsedSyntax TokenStreamParseFailure -> "invalid syntax"
  ParsedSyntax FractionalLiteralPattern -> "fractional literal patterns are not supported"
  LexicalError reason -> renderLexicalFailureReason reason
  DuplicateOperatorDeclaration name -> "duplicate operator declaration '" <> name <> "'"
  UndeclaredOperatorUse name -> "operator '" <> name <> "' is not declared before this use"
  NonAssociativeOperatorChain -> "non-associative operators require explicit grouping"
  PatternLambdaArity arity -> "pattern-lambda clause requires " <> Text.pack (show arity) <> " parameters"
  DuplicatePatternBinder name -> "duplicate case pattern binder '" <> name <> "'"
  OrPatternBindersMismatch -> "or-pattern alternatives must bind the same names"
  DeclarationRequiresModuleScope kind -> declarationLabel kind <> " is only allowed at module scope"
  SignatureWithoutDeclarationScope -> "signature requires a declaration scope"
  OperatorWithoutSourceUnit -> "operator declarations require a source unit"
  HeaderWithoutSourceUnit -> "module headers require a source unit"
  InvalidImplPrerequisite -> "impl prerequisites must apply a class to one head-bound variable"
  ReservedBuiltinName name -> "reserved builtin name '" <> name <> "' cannot be declared"
  InvalidOperatorSymbol name -> "invalid or reserved operator symbol '" <> name <> "'"
  InvalidOperatorTier -> "operator requires tier 1-5"
  InvalidOperatorPrecedence -> "operator requires precedence 1-99"
  OperatorBindingBeforeDeclaration name -> "operator '" <> name <> "' must be declared before its binding or signature"
  BuiltinOperatorBinding name -> "builtin operator '" <> name <> "' cannot be bound or signed"
  ImportedOperatorBinding name -> "imported operator '" <> name <> "' cannot be rebound or signed"
  ClassDefaultWithoutSignature name -> "class default requires a method signature for '" <> name <> "'"

declarationLabel :: DeclarationKind -> Text
declarationLabel kind = case kind of
  DataDeclaration -> "data declaration"
  ClassDeclaration -> "class declaration"
  ImplementationDeclaration -> "implementation declaration"
  OperatorDeclaration -> "operator declaration"
  OperatorBinding -> "operator binding"
  OperatorSignature -> "operator signature"

renderLexicalFailureReason :: LexicalFailureReason -> Text
renderLexicalFailureReason reason =
  case reason of
    UnexpectedCharacter value -> "unexpected character '" <> Text.singleton value <> "'"
    UnexpectedEndOfInput -> "unexpected end of input"
    InvalidCharacterLength _ -> "character literal must contain exactly one Unicode scalar"
    UnterminatedLiteral literalKind -> "unterminated " <> literalKindLabel literalKind <> " literal"
    RawNewline literalKind -> "raw newline is not allowed in a " <> literalKindLabel literalKind <> " literal"
    InvalidEscape value -> "invalid escape '\\" <> Text.singleton value <> "'"
    UnterminatedUnicodeEscape -> "unterminated Unicode escape"
    MalformedUnicodeEscape _ -> "Unicode escape must contain 1-6 hexadecimal digits"
    NonScalarUnicodeEscape _ -> "Unicode escape is not a scalar value"
    InvalidLiteralCharacter literalKind _ -> "invalid " <> literalKindLabel literalKind <> " literal character"

literalKindLabel :: LexicalLiteralKind -> Text
literalKindLabel literalKind =
  case literalKind of
    CharacterLiteral -> "character"
    TextLiteral -> "text"
