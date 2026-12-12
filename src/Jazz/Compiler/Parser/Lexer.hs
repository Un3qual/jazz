{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Lexer for the current surface syntax. It keeps the token set
-- intentionally small while preserving spans for diagnostics.
module Jazz.Compiler.Parser.Lexer
  ( LexicalFailure (..),
    LexicalFailureReason (..),
    LexicalLiteralKind (..),
    Token (..),
    LexedSource (..),
    TokenKind (..),
    tokenize,
    tokenizeDetailed,
  )
where

import Control.Applicative ((<|>))
import Control.DeepSeq (NFData)
import Control.Monad (void, when)
import Data.Bifunctor (first)
import Data.Char (chr, isAscii, isDigit, isHexDigit, ord)
import Data.Foldable (asum)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Read as TextRead
import GHC.Generics (Generic)
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    SourceSpan,
    mkSyntaxError,
    setDiagnosticPrimarySpan,
  )
import Jazz.Compiler.Diagnostics.Syntax (LexicalFailureReason (..), LexicalLiteralKind (..), SyntaxErrorCause (LexicalError))
import Jazz.Compiler.FractionalLiteral (FractionalLiteralSource, mkFractionalLiteralSource)
import Jazz.Compiler.Keywords (Keyword, lookupKeyword)
import Jazz.Compiler.Name
  ( isIdentifierContinuationCharacter,
    isIdentifierStartCharacter,
  )
import Jazz.Compiler.OperatorSpelling
  ( isOperatorChar,
  )
import Jazz.Compiler.SourceSpan (SourcePath, SourceSpan (spanSourcePath), pointSpan, rangeSpan)
import Jazz.Compiler.TypeRepresentation (NumericType (..))
import Text.Megaparsec
  ( Parsec,
  )
import qualified Text.Megaparsec as MP
import Text.Megaparsec.Char
  ( char,
    space1,
  )
import qualified Text.Megaparsec.Char.Lexer as L
import Text.Megaparsec.Error
  ( ErrorFancy (..),
    ParseError (..),
  )
import Text.Megaparsec.Pos
  ( unPos,
  )

-- | Token vocabulary understood by the current parser foundation.
data TokenKind
  = TIdentifier Text
  | TKeyword Keyword
  | TLambda
  | TArrow
  | TAt
  | TInt Integer
  | TFloat FractionalLiteralSource NumericType
  | TChar Char
  | TText Text
  | TEquals
  | TOperator Text
  | TColon
  | TColonColon
  | TDot
  | TLBrace
  | TRBrace
  | TLParen
  | TRParen
  | TLBracket
  | TRBracket
  | TComma
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- | Concrete token annotated with the original lexeme and its starting source
-- span so later parser errors can report precise locations.
data Token = Token
  { tokenKind :: TokenKind,
    tokenLexeme :: Text,
    tokenSpan :: SourceSpan
  }
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

data LexicalFailure = LexicalFailure
  { lexicalFailureReason :: LexicalFailureReason,
    lexicalFailureSpan :: SourceSpan
  }
  deriving (Eq, Ord, Show)

type LexerParser = Parsec LexicalFailure Text

-- Tokenizes the current parser foundation grammar while preserving 1-based
-- line/column spans for diagnostics.
data LexedSource = LexedSource
  { lexedTokens :: [Token],
    lexedEnd :: SourceSpan
  }
  deriving stock (Generic)
  deriving anyclass (NFData)

tokenize :: Maybe SourcePath -> Text -> Either Diagnostic LexedSource
tokenize path = first lexicalFailureDiagnostic . tokenizeDetailed path

tokenizeDetailed :: Maybe SourcePath -> Text -> Either LexicalFailure LexedSource
tokenizeDetailed path source =
  {-# SCC "jazz-stage:lexing" #-}
  first
    (locateFailure . lexerFailureFromBundle source)
    ( MP.runParser
        (skipIgnored *> (LexedSource <$> lexerTokens path <*> end) <* MP.eof)
        "jazz source"
        source
    )
  where
    end = located . sourcePosSpan <$> MP.getSourcePos
    located at = at {spanSourcePath = path}
    locateFailure failure = failure {lexicalFailureSpan = located (lexicalFailureSpan failure)}

lexerTokens :: Maybe SourcePath -> LexerParser [Token]
lexerTokens path = MP.many (L.lexeme skipIgnored (tokenParser path))

skipIgnored :: LexerParser ()
skipIgnored =
  L.space space1 (L.skipLineComment "#") MP.empty

tokenParser :: Maybe SourcePath -> LexerParser Token
tokenParser path = do
  start <- MP.getSourcePos
  startOffset <- MP.getOffset
  let !startLine = unPos (MP.sourceLine start)
      !startColumn = unPos (MP.sourceColumn start)
      spanValue = pointSpan startLine startColumn
  (raw, kind) <- do
    next <- MP.lookAhead MP.anySingle
    case next of
      '\'' -> matchLiteral $ do
        value <- quotedText '\'' CharacterLiteral spanValue
        case Text.uncons value of
          Just (scalar, rest) | Text.null rest -> pure (TChar scalar)
          _ ->
            let !count = Text.length value
             in literalFailure spanValue (InvalidCharacterLength count)
      '"' -> matchLiteral (TText <$> quotedText '"' TextLiteral spanValue)
      _
        | isDigit next -> matchLiteral numericToken
        | isIdentifierStartCharacter next -> do
            ident <- MP.takeWhile1P (Just "identifier character") isIdentifierContinuationCharacter
            pure (ident, identifierKind ident)
        | isOperatorChar next -> do
            symbol <- MP.takeWhile1P (Just "operator") isOperatorChar
            pure
              ( symbol,
                case symbol of
                  "=" -> TEquals
                  "->" -> TArrow
                  _ -> TOperator symbol
              )
        | otherwise -> symbolToken spanValue
  -- ASCII tokens occupy one line; other spellings need Unicode widths and tab stops.
  !endColumn <- case kind of
    TChar _ -> unPos . MP.sourceColumn <$> MP.getSourcePos
    TText _ -> unPos . MP.sourceColumn <$> MP.getSourcePos
    TIdentifier ident | not (Text.all isAscii ident) -> unPos . MP.sourceColumn <$> MP.getSourcePos
    _ -> (\offset -> startColumn + offset - startOffset) <$> MP.getOffset
  pure
    Token
      { tokenKind = kind,
        tokenLexeme = raw,
        tokenSpan = (rangeSpan startLine startColumn startLine endColumn) {spanSourcePath = path}
      }

-- Force the slice while matching so the raw spelling keeps no lexer state.
{-# INLINE matchLiteral #-}
matchLiteral :: LexerParser TokenKind -> LexerParser (Text, TokenKind)
matchLiteral parser = do
  (!raw, kind) <- MP.match parser
  pure (raw, kind)

quotedText :: Char -> LexicalLiteralKind -> SourceSpan -> LexerParser Text
quotedText delimiter literalKind spanValue = do
  chunks <- char delimiter *> MP.manyTill chunk (char delimiter)
  pure $! assemble chunks
  where
    -- concat shares a single chunk; decoded Text must not retain the source buffer.
    assemble [value]
      | TextLiteral <- literalKind = Text.copy value
      | otherwise = value
    assemble values = Text.concat values
    ordinary value =
      value /= delimiter
        && value /= '\\'
        && value /= '\n'
        && value /= '\r'
        && unicodeScalar value
    chunk = do
      next <- MP.optional (MP.lookAhead MP.anySingle)
      case next of
        Nothing -> literalFailure spanValue (UnterminatedLiteral literalKind)
        Just '\\' -> do
          escapes <- MP.some (escapedScalar delimiter literalKind spanValue)
          pure $! Text.pack escapes
        Just value
          | ordinary value -> do
              -- Scan a nonempty run as Text, then advance Megaparsec by the
              -- character count so offsets remain correct for Unicode.
              input <- MP.getInput
              MP.takeP Nothing (Text.length (Text.takeWhile ordinary input))
          | otherwise -> do
              void MP.anySingle
              if value == '\n' || value == '\r'
                then literalFailure spanValue (RawNewline literalKind)
                else literalFailure spanValue (InvalidLiteralCharacter literalKind value)

escapedScalar :: Char -> LexicalLiteralKind -> SourceSpan -> LexerParser Char
escapedScalar delimiter literalKind spanValue = do
  void (char '\\')
  maybeEscape <- MP.optional MP.anySingle
  case maybeEscape of
    Nothing -> literalFailure spanValue (UnterminatedLiteral literalKind)
    Just escape ->
      case escape of
        '\\' -> pure '\\'
        '\'' -> pure '\''
        '"' -> pure '"'
        'n' -> pure '\n'
        'r' -> pure '\r'
        't' -> pure '\t'
        '0' -> pure '\0'
        'u' -> unicodeScalarEscape delimiter spanValue
        _ -> literalFailure spanValue (InvalidEscape escape)

unicodeScalarEscape :: Char -> SourceSpan -> LexerParser Char
unicodeScalarEscape delimiter spanValue = do
  maybeOpen <- MP.optional (char '{')
  when (isNothing maybeOpen) (literalFailure spanValue UnterminatedUnicodeEscape)
  digits <- MP.takeWhileP (Just "Unicode scalar body") insideEscape
  maybeClose <- MP.optional (char '}')
  when (isNothing maybeClose) (literalFailure spanValue UnterminatedUnicodeEscape)
  when (Text.null digits || Text.compareLength digits 6 == GT || not (Text.all isHexDigit digits)) $
    unicodeFailure MalformedUnicodeEscape digits
  case TextRead.hexadecimal digits :: Either String (Integer, Text) of
    Right (value, trailing)
      | Text.null trailing,
        value <= 0x10FFFF,
        not (value >= 0xD800 && value <= 0xDFFF) ->
          pure (chr (fromInteger value))
    _ -> unicodeFailure NonScalarUnicodeEscape digits
  where
    insideEscape value = value /= '}' && value /= delimiter && value /= '\n' && value /= '\r'
    unicodeFailure reason digits =
      -- Rendering can ignore the payload, so establish ownership before failing.
      let owned = Text.copy digits
       in owned `seq` literalFailure spanValue (reason owned)

unicodeScalar :: Char -> Bool
unicodeScalar value =
  let scalar = ord value
   in scalar < 0xD800 || scalar > 0xDFFF

literalFailure :: SourceSpan -> LexicalFailureReason -> LexerParser a
literalFailure spanValue reason =
  MP.customFailure (LexicalFailure reason spanValue)

-- Known spellings avoid retaining generic match snapshots.
symbolToken :: SourceSpan -> LexerParser (Text, TokenKind)
symbolToken spanValue = do
  nextChar <- MP.anySingle
  case nextChar of
    ':' -> (("::", TColonColon) <$ char ':') <|> pure (":", TColon)
    '@' -> pure ("@", TAt)
    '\\' -> pure ("\\", TLambda)
    '.' -> pure (".", TDot)
    '{' -> pure ("{", TLBrace)
    '}' -> pure ("}", TRBrace)
    '(' -> pure ("(", TLParen)
    ')' -> pure (")", TRParen)
    '[' -> pure ("[", TLBracket)
    ']' -> pure ("]", TRBracket)
    ',' -> pure (",", TComma)
    _ -> literalFailure spanValue (UnexpectedCharacter nextChar)

numericToken :: LexerParser TokenKind
numericToken = do
  !whole <- decimalValue <$> MP.takeWhile1P (Just "integer") isDigit
  fractional <- MP.optional (MP.try (char '.' <* MP.lookAhead (MP.satisfy isDigit)))
  case fractional of
    Nothing -> pure (TInt whole)
    Just _ -> do
      digits <- MP.takeWhile1P (Just "fractional digits") isDigit
      target <- MP.optional . MP.try $ do
        width <-
          MP.choice
            [ NumericFloat16 <$ MP.chunk "f16",
              NumericFloat32 <$ MP.chunk "f32",
              NumericFloat64 <$ MP.chunk "f64"
            ]
        MP.notFollowedBy (MP.satisfy isIdentifierContinuationCharacter)
        pure width
      let !fraction = decimalValue digits
      pure (TFloat (mkFractionalLiteralSource whole fraction (Text.length digits)) (fromMaybe NumericFloat64 target))

-- Keep the tight fold for ordinary numbers. For long inputs, combining
-- balanced halves avoids multiplying a growing Integer once per digit.
-- The caller keeps the original fractional width, including leading zeros.
decimalValue :: Text -> Integer
decimalValue digits
  | Text.compareLength digits chunkSize == GT =
      let significant = Text.dropWhile (== '0') digits
       in convert (Text.length significant) significant
  | otherwise = small digits
  where
    chunkSize = 96
    small = Text.foldl' (\value digit -> value * 10 + fromIntegral (ord digit - ord '0')) 0
    convert width input
      | width <= chunkSize = small input
      | otherwise =
          let leftWidth = quot width 2
              rightWidth = width - leftWidth
              (left, right) = Text.splitAt leftWidth input
           in convert leftWidth left * 10 ^ rightWidth + convert rightWidth right

identifierKind :: Text -> TokenKind
identifierKind ident = maybe (TIdentifier ident) TKeyword (lookupKeyword ident)

sourcePosSpan :: MP.SourcePos -> SourceSpan
sourcePosSpan (MP.SourcePos _ line column) =
  pointSpan (unPos line) (unPos column)

lexerFailureFromBundle :: Text -> MP.ParseErrorBundle Text LexicalFailure -> LexicalFailure
lexerFailureFromBundle source bundle =
  case firstCustomLexerFailure bundle of
    Just failure -> failure
    Nothing -> fallbackLexerFailure source bundle

firstCustomLexerFailure :: MP.ParseErrorBundle Text LexicalFailure -> Maybe LexicalFailure
firstCustomLexerFailure bundle =
  asum (map customErrorMessage (NonEmpty.toList (MP.bundleErrors bundle)))
  where
    customErrorMessage parseError =
      case parseError of
        FancyError _ fancyErrors ->
          listToMaybe
            [ failure
            | ErrorCustom failure <- Set.toList fancyErrors
            ]
        TrivialError {} -> Nothing

fallbackLexerFailure :: Text -> MP.ParseErrorBundle Text LexicalFailure -> LexicalFailure
fallbackLexerFailure source bundle =
  let offset = MP.errorOffset (NonEmpty.head (MP.bundleErrors bundle))
      spanValue = sourcePosSpan (MP.pstateSourcePos (MP.reachOffsetNoLine offset (MP.bundlePosState bundle)))
   in case Text.uncons (Text.drop offset source) of
        Just (value, _) -> LexicalFailure (UnexpectedCharacter value) spanValue
        Nothing -> LexicalFailure UnexpectedEndOfInput spanValue

lexicalFailureDiagnostic :: LexicalFailure -> Diagnostic
lexicalFailureDiagnostic failure =
  setDiagnosticPrimarySpan
    (lexicalFailureSpan failure)
    (mkSyntaxError (LexicalError (lexicalFailureReason failure)))
