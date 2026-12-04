{-# LANGUAGE TypeFamilies #-}

-- | Indexed parser input. Slices share one immutable token array, so parser
-- cursors and Megaparsec position state cannot retain separate list prefixes.
module Jazz.Compiler.Parser.TokenStream
  ( TokenStream,
    tokenStreamAt,
    tokenStreamFromList,
  )
where

import qualified Data.Vector as Vector
import qualified Jazz.Compiler.Parser.Lexer as Lexer
import Text.Megaparsec (Stream (..))

newtype TokenStream = TokenStream (Vector.Vector Lexer.Token)
  deriving (Eq, Ord, Show)

-- | Constant-time lookup in the current slice.
tokenStreamAt :: Int -> TokenStream -> Maybe Lexer.Token
tokenStreamAt index (TokenStream tokens) = tokens Vector.!? index

tokenStreamFromList :: [Lexer.Token] -> TokenStream
tokenStreamFromList = TokenStream . Vector.fromList

instance Stream TokenStream where
  type Token TokenStream = Lexer.Token
  type Tokens TokenStream = TokenStream

  tokenToChunk _ token = TokenStream (Vector.singleton token)
  tokensToChunk _ = tokenStreamFromList
  chunkToTokens _ (TokenStream tokens) = Vector.toList tokens
  chunkLength _ (TokenStream tokens) = Vector.length tokens
  chunkEmpty _ (TokenStream tokens) = Vector.null tokens
  take1_ (TokenStream tokens) = case Vector.uncons tokens of
    Nothing -> Nothing
    Just (token, remaining) -> Just (token, TokenStream remaining)
  takeN_ requested stream
    | requested <= 0 = Just (TokenStream Vector.empty, stream)
    | otherwise = case stream of
        TokenStream tokens
          | Vector.null tokens -> Nothing
          | otherwise ->
              let (prefix, suffix) = Vector.splitAt requested tokens
               in Just (TokenStream prefix, TokenStream suffix)
  takeWhile_ predicate (TokenStream tokens) =
    let (prefix, suffix) = Vector.span predicate tokens
     in (TokenStream prefix, TokenStream suffix)
