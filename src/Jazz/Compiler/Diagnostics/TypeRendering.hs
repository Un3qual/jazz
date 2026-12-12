{-# LANGUAGE OverloadedStrings #-}

-- | Shared structural rendering with source- or inference-specific name callbacks.
module Jazz.Compiler.Diagnostics.TypeRendering
  ( renderSemanticTypeUsing,
    renderDiagnosticType,
  )
where

import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.BuiltinCatalog
  ( renderNumericTypeName,
  )
import Jazz.Compiler.TypeRepresentation
  ( SemanticType (..),
  )

{-# INLINE renderSemanticTypeUsing #-}
renderSemanticTypeUsing :: (name -> Text) -> (variable -> Text) -> SemanticType name variable -> Text
renderSemanticTypeUsing = renderType (const Nothing)

-- Only diagnostic summaries abbreviate repeated pairs. Keep source signatures
-- verbatim and compare the actual types before displaying variable names.
renderDiagnosticType :: (Eq variable) => (variable -> Text) -> SemanticType Text variable -> Text
renderDiagnosticType = renderType (pairDepth (0 :: Int)) id
  where
    pairDepth n (SemanticTuple [a, b]) | a == b = pairDepth (n + 1) a
    pairDepth n element
      | n >= 5 = Just (n, element)
      | otherwise = Nothing

{-# INLINE renderType #-}
renderType ::
  (SemanticType name variable -> Maybe (Int, SemanticType name variable)) ->
  (name -> Text) ->
  (variable -> Text) ->
  SemanticType name variable ->
  Text
renderType repeatedPair renderTypeName renderVariable semanticType = Text.concat (render semanticType [])
  where
    render current rest = case current of
      SemanticNumeric numeric -> renderNumericTypeName numeric : rest
      SemanticBool -> "Bool" : rest
      SemanticChar -> "Char" : rest
      SemanticText -> "Text" : rest
      SemanticVariable variable -> renderVariable variable : rest
      SemanticListConstructor -> "List" : rest
      SemanticNamedConstructor name -> renderTypeName name : rest
      SemanticList element -> "[" : atom element ("]" : rest)
      SemanticTuple {}
        | Just (depth, element) <- repeatedPair current ->
            "<" : Text.pack (show depth) : " nested pairs of " : render element (">" : rest)
      SemanticTuple elements -> "(" : renderManyChunks render elements (")" : rest)
      SemanticFunction argument result -> atom argument (" -> " : render result rest)
      SemanticApplication constructor argument ->
        let application constructorHead chunks = case constructorHead of
              SemanticApplication constructor' argument' ->
                application constructor' (render argument' (", " : chunks))
              _ -> atom constructorHead ("(" : chunks)
         in application constructor (render argument (")" : rest))
    atom current rest = case current of
      SemanticFunction {} -> "(" : render current (")" : rest)
      _ -> render current rest

renderManyChunks :: (value -> [Text] -> [Text]) -> [value] -> [Text] -> [Text]
renderManyChunks _ [] rest = rest
renderManyChunks render (first : remaining) rest =
  render first (foldr (\value chunks -> ", " : render value chunks) rest remaining)
