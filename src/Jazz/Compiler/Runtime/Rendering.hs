{-# LANGUAGE OverloadedStrings #-}

-- | Runtime value presentation and diagnostics.
module Jazz.Compiler.Runtime.Rendering
  ( renderRuntimeValue,
    renderRuntimeType,
    runtimeDiagnostic,
    runtimeInvariant,
  )
where

import Data.Char (isControl, ord, toUpper)
import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.Diagnostics (runtimeDiagnostic, runtimeInvariant)
import Jazz.Compiler.Name
  ( resolvedNameMemberText,
  )
import Jazz.Compiler.Runtime.Types
  ( RuntimeValue (..),
    runtimeConstructorName,
  )
import Numeric (showHex)

data RenderTask = RenderValue RuntimeValue | RenderText Text | RenderFields [RuntimeValue]

renderRuntimeValue :: RuntimeValue -> Text
renderRuntimeValue value = Text.concat (renderTasks [RenderValue value])

-- Emit chunks in order with explicit pending work. Text.concat sizes and copies
-- them once, so nesting does not repeatedly copy the already-rendered prefix.
renderTasks :: [RenderTask] -> [Text]
renderTasks tasks = case tasks of
  [] -> []
  RenderText text : rest -> text : renderTasks rest
  RenderFields [] : rest -> renderTasks rest
  RenderFields (value : values) : rest ->
    renderTasks
      ( RenderValue value : case values of
          [] -> rest
          _ -> RenderText ", " : RenderFields values : rest
      )
  RenderValue value : rest -> case value of
    VInt number -> Text.pack (show number) : renderTasks rest
    VFloat number -> Text.pack (show number) : renderTasks rest
    VBool boolean -> (if boolean then "True" else "False") : renderTasks rest
    VChar char -> ("'" <> renderQuotedScalar char <> "'") : renderTasks rest
    VText text ->
      case Text.break needsEscape text of
        (plain, suffix)
          | Text.null suffix -> ("\"" <> plain <> "\"") : renderTasks rest
          | otherwise -> "\"" : plain : renderEscaped suffix ("\"" : renderTasks rest)
    VList elements -> "[" : renderTasks (RenderFields elements : RenderText "]" : rest)
    VTuple elements -> "(" : renderTasks (RenderFields elements : RenderText ")" : rest)
    VData shape fields ->
      resolvedNameMemberText (runtimeConstructorName shape)
        : renderTasks
          ( case fields of
              [] -> rest
              _ -> RenderText "(" : RenderFields fields : RenderText ")" : rest
          )
    VAnnotated _ inner -> renderTasks (RenderValue inner : rest)
    _ -> "<function>" : renderTasks rest

needsEscape :: Char -> Bool
needsEscape c = c == '\\' || c == '\'' || c == '"' || isControlChar c

-- Ordinary ASCII dominates the text scan. Avoid the Unicode lookup for it.
isControlChar :: Char -> Bool
isControlChar c = c < ' ' || (c >= '\DEL' && isControl c)

-- Start at an escape and share the following ordinary run. When escapes
-- are adjacent or separated by one character, batch them to avoid building
-- a list of tiny slices. Bound the batch so a long plain suffix stays cheap.
renderEscaped :: Text -> [Text] -> [Text]
renderEscaped text rest = case Text.uncons text of
  Nothing -> rest
  Just (c, more) -> case Text.break needsEscape more of
    (plain, suffix)
      | Text.compareLength plain 2 == LT ->
          case Text.splitAt 1024 text of
            (chunk, remaining) -> Text.concatMap renderQuotedScalar chunk : resume remaining
      | otherwise -> renderQuotedScalar c : plain : renderEscaped suffix rest
  where
    resume input = case Text.break needsEscape input of
      (chunk, suffix) -> chunk : renderEscaped suffix rest

renderQuotedScalar :: Char -> Text
renderQuotedScalar value =
  case value of
    '\\' -> "\\\\"
    '\'' -> "\\'"
    '"' -> "\\\""
    '\n' -> "\\n"
    '\r' -> "\\r"
    '\t' -> "\\t"
    '\0' -> "\\0"
    _
      | isControlChar value ->
          "\\u{" <> Text.pack (map toUpper (showHex (ord value) "")) <> "}"
    _ -> Text.singleton value

-- | Render coarse runtime type names for diagnostics.
renderRuntimeType :: RuntimeValue -> Text
renderRuntimeType value =
  case value of
    VInt {} -> "Int"
    VFloat {} -> "Float"
    VBool {} -> "Bool"
    VChar {} -> "Char"
    VText {} -> "Text"
    VList {} -> "List"
    VTuple {} -> "Tuple"
    VClosure {} -> "Function"
    VBuiltin {} -> "Function"
    VConstructorApplication {} -> "Function"
    VData {} -> "Data"
    VAnnotated _ innerValue -> renderRuntimeType innerValue
