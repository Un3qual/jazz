{-# LANGUAGE OverloadedStrings #-}

-- | Behavioral grammar tests distinguish parsing from early semantic checks.
module Jazz.Compiler.Parser.Contract (syntaxCases, syntaxFailures, semanticFailures) where

import Data.Text (Text)
import Jazz.Compiler.Parser (parseSourceUnit)
import Jazz.TestCore (resolveSourceFixture)
import Jazz.TestHarness (NamedTest, assertRight, failTest)

syntaxCases :: [Text] -> [NamedTest]
syntaxCases = map $ \source ->
  ("parses " <> source, assertRight "syntax" (parseSourceUnit Nothing source) (const (pure ())))

syntaxFailures :: [Text] -> [NamedTest]
syntaxFailures = map $ \source ->
  ( "rejects syntax " <> source,
    case parseSourceUnit Nothing source of
      Left _ -> pure ()
      Right _ -> failTest "malformed syntax was accepted"
  )

semanticFailures :: [Text] -> [NamedTest]
semanticFailures = map $ \source ->
  ( "validates " <> source,
    assertRight "syntax must preserve semantic evidence" (parseSourceUnit Nothing source) $ \_ ->
      case resolveSourceFixture source of
        Left _ -> pure ()
        Right _ -> failTest "invalid surface program passed semantic validation"
  )
