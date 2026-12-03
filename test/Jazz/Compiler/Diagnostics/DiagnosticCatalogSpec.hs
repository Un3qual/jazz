{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.Diagnostics.Catalog
  ( DiagnosticCode,
    WarningCategory (..),
    allWarningCategories,
    diagnosticCodeText,
    diagnosticCodeWarningCategory,
    errorCode,
    lookupWarningCategory,
    warningCode,
    warningToken,
  )
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    runTestSuite,
  )

main :: IO ()
main = runTestSuite "DiagnosticCatalog" tests

tests :: [NamedTest]
tests =
  [ ("catalog publishes the exact existing inventory", testExactPublishedInventory),
    ("catalog codes are unique and well formed", testUniqueWellFormedCodes),
    ("warning codes round trip through stable tokens", testWarningMetadataRoundTrips)
  ]

testExactPublishedInventory :: IO ()
testExactPublishedInventory =
  assertEqual
    "published diagnostic code inventory"
    expectedPublishedCodes
    (map diagnosticCodeText publishedCodes)

testUniqueWellFormedCodes :: IO ()
testUniqueWellFormedCodes = do
  let codes = map diagnosticCodeText publishedCodes
  assertEqual "unique code count" (length codes) (length (nub codes))
  assertEqual "all codes have E#### or W#### shape" True (all isPublishedCode codes)

testWarningMetadataRoundTrips :: IO ()
testWarningMetadataRoundTrips = do
  assertEqual
    "warning categories follow catalog order"
    [ShadowingOuterScope, UnusedBinding]
    allWarningCategories
  mapM_
    ( \category -> do
        assertEqual
          ("warning token lookup for " <> warningToken category)
          (Just category)
          (lookupWarningCategory (Text.toUpper (warningToken category)))
        assertEqual
          ("warning code metadata for " <> warningToken category)
          (Just category)
          (diagnosticCodeWarningCategory (warningCode category))
    )
    allWarningCategories

publishedCodes :: [DiagnosticCode]
publishedCodes = map errorCode [minBound .. maxBound] <> map warningCode allWarningCategories

expectedPublishedCodes :: [Text]
expectedPublishedCodes =
  map (formatCode "E") expectedErrorNumbers
    <> map (formatCode "W") [2, 3]

expectedErrorNumbers :: [Int]
expectedErrorNumbers =
  [1 .. 3]
    <> [1001, 1002, 1004]
    <> [1007]
    <> [1010, 1011]
    <> [2001 .. 2003]
    <> [2005 .. 2007]
    <> [2009]
    <> [2011 .. 2021]
    <> [3001]
    <> [3009, 3010]
    <> [3020 .. 3022]
    <> [3024, 3025]
    <> [3030 .. 3031]
    <> [4001 .. 4009]
    <> [4011 .. 4016]
    <> [5001 .. 5006]

formatCode :: Text -> Int -> Text
formatCode prefix number =
  prefix <> Text.justifyRight 4 '0' (Text.pack (show number))

isPublishedCode :: Text -> Bool
isPublishedCode code =
  Text.length code == 5
    && Text.take 1 code `elem` ["E", "W"]
    && Text.all isAsciiDigit (Text.drop 1 code)
  where
    isAsciiDigit character = character >= '0' && character <= '9'
