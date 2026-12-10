{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.Diagnostics.Catalog
  ( WarningCategory (..),
    diagnosticCodeText,
    warningCode,
    warningToken,
  )
import Jazz.Compiler.Diagnostics.Warnings
  ( WarningDirective (..),
    WarningSettings,
    isWarningEnabled,
    isWarningError,
    parseCliWarningDirective,
    parseWarningCategory,
    resolveWarningSettings,
  )
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    assertLeftContains,
    assertLeftDiagnosticCodeAndContains,
    assertRight,
    runTestSuite,
  )

main :: IO ()
main = runTestSuite "WarningConfig" tests

tests :: [NamedTest]
tests =
  [ ("parseWarningCategory accepts known category", testParseWarningCategoryKnown),
    ("parseWarningCategory accepts Text token", testParseWarningCategoryTextToken),
    ("reserved warning metadata stays stable", testReservedWarningMetadataStable),
    ("warning categories parse from config with current emitter metadata", testReservedWarningConfigParsing),
    ("parseWarningCategory rejects unknown category", testParseWarningCategoryUnknown),
    ("parseCliWarningDirective parses all phase-1 forms", testParseCliWarningDirectiveForms),
    ("resolveWarningSettings handles standalone -Werror=<category>", testCliPromoteCategoryStandalone),
    ("resolveWarningSettings promotes enabled warnings via -Werror", testPromoteAllEnabledToError),
    ("resolveWarningSettings applies CLI > env > config > default", testPrecedenceOrder),
    ("resolveWarningSettings applies env error directives after env warning directives", testEnvErrorOverridesEnvWarning),
    ("resolveWarningSettings defaults to all warnings disabled", testDefaultDisabled),
    ("resolveWarningSettings rejects malformed env warning token list", testMalformedEnvWarningTokenList),
    ("resolveWarningSettings fails on unknown CLI category", testUnknownCliCategory),
    ("resolveWarningSettings fails on unknown env category", testUnknownEnvCategory),
    ("resolveWarningSettings fails on unknown config category", testUnknownConfigCategory)
  ]

testParseWarningCategoryKnown :: IO ()
testParseWarningCategoryKnown =
  assertEqual
    "shadowing-outer-scope"
    (Right ShadowingOuterScope)
    (parseWarningCategory "shadowing-outer-scope")

testParseWarningCategoryTextToken :: IO ()
testParseWarningCategoryTextToken =
  let token :: Text
      token = "shadowing-outer-scope"
   in assertEqual
        "shadowing-outer-scope Text token"
        (Right ShadowingOuterScope)
        (parseWarningCategory token)

testReservedWarningMetadataStable :: IO ()
testReservedWarningMetadataStable = do
  assertWarningMetadata ShadowingOuterScope "W0002" "shadowing-outer-scope"
  assertWarningMetadata UnusedBinding "W0003" "unused-binding"

testReservedWarningConfigParsing :: IO ()
testReservedWarningConfigParsing =
  assertRight
    "warning config parsing"
    (resolveWarningSettings [] Nothing Nothing (Just "shadowing-outer-scope\nunused-binding\n"))
    ( \settings -> do
        assertCategoryState settings ShadowingOuterScope True False
        assertCategoryState settings UnusedBinding True False
    )

testParseWarningCategoryUnknown :: IO ()
testParseWarningCategoryUnknown =
  assertLeftDiagnosticCodeAndContains "unknown category" "E5001" "unknown warning category" (parseWarningCategory "nope")

testParseCliWarningDirectiveForms :: IO ()
testParseCliWarningDirectiveForms = do
  assertEqual
    "-Wshadowing-outer-scope"
    (Right (EnableCategory ShadowingOuterScope))
    (parseCliWarningDirective "-Wshadowing-outer-scope")
  assertEqual
    "-Wno-shadowing-outer-scope"
    (Right (DisableCategory ShadowingOuterScope))
    (parseCliWarningDirective "-Wno-shadowing-outer-scope")
  assertEqual
    "-Werror=shadowing-outer-scope"
    (Right (PromoteCategoryToError ShadowingOuterScope))
    (parseCliWarningDirective "-Werror=shadowing-outer-scope")
  assertEqual
    "-Werror"
    (Right PromoteAllEnabledToError)
    (parseCliWarningDirective "-Werror")
  assertEqual
    "-Wnone"
    (Right DisableAllCategories)
    (parseCliWarningDirective "-Wnone")

testPrecedenceOrder :: IO ()
testPrecedenceOrder =
  assertRight
    "resolve precedence"
    ( resolveWarningSettings
        ["-Wshadowing-outer-scope"]
        (Just "-shadowing-outer-scope")
        Nothing
        (Just "shadowing-outer-scope")
    )
    (\settings -> assertWarningState settings True False)

testCliPromoteCategoryStandalone :: IO ()
testCliPromoteCategoryStandalone =
  assertRight
    "standalone -Werror promotion"
    (resolveWarningSettings ["-Werror=shadowing-outer-scope"] Nothing Nothing Nothing)
    ( \settings -> do
        assertWarningState settings True True
        assertCategoryState settings UnusedBinding False False
    )

testPromoteAllEnabledToError :: IO ()
testPromoteAllEnabledToError =
  assertRight
    "-Werror promotes enabled warnings"
    (resolveWarningSettings ["-Wshadowing-outer-scope", "-Werror"] Nothing Nothing Nothing)
    (\settings -> assertWarningState settings True True)

testEnvErrorOverridesEnvWarning :: IO ()
testEnvErrorOverridesEnvWarning =
  assertRight
    "env error overrides env warning for same category"
    ( resolveWarningSettings
        []
        (Just "-shadowing-outer-scope")
        (Just "shadowing-outer-scope")
        Nothing
    )
    (\settings -> assertWarningState settings True True)

testDefaultDisabled :: IO ()
testDefaultDisabled =
  assertRight
    "default config"
    (resolveWarningSettings [] Nothing Nothing Nothing)
    (\settings -> assertWarningState settings False False)

testMalformedEnvWarningTokenList :: IO ()
testMalformedEnvWarningTokenList =
  assertLeftContains
    "malformed env warning token list"
    "empty warning token"
    (resolveWarningSettings [] (Just "shadowing-outer-scope,,unused-binding") Nothing Nothing)

testUnknownCliCategory :: IO ()
testUnknownCliCategory =
  assertLeftContains
    "unknown cli category"
    "unknown warning category"
    (resolveWarningSettings ["-Wnot-real"] Nothing Nothing Nothing)

testUnknownEnvCategory :: IO ()
testUnknownEnvCategory =
  assertLeftContains
    "unknown env category"
    "unknown warning category"
    (resolveWarningSettings [] (Just "not-real") Nothing Nothing)

testUnknownConfigCategory :: IO ()
testUnknownConfigCategory =
  assertLeftContains
    "unknown config category"
    "unknown warning category"
    (resolveWarningSettings [] Nothing Nothing (Just "not-real\n"))

assertWarningState :: WarningSettings -> Bool -> Bool -> IO ()
assertWarningState settings expectedEnabled expectedError = do
  assertEqual
    "enabled state"
    expectedEnabled
    (isWarningEnabled settings ShadowingOuterScope)
  assertEqual
    "error state"
    expectedError
    (isWarningError settings ShadowingOuterScope)

assertCategoryState :: WarningSettings -> WarningCategory -> Bool -> Bool -> IO ()
assertCategoryState settings category expectedEnabled expectedError = do
  assertEqual
    ("enabled state for " <> Text.pack (show category))
    expectedEnabled
    (isWarningEnabled settings category)
  assertEqual
    ("error state for " <> Text.pack (show category))
    expectedError
    (isWarningError settings category)

assertWarningMetadata :: WarningCategory -> Text -> Text -> IO ()
assertWarningMetadata category expectedCode expectedToken = do
  assertEqual ("warning code for " <> expectedToken) expectedCode (diagnosticCodeText (warningCode category))
  assertEqual ("warning token for " <> expectedToken) expectedToken (warningToken category)
