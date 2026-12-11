{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.AST
  ( Expr (..),
    Literal (..),
    Method (..),
    NominalDeclaration (..),
    Statement (..),
    parsedSourceBody,
  )
import Jazz.Compiler.BuiltinCatalog
  ( BuiltinSymbol (..),
    ScalarType (..),
    allBuiltinSymbols,
    builtinSymbolArity,
    builtinSymbolKernelName,
    builtinSymbolName,
    lookupKernelBuiltinSymbol,
    renderNumericTypeName,
  )
import Jazz.Compiler.BundledPrelude
  ( bundledPreludeSource,
  )
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Driver
  ( compileErrors,
    compileSource,
    defaultCompilerOptions,
    runCompileErrors,
    runOutput,
    runRuntimeErrors,
    runSource,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Name
  ( identifierText,
    mkIdentifier,
  )
import Jazz.Compiler.Parser (parseSourceUnit)
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.Semantics.Runtime.Fixtures
  ( FixtureExpr,
    expressionApply,
    expressionBlock,
    expressionKernelFunction,
    expressionList,
    expressionLiteral,
    expressionVariable,
    statementExpression,
  )
import Jazz.Compiler.Semantics.Runtime.ResolvedFixture (evaluateFixture)
import Jazz.Compiler.SourceSpan (pointSpan)
import Jazz.Compiler.TypeRepresentation (NumericType (..), SemanticType (..))
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    assertLeftDiagnosticContains,
    assertRight,
    noPreludeOptions,
    runTestSuite,
  )
import Jazz.TestSource
  ( readCheckedInJazzSource,
  )

main :: IO ()
main = runTestSuite "BuiltinCatalog" tests

tests :: [NamedTest]
tests =
  [ ("catalog round-trips builtin names", testCatalogRoundTripsBuiltinNames),
    ("catalog arity contract is stable", testCatalogArityContract),
    ("ordinary Jazz conversions wire the complete numeric matrix", testConversionMatrix),
    ("default conversion aliases stay prelude-only", testDefaultConversionAliasesStayPreludeOnly),
    ("bundled prelude embeds the checked-in Jazz source", testBundledPreludeMatchesCheckedInSource),
    ("bundled prelude keeps text traversal intrinsics private", testBundledPreludeKeepsTextTraversalIntrinsicsPrivate),
    ("bundled prelude keeps host IO intrinsics private", testBundledPreludeKeepsHostIOIntrinsicsPrivate),
    ("no-prelude compilation keeps map kernel-only", testNoPreludeMapStaysKernelOnly),
    ("compile pipeline treats catalog builtins as bound names", testCompilePipelineTreatsCatalogBuiltinsAsBound),
    ("runtime exposes catalog builtins as callable values", testRuntimeExposesCatalogBuiltinsAsFunctions),
    ("no-prelude path rejects canonical builtin aliases", testNoPreludePathRejectsCanonicalAliases),
    ("no-prelude path keeps kernel builtin names available", testNoPreludePathKeepsKernelNames),
    ("builtin over-application reports runtime failure after saturation", testRuntimeBuiltinOverApplicationFails)
  ]

expectedBuiltins :: [(BuiltinSymbol, Text, Int)]
expectedBuiltins =
  [ (BuiltinAdd NumericInt64, "addInt64", 2),
    (BuiltinSubtract NumericInt64, "subtractInt64", 2),
    (BuiltinMultiply NumericInt64, "multiplyInt64", 2),
    (BuiltinDivide NumericInt64, "divideInt64", 2),
    (BuiltinEquals ScalarBool, "equalsBool", 2),
    (BuiltinLessThan NumericInt64, "lessThanInt64", 2),
    (BuiltinGreaterThan NumericInt64, "greaterThanInt64", 2),
    (BuiltinMap, "map", 2),
    (BuiltinFilter, "filter", 2),
    (BuiltinHd, "hd", 1),
    (BuiltinTl, "tl", 1),
    (BuiltinConvert NumericInt64 NumericInt8, "convertInt64ToInt8", 1),
    (BuiltinConvert NumericInt64 NumericInt16, "convertInt64ToInt16", 1),
    (BuiltinConvert NumericInt64 NumericInt32, "convertInt64ToInt32", 1),
    (BuiltinConvert NumericInt64 NumericInt64, "convertInt64ToInt64", 1),
    (BuiltinConvert NumericInt64 NumericUInt8, "convertInt64ToUInt8", 1),
    (BuiltinConvert NumericInt64 NumericUInt16, "convertInt64ToUInt16", 1),
    (BuiltinConvert NumericInt64 NumericUInt32, "convertInt64ToUInt32", 1),
    (BuiltinConvert NumericInt64 NumericUInt64, "convertInt64ToUInt64", 1),
    (BuiltinConvert NumericInt64 NumericFloat16, "convertInt64ToFloat16", 1),
    (BuiltinConvert NumericInt64 NumericFloat32, "convertInt64ToFloat32", 1),
    (BuiltinConvert NumericInt64 NumericFloat64, "convertInt64ToFloat64", 1),
    (BuiltinListPrependRaw, "listPrependRaw", 2),
    (BuiltinListReverseRaw, "listReverseRaw", 1),
    (BuiltinCharToUInt32, "charToUInt32", 1),
    (BuiltinCharFromUInt32Raw, "charFromUInt32Raw", 1),
    (BuiltinCharIsAlpha, "charIsAlpha", 1),
    (BuiltinCharIsAlphaNum, "charIsAlphaNum", 1),
    (BuiltinCharIsDigit, "charIsDigit", 1),
    (BuiltinCharIsSpace, "charIsSpace", 1),
    (BuiltinCharIsHexDigit, "charIsHexDigit", 1),
    (BuiltinCharIsLower, "charIsLower", 1),
    (BuiltinCharIsUpper, "charIsUpper", 1),
    (BuiltinCharToLower, "charToLower", 1),
    (BuiltinCharToUpper, "charToUpper", 1),
    (BuiltinTextLength, "textLength", 1),
    (BuiltinTextUnconsRaw, "textUnconsRaw", 1),
    (BuiltinTextAppend, "textAppend", 2),
    (BuiltinTextAppendChar, "textAppendChar", 2),
    (BuiltinTextFromChars, "textFromChars", 1),
    (BuiltinTextConcat, "textConcat", 1),
    (BuiltinRenderValue, "renderValue", 1),
    (BuiltinReadTextRaw, "readTextRaw!", 1),
    (BuiltinWriteTextRaw, "writeTextRaw!", 2),
    (BuiltinReadStdinRaw, "readStdinRaw!", 1),
    (BuiltinWriteStdoutRaw, "writeStdoutRaw!", 1),
    (BuiltinWriteStderrRaw, "writeStderrRaw!", 1),
    (BuiltinArguments, "arguments!", 1),
    (BuiltinExit, "exit!", 1)
  ]

testCatalogRoundTripsBuiltinNames :: IO ()
testCatalogRoundTripsBuiltinNames = do
  mapM_ assertRoundTrip expectedBuiltins
  mapM_
    ( \symbol ->
        assertEqual
          "concrete family lookup"
          (Just symbol)
          (lookupKernelBuiltinSymbol (builtinSymbolKernelName symbol))
    )
    allBuiltinSymbols
  where
    assertRoundTrip (symbol, name, _) = do
      assertEqual ("builtin name for " <> Text.pack (show symbol)) name (builtinSymbolName symbol)
      assertEqual
        ("kernel lookup for " <> name)
        (Just symbol)
        (lookupKernelBuiltinSymbol (builtinSymbolKernelName symbol))

testCatalogArityContract :: IO ()
testCatalogArityContract = do
  mapM_ assertArity expectedBuiltins
  where
    assertArity (symbol, _, expectedArity) =
      assertEqual
        ("arity for " <> Text.pack (show symbol))
        expectedArity
        (builtinSymbolArity symbol)

testDefaultConversionAliasesStayPreludeOnly :: IO ()
testDefaultConversionAliasesStayPreludeOnly = do
  toIntResult <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions "x = __kernel_toInt 1."
  assertEqual
    "no-prelude compile rejects __kernel_toInt"
    ["error: E1001 <standalone>:1:5: unbound variable '__kernel_toInt'"]
    (map renderDiagnostic (compileErrors toIntResult))
  toFloatResult <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions "x = __kernel_toFloat 1."
  assertEqual
    "no-prelude compile rejects __kernel_toFloat"
    ["error: E1001 <standalone>:1:5: unbound variable '__kernel_toFloat'"]
    (map renderDiagnostic (compileErrors toFloatResult))

testBundledPreludeMatchesCheckedInSource :: IO ()
testBundledPreludeMatchesCheckedInSource = do
  checkedInPrelude <- readCheckedInJazzSource "Prelude.jz"
  assertEqual
    "embedded prelude matches normalized checked-in source"
    bundledPreludeSource
    (normalizePreludeLineEndings checkedInPrelude)

testBundledPreludeKeepsTextTraversalIntrinsicsPrivate :: IO ()
testBundledPreludeKeepsTextTraversalIntrinsicsPrivate =
  mapM_ assertPrivateIntrinsic ["textLength", "textUnconsRaw"]

testBundledPreludeKeepsHostIOIntrinsicsPrivate :: IO ()
testBundledPreludeKeepsHostIOIntrinsicsPrivate =
  mapM_
    assertPrivateIntrinsic
    [ "readTextRaw!",
      "writeTextRaw!",
      "readStdinRaw!",
      "writeStdoutRaw!",
      "writeStderrRaw!",
      "arguments!",
      "exit!"
    ]

assertPrivateIntrinsic :: Text -> IO ()
assertPrivateIntrinsic name = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions (name <> ".")
  assertEqual
    ("intrinsic has no public alias: " <> name)
    ["error: E1001 <standalone>:1:1: unbound variable '" <> name <> "'"]
    (map renderDiagnostic (compileErrors result))

normalizePreludeLineEndings :: Text -> Text
normalizePreludeLineEndings text =
  let withoutCrLf = Text.replace "\r\n" "\n" text
   in Text.replace "\r" "\n" withoutCrLf

testNoPreludeMapStaysKernelOnly :: IO ()
testNoPreludeMapStaysKernelOnly = do
  kernelResult <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions "__kernel_map."
  assertEqual "no-prelude compilation accepts kernel map" [] (compileErrors kernelResult)
  canonicalResult <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions "map."
  assertEqual
    "no-prelude compilation rejects canonical map alias"
    ["error: E1001 <standalone>:1:1: unbound variable 'map'"]
    (map renderDiagnostic (compileErrors canonicalResult))

testCompilePipelineTreatsCatalogBuiltinsAsBound :: IO ()
testCompilePipelineTreatsCatalogBuiltinsAsBound =
  mapM_ assertBuiltinCompiles expectedPreludeTargets
  where
    assertBuiltinCompiles (_, name, _) = do
      result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions ("x! = " <> name <> ".")
      assertEqual ("compile errors for " <> name) [] (compileErrors result)

testRuntimeExposesCatalogBuiltinsAsFunctions :: IO ()
testRuntimeExposesCatalogBuiltinsAsFunctions =
  mapM_ assertBuiltinRuns expectedPreludeTargets
  where
    assertBuiltinRuns (_, name, _) = do
      result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost (name <> ".")
      assertEqual ("compile errors for " <> name) [] (runCompileErrors result)
      assertEqual ("runtime errors for " <> name) [] (runRuntimeErrors result)
      assertEqual ("runtime output for " <> name) (Just "<function>") (runOutput result)

testNoPreludePathRejectsCanonicalAliases :: IO ()
testNoPreludePathRejectsCanonicalAliases =
  mapM_ assertBuiltinRejectedWithoutPrelude expectedPreludeTargets
  where
    assertBuiltinRejectedWithoutPrelude (_, name, _) = do
      compileResult <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions ("x = " <> name <> ".")
      assertEqual
        ("no-prelude compile rejects canonical alias " <> name)
        ["error: E1001 <standalone>:1:5: unbound variable '" <> name <> "'"]
        (map renderDiagnostic (compileErrors compileResult))
      runResult <- runSource SourceIdentity.standaloneSourceFile noPreludeOptions disabledRuntimeHost (name <> ".")
      assertEqual
        ("no-prelude runtime compile rejects canonical alias " <> name)
        ["error: E1001 <standalone>:1:1: unbound variable '" <> name <> "'"]
        (map renderDiagnostic (runCompileErrors runResult))
      assertEqual ("no-prelude runtime errors stay empty on compile failure for " <> name) [] (runRuntimeErrors runResult)
      assertEqual ("no-prelude runtime output is suppressed for " <> name) Nothing (runOutput runResult)

testNoPreludePathKeepsKernelNames :: IO ()
testNoPreludePathKeepsKernelNames =
  mapM_ assertKernelBuiltinRunsWithoutPrelude expectedBuiltins
  where
    assertKernelBuiltinRunsWithoutPrelude (symbol, _, _) = do
      let kernelName = builtinSymbolKernelName symbol
      compileResult <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions ("x! = " <> kernelName <> ".")
      assertEqual ("no-prelude compile errors for " <> kernelName) [] (compileErrors compileResult)
      runResult <- runSource SourceIdentity.standaloneSourceFile noPreludeOptions disabledRuntimeHost (kernelName <> ".")
      assertEqual ("no-prelude runtime compile errors for " <> kernelName) [] (runCompileErrors runResult)
      assertEqual ("no-prelude runtime errors for " <> kernelName) [] (runRuntimeErrors runResult)
      assertEqual ("no-prelude runtime output for " <> kernelName) (Just "<function>") (runOutput runResult)

testRuntimeBuiltinOverApplicationFails :: IO ()
testRuntimeBuiltinOverApplicationFails =
  mapM_ assertOverApplicationFails expectedPreludeTargets
  where
    assertOverApplicationFails (_, name, _) = do
      let expr = overAppliedBuiltinExpr name
      assertLeftDiagnosticContains
        ("over-application runtime error for " <> name)
        "E3020"
        =<< evaluateFixture expr

-- Apply one extra argument after a builtin is fully saturated. Runtime should
-- reject application of the resulting non-function value.
overAppliedBuiltinExpr :: Text -> FixtureExpr
overAppliedBuiltinExpr name =
  runtimeExpr $
    case name of
      "filter" ->
        expressionApply
          ( expressionApply
              (expressionApply (expressionVariable "__kernel_filter") (expressionApply (expressionKernelFunction "<") (expressionLiteral (LInt 1))))
              (expressionList [expressionLiteral (LInt 2), expressionLiteral (LInt 3)])
          )
          (expressionLiteral (LInt 4))
      "hd" ->
        expressionApply
          (expressionApply (expressionVariable "__kernel_hd") (expressionList [expressionLiteral (LInt 1)]))
          (expressionLiteral (LInt 2))
      "tl" ->
        expressionApply
          (expressionApply (expressionVariable "__kernel_tl") (expressionList [expressionLiteral (LInt 1), expressionLiteral (LInt 2)]))
          (expressionLiteral (LInt 3))
      _ -> expressionApply (expressionVariable (mkIdentifier name)) (expressionLiteral (LInt 1))

runtimeExpr :: FixtureExpr -> FixtureExpr
runtimeExpr expr =
  expressionBlock
    [ statementExpression
        (pointSpan 1 1)
        expr
    ]

expectedPreludeTargets :: [(BuiltinSymbol, Text, Int)]
expectedPreludeTargets =
  [(BuiltinFilter, "filter", 2), (BuiltinHd, "hd", 1), (BuiltinTl, "tl", 1)]

-- A type-correct but swapped bridge is still wrong. Inspect authored wiring,
-- including class target, implementation source, method name and kernel target.
testConversionMatrix :: IO ()
testConversionMatrix =
  assertRight "parse Prelude conversion declarations" (parseSourceUnit Nothing bundledPreludeSource) $ \source ->
    assertEqual "conversion matrix" (sort expected) (sort (actual (parsedSourceBody source)))
  where
    numericTypes = [minBound .. maxBound]
    targets = ["To" <> renderNumericTypeName target | target <- numericTypes]
    expected =
      [ ( "To" <> targetName,
          renderNumericTypeName source,
          "to" <> targetName,
          builtinSymbolKernelName (BuiltinConvert source target)
        )
      | source <- numericTypes,
        target <- numericTypes,
        let targetName = renderNumericTypeName target
      ]
    actual :: [Statement] -> [(Text, Text, Text, Text)]
    actual statements =
      [ (identifierText capability, identifierText source, identifierText method, identifierText kernel)
      | (SNominal _ (NominalImplementation capability (SemanticNamedConstructor source, []) [Method _ method body])) <- statements,
        identifierText capability `elem` targets,
        EVar _ kernel <- [body]
      ]
