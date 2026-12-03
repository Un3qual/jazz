{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Semantics.BindingSignature.Shared
  ( validSignatureProgram,
    separatedSignatureProgram,
    mismatchedSignatureProgram,
    useBeforeDefinitionProgram,
    nestedScopeProgram,
    selfRecursiveProgram,
    mutualRecursionProgram,
    threeNodeMutualRecursionProgram,
    nonRecursiveForwardReferenceProgram,
    retroactiveRebindingProgram,
    signatureTypeMismatchProgram,
    assertSourceOk,
    assertSourceOkWithoutPrelude,
    assertSourceErrorContains,
    assertSourceSingleErrorContains,
    assertSourceSingleErrorContainsWithoutPrelude,
    assertSourceSingleErrorCodeAndPrimarySpan,
    withSourceFixture,
    qualifiedEqSource,
    compileModuleSources,
  )
where

import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Jazz.Compiler.Diagnostics
  ( SourceSpan,
    qualifySourceSpan,
  )
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Driver
  ( CompileResult,
    compileErrors,
    compileModuleGraph,
    compileSource,
    defaultCompilerOptions,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Modules.Resolver (ModuleResolutionConfig (..))
import Jazz.Compiler.SourceRead (SourceRead (..))
import Jazz.TestHarness
  ( assertContains,
    assertEqual,
    assertSingleDiagnosticCode,
    assertSingleDiagnosticContains,
    assertSingleDiagnosticPrimaryStart,
    noPreludeOptions,
    testModulePath,
  )
import Jazz.TestSource (readCheckedInJazzTestFixture)

withSourceFixture :: FilePath -> (Text.Text -> IO ()) -> IO ()
withSourceFixture path check =
  readCheckedInJazzTestFixture ("semantics/binding-signature/" <> path) >>= check

validSignatureProgram :: Text.Text
validSignatureProgram = "x : Int.\nx = 1.\nx."

separatedSignatureProgram :: Text.Text
separatedSignatureProgram = "x : Int.\n1.\nx = 2."

mismatchedSignatureProgram :: Text.Text
mismatchedSignatureProgram = "x : Int.\ny = 2."

useBeforeDefinitionProgram :: Text.Text
useBeforeDefinitionProgram = "x.\nx = 1."

nestedScopeProgram :: Text.Text
nestedScopeProgram = "x = 1.\nnested = { x. }."

selfRecursiveProgram :: Text.Text
selfRecursiveProgram = " f = f. "

mutualRecursionProgram :: Text.Text
mutualRecursionProgram = " even = odd.\nodd = even. \neven."

threeNodeMutualRecursionProgram :: Text.Text
threeNodeMutualRecursionProgram = " a = b.\nb = c.\nc = a. \na."

nonRecursiveForwardReferenceProgram :: Text.Text
nonRecursiveForwardReferenceProgram = "x = y.\ny = 1.\nx."

retroactiveRebindingProgram :: Text.Text
retroactiveRebindingProgram = "x = y.\ny = 1.\ny = x.\nx."

signatureTypeMismatchProgram :: Text.Text
signatureTypeMismatchProgram = "x : Int.\nx = True."

assertSourceOk :: Text.Text -> IO ()
assertSourceOk src = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions src
  assertEqual "compile errors" [] (compileErrors result)

assertSourceOkWithoutPrelude :: Text.Text -> IO ()
assertSourceOkWithoutPrelude src = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions src
  assertEqual "compile errors" [] (compileErrors result)

assertSourceErrorContains :: Text.Text -> Text.Text -> IO ()
assertSourceErrorContains src needle = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions src
  assertContains "source error" needle (Text.unlines (map renderDiagnostic (compileErrors result)))

assertSourceSingleErrorContains :: Text.Text -> Text.Text -> IO ()
assertSourceSingleErrorContains src needle = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions src
  assertSingleDiagnosticContains "source error" needle (compileErrors result)

assertSourceSingleErrorContainsWithoutPrelude :: Text.Text -> Text.Text -> IO ()
assertSourceSingleErrorContainsWithoutPrelude src needle = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions src
  assertSingleDiagnosticContains "source error" needle (compileErrors result)

assertSourceSingleErrorCodeAndPrimarySpan :: Text.Text -> Text.Text -> SourceSpan -> IO ()
assertSourceSingleErrorCodeAndPrimarySpan src expectedCode expectedSpan = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions src
  assertSingleDiagnosticCode "source error code" expectedCode (compileErrors result)
  assertSingleDiagnosticPrimaryStart "source error primary span" (qualifySourceSpan "<standalone>" expectedSpan) (compileErrors result)

qualifiedEqSource :: Text.Text
qualifiedEqSource =
  """
  class Equatable(a) {
  equals : a -> a -> Bool.
  }.
  impl Equatable(Int) {
  equals = __kernel_equalsInt64.
  }.

  """

-- | Compile an App entry module and its dependencies from in-memory sources.
compileModuleSources :: [(FilePath, Text.Text)] -> IO CompileResult
compileModuleSources sources =
  compileModuleGraph
    noPreludeOptions
    (ModuleResolutionConfig ["src"] ".jz")
    (testModulePath "App")
    (pure . maybe SourceMissing SourceLoaded . (`Map.lookup` Map.fromList sources))
