{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Semantics.PrimitiveSemantics.Shared
  ( assertCompileError,
    assertCompileErrorWithBundledPrelude,
    assertCompiles,
    assertCompilesWithBundledPrelude,
  )
where

import qualified Data.Text as Text
import Jazz.Compiler.BundledPrelude
  ( bundledPreludeSource,
  )
import Jazz.Compiler.Driver
  ( CompilerOptions (..),
    PreludeSource (..),
    compileErrors,
    compileSource,
    defaultCompilerOptions,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.TestHarness
  ( assertEqual,
    assertSingleDiagnosticContains,
  )

assertCompiles :: String -> IO ()
assertCompiles source = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions (Text.pack source)
  assertEqual "compile errors" [] (compileErrors result)

assertCompilesWithBundledPrelude :: String -> IO ()
assertCompilesWithBundledPrelude source = do
  result <-
    compileSource SourceIdentity.standaloneSourceFile (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") bundledPreludeSource}) (Text.pack source)
  assertEqual "compile errors" [] (compileErrors result)

assertCompileError :: String -> String -> String -> IO ()
assertCompileError source failureLabel errorCode = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions (Text.pack source)
  assertSingleDiagnosticContains
    (Text.pack failureLabel)
    (Text.pack errorCode)
    (compileErrors result)

assertCompileErrorWithBundledPrelude :: String -> String -> String -> IO ()
assertCompileErrorWithBundledPrelude source failureLabel errorCode = do
  result <-
    compileSource SourceIdentity.standaloneSourceFile (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") bundledPreludeSource}) (Text.pack source)
  assertSingleDiagnosticContains
    (Text.pack failureLabel)
    (Text.pack errorCode)
    (compileErrors result)
