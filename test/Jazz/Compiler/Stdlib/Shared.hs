{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Stdlib.Shared
  ( assertStdlibConstructorPrivate,
    assertSuccessfulStdlibOutput,
    runStdlibFixtureExpecting,
    runStdlibPrivateProbeValue,
    runStdlibSource,
    runStdlibSourceObserved,
  )
where

import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.BundledPrelude
  ( bundledPreludeSource,
  )
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    DiagnosticOrigin (CompilationOrigin),
    mkErrorDiagnostic,
  )
import Jazz.Compiler.Diagnostics.Catalog
  ( ErrorCode (E4001),
  )
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Diagnostics.Warnings
  ( defaultWarningSettings,
  )
import Jazz.Compiler.Driver
  ( CompilerOptions (..),
    RunResult,
    buildModuleProgram,
    defaultCompilerOptions,
    runCompileErrors,
    runModuleGraph,
    runOutput,
    runRuntimeErrors,
  )
import Jazz.Compiler.Modules.Compiler (BuildResult (..))
import Jazz.Compiler.Modules.Resolver
  ( ModuleResolutionConfig (..),
  )
import Jazz.Compiler.Modules.Runtime
  ( evaluateCompiledProgram,
  )
import Jazz.Compiler.Prelude
  ( PreludeSource (PreludeBundled),
  )
import Jazz.Compiler.Runtime
  ( RuntimeValue,
  )
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.Runtime.Observation
  ( RuntimeObservationRequest,
  )
import Jazz.Compiler.Runtime.Outcome (RuntimeOutcome (..))
import Jazz.Compiler.SourceRead (SourceRead (..))
import Jazz.TestHarness
  ( assertContains,
    assertEqual,
    failTest,
    testModulePath,
  )
import Jazz.TestSource
  ( readCheckedInJazzModuleSource,
    readCheckedInJazzTestFixture,
  )

runStdlibFixture :: [Text] -> FilePath -> IO RunResult
runStdlibFixture modulePath fixturePath = do
  source <- readCheckedInJazzTestFixture fixturePath
  runStdlibSource modulePath source

runStdlibFixtureExpecting :: [Text] -> FilePath -> Text -> IO ()
runStdlibFixtureExpecting modulePath fixturePath expectedOutput = do
  result <- runStdlibFixture modulePath fixturePath
  assertSuccessfulStdlibOutput expectedOutput result

assertSuccessfulStdlibOutput :: Text -> RunResult -> IO ()
assertSuccessfulStdlibOutput expectedOutput result = do
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just expectedOutput) (runOutput result)

assertStdlibConstructorPrivate :: [Text] -> Text -> Text -> IO ()
assertStdlibConstructorPrivate modulePath constructorName source = do
  result <- runStdlibSource modulePath source
  case runCompileErrors result of
    [] -> failTest (constructorName <> " constructor was unexpectedly public")
    diagnostics ->
      assertContains
        (constructorName <> " private-constructor diagnostic")
        ("unbound variable '" <> constructorName <> "'")
        (Text.unlines (map renderDiagnostic diagnostics))

runStdlibPrivateProbeValue :: [Text] -> Text -> IO (Either Diagnostic (Maybe RuntimeValue))
runStdlibPrivateProbeValue targetModulePath probeSource = do
  analyzedResult <-
    buildModuleProgram
      defaultWarningSettings
      (PreludeBundled bundledPreludeSource)
      resolverConfig
      (testModulePath (Text.intercalate "::" targetModulePath))
      probeSourceLookup
  case analyzedResult of
    BuildRejected (diagnostic : _) -> pure (Left diagnostic)
    BuildRejected [] -> pure (Left (privateProbeDiagnostic targetModulePath))
    BuildSucceeded analyzedProgram ->
      evaluateCompiledProgram analyzedProgram >>= \case
        RuntimeOutcomeCompleted runtime -> pure (Right (runtime))
        RuntimeOutcomeFailed diagnostic -> pure (Left diagnostic)
        RuntimeOutcomeExited status -> fail ("unexpected private probe exit: " <> show status)
  where
    targetSourcePath = "src/" <> modulePathFile targetModulePath <> ".jz"
    probeSourceLookup sourcePath = do
      maybeSource <- readCheckedInJazzModuleSource sourcePath
      pure
        ( case maybeSource of
            SourceLoaded source | sourcePath == targetSourcePath -> SourceLoaded (injectPrivateProbe probeSource source)
            other -> other
        )

runStdlibSource :: [Text] -> Text -> IO RunResult
runStdlibSource modulePath entrySource =
  runModuleGraph
    defaultCompilerOptions
    disabledRuntimeHost
    resolverConfig
    (testModulePath (Text.intercalate "::" modulePath))
    lookupSource
  where
    entryPath = "src/" <> modulePathFile modulePath <> ".jz"

    lookupSource path
      | path == entryPath = pure (SourceLoaded entrySource)
      | otherwise = readCheckedInJazzModuleSource path

runStdlibSourceObserved :: RuntimeObservationRequest -> [Text] -> Text -> IO RunResult
runStdlibSourceObserved observationRequest modulePath entrySource =
  runModuleGraph
    (defaultCompilerOptions {compilerObservation = observationRequest})
    disabledRuntimeHost
    resolverConfig
    (testModulePath (Text.intercalate "::" modulePath))
    lookupSource
  where
    entryPath = "src/" <> modulePathFile modulePath <> ".jz"

    lookupSource path
      | path == entryPath = pure (SourceLoaded entrySource)
      | otherwise = readCheckedInJazzModuleSource path

resolverConfig :: ModuleResolutionConfig
resolverConfig =
  ModuleResolutionConfig
    { moduleRoots = ["src"],
      moduleExtension = ".jz"
    }

modulePathFile :: [Text] -> FilePath
modulePathFile =
  foldr1 (\segment suffix -> segment <> "/" <> suffix) . map Text.unpack

injectPrivateProbe :: Text -> Text -> Text
injectPrivateProbe probeSource moduleSource =
  case Text.breakOnEnd "}" moduleSource of
    (prefix, suffix)
      | not (Text.null prefix) ->
          Text.dropEnd 1 prefix <> "\n" <> probeSource <> "\n}" <> suffix
    _ -> moduleSource

privateProbeDiagnostic :: [Text] -> Diagnostic
privateProbeDiagnostic modulePath =
  mkErrorDiagnostic
    E4001
    CompilationOrigin
    ("private stdlib probe could not retain module scope '" <> Text.intercalate "::" modulePath <> "'")
