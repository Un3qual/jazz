{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Modules.Loader.Shared
  ( moduleGraphProjectedSources,
    lookupSourceIn,
    resolverConfig,
    runModuleSources,
    compileModuleSources,
    assertModuleOutput,
    runsWithoutPrelude,
  )
where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Jazz.Compiler.Driver
  ( CompileResult,
    CompilerOptions,
    RunResult,
    compileModuleGraph,
    runCompileErrors,
    runModuleGraph,
    runOutput,
    runRuntimeErrors,
  )
import Jazz.Compiler.Modules.Resolver
  ( ModuleResolutionConfig (..),
  )
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.SourceRead (SourceRead (..))
import Jazz.TestHarness (NamedTest, assertEqual, noPreludeOptions, testModulePath)

moduleGraphProjectedSources :: Text -> Map.Map FilePath Text
moduleGraphProjectedSources projectedExpr =
  -- Explicit fragments are intentional: this program embeds a caller-supplied expression.
  Map.fromList
    [ ( "src/App/Main.jz",
        """
        module App::Main {
        import Lib::Data.
        projected.
        }
        """
      ),
      ("src/Lib/Data.jz", "module Lib::Data {\nvalues = [[1, 2], [3]].\nprojected = " <> projectedExpr <> ".\n}")
    ]

lookupSourceIn :: Map.Map FilePath Text -> FilePath -> IO SourceRead
lookupSourceIn sourceMap path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sourceMap)

resolverConfig :: ModuleResolutionConfig
resolverConfig =
  ModuleResolutionConfig
    { moduleRoots = ["src"],
      moduleExtension = ".jz"
    }

runModuleSources :: CompilerOptions -> Map.Map FilePath Text -> IO RunResult
runModuleSources options sources =
  runModuleGraph options disabledRuntimeHost resolverConfig (testModulePath "App::Main") (lookupSourceIn sources)

compileModuleSources :: CompilerOptions -> Map.Map FilePath Text -> IO CompileResult
compileModuleSources options sources =
  compileModuleGraph options resolverConfig (testModulePath "App::Main") (lookupSourceIn sources)

assertModuleOutput :: Maybe Text -> RunResult -> IO ()
assertModuleOutput expected result = do
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" expected (runOutput result)

runsWithoutPrelude :: Text -> Text -> [(FilePath, Text)] -> NamedTest
runsWithoutPrelude label expected files = (label, check)
  where
    check = runModuleSources noPreludeOptions (Map.fromList files) >>= assertModuleOutput (Just expected)
