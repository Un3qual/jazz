{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Modules.Loader.BasicTests
  ( basicTests,
  )
where

import Data.IORef
  ( newIORef,
    readIORef,
    writeIORef,
  )
import qualified Data.Map.Strict as Map
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Driver
  ( CompilerOptions (..),
    PreludeSource (..),
    compileErrors,
    compileWarnings,
    defaultCompilerOptions,
    runCompileErrors,
    runModuleGraph,
    runOutput,
    runRuntimeErrors,
    runWarnings,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Modules.Loader.Shared
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.SourceRead (SourceRead (..))
import Jazz.TestHarness
  ( NamedTest,
    assertContains,
    assertEqual,
    failTest,
    noPreludeOptions,
    testModulePath,
  )

basicTests :: [NamedTest]
basicTests =
  [ ("compile module graph succeeds for resolvable entry module", testCompileModuleGraphSuccess),
    ("run module graph produces runtime output from entry module", testRunModuleGraphSuccess),
    ("compile module graph default helper loads bundled prelude", testCompileModuleGraphDefaultLoadsBundledPrelude),
    ("run module graph explicit prelude exposes public helpers across files", testRunModuleGraphExplicitPreludeExposesPublicHelpersAcrossFiles),
    ("run module graph ignores dependency expression statements", testRunModuleGraphIgnoresDependencyExpressions),
    ("compile module graph validates dependency expression statements", testCompileModuleGraphValidatesDependencyExpressions),
    ("run module graph validates dependency expression statements before runtime", testRunModuleGraphValidatesDependencyExpressionsBeforeRuntime),
    ("compile module graph qualifies semantic diagnostic spans with source paths", testCompileModuleGraphQualifiesSemanticDiagnosticSpans),
    ("compile module graph qualifies explicit type application diagnostic spans", testCompileModuleGraphQualifiesExplicitTypeApplicationDiagnosticSpans),
    ("compile module graph reports module source parse diagnostics", testCompileModuleGraphParseFailure),
    ("run module graph skips unused dependency bindings during module evaluation", testRunModuleGraphSkipsUnusedDependencyBindingsDuringEvaluation),
    ("run module graph qualifies sibling data fields across modules", testRunModuleGraphQualifiesSiblingDataFieldsAcrossModules),
    ("loader reuses memoized source lookup across resolution and compilation", testMemoizedLookupReuse)
  ]

testCompileModuleGraphSuccess :: IO ()
testCompileModuleGraphSuccess = do
  result <- compileModuleSources noPreludeOptions sourceMap
  assertEqual "compile errors" [] (compileErrors result)
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Util.
            util.
            }
            """
          ),
          ( "src/Lib/Util.jz",
            """
            module Lib::Util {
            util = 1.
            }
            """
          )
        ]

testRunModuleGraphSuccess :: IO ()
testRunModuleGraphSuccess = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "1") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Util.
            util.
            }
            """
          ),
          ( "src/Lib/Util.jz",
            """
            module Lib::Util {
            util = 1.
            }
            """
          )
        ]

testCompileModuleGraphDefaultLoadsBundledPrelude :: IO ()
testCompileModuleGraphDefaultLoadsBundledPrelude = do
  result <- compileModuleSources defaultCompilerOptions sourceMap
  assertEqual "warnings" [] (compileWarnings result)
  assertEqual "compile errors" [] (compileErrors result)
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Data.
            map hd values.
            }
            """
          ),
          ( "src/Lib/Data.jz",
            """
            module Lib::Data {
            values = [[1, 2], [3], [4, 5]].
            }
            """
          )
        ]

testRunModuleGraphExplicitPreludeExposesPublicHelpersAcrossFiles :: IO ()
testRunModuleGraphExplicitPreludeExposesPublicHelpersAcrossFiles = do
  result <-
    runModuleSources
      ( defaultCompilerOptions
          { compilerPrelude =
              ( PreludeExplicit
                  (SourceIdentity.mkSourceFile "<explicit-prelude>")
                  """
                  map = __kernel_map.
                  hd = __kernel_hd.
                  """
              )
          }
      )
      sourceMap
  assertEqual "warnings" [] (runWarnings result)
  assertModuleOutput (Just "[1, 3]") result
  where
    sourceMap = moduleGraphProjectedSources "map hd values"

testRunModuleGraphIgnoresDependencyExpressions :: IO ()
testRunModuleGraphIgnoresDependencyExpressions = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "1") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Util.
            util.
            }
            """
          ),
          ( "src/Lib/Util.jz",
            """
            module Lib::Util {
            util = 1.
            __kernel_divideInt64 1 0.
            }
            """
          )
        ]

testCompileModuleGraphValidatesDependencyExpressions :: IO ()
testCompileModuleGraphValidatesDependencyExpressions = do
  result <- compileModuleSources noPreludeOptions sourceMap
  assertEqual "warnings" [] (compileWarnings result)
  case compileErrors result of
    [err] ->
      assertContains
        "dependency expression type"
        "E2006"
        (renderDiagnostic err)
    _ -> failTest "expected exactly one dependency expression type error"
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Util.
            util.
            }
            """
          ),
          ( "src/Lib/Util.jz",
            """
            module Lib::Util {
            util : Int.
            __kernel_addInt64 True 1.
            util = 1.
            }
            """
          )
        ]

testRunModuleGraphValidatesDependencyExpressionsBeforeRuntime :: IO ()
testRunModuleGraphValidatesDependencyExpressionsBeforeRuntime = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertEqual "warnings" [] (runWarnings result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output is suppressed" Nothing (runOutput result)
  case runCompileErrors result of
    [err] ->
      assertContains
        "dependency validation error"
        "E2006"
        (renderDiagnostic err)
    _ -> failTest "expected exactly one dependency validation compile error"
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Util.
            util.
            }
            """
          ),
          ( "src/Lib/Util.jz",
            """
            module Lib::Util {
            util : Int.
            __kernel_addInt64 True 1.
            util = 1.
            }
            """
          )
        ]

testCompileModuleGraphQualifiesSemanticDiagnosticSpans :: IO ()
testCompileModuleGraphQualifiesSemanticDiagnosticSpans = do
  result <- compileModuleSources noPreludeOptions sourceMap
  case compileErrors result of
    [err] -> do
      assertContains "semantic error code" "E2005" (renderDiagnostic err)
      assertContains "semantic primary source" "src/Lib/Bad.jz:3:5" (renderDiagnostic err)
      assertContains "semantic related source" "declared signature src/Lib/Bad.jz:2:1" (renderDiagnostic err)
    _ -> failTest "expected exactly one source-qualified dependency semantic error"
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Bad (x).
            x.
            }
            """
          ),
          ( "src/Lib/Bad.jz",
            """
            module Lib::Bad {
            x : Int.
            x = True.
            }
            """
          )
        ]

testCompileModuleGraphQualifiesExplicitTypeApplicationDiagnosticSpans :: IO ()
testCompileModuleGraphQualifiesExplicitTypeApplicationDiagnosticSpans = do
  result <- compileModuleSources noPreludeOptions sourceMap
  case compileErrors result of
    [err] -> do
      assertContains "explicit type application error code" "E2009" (renderDiagnostic err)
      assertContains "explicit type application source" "src/App/Main.jz:3:" (renderDiagnostic err)
    _ -> failTest "expected exactly one source-qualified explicit type application error"
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            id = \\(candidate) -> candidate.
            result = id @Unknown 1.
            result.
            }
            """
          )
        ]

testCompileModuleGraphParseFailure :: IO ()
testCompileModuleGraphParseFailure = do
  result <- compileModuleSources noPreludeOptions sourceMap
  assertEqual "warnings" [] (compileWarnings result)
  case compileErrors result of
    [err] -> do
      let rendered = renderDiagnostic err
      assertContains "module parse code" "E4004" rendered
      assertContains "module parse path" "src/App/Main.jz" rendered
      assertContains "merged module syntax" "expected '(' or '::' or '{'" rendered
    _ -> failTest "expected exactly one module parse error"
  where
    sourceMap =
      Map.fromList
        [("src/App/Main.jz", "module App::Main.")]

testRunModuleGraphSkipsUnusedDependencyBindingsDuringEvaluation :: IO ()
testRunModuleGraphSkipsUnusedDependencyBindingsDuringEvaluation = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "1") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Util.
            util.
            }
            """
          ),
          ( "src/Lib/Util.jz",
            """
            module Lib::Util {
            util = 1.
            bomb = __kernel_divideInt64 1 0.
            }
            """
          )
        ]

testRunModuleGraphQualifiesSiblingDataFieldsAcrossModules :: IO ()
testRunModuleGraphQualifiesSiblingDataFieldsAcrossModules = do
  result <- runModuleSources noPreludeOptions sourceMap
  assertModuleOutput (Just "Outer(Inner)") result
  where
    sourceMap =
      Map.fromList
        [ ( "src/App/Main.jz",
            """
            module App::Main {
            import Lib::Api (makeOuter).
            makeOuter.
            }
            """
          ),
          ( "src/Lib/Api.jz",
            """
            module Lib::Api {
            data Inner = Inner.
            data Outer = Outer Inner.
            makeOuter = Outer Inner.
            }
            """
          )
        ]

testMemoizedLookupReuse :: IO ()
testMemoizedLookupReuse = do
  readCountsRef <- newIORef (Map.empty :: Map.Map FilePath Int)
  result <-
    runModuleGraph
      noPreludeOptions
      disabledRuntimeHost
      resolverConfig
      (testModulePath "App::Main")
      (lookupSource readCountsRef)
  readCounts <- readIORef readCountsRef
  assertModuleOutput (Just "1") result
  assertEqual
    "entry module read exactly once"
    (Just 1)
    (Map.lookup "src/App/Main.jz" readCounts)
  assertEqual
    "dependency module read exactly once"
    (Just 1)
    (Map.lookup "src/Lib/Util.jz" readCounts)
  where
    lookupSource readCountsRef path = do
      readCounts <- readIORef readCountsRef
      let previousReads = Map.findWithDefault 0 path readCounts
          nextReadCount = previousReads + 1
      writeIORef readCountsRef (Map.insert path nextReadCount readCounts)
      pure (lookupByReadCount path nextReadCount)

    lookupByReadCount :: FilePath -> Int -> SourceRead
    lookupByReadCount path readCount =
      case path of
        -- Without memoization this second read would replace the resolver-accepted
        -- source and fail compilation. Memoized lookup should keep first-read content.
        "src/App/Main.jz"
          | readCount == 1 ->
              SourceLoaded
                """
                module App::Main {
                import Lib::Util.
                util.
                }
                """
          | otherwise -> SourceLoaded "broken = ."
        "src/Lib/Util.jz" ->
          SourceLoaded
            """
            module Lib::Util {
            util = 1.
            }
            """
        _ -> SourceMissing
