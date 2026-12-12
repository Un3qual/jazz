{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.DeepSeq (rnf)
import Control.Exception (IOException, evaluate, throw, try)
import Data.IORef
  ( IORef,
    modifyIORef',
    newIORef,
    readIORef,
  )
import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.Diagnostics
  ( DiagnosticLabelRole (CustomLabel),
    DiagnosticOrigin (CompilationOrigin),
    appendDiagnosticSecondaryLabel,
    mkErrorDiagnostic,
    setDiagnosticPrimaryLabel,
  )
import Jazz.Compiler.Diagnostics.Catalog (ErrorCode (E1001))
import Jazz.Compiler.Force
  ( forceRuntimeOutputResult,
  )
import Jazz.Compiler.Identity
  ( BinderId (..),
    CapabilityId (..),
    Declaration (..),
    ImplId (..),
    NodeId (..),
    ResolvedReference (LexicalReference),
  )
import Jazz.Compiler.Modules.Exports (ModuleExport (..), exportTable)
import Jazz.Compiler.Modules.Identity (SourceUnitOwner (StandaloneSourceUnit), standaloneModulePath)
import Jazz.Compiler.Modules.Interface
  ( ModuleEntry (..),
    emptyModuleInterface,
    interfaceNames,
  )
import Jazz.Compiler.Name
  ( NameNamespace (CapabilityNamespace, ConstructorNamespace, TypeNamespace, ValueNamespace),
    mkIdentifier,
    resolvedLocalName,
    resolvedNameMemberText,
  )
import Jazz.Compiler.NominalFixtures (nominalFixtures)
import Jazz.Compiler.Profiling
  ( BenchmarkGroup (..),
    CompilerStage (..),
    CompilerStageBoundary (..),
    benchmarkGroupName,
    compilerStageMarkerName,
    compilerStageName,
    withCompilerStageMarkers,
  )
import Jazz.Compiler.Runtime.Executable (RuntimeConstructorShape (..))
import Jazz.Compiler.Runtime.Outcome (RuntimeOutcome (..))
import Jazz.Compiler.Runtime.Types (RuntimeValue (VConstructorApplication))
import Jazz.Compiler.SemanticDeclarations
  ( ClassDefinition (ClassDefinition),
    ClassMethodType (ClassMethodScheme),
    DeclarationEnvironment (..),
    ImplementationTemplate (..),
    SchemeBinder (..),
    ScopeCapabilityFacts (..),
    SemanticBinding (SchemeTypeBinding),
    monomorphicScheme,
    quantifiedScheme,
  )
import Jazz.Compiler.SourceSpan (mkSourcePath, pointSpan, qualifySourceSpan)
import Jazz.Compiler.TypeRepresentation
  ( Kind (..),
    SemanticType (..),
  )
import Jazz.TestCore (publishClosedFixture)
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    runTestSuite,
  )
import System.Directory (doesFileExist)

main :: IO ()
main = runTestSuite "ProfilingSpec" tests

tests :: [NamedTest]
tests =
  [ ("benchmark group names are stable", testBenchmarkGroupMetadata),
    ("compiler stage names are stable, non-empty, and unique", testCompilerStageNames),
    ("compiler stage markers pair around successful actions", testSuccessfulStageMarkers),
    ("compiler stage markers pair around failed actions", testFailedStageMarkers),
    ("module interface forcing evaluates nested payloads", testDeepModuleInterfaceForcing),
    ("module publication materializes owned capability products", testOwnedCapabilityPublication),
    ("diagnostic forcing evaluates nested spans and labels", testDeepDiagnosticForcing),
    ("runtime-result forcing follows rendered-output semantics", testRuntimeResultForcingFollowsRendering),
    ("GHC profiling presets are checked in separately", testProfilingPresetsExist)
  ]

testBenchmarkGroupMetadata :: IO ()
testBenchmarkGroupMetadata = do
  let groups = [minBound .. maxBound] :: [BenchmarkGroup]
  assertEqual
    "benchmark group names"
    [ "source-preparation",
      "compilation",
      "runtime",
      "whole-program"
    ]
    (map benchmarkGroupName groups)

testCompilerStageNames :: IO ()
testCompilerStageNames = do
  let stages = [minBound .. maxBound] :: [CompilerStage]
      names = map compilerStageName stages
  assertEqual "stage names are non-empty" True (all (not . Text.null) names)
  assertEqual "stage names are unique" (length names) (length (nub names))

testSuccessfulStageMarkers :: IO ()
testSuccessfulStageMarkers = do
  markers <- newIORef []
  result <-
    withCompilerStageMarkers
      (recordMarker markers)
      ParsingStage
      (pure (42 :: Int))
  recorded <- reverse <$> readIORef markers
  assertEqual "profiled action result" 42 result
  assertEqual
    "successful marker pair"
    [ compilerStageMarkerName CompilerStageBegin ParsingStage,
      compilerStageMarkerName CompilerStageEnd ParsingStage
    ]
    recorded

testFailedStageMarkers :: IO ()
testFailedStageMarkers = do
  markers <- newIORef []
  result <-
    try
      ( withCompilerStageMarkers
          (recordMarker markers)
          EvaluationStage
          (ioError (userError "profiled stage failure"))
      ) ::
      IO (Either IOException ())
  recorded <- reverse <$> readIORef markers
  assertEqual "profiled action failed" True (either (const True) (const False) result)
  assertEqual
    "failed marker pair"
    [ compilerStageMarkerName CompilerStageBegin EvaluationStage,
      compilerStageMarkerName CompilerStageEnd EvaluationStage
    ]
    recorded

testDeepModuleInterfaceForcing :: IO ()
testDeepModuleInterfaceForcing =
  mapM_
    assertInterfaceForced
    [ ( "value type",
        "nested expression type was forced",
        withEnvironment
          ( DeclarationEnvironment
              ( Map.singleton
                  (LexicalReference (BinderId (StandaloneSourceUnit standaloneModulePath, NodeId 1)))
                  (SchemeTypeBinding (monomorphicScheme (SemanticList deferredExpressionType)))
              )
              mempty
              mempty
          )
      ),
      ( "data type",
        "nested expression type was forced",
        withEnvironment
          mempty
            { declarationDataTypes =
                nominalFixtures
                  [ ( resolvedLocalName TypeNamespace (mkIdentifier "Container"),
                      [],
                      [ ( resolvedLocalName ConstructorNamespace (mkIdentifier "Container"),
                          [SemanticList (throw (userError "nested expression type was forced"))]
                        )
                      ]
                    )
                  ]
            }
      ),
      ( "class method",
        "nested signature type was forced",
        withEnvironment
          mempty
            { declarationCapabilities =
                mempty
                  { scopeClassFacts =
                      Map.singleton
                        (CapabilityId (resolvedLocalName CapabilityNamespace (mkIdentifier "Capability")))
                        ( ClassDefinition
                            TypeKind
                            []
                            ( Map.singleton
                                (mkIdentifier "method")
                                ( ClassMethodScheme
                                    0
                                    ( quantifiedScheme
                                        [SchemeBinder 0 TypeKind Nothing]
                                        []
                                        (SemanticList (throw (userError "nested signature type was forced")))
                                    )
                                    False
                                )
                            )
                        )
                  }
            }
      ),
      ( "impl method",
        "nested signature type was forced",
        withEnvironment
          mempty
            { declarationCapabilities =
                mempty
                  { scopeImplementations =
                      let identity = ImplId (StandaloneSourceUnit standaloneModulePath, NodeId 0)
                          capability = CapabilityId (resolvedLocalName CapabilityNamespace (mkIdentifier "Capability"))
                       in Map.singleton
                            identity
                            ( ImplementationTemplate
                                identity
                                (pointSpan 1 1)
                                capability
                                ( quantifiedScheme
                                    []
                                    []
                                    (SemanticList (throw (userError "nested signature type was forced")))
                                )
                                (Just [])
                            )
                  }
            }
      )
    ]
  where
    withEnvironment environment =
      either (error . show) id $
        publishClosedFixture
          ( exportTable
              ( Map.fromList
                  ( [ (ModuleExport ValueNamespace "value", ModuleTerm (Declaration key (resolvedLocalName ValueNamespace (mkIdentifier "value"))) Nothing)
                    | key <- Map.keys (declarationValues environment)
                    ]
                      <> [ (ModuleExport TypeNamespace (resolvedNameMemberText name), ModuleNominal name)
                         | name <- Map.keys (declarationDataTypes environment)
                         ]
                  )
              )
          )
          environment
          mempty
    deferredExpressionType = throw (userError "nested expression type was forced")
    assertInterfaceForced (label, marker, interface) =
      assertForcesMarker (label <> " payload") marker (evaluate (rnf interface))

testOwnedCapabilityPublication :: IO ()
testOwnedCapabilityPublication =
  mapM_
    check
    [ ( "class payload",
        mempty
          { scopeClassFacts =
              Map.singleton capability $
                ClassDefinition TypeKind [] $
                  Map.singleton (mkIdentifier "method") $
                    ClassMethodScheme 0 (monomorphicScheme (SemanticTuple [])) (deferred "class payload")
          }
      ),
      ( "superclass route",
        mempty
          { scopeSuperclassRoutes =
              Map.singleton capability (Map.singleton capability [deferred "superclass route"])
          }
      ),
      ( "implementation index",
        mempty {scopeImplementationIndex = deferred "implementation index"}
      )
    ]
  where
    capability = CapabilityId (resolvedLocalName CapabilityNamespace (mkIdentifier "Capability"))
    deferred label = throw (userError label)
    check (label, facts) =
      assertForcesMarker "owned capability publication" label
        $ evaluate
        $ publishClosedFixture
          (interfaceNames emptyModuleInterface)
          (mempty {declarationCapabilities = facts})
          mempty
        `seq` ()

testDeepDiagnosticForcing :: IO ()
testDeepDiagnosticForcing =
  mapM_
    (\(label, marker, diagnostic) -> assertForcesMarker label marker (evaluate (rnf diagnostic)))
    [ ( "primary label span",
        "diagnostic primary label span was forced",
        setDiagnosticPrimaryLabel
          ((qualifySourceSpan (throw (userError "diagnostic primary label span was forced")) (pointSpan 1 1)))
          (CustomLabel "primary")
          baseDiagnostic
      ),
      ( "primary label source path tail",
        "diagnostic source path tail was forced",
        setDiagnosticPrimaryLabel
          ( qualifySourceSpan
              (mkSourcePath ('x' : throw (userError "diagnostic source path tail was forced")))
              (pointSpan 1 1)
          )
          (CustomLabel "primary")
          baseDiagnostic
      ),
      ( "secondary label message",
        "diagnostic secondary label message was forced",
        appendDiagnosticSecondaryLabel
          (pointSpan 2 3)
          (throw (userError "diagnostic secondary label message was forced"))
          baseDiagnostic
      )
    ]
  where
    baseDiagnostic = mkErrorDiagnostic E1001 CompilationOrigin "diagnostic"

assertForcesMarker :: Text -> String -> IO () -> IO ()
assertForcesMarker label marker action = do
  result <- try action :: IO (Either IOException ())
  case result of
    Left exception
      | Text.pack marker `Text.isInfixOf` Text.pack (show exception) -> pure ()
      | otherwise -> throw exception
    Right () -> ioError (userError (Text.unpack (label <> " stayed lazy")))

testRuntimeResultForcingFollowsRendering :: IO ()
testRuntimeResultForcingFollowsRendering = do
  let unrenderedArgument = throw (userError "unrendered partial-constructor argument was forced")
      value =
        VConstructorApplication
          (RuntimeConstructorShape (resolvedLocalName ConstructorNamespace (mkIdentifier "Partial")) 2)
          (Seq.singleton unrenderedArgument)
  result <-
    try (evaluate (forceRuntimeOutputResult (RuntimeOutcomeCompleted (Just value)))) ::
      IO (Either IOException ())
  case result of
    Left exception -> throw exception
    Right () -> pure ()

testProfilingPresetsExist :: IO ()
testProfilingPresetsExist = do
  stagePreset <- doesFileExist "cabal.project.profile-stages"
  hotspotPreset <- doesFileExist "cabal.project.profile-hotspots"
  assertEqual "stage profiling preset" True stagePreset
  assertEqual "hotspot profiling preset" True hotspotPreset

recordMarker :: IORef [Text] -> Text -> IO ()
recordMarker markers marker =
  modifyIORef' markers (marker :)
