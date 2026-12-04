{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (bracket)
import Data.Aeson (Value (..), eitherDecode, object, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LazyByteString
import qualified Data.Text as Text
import Jazz.Benchmark.Metadata
  ( BenchmarkArtifactPaths (benchmarkArtifactDirectory),
    BenchmarkBuildMode (..),
    BenchmarkEnvironment (..),
    BenchmarkEnvironmentCapture (..),
    BenchmarkTimeMode (..),
    EnvironmentFact (..),
    benchmarkArtifactPaths,
    benchmarkBuildModeForProfiling,
    benchmarkEnvironmentJson,
    captureBenchmarkEnvironment,
    classifyProcessFact,
    createBenchmarkArtifactDirectory,
    validateEnvironmentLabel,
    writeBenchmarkEnvironment,
  )
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    failTest,
    runTestSuite,
  )
import System.Directory
  ( createDirectoryIfMissing,
    doesFileExist,
    getTemporaryDirectory,
    listDirectory,
    removeFile,
    removePathForcibly,
  )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, openTempFile)

main :: IO ()
main = runTestSuite "BenchmarkMetadata" tests

tests :: [NamedTest]
tests =
  [ ("encodes stable environment JSON", testStableEncoding),
    ("records unavailable optional platform facts", testUnavailablePlatformFact),
    ("records unavailable process facts without aborting", testUnavailableProcessFacts),
    ("classifies process command output", testProcessFactClassification),
    ("derives benchmark build mode from profiling configuration", testBuildModeSelection),
    ("accepts only path-safe environment labels", testEnvironmentLabels),
    ("writes labelled environment artifacts", testRecordedEnvironmentArtifact)
  ]

testStableEncoding :: IO ()
testStableEncoding = do
  let encoded = benchmarkEnvironmentJson fixtureEnvironment
  assertEqual
    "stable JSON schema and values"
    (eitherDecode expectedFixtureJson :: Either String Value)
    (eitherDecode encoded)

testUnavailablePlatformFact :: IO ()
testUnavailablePlatformFact = do
  let unavailableEnvironment =
        fixtureEnvironment
          { environmentCpuIdentity = UnavailableEnvironmentFact "not reported"
          }
  case eitherDecode (benchmarkEnvironmentJson unavailableEnvironment) of
    Left message -> failTest ("could not decode unavailable CPU identity: " <> Text.pack message)
    Right (Object fields) ->
      assertEqual
        "unavailable platform fact"
        (Just (object ["status" .= ("unavailable" :: Text.Text), "reason" .= ("not reported" :: Text.Text)]))
        (KeyMap.lookup "cpu_identity" fields)
    Right _ -> failTest "expected an environment object"

testUnavailableProcessFacts :: IO ()
testUnavailableProcessFacts =
  withTemporaryDirectory $ \emptyPath ->
    withEnvironmentVariable "PATH" emptyPath $ do
      environment <- captureBenchmarkEnvironment fixtureCapture
      assertUnavailable "git revision" (environmentGitRevision environment)
      assertUnavailable "git dirty state" (environmentGitDirty environment)
      assertUnavailable "Cabal version" (environmentCabalVersion environment)

testProcessFactClassification :: IO ()
testProcessFactClassification = do
  assertEqual
    "successful non-empty command output"
    (Right "revision")
    (classifyProcessFact False ExitSuccess "  revision\n" "")
  assertEqual
    "successful allowed empty command output"
    (Right "")
    (classifyProcessFact True ExitSuccess "  \n" "")
  assertEqual
    "successful empty command output"
    (Left "command produced no output")
    (classifyProcessFact False ExitSuccess "" "")
  assertEqual
    "failed command retains stderr"
    (Left "command failed (ExitFailure 1): failure details")
    (classifyProcessFact False (ExitFailure 1) "partial output" "  failure details\n")

testBuildModeSelection :: IO ()
testBuildModeSelection = do
  assertEqual "optimized build mode" OptimizedBenchmarkBuild (benchmarkBuildModeForProfiling False)
  assertEqual "profiling build mode" ProfilingBenchmarkBuild (benchmarkBuildModeForProfiling True)

testEnvironmentLabels :: IO ()
testEnvironmentLabels = do
  mapM_ assertAccepted ["m1-arm64", "linux_ci.2", "release-2026_07"]
  mapM_
    assertRejected
    [ "",
      ".hidden",
      "../escape",
      "nested/path",
      "with space",
      "mächine",
      Text.replicate 65 "a"
    ]
  where
    assertAccepted label =
      assertEqual ("accepted label " <> label) (Right label) (validateEnvironmentLabel label)
    assertRejected label =
      case validateEnvironmentLabel label of
        Left _ -> pure ()
        Right value -> failTest ("expected unsafe label to be rejected: " <> value)

testRecordedEnvironmentArtifact :: IO ()
testRecordedEnvironmentArtifact =
  withTemporaryDirectory $ \resultRoot -> do
    let environment =
          fixtureEnvironment
            { environmentLabel = "artifact-smoke",
              environmentSelectedCases = ["identifier-classifier"]
            }
    artifactPaths <-
      case benchmarkArtifactPaths resultRoot (environmentLabel environment) (environmentRunIdentifier environment) of
        Left message -> failTest message
        Right value -> pure value
    createBenchmarkArtifactDirectory artifactPaths
    writeBenchmarkEnvironment artifactPaths environment
    runDirectories <- listDirectory (resultRoot </> "artifact-smoke")
    assertEqual "one labelled run directory" [Text.unpack (environmentRunIdentifier environment)] runDirectories
    let environmentPath = benchmarkArtifactDirectory artifactPaths </> "environment.json"
    environmentExists <- doesFileExist environmentPath
    assertEqual "environment.json exists" True environmentExists
    encodedEnvironment <- LazyByteString.readFile environmentPath
    case eitherDecode encodedEnvironment of
      Left message -> failTest ("could not decode recorded metadata: " <> Text.pack message)
      Right (Object fields) -> do
        assertEqual "recorded environment label" (Just (String "artifact-smoke")) (KeyMap.lookup "environment_label" fields)
        assertEqual
          "recorded selected cases"
          (eitherDecode "[\"identifier-classifier\"]" :: Either String Value)
          (maybe (Left "missing selected_cases") Right (KeyMap.lookup "selected_cases" fields))
        assertEqual "recorded artifact directory" (benchmarkArtifactDirectory artifactPaths) (takeDirectory environmentPath)
      Right _ -> failTest "expected a recorded environment object"

fixtureEnvironment :: BenchmarkEnvironment
fixtureEnvironment =
  BenchmarkEnvironment
    { environmentSchemaVersion = 2,
      environmentRunIdentifier = "20260714T120000000000Z",
      environmentLabel = "m1-arm64",
      environmentGitRevision = AvailableEnvironmentFact "0123456789abcdef",
      environmentGitDirty = AvailableEnvironmentFact False,
      environmentCorpusSchemaVersion = 1,
      environmentSelectedCases = ["identifier-classifier", "mini-frontend"],
      environmentGhcVersion = "9.14.1",
      environmentCabalVersion = AvailableEnvironmentFact "3.16.0.0",
      environmentPackageVersion = "0.1.0.0",
      environmentOperatingSystem = "darwin",
      environmentArchitecture = "aarch64",
      environmentCpuIdentity = AvailableEnvironmentFact "Example CPU",
      environmentBuildMode = OptimizedBenchmarkBuild,
      environmentRtsCapabilities = 1,
      environmentRtsArguments = ["-T"],
      environmentBenchmarkArguments = ["--stdev=5", "--time-mode=cpu"],
      environmentTimeMode = CpuBenchmarkTime,
      environmentRunTimestamp = "2026-07-14T12:00:00Z"
    }

expectedFixtureJson :: LazyByteString.ByteString
expectedFixtureJson =
  "{\"schema_version\":2,\"run_id\":\"20260714T120000000000Z\",\"environment_label\":\"m1-arm64\",\"git_revision\":{\"status\":\"available\",\"value\":\"0123456789abcdef\"},\"git_dirty\":{\"status\":\"available\",\"value\":false},\"corpus_schema_version\":1,\"selected_cases\":[\"identifier-classifier\",\"mini-frontend\"],\"ghc_version\":\"9.14.1\",\"cabal_version\":{\"status\":\"available\",\"value\":\"3.16.0.0\"},\"package_version\":\"0.1.0.0\",\"operating_system\":\"darwin\",\"architecture\":\"aarch64\",\"cpu_identity\":{\"status\":\"available\",\"value\":\"Example CPU\"},\"build_mode\":\"optimized\",\"rts_capabilities\":1,\"rts_arguments\":[\"-T\"],\"benchmark_arguments\":[\"--stdev=5\",\"--time-mode=cpu\"],\"time_mode\":\"cpu\",\"run_timestamp\":\"2026-07-14T12:00:00Z\"}"

fixtureCapture :: BenchmarkEnvironmentCapture
fixtureCapture =
  BenchmarkEnvironmentCapture
    { capturePackageRoot = ".",
      captureRunIdentifier = "20260714T120000000000Z",
      captureEnvironmentLabel = "missing-tools",
      captureCorpusSchemaVersion = 1,
      captureSelectedCases = ["identifier-classifier"],
      captureBuildMode = OptimizedBenchmarkBuild,
      captureBenchmarkArguments = [],
      captureTimeMode = CpuBenchmarkTime,
      captureRunTimestamp = "2026-07-14T12:00:00Z"
    }

assertUnavailable :: Text.Text -> EnvironmentFact value -> IO ()
assertUnavailable label environmentFact =
  case environmentFact of
    UnavailableEnvironmentFact reason
      | not (Text.null reason) -> pure ()
    AvailableEnvironmentFact _ -> failTest (label <> " should be unavailable")
    UnavailableEnvironmentFact _ -> failTest (label <> " should include a reason")

withEnvironmentVariable :: String -> String -> IO value -> IO value
withEnvironmentVariable name value action =
  bracket
    (do previous <- lookupEnv name; setEnv name value; pure previous)
    (maybe (unsetEnv name) (setEnv name))
    (const action)

withTemporaryDirectory :: (FilePath -> IO a) -> IO a
withTemporaryDirectory = bracket create removePathForcibly
  where
    create = do
      temporaryDirectory <- getTemporaryDirectory
      (path, handle) <- openTempFile temporaryDirectory "jazz-benchmark-metadata"
      hClose handle
      removeFile path
      createDirectoryIfMissing True path
      pure path
