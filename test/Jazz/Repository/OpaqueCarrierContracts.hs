{-# LANGUAGE OverloadedStrings #-}

module Jazz.Repository.OpaqueCarrierContracts
  ( opaqueCarrierRecordUpdateTests,
  )
where

import Control.Exception (bracket)
import Control.Monad (filterM, forM_, unless)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import Jazz.Repository.Root (findJazzPackageRoot)
import Jazz.TestHarness (NamedTest, failTest)
import System.Directory
  ( doesDirectoryExist,
    getTemporaryDirectory,
    removeFile,
  )
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, openTempFile)
import System.Process (CreateProcess (cwd), proc, readCreateProcessWithExitCode)

opaqueCarrierRecordUpdateTests :: [NamedTest]
opaqueCarrierRecordUpdateTests =
  [ ( "rejects external record updates for opaque compiler carriers",
      testRejectsOpaqueCarrierRecordUpdates
    )
  ]

data RecordUpdateCase = RecordUpdateCase
  { recordUpdateLabel :: Text,
    recordUpdateField :: Text,
    recordUpdateSource :: Text
  }

testRejectsOpaqueCarrierRecordUpdates :: IO ()
testRejectsOpaqueCarrierRecordUpdates = do
  packageRootResult <- findJazzPackageRoot
  packageRoot <-
    case packageRootResult of
      Left message -> failTest message
      Right root -> pure root
  packageDatabase <- findCompilerPackageDatabase packageRoot
  packageUnit <- findCompilerPackageUnit packageRoot packageDatabase
  temporaryRoot <- getTemporaryDirectory
  forM_ recordUpdateCases $ \recordUpdateCase ->
    withTemporarySource temporaryRoot (recordUpdateSource recordUpdateCase) $ \sourcePath -> do
      (exitCode, standardOutput, standardError) <-
        readCreateProcessWithExitCode
          ( ( proc
                "ghc"
                [ "-fno-code",
                  "-fforce-recomp",
                  "-v0",
                  "-package-db",
                  packageDatabase,
                  "-package-id",
                  packageUnit,
                  sourcePath
                ]
            )
              { cwd = Just packageRoot
              }
          )
          ""
      let compilerOutput = Text.pack (standardOutput <> standardError)
      case exitCode of
        ExitSuccess ->
          failTest
            ( recordUpdateLabel recordUpdateCase
                <> ": external record update unexpectedly compiled"
            )
        ExitFailure _ -> do
          unless ("record field" `Text.isInfixOf` compilerOutput) $
            failTest
              ( recordUpdateLabel recordUpdateCase
                  <> ": compilation failed for an unrelated reason: "
                  <> compilerOutput
              )
          let fieldName = recordUpdateField recordUpdateCase
          unless (fieldName `Text.isInfixOf` compilerOutput) $
            failTest
              ( recordUpdateLabel recordUpdateCase
                  <> ": compiler output did not reject field '"
                  <> fieldName
                  <> "': "
                  <> compilerOutput
              )

findCompilerPackageUnit :: FilePath -> FilePath -> IO String
findCompilerPackageUnit packageRoot packageDatabase = do
  (exitCode, standardOutput, standardError) <-
    readCreateProcessWithExitCode
      ( ( proc
            "ghc-pkg"
            [ "--package-db",
              packageDatabase,
              "find-module",
              "Jazz.Compiler.Modules.Resolved",
              "--simple-output"
            ]
        )
          { cwd = Just packageRoot
          }
      )
      ""
  case (exitCode, words standardOutput) of
    (ExitSuccess, [packageName]) ->
      resolveCompilerPackageUnit packageRoot packageDatabase packageName
    _ ->
      failTest
        ( "could not locate the built Jazz compiler package: "
            <> Text.pack (standardOutput <> standardError)
        )

resolveCompilerPackageUnit :: FilePath -> FilePath -> String -> IO String
resolveCompilerPackageUnit packageRoot packageDatabase packageName = do
  (exitCode, standardOutput, standardError) <-
    readCreateProcessWithExitCode
      ( ( proc
            "ghc-pkg"
            [ "--package-db",
              packageDatabase,
              "field",
              packageName,
              "id",
              "--simple-output"
            ]
        )
          { cwd = Just packageRoot
          }
      )
      ""
  case (exitCode, words standardOutput) of
    (ExitSuccess, [packageUnit]) -> pure packageUnit
    _ ->
      failTest
        ( "could not resolve the Jazz compiler package unit: "
            <> Text.pack (standardOutput <> standardError)
        )

findCompilerPackageDatabase :: FilePath -> IO FilePath
findCompilerPackageDatabase packageRoot = do
  (exitCode, standardOutput, standardError) <-
    readCreateProcessWithExitCode
      ((proc "ghc" ["--numeric-version"]) {cwd = Just packageRoot})
      ""
  case (exitCode, words standardOutput) of
    (ExitSuccess, [compilerVersion]) -> do
      executable <- getExecutablePath
      let ancestors = takeWhile (\path -> path /= takeDirectory path) (iterate takeDirectory executable)
          candidates =
            [directory </> "packagedb" </> ("ghc-" <> compilerVersion) | directory <- ancestors]
              <> [ packageRoot </> "dist-newstyle" </> "packagedb" </> ("ghc-" <> compilerVersion),
                   packageRoot </> "dist" </> "package.conf.inplace"
                 ]
      databases <- filterM doesDirectoryExist candidates
      case databases of
        packageDatabase : _ -> pure packageDatabase
        [] ->
          failTest
            ( "could not locate the compiler package database in "
                <> Text.pack (show candidates)
            )
    _ ->
      failTest
        ( "could not identify the active GHC version: "
            <> Text.pack (standardOutput <> standardError)
        )

withTemporarySource :: FilePath -> Text -> (FilePath -> IO result) -> IO result
withTemporarySource temporaryRoot source action =
  bracket createSource removeFile $ \sourcePath -> do
    TextIO.writeFile sourcePath source
    action sourcePath
  where
    createSource = do
      (sourcePath, handle) <- openTempFile temporaryRoot "jazz-opaque-record-update.hs"
      hClose handle
      pure sourcePath

recordUpdateCases :: [RecordUpdateCase]
recordUpdateCases =
  [ externalRecordUpdateCase
      "CompiledProgram artifact opacity"
      []
      ["import qualified Jazz.Compiler.Modules.Compiler as Compiler"]
      "Compiler.CompiledProgram"
      "Compiler.compiledExecutable"
      "Compiler.compiledExecutable",
    externalRecordUpdateCase
      "ExportTable opacity"
      []
      ["import qualified Jazz.Compiler.Modules.Exports as Exports"]
      "(Exports.ExportTable ())"
      "Exports.inventoryEntries"
      "Exports.exportInventoryEntries"
  ]

externalRecordUpdateCase :: Text -> [Text] -> [Text] -> Text -> Text -> Text -> RecordUpdateCase
externalRecordUpdateCase label languagePragmas imports carrierType fieldName accessorName =
  RecordUpdateCase
    { recordUpdateLabel = label,
      recordUpdateField = Text.takeWhileEnd (/= '.') fieldName,
      recordUpdateSource =
        Text.unlines
          ( languagePragmas
              <> ["module ExternalRecordUpdate where"]
              <> imports
              <> [ "escape :: " <> carrierType <> " -> " <> carrierType,
                   "escape value = value { " <> fieldName <> " = " <> accessorName <> " value }"
                 ]
          )
    }
