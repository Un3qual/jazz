{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (IOException, bracket, try)
import Control.Monad (forM, forM_, unless, when)
import Data.Aeson (Value (..), eitherDecodeStrict')
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import Data.Char (toLower)
import Data.Foldable (toList)
import Data.List (sort, sortOn, stripPrefix)
import Data.Maybe (isNothing, listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import Distribution.PackageDescription
  ( Library (..),
    LibraryName (LSubLibName),
    LibraryVisibility (LibraryVisibilityPrivate),
    PackageDescription (..),
    pkgName,
  )
import Distribution.PackageDescription.Configuration (flattenPackageDescription)
import Distribution.PackageDescription.Parsec (parseGenericPackageDescriptionMaybe)
import Distribution.Pretty (prettyShow)
import Distribution.Types.UnqualComponentName (mkUnqualComponentName)
import qualified Jazz.Compiler.AST as AST
import qualified Jazz.Compiler.AST as Surface
import Jazz.Compiler.Diagnostics
  ( DiagnosticOrigin (ToolingOrigin),
    mkErrorDiagnostic,
  )
import Jazz.Compiler.Diagnostics.Catalog
  ( ErrorCode (E5001),
  )
import Jazz.Compiler.Diagnostics.Render (renderDiagnostic)
import Jazz.Compiler.Diagnostics.TypeRendering
  ( renderSemanticTypeUsing,
  )
import Jazz.Compiler.Modules.Identity (modulePathTextSegments)
import Jazz.Compiler.Name (identifierText)
import Jazz.Compiler.Parser (parseSourceUnit)
import Jazz.Compiler.TypeRepresentation (SemanticType (..))
import qualified Jazz.Compiler.TypeRepresentation as TypeRep
import qualified Jazz.Repository.AuthoredSources as AuthoredSources
import Jazz.Repository.FeatureInventory
  ( inventorySurface,
    requiredAuthoredFeatures,
  )
import Jazz.Repository.OpaqueCarrierContracts (opaqueCarrierRecordUpdateTests)
import Jazz.Repository.Root (findJazzPackageRoot)
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    failTest,
    runTestSuite,
  )
import System.Directory
  ( canonicalizePath,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    getTemporaryDirectory,
    listDirectory,
    removeFile,
    removePathForcibly,
  )
import System.Exit (ExitCode (..))
import System.FilePath (makeRelative, normalise, takeDirectory, takeExtension, (</>))
import System.IO (hClose, openTempFile)
import System.Process (CreateProcess (cwd), proc, readCreateProcessWithExitCode)

main :: IO ()
main = runTestSuite "RepositoryAudit" tests

tests :: [NamedTest]
tests =
  [ ("discovers authored sources recursively by role and in path order", testAuthoredSourceInventory),
    ("covers the implemented Jazz surface across authored sources", testAuthoredFeatureInventory),
    ("covers every public standard-library module family", testStandardLibraryModuleInventory),
    ("uses the locked checked-in Jazz source tree", testCheckedInJazzSourceTree),
    ("validates the Jazz editor package metadata", testEditorPackageMetadata),
    ("parses the representative editor fixture", testEditorFixtureParses),
    ("uses the canonical repository layout", testCanonicalRepositoryLayout),
    ("locates the Jazz package root", testPackageRoot),
    ("validates the checked-in Cabal package policy", testCheckedInPackagePolicy),
    ("packages the complete public source distribution", testSourceDistributionInventory),
    ("falls back to scoped source-tree inventory without Git metadata", testSourceDistributionFallback),
    ("does not trust an unrelated parent Git repository", testSourceDistributionNestedRepositoryFallback),
    ("normalizes Windows-style Git inventory roots", testSourceDistributionWindowsRoots),
    ("normalizes Windows-style required source paths", testSourceDistributionWindowsRequiredPaths),
    ("rejects cross-platform generated source-distribution paths", testForbiddenSourceDistributionPaths),
    ("ignores generated VS Code extension packages", testVsixArtifactsIgnored),
    ("integrates the unified diagnostic and signature-rendering boundaries", testDiagnosticRenderingBoundaries),
    ("documents the shared program corpus and performance workflows", testPerformanceDocumentation)
  ]
    <> opaqueCarrierRecordUpdateTests

testAuthoredSourceInventory :: IO ()
testAuthoredSourceInventory =
  withTemporaryDirectory "jazz-authored-sources" $ \root -> do
    let expected =
          [ ("jazz/stdlib/One.jz", AuthoredSources.StandardLibrarySource),
            ("examples/Z.jz", AuthoredSources.ExampleSource),
            ("examples/nested/A.jz", AuthoredSources.ExampleSource),
            ("programs/sample/Main.jz", AuthoredSources.ProgramSource),
            ("editors/vscode-jazz/fixtures/syntax.jz", AuthoredSources.EditorFixtureSource)
          ]
    forM_ expected $ \(path, _) -> do
      createDirectoryIfMissing True (takeDirectory (root </> path))
      TextIO.writeFile (root </> path) "answer = 1."
    TextIO.writeFile (root </> "examples/ignored.txt") "This is not Jazz syntax."
    sources <- AuthoredSources.readAuthoredSources root
    assertEqual
      "discovered paths and roles"
      (sortOn fst expected)
      [(AuthoredSources.authoredRelativePath source, AuthoredSources.authoredRole source) | source <- sources]

testAuthoredFeatureInventory :: IO ()
testAuthoredFeatureInventory =
  withPackageRoot $ \packageRoot -> do
    sources <- AuthoredSources.readAuthoredSources packageRoot
    let observed =
          Set.unions
            [ inventorySurface (AuthoredSources.authoredSurface source)
            | source <- sources
            ]
        missing = requiredAuthoredFeatures `Set.difference` observed
    unless (Set.null missing) $
      failTest
        ( "authored Jazz sources do not exercise: "
            <> Text.pack (show (Set.toAscList missing))
        )

testStandardLibraryModuleInventory :: IO ()
testStandardLibraryModuleInventory =
  withPackageRoot $ \packageRoot -> do
    sources <- AuthoredSources.readAuthoredSources packageRoot
    let stdlibSources =
          filter
            ((== AuthoredSources.StandardLibrarySource) . AuthoredSources.authoredRole)
            sources
        publicModulePaths =
          Set.unions
            [ surfaceModulePaths (AuthoredSources.authoredSurface source)
            | source <- stdlibSources,
              AuthoredSources.authoredRelativePath source /= "jazz/stdlib/Prelude.jz"
            ]
        expectedModulePaths =
          Set.fromList
            [ ["Char"],
              ["Dictionary"],
              ["IO"],
              ["IOError"],
              ["List"],
              ["Map"],
              ["Maybe"],
              ["NonEmpty"],
              ["Queue"],
              ["Reduce"],
              ["Result"],
              ["Set"],
              ["Text"]
            ]
        preludeSources =
          filter
            ((== "jazz/stdlib/Prelude.jz") . AuthoredSources.authoredRelativePath)
            stdlibSources
    assertEqual "public standard-library module paths" expectedModulePaths publicModulePaths
    assertEqual "one ambient Prelude source" 1 (length preludeSources)
    assertEqual
      "ambient Prelude has no module wrapper"
      Set.empty
      (Set.unions (map (surfaceModulePaths . AuthoredSources.authoredSurface) preludeSources))

surfaceModulePaths :: Surface.ParsedSource -> Set.Set [Text]
surfaceModulePaths source =
  Set.fromList
    [ toList (modulePathTextSegments (Surface.sourceHeaderPath header))
    | Just header <- [Surface.parsedSourceHeader source]
    ]

testCheckedInJazzSourceTree :: IO ()
testCheckedInJazzSourceTree =
  withPackageRoot $ \packageRoot -> do
    let jazzRoot = packageRoot </> "jazz"
        stdlibRoot = jazzRoot </> "stdlib"
        legacyRoot = packageRoot </> "stdlib"
    stdlibExists <- doesDirectoryExist stdlibRoot
    legacyExists <- doesDirectoryExist legacyRoot
    assertEqual "stdlib source root exists" True stdlibExists
    assertEqual "legacy stdlib root is absent" False legacyExists

testEditorPackageMetadata :: IO ()
testEditorPackageMetadata =
  withPackageRoot $ \packageRoot -> do
    let editorRoot = packageRoot </> "editors" </> "vscode-jazz"
        configurationPath = editorRoot </> "language-configuration.json"
        grammarPath = editorRoot </> "syntaxes" </> "jazz.tmLanguage.json"
    manifest <- decodeJsonFile (editorRoot </> "package.json")
    languageConfiguration <- decodeJsonFile configurationPath
    grammar <- decodeJsonFile grammarPath
    let languages = maybe [] jsonArray (jsonPath ["contributes", "languages"] manifest)
        grammars = maybe [] jsonArray (jsonPath ["contributes", "grammars"] manifest)
        language = firstValue languages
        contributedGrammar = firstValue grammars
        extensions = maybe [] jsonArray (language >>= jsonPath ["extensions"])
        packagedFiles = maybe [] jsonArray (jsonPath ["files"] manifest)
    assertEqual "manifest language id" (Just (String "jazz")) (language >>= jsonPath ["id"])
    assertEqual "manifest .jz extension" True (String ".jz" `elem` extensions)
    assertEqual
      "manifest language configuration path"
      (Just (String "./language-configuration.json"))
      (language >>= jsonPath ["configuration"])
    assertEqual
      "manifest grammar scope"
      (Just (String "source.jazz"))
      (contributedGrammar >>= jsonPath ["scopeName"])
    assertEqual
      "manifest grammar path"
      (Just (String "./syntaxes/jazz.tmLanguage.json"))
      (contributedGrammar >>= jsonPath ["path"])
    forM_ ["README.md", "LICENSE", "icon.png", "language-configuration.json", "syntaxes"] $ \asset ->
      assertEqual "required extension asset is packaged" True (String asset `elem` packagedFiles)
    assertEqual "syntax-only extension has no runtime entrypoint" Nothing (jsonPath ["main"] manifest)
    assertEqual "syntax-only extension has no browser entrypoint" Nothing (jsonPath ["browser"] manifest)
    configurationExists <- doesFileExist configurationPath
    grammarExists <- doesFileExist grammarPath
    let iconPath = editorRoot </> "icon.png"
        licensePath = editorRoot </> "LICENSE"
    iconExists <- doesFileExist iconPath
    licenseExists <- doesFileExist licensePath
    assertEqual "language configuration exists" True configurationExists
    assertEqual "TextMate grammar exists" True grammarExists
    assertEqual "extension icon exists" True iconExists
    assertEqual "extension license exists" True licenseExists
    repositoryLicense <- ByteString.readFile (packageRoot </> "LICENSE")
    extensionLicense <- ByteString.readFile licensePath
    assertEqual "extension license matches repository license" repositoryLicense extensionLicense
    assertEqual
      "language configuration comment marker"
      (Just (String "#"))
      (jsonPath ["comments", "lineComment"] languageConfiguration)
    assertEqual "grammar root scope" (Just (String "source.jazz")) (jsonPath ["scopeName"] grammar)

testEditorFixtureParses :: IO ()
testEditorFixtureParses =
  withPackageRoot $ \packageRoot -> do
    let fixturePath =
          packageRoot
            </> "editors"
            </> "vscode-jazz"
            </> "fixtures"
            </> "representative.jz"
    source <- TextIO.readFile fixturePath
    case parseSourceUnit Nothing source of
      Left diagnostic ->
        failTest
          ( Text.pack fixturePath
              <> ": failed to parse: "
              <> renderDiagnostic diagnostic
          )
      Right _ -> pure ()

decodeJsonFile :: FilePath -> IO Value
decodeJsonFile path = do
  bytes <- ByteString.readFile path
  case eitherDecodeStrict' bytes of
    Left message ->
      failTest
        ( Text.pack path
            <> ": invalid JSON: "
            <> Text.pack message
        )
    Right value -> pure value

jsonPath :: [Text] -> Value -> Maybe Value
jsonPath keys value =
  case keys of
    [] -> Just value
    key : remaining ->
      case value of
        Object object -> KeyMap.lookup (Key.fromText key) object >>= jsonPath remaining
        _ -> Nothing

jsonArray :: Value -> [Value]
jsonArray value =
  case value of
    Array values -> toList values
    _ -> []

firstValue :: [Value] -> Maybe Value
firstValue = listToMaybe

testPackageRoot :: IO ()
testPackageRoot =
  withPackageRoot $ \packageRoot -> do
    packageSource <- TextIO.readFile (packageRoot </> "jazz.cabal")
    unless ("name: jazz" `Text.isInfixOf` packageSource) $ do
      failTest "located package root does not contain the jazz package"

testCanonicalRepositoryLayout :: IO ()
testCanonicalRepositoryLayout =
  withPackageRoot $ \repositoryRoot -> do
    forM_ ["jazz-hs", "jazz2", "jazz" <> "-next"] $ \relativePath -> do
      exists <- doesDirectoryExist (repositoryRoot </> relativePath)
      assertEqual (Text.pack relativePath <> " is absent") False exists
    markerExists <- doesFileExist (repositoryRoot </> "jazz.cabal")
    assertEqual "jazz.cabal exists at the repository root" True markerExists
    forM_
      [ "app",
        "benchmark",
        "editors",
        "jazz",
        "program-support",
        "programs",
        "src",
        "test"
      ]
      $ \relativePath -> do
        exists <- doesDirectoryExist (repositoryRoot </> relativePath)
        assertEqual (Text.pack relativePath <> " exists at the repository root") True exists

testCheckedInPackagePolicy :: IO ()
testCheckedInPackagePolicy =
  withPackageRoot $ \packageRoot -> do
    source <- ByteString.readFile (packageRoot </> "jazz.cabal")
    packageInfo <- maybe (failTest "invalid Cabal package") (pure . flattenPackageDescription) (parseGenericPackageDescriptionMaybe source)
    assertEqual "package identity" "jazz" (prettyShow (pkgName (package packageInfo)))
    assertEqual "no public main library" True (isNothing (library packageInfo))
    let private name = (LSubLibName (mkUnqualComponentName name), LibraryVisibilityPrivate)
    assertEqual
      "private compiler and test support libraries"
      [private "jazz-internal", private "jazz-test-support"]
      [(libName lib, libVisibility lib) | lib <- sortOn libName (subLibraries packageInfo)]

testSourceDistributionInventory :: IO ()
testSourceDistributionInventory =
  withPackageRoot $ \packageRoot -> do
    requiredDirectoryFiles <-
      listRepositoryFiles
        packageRoot
        [ "docs",
          "rfcs",
          "examples",
          "jazz",
          "programs",
          "editors" </> "vscode-jazz",
          "test" </> "fixtures" </> "runtime-observation"
        ]
    let requiredFiles =
          normalizeSourceDistributionPaths
            ( [ "README.md",
                "CHANGELOG.md",
                "CONTRIBUTING.md",
                "SECURITY.md",
                "RELEASING.md",
                "PERFORMANCE.md",
                ".gitignore",
                "LICENSE",
                "editors" </> "vscode-jazz" </> "LICENSE",
                "editors" </> "vscode-jazz" </> "icon.png"
              ]
                <> requiredDirectoryFiles
            )
        command = (proc "cabal" ["sdist", "--list-only", "all"]) {cwd = Just packageRoot}
    (exitCode, standardOutput, standardError) <- readCreateProcessWithExitCode command ""
    case exitCode of
      ExitFailure status ->
        failTest
          ( "cabal sdist --list-only failed with status "
              <> Text.pack (show status)
              <> ":\n"
              <> Text.pack standardError
          )
      ExitSuccess -> do
        let packagedFiles = sort (map normalizeSourceDistributionPath (lines standardOutput))
            missingFiles = filter (`notElem` packagedFiles) requiredFiles
            forbiddenFiles = filter isForbiddenSourceDistributionPath packagedFiles
        assertEqual "required source-distribution files" [] missingFiles
        assertEqual "forbidden source-distribution files" [] forbiddenFiles

testSourceDistributionFallback :: IO ()
testSourceDistributionFallback =
  withTemporaryDirectory "jazz-sdist-fallback" $ \packageRoot -> do
    let documentationRoot = packageRoot </> "docs"
        editorRoot = packageRoot </> "editors" </> "vscode-jazz"
    createDirectoryIfMissing True documentationRoot
    createDirectoryIfMissing True editorRoot
    TextIO.writeFile (documentationRoot </> "contract.md") "public contract\n"
    TextIO.writeFile (editorRoot </> "package.json") "{}\n"
    TextIO.writeFile (editorRoot </> "generated.vsix") "generated package\n"
    TextIO.writeFile (editorRoot </> "render.tmp") "render scratch\n"
    files <-
      listRepositoryFiles
        packageRoot
        ["docs", "editors" </> "vscode-jazz"]
    assertEqual
      "fallback inventory contains scoped source files only"
      ["docs/contract.md", "editors/vscode-jazz/package.json"]
      (sort files)

testSourceDistributionNestedRepositoryFallback :: IO ()
testSourceDistributionNestedRepositoryFallback =
  withTemporaryDirectory "jazz-sdist-parent-repository" $ \parentRoot -> do
    let packageRoot = parentRoot </> "nested" </> "jazz"
        documentationRoot = packageRoot </> "docs"
    createDirectoryIfMissing True documentationRoot
    TextIO.writeFile (documentationRoot </> "contract.md") "public contract\n"
    runGit parentRoot ["init", "--quiet"]
    files <- listRepositoryFiles packageRoot ["docs"]
    assertEqual
      "nested package uses scoped fallback instead of its parent index"
      ["docs/contract.md"]
      files

testSourceDistributionWindowsRoots :: IO ()
testSourceDistributionWindowsRoots =
  withTemporaryDirectory "jazz-sdist-windows-roots" $ \packageRoot -> do
    let documentationRoot = packageRoot </> "docs" </> "language"
        documentationPath = documentationRoot </> "contract.md"
    createDirectoryIfMissing True documentationRoot
    TextIO.writeFile documentationPath "public contract\n"
    runGit packageRoot ["init", "--quiet"]
    runGit packageRoot ["add", "--", "docs/language/contract.md"]
    actualRoot <- isActualGitRoot packageRoot
    assertEqual "temporary repository is its actual Git root" True actualRoot
    files <- listRepositoryFiles packageRoot ["docs\\language"]
    assertEqual
      "Git inventory normalizes Windows pathspec separators"
      ["docs/language/contract.md"]
      files

testSourceDistributionWindowsRequiredPaths :: IO ()
testSourceDistributionWindowsRequiredPaths =
  assertEqual
    "required source paths use archive separators"
    ["docs/language/contract.md", "editors/vscode-jazz/icon.png"]
    ( normalizeSourceDistributionPaths
        ["editors\\vscode-jazz\\icon.png", "docs/language/contract.md"]
    )

testForbiddenSourceDistributionPaths :: IO ()
testForbiddenSourceDistributionPaths = do
  assertEqual
    "forbidden paths recognize Windows separators and generated artifacts"
    [ True,
      True,
      True,
      True,
      True,
      False,
      False
    ]
    ( map
        isForbiddenSourceDistributionPath
        [ ".codex\\plans\\internal.md",
          "website\\build\\index.html",
          "dist-newstyle\\sdist\\jazz-0.1.0.0.tar.gz",
          "editors\\vscode-jazz\\jazz-language-0.1.0.vsix",
          "editors/vscode-jazz/Jazz-Language.VSIX",
          "website/build-not/generated.html",
          "docs/reference/output.md"
        ]
    )

testVsixArtifactsIgnored :: IO ()
testVsixArtifactsIgnored =
  withPackageRoot $ \packageRoot -> do
    gitCheckout <- isActualGitRoot packageRoot
    when gitCheckout $ do
      let artifacts = ["release.vsix", "editors/vscode-jazz/release.vsix", "nested/deeper/release.vsix"]
          command = (proc "git" ["-c", "core.excludesFile=/dev/null", "check-ignore", "--no-index", "--stdin"]) {cwd = Just packageRoot}
      (status, ignored, errors) <- readCreateProcessWithExitCode command (unlines artifacts)
      assertEqual ("git check-ignore: " <> Text.pack errors) ExitSuccess status
      assertEqual "VSIX artifacts are ignored at every depth" artifacts (lines ignored)

listRepositoryFiles :: FilePath -> [FilePath] -> IO [FilePath]
listRepositoryFiles packageRoot relativeRoots = do
  let normalizedRoots = map normalizeSourceDistributionPath relativeRoots
  actualGitRoot <- isActualGitRoot packageRoot
  if actualGitRoot
    then listTrackedRepositoryFiles packageRoot normalizedRoots
    else listScopedSourceTreeFiles packageRoot normalizedRoots

isActualGitRoot :: FilePath -> IO Bool
isActualGitRoot packageRoot = do
  let rootCommand = (proc "git" ["rev-parse", "--show-toplevel"]) {cwd = Just packageRoot}
  rootResult <-
    try (readCreateProcessWithExitCode rootCommand "") :: IO (Either IOException (ExitCode, String, String))
  case rootResult of
    Right (ExitSuccess, standardOutput, _) -> do
      reportedRoot <- canonicalizePath (Text.unpack (Text.strip (Text.pack standardOutput)))
      expectedRoot <- canonicalizePath packageRoot
      pure (normalise reportedRoot == normalise expectedRoot)
    _ -> pure False

listTrackedRepositoryFiles :: FilePath -> [FilePath] -> IO [FilePath]
listTrackedRepositoryFiles packageRoot relativeRoots = do
  let command =
        (proc "git" (["ls-files", "-z", "--"] <> relativeRoots))
          { cwd = Just packageRoot
          }
  gitResult <-
    try (readCreateProcessWithExitCode command "") :: IO (Either IOException (ExitCode, String, String))
  case gitResult of
    Right (ExitSuccess, standardOutput, _) -> do
      let trackedPaths =
            map
              normalizeSourceDistributionPath
              (filter (not . null) (splitOn '\0' standardOutput))
      existingPaths <-
        forM trackedPaths $ \relativePath -> do
          exists <- doesFileExist (packageRoot </> relativePath)
          pure [relativePath | exists]
      pure (concat existingPaths)
    Left _ -> listScopedSourceTreeFiles packageRoot relativeRoots
    Right (ExitFailure _, _, _) -> listScopedSourceTreeFiles packageRoot relativeRoots

listScopedSourceTreeFiles :: FilePath -> [FilePath] -> IO [FilePath]
listScopedSourceTreeFiles packageRoot relativeRoots =
  concat <$> mapM (go . (packageRoot </>)) relativeRoots
  where
    go directory = do
      entries <- sort <$> listDirectory directory
      concat
        <$> forM
          entries
          ( \entry -> do
              let path = directory </> entry
                  relativePath =
                    normalizeSourceDistributionPath (makeRelative packageRoot path)
              isDirectory <- doesDirectoryExist path
              if isForbiddenSourceDistributionPath relativePath
                then pure []
                else
                  if isDirectory
                    then go path
                    else pure [relativePath]
          )

normalizeSourceDistributionPath :: FilePath -> FilePath
normalizeSourceDistributionPath = dropCurrentDirectory . map normalizeSeparator
  where
    normalizeSeparator '\\' = '/'
    normalizeSeparator character = character
    dropCurrentDirectory path =
      maybe path dropCurrentDirectory (stripPrefix "./" path)

normalizeSourceDistributionPaths :: [FilePath] -> [FilePath]
normalizeSourceDistributionPaths =
  Set.toAscList . Set.fromList . map normalizeSourceDistributionPath

isForbiddenSourceDistributionPath :: FilePath -> Bool
isForbiddenSourceDistributionPath path =
  hasForbiddenComponentPrefix components
    || map toLower (takeExtension normalizedPath) `elem` [".vsix", ".tmp"]
  where
    normalizedPath = normalizeSourceDistributionPath path
    components = map (map toLower) (filter (`notElem` ["", "."]) (splitOn '/' normalizedPath))

hasForbiddenComponentPrefix :: [FilePath] -> Bool
hasForbiddenComponentPrefix components =
  any (`isComponentPrefixOf` components) forbiddenPrefixes
    || case components of
      firstComponent : _ ->
        "dist-newstyle-profile-" `isPathPrefixOf` firstComponent
      [] -> False
  where
    forbiddenPrefixes =
      [ [".codex"],
        ["website", "build"],
        ["website", "node_modules"],
        ["website", ".docusaurus"],
        ["benchmark-results"],
        ["profile-results"],
        ["dist-newstyle"]
      ]

isComponentPrefixOf :: [FilePath] -> [FilePath] -> Bool
isComponentPrefixOf prefix components =
  take (length prefix) components == prefix

isPathPrefixOf :: FilePath -> FilePath -> Bool
isPathPrefixOf prefix path =
  case stripPrefix prefix path of
    Just _ -> True
    Nothing -> False

splitOn :: (Eq value) => value -> [value] -> [[value]]
splitOn separator values =
  case break (== separator) values of
    (segment, []) -> [segment]
    (segment, _ : remaining) -> segment : splitOn separator remaining

withTemporaryDirectory :: FilePath -> (FilePath -> IO result) -> IO result
withTemporaryDirectory prefix =
  bracket acquire removePathForcibly
  where
    acquire = do
      temporaryRoot <- getTemporaryDirectory
      (path, handle) <- openTempFile temporaryRoot prefix
      hClose handle
      removeFile path
      createDirectoryIfMissing True path
      pure path

runGit :: FilePath -> [String] -> IO ()
runGit workingDirectory arguments = do
  let command = (proc "git" arguments) {cwd = Just workingDirectory}
  (exitCode, _, standardError) <- readCreateProcessWithExitCode command ""
  case exitCode of
    ExitSuccess -> pure ()
    ExitFailure status ->
      failTest
        ( "git command failed with status "
            <> Text.pack (show status)
            <> ":\n"
            <> Text.pack standardError
        )

testDiagnosticRenderingBoundaries :: IO ()
testDiagnosticRenderingBoundaries = do
  assertEqual
    "tooling diagnostic rendering"
    "error: E5001: invalid command-line option"
    (renderDiagnostic (mkErrorDiagnostic E5001 ToolingOrigin "invalid command-line option"))
  assertEqual
    "source-signature rendering"
    "[Int64] -> Text"
    ( renderSemanticTypeUsing
        identifierText
        identifierText
        ( SemanticFunction (SemanticList (TypeRep.SemanticNumeric TypeRep.NumericInt64)) SemanticText ::
            AST.SourceType
        )
    )

testPerformanceDocumentation :: IO ()
testPerformanceDocumentation =
  withPackageRoot $ \packageRoot ->
    forM_
      [ "PERFORMANCE.md",
        "editors" </> "vscode-jazz" </> "README.md",
        "programs" </> "README.md",
        "programs" </> "corpus.json"
      ]
      (assertPackageFileExists packageRoot)

assertPackageFileExists :: FilePath -> FilePath -> IO ()
assertPackageFileExists packageRoot relativePath = do
  exists <- doesFileExist (packageRoot </> relativePath)
  assertEqual (Text.pack relativePath <> " exists") True exists

withPackageRoot :: (FilePath -> IO ()) -> IO ()
withPackageRoot action = do
  rootResult <- findJazzPackageRoot
  case rootResult of
    Left message -> failTest message
    Right packageRoot -> action packageRoot
