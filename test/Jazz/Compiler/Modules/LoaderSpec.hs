{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception
  ( SomeException,
    try,
  )
import Data.IORef
  ( IORef,
    modifyIORef',
    newIORef,
    readIORef,
  )
import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.BundledPrelude (bundledPreludeSource)
import Jazz.Compiler.Driver
  ( CompilerOptions (..),
    PreludeSource (..),
    RunResult,
    defaultCompilerOptions,
    runCompileErrors,
    runModuleGraph,
    runOutput,
    runRuntimeErrors,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Modules.Loader.AliasClassTests (aliasClassTests)
import Jazz.Compiler.Modules.Loader.BasicTests (basicTests)
import Jazz.Compiler.Modules.Loader.CapabilitiesTests (capabilitiesTests)
import Jazz.Compiler.Modules.Loader.DiagnosticsTests (diagnosticTests)
import Jazz.Compiler.Modules.Loader.OperatorsTests (operatorTests)
import Jazz.Compiler.Modules.Loader.Shared
  ( resolverConfig,
  )
import Jazz.Compiler.Modules.Loader.VisibilityTests (visibilityTests)
import Jazz.Compiler.Runtime.Host
  ( HostIOCategory (..),
    RuntimeHost (..),
    disabledRuntimeHost,
  )
import Jazz.Compiler.SourceRead (SourceRead (..))
import Jazz.TestHarness (NamedTest, assertEqual, failTest, noPreludeOptions, runTestSuite, testModulePath)
import Jazz.TestSource
  ( readCheckedInJazzModuleSource,
    readCheckedInJazzSource,
  )
import System.Timeout (timeout)

main :: IO ()
main = runTestSuite "Loader" tests

tests :: [NamedTest]
tests =
  [ ( "checked-in Maybe and Result modules transport generic ADTs through the loader",
      testStdlibMaybeAndResultModules
    ),
    ( "checked-in Text module traverses Unicode through Maybe",
      testStdlibTextModule
    ),
    ( "checked-in List Char and Text modules expose collection and scalar APIs",
      testStdlibCollectionScalarModules
    ),
    ( "checked-in List reverse preserves concrete hints for non-empty and empty lists",
      testStdlibListReversePreservesConcreteHints
    ),
    ( "checked-in IO modules transport successful host operations",
      testStdlibIOSuccesses
    ),
    ( "checked-in IO modules decode every host error category",
      testStdlibIOErrors
    ),
    ( "imported tail-recursive closures are stack safe at 20,000 calls",
      testImportedTailRecursiveClosureIsStackSafe
    )
  ]
    ++ basicTests
    ++ visibilityTests
    ++ capabilitiesTests
    ++ aliasClassTests
    ++ operatorTests
    ++ diagnosticTests

testImportedTailRecursiveClosureIsStackSafe :: IO ()
testImportedTailRecursiveClosureIsStackSafe = do
  maybeResult <-
    timeout
      30000000
      ( try
          ( runModuleGraph
              noPreludeOptions
              disabledRuntimeHost
              resolverConfig
              (testModulePath "App::Main")
              lookupSource
          ) ::
          IO (Either SomeException RunResult)
      )
  case maybeResult of
    Nothing -> failTest "20,000-call imported tail recursion timed out"
    Just (Left err) ->
      failTest ("imported tail recursion leaked host exception: " <> Text.pack (show err))
    Just (Right result) -> do
      assertEqual "imported tail compile errors" [] (runCompileErrors result)
      assertEqual "imported tail runtime errors" [] (runRuntimeErrors result)
      assertEqual "imported tail output" (Just "0") (runOutput result)
  where
    counterSource =
      """
      module Library::Counter (countDown) {
      countDown = \\(remaining) -> case remaining of {
      | 0 -> 0.
      | _ -> countDown (__kernel_subtractInt64 remaining 1).
      }.
      }
      """
    entrySource =
      """
      module App::Main {
      import Library::Counter.
      countDown 20000.
      }
      """
    lookupSource "src/Library/Counter.jz" = pure (SourceLoaded counterSource)
    lookupSource "src/App/Main.jz" = pure (SourceLoaded entrySource)
    lookupSource _ = pure SourceMissing

testStdlibMaybeAndResultModules :: IO ()
testStdlibMaybeAndResultModules = do
  result <-
    runModuleGraph
      (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") bundledPreludeSource})
      disabledRuntimeHost
      resolverConfig
      (testModulePath "App::Main")
      lookupSource
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(41, 1)") (runOutput result)
  where
    entrySource =
      """
      module App::Main {
      import Maybe as Maybe. import Maybe (Nothing, Just).
      import Result as Result. import Result (Err, Ok).
      maybeValue : Maybe::Maybe(Int).
      maybeValue = Just 41.
      resultValue : Result::Result(Text, Int).
      resultValue = Ok 1.
      maybeNumber = case maybeValue of { | Nothing -> 0. | Just item -> item. }.
      resultNumber = case resultValue of { | Err message -> 0. | Ok item -> item. }.
      (maybeNumber, resultNumber).
      }
      """
    lookupSource "src/App/Main.jz" = pure (SourceLoaded entrySource)
    lookupSource "src/Maybe.jz" = readStdlibSource "Maybe.jz"
    lookupSource "src/Result.jz" = readStdlibSource "Result.jz"
    lookupSource _ = pure SourceMissing

testStdlibTextModule :: IO ()
testStdlibTextModule = do
  result <-
    runModuleGraph
      defaultCompilerOptions
      disabledRuntimeHost
      resolverConfig
      (testModulePath "App::Main")
      lookupSource
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "runtime output" (Just "(True, 3, True, '🙂', 'x', True)") (runOutput result)
  where
    entrySource =
      """
      module App::Main {
      import Text as Text.
      import Maybe as Maybe. import Maybe (Nothing, Just).
      case Text::uncons \"🙂x\" of {
      | Nothing -> (Text::isEmpty Text::empty, Text::length \"a🙂é\", Text::uncons \"\" == Nothing, '?', '?', False).
      | Just (first, rest) -> case Text::uncons rest of {
      | Nothing -> (Text::isEmpty Text::empty, Text::length \"a🙂é\", Text::uncons \"\" == Nothing, first, '?', False).
      | Just (second, tail) -> (Text::isEmpty Text::empty, Text::length \"a🙂é\", Text::uncons \"\" == Nothing, first, second, Text::isEmpty tail).
      }.
      }.
      }
      """
    lookupSource "src/App/Main.jz" = pure (SourceLoaded entrySource)
    lookupSource path = readCheckedInJazzModuleSource path

testStdlibCollectionScalarModules :: IO ()
testStdlibCollectionScalarModules = do
  result <-
    runModuleGraph
      defaultCompilerOptions
      disabledRuntimeHost
      resolverConfig
      (testModulePath "App::Main")
      lookupSource
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual
    "runtime output"
    (Just "([\"second\", \"first\"], 2, Just('🙂'), Nothing, (True, True, True, True, True, True), \"Jazz\")")
    (runOutput result)
  where
    entrySource =
      """
      module App::Main {
      import List as List.
      import Char as Char.
      import Text as Text.
      items = List::prepend \"first\" [\"second\"].
      surrogate : UInt32.
      surrogate = 55296.
      (List::reverse items, List::length items, Char::fromUInt32 (Char::toUInt32 '🙂'), Char::fromUInt32 surrogate, (Char::isAlpha 'é', Char::isAlphaNum '9', Char::isDigit '9', Char::isSpace '\\t', Char::isHexDigit 'F', Char::isNewline '\\n'), Text::appendChar (Text::append \"Ja\" \"z\") 'z').
      }
      """
    lookupSource "src/App/Main.jz" = pure (SourceLoaded entrySource)
    lookupSource path = readCheckedInJazzModuleSource path

testStdlibListReversePreservesConcreteHints :: IO ()
testStdlibListReversePreservesConcreteHints = do
  result <-
    runModuleGraph
      defaultCompilerOptions
      disabledRuntimeHost
      resolverConfig
      (testModulePath "App::Main")
      lookupSource
  assertEqual "list reverse hint compile errors" [] (runCompileErrors result)
  assertEqual "list reverse hint runtime errors" [] (runRuntimeErrors result)
  assertEqual "list reverse hint output" (Just "(False, False)") (runOutput result)
  where
    entrySource =
      """
      module App::Main {
      import List as List.
      class RuntimePick(a) { pick : [a] -> Bool. }.
      impl RuntimePick(Bool) { pick = \\(values) -> True. }.
      impl RuntimePick(Int64) { pick = \\(values) -> False. }.
      values : [Int64].
      values = [1].
      emptyValues : [Int64].
      emptyValues = [].
      (RuntimePick::pick (List::reverse values), RuntimePick::pick (List::reverse emptyValues)).
      }
      """
    lookupSource "src/App/Main.jz" = pure (SourceLoaded entrySource)
    lookupSource "src/List.jz" = readStdlibSource "List.jz"
    lookupSource "src/Maybe.jz" = readStdlibSource "Maybe.jz"
    lookupSource _ = pure SourceMissing

testStdlibIOSuccesses :: IO ()
testStdlibIOSuccesses = do
  callsRef <- newIORef []
  result <-
    runModuleGraph
      (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") bundledPreludeSource})
      (successfulIOHost callsRef)
      resolverConfig
      (testModulePath "App::Main")
      lookupSource
  calls <- readIORef callsRef
  assertEqual "IO success compile errors" [] (runCompileErrors result)
  assertEqual "IO success runtime errors" [] (runRuntimeErrors result)
  assertEqual
    "IO success output"
    (Just "(Ok(\"file text\"), Ok(()), Ok(\"stdin text\"), Ok(()), Ok(()), [\"one\", \"two\"])")
    (runOutput result)
  assertEqual
    "IO success host order"
    [ "read:source.jz",
      "write:output.txt:Jazz",
      "stdin",
      "stdout:out",
      "stderr:err",
      "arguments"
    ]
    calls
  where
    entrySource =
      """
      module App::Main {
      import IO.
      read! = readText! \"source.jz\".
      write! = writeText! \"output.txt\" \"Jazz\".
      stdin! = readStdin! ().
      stdout! = writeStdout! \"out\".
      stderr! = writeStderr! \"err\".
      (read!, write!, stdin!, stdout!, stderr!, arguments! ()).
      }
      """
    lookupSource = lookupIOSource entrySource

testStdlibIOErrors :: IO ()
testStdlibIOErrors = do
  result <-
    runModuleGraph
      (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") bundledPreludeSource})
      failingIOHost
      resolverConfig
      (testModulePath "App::Main")
      lookupSource
  assertEqual "IO error compile errors" [] (runCompileErrors result)
  assertEqual "IO error runtime errors" [] (runRuntimeErrors result)
  assertEqual
    "IO error output"
    ( Just
        "(Err(IOError(NotFound, Just(\"not-found\"), \"resource not found\")), Err(IOError(PermissionDenied, Just(\"permission-denied\"), \"permission denied\")), Err(IOError(AlreadyExists, Just(\"already-exists\"), \"resource already exists\")), Err(IOError(InvalidData, Just(\"invalid-data\"), \"input is not valid UTF-8\")), Err(IOError(ResourceExhausted, Just(\"resource-exhausted\"), \"resource exhausted\")), Err(IOError(Interrupted, Just(\"interrupted\"), \"operation interrupted\")), Err(IOError(Unsupported, Just(\"unsupported\"), \"operation unsupported\")), Err(IOError(Other, Just(\"other\"), \"host I/O failed\")), Err(IOError(Other, Nothing, \"host I/O failed\")))"
    )
    (runOutput result)
  where
    entrySource =
      """
      module App::Main {
      import IO.
      (readText! \"not-found\", readText! \"permission-denied\", readText! \"already-exists\", readText! \"invalid-data\", readText! \"resource-exhausted\", readText! \"interrupted\", readText! \"unsupported\", readText! \"other\", readStdin! ()).
      }
      """
    lookupSource = lookupIOSource entrySource

lookupIOSource :: Text -> FilePath -> IO SourceRead
lookupIOSource entrySource path =
  case path of
    "src/App/Main.jz" -> pure (SourceLoaded entrySource)
    "src/IO.jz" -> readStdlibSource "IO.jz"
    "src/IOError.jz" -> readStdlibSource "IOError.jz"
    "src/Maybe.jz" -> readStdlibSource "Maybe.jz"
    "src/Result.jz" -> readStdlibSource "Result.jz"
    _ -> pure SourceMissing

successfulIOHost :: IORef [Text] -> RuntimeHost
successfulIOHost callsRef =
  RuntimeHost
    { runtimeHostReadText = \path -> record ("read:" <> path) (Right "file text"),
      runtimeHostWriteText = \path contents -> record ("write:" <> path <> ":" <> contents) (Right ()),
      runtimeHostReadStdin = record "stdin" (Right "stdin text"),
      runtimeHostWriteStdout = \contents -> record ("stdout:" <> contents) (Right ()),
      runtimeHostWriteStderr = \contents -> record ("stderr:" <> contents) (Right ()),
      runtimeHostArguments = record "arguments" ["one", "two"],
      runtimeHostExit = \status -> record ("exit:" <> Text.pack (show status)) (Right ())
    }
  where
    record call value = do
      modifyIORef' callsRef (<> [call])
      pure value

failingIOHost :: RuntimeHost
failingIOHost =
  RuntimeHost
    { runtimeHostReadText = \path -> pure (Left (failureForToken path)),
      runtimeHostWriteText = \_ _ -> pure (Left HostOther),
      runtimeHostReadStdin = pure (Left HostOther),
      runtimeHostWriteStdout = \_ -> pure (Left HostOther),
      runtimeHostWriteStderr = \_ -> pure (Left HostOther),
      runtimeHostArguments = pure [],
      runtimeHostExit = \_ -> pure (Right ())
    }
  where
    failureForToken token =
      case token of
        "not-found" -> HostNotFound
        "permission-denied" -> HostPermissionDenied
        "already-exists" -> HostAlreadyExists
        "invalid-data" -> HostInvalidData
        "resource-exhausted" -> HostResourceExhausted
        "interrupted" -> HostInterrupted
        "unsupported" -> HostUnsupported
        _ -> HostOther

readStdlibSource :: FilePath -> IO SourceRead
readStdlibSource fileName =
  SourceLoaded <$> readCheckedInJazzSource fileName
