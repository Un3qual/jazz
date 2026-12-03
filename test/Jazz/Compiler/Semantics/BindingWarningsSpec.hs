{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Text (Text)
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    diagnosticCode,
    diagnosticPrimarySpan,
    diagnosticSubject,
    diagnosticWarningCategory,
    sourceSpanStart,
  )
import Jazz.Compiler.Diagnostics.Catalog (WarningCategory (..), diagnosticCodeText)
import Jazz.Compiler.Diagnostics.Warnings (WarningSettings, resolveWarningSettings)
import Jazz.Compiler.Driver
  ( CompileResult (..),
    CompilerOptions (..),
    PreludeSource (..),
    compileErrors,
    compileSource,
    compileWarnings,
    defaultCompilerOptions,
    runCompileErrors,
    runDiagnostics,
    runRuntimeErrors,
    runSource,
    runWarnings,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.SourceSpan (pointSpan, qualifySourceSpan)
import Jazz.TestHarness (NamedTest, assertEqual, firstSecondarySpan, noPreludeOptions, runTestSuite)

main :: IO ()
main = runTestSuite "BindingWarnings" tests

tests :: [NamedTest]
tests =
  [ ("warnings remain opt-in and can be promoted", testWarningPolicy),
    ("unrooted recursive functions warn in source order", testDeadRecursiveBindings),
    ("dead nested closures do not keep outer helpers used", testDeadNestedClosure),
    ("an external use reaches the whole recursive component", testReachableComponent),
    ("executed initializers retain dependencies without using their own result", testInitializerRoots),
    ("available method bodies retain helper dependencies", testMethodRoots),
    ("shadowing preserves distinct binder identities and source locations", testShadowing),
    ("lambda shadowing points to the parameter declaration", testLambdaShadowing),
    ("pattern binders share shadowing policy and or-pattern identity", testPatternShadowing),
    ("imported prelude locations are not fabricated", testImportedShadowing),
    ("custom prelude warnings follow reachable external uses", testPreludeUses),
    ("same-scope value and constructor collisions are unconditional errors", testCollisions),
    ("diagnostic streams retain warnings and native errors", testDiagnosticStreams)
  ]

settings :: [Text] -> IO WarningSettings
settings flags = either (fail . show) pure (resolveWarningSettings flags Nothing Nothing Nothing)

compileWith :: [Text] -> Text -> IO CompileResult
compileWith flags source = do
  warnings <- settings flags
  compileSource SourceIdentity.standaloneSourceFile (noPreludeOptions {compilerWarnings = warnings}) source

subjects :: [Diagnostic] -> [Maybe Text]
subjects = map diagnosticSubject

testWarningPolicy :: IO ()
testWarningPolicy = do
  disabled <- compileWith [] "unused = 1."
  enabled <- compileWith ["-Wunused-binding"] "unused = 1."
  promoted <- compileWith ["-Werror=unused-binding"] "unused = 1."
  assertEqual "default diagnostics" [] (compileDiagnostics disabled)
  assertEqual "enabled subjects" [Just "unused"] (subjects (compileWarnings enabled))
  assertEqual "unused code" ["W0003"] (map (diagnosticCodeText . diagnosticCode) (compileWarnings enabled))
  assertEqual "promoted subjects" [Just "unused"] (subjects (compileErrors promoted))
  assertEqual "promoted category" [Just UnusedBinding] (map diagnosticWarningCategory (compileErrors promoted))

testDeadRecursiveBindings :: IO ()
testDeadRecursiveBindings = do
  result <-
    compileWith
      ["-Wunused-binding"]
      "f = \\(x) -> g x. g = \\(x) -> f x. self = \\(x) -> self x. 42."
  assertEqual "compile errors" [] (compileErrors result)
  assertEqual "unreachable component members" [Just "f", Just "g", Just "self"] (subjects (compileWarnings result))

testDeadNestedClosure :: IO ()
testDeadNestedClosure = do
  result <-
    compileWith
      ["-Wunused-binding"]
      "helper = \\(x) -> x. { dead = \\(x) -> helper x. 42. }."
  assertEqual
    "dead local closure and its outer dependency"
    [Just "helper", Just "dead"]
    (subjects (compileWarnings result))
  assertEqual "compile errors" [] (compileErrors result)

testReachableComponent :: IO ()
testReachableComponent = do
  result <-
    compileWith
      ["-Werror=unused-binding"]
      "f = \\(x) -> g x. g = \\(x) -> f x. f."
  assertEqual "reachable component" [] (compileDiagnostics result)

testInitializerRoots :: IO ()
testInitializerRoots = do
  result <-
    compileWith
      ["-Wunused-binding"]
      "helper = \\(x) -> x. unused = helper 1. 42."
  assertEqual "only the initializer result is unused" [Just "unused"] (subjects (compileWarnings result))
  assertEqual "compile errors" [] (compileErrors result)

testMethodRoots :: IO ()
testMethodRoots = do
  result <-
    compileWith
      ["-Werror=unused-binding"]
      "helper = \\(x) -> x. class C(a) { method : a -> a. }. impl C(Int) { method = helper. }. 42."
  assertEqual "method helper" [] (compileDiagnostics result)

testShadowing :: IO ()
testShadowing = do
  result <-
    compileWith
      ["-Wunused-binding", "-Wshadowing-outer-scope"]
      "x = 1.\n{ x = True. x. }."
  assertEqual "compile errors" [] (compileErrors result)
  assertEqual
    "unused outer and shadowing inner"
    [Just UnusedBinding, Just ShadowingOuterScope]
    (map diagnosticWarningCategory (compileWarnings result))
  case compileWarnings result of
    [_, warning] -> do
      assertEqual
        "shadow location"
        (Just ((qualifySourceSpan "<standalone>" (pointSpan 2 3))))
        (sourceSpanStart <$> diagnosticPrimarySpan warning)
      assertEqual
        "outer declaration"
        (Just ((qualifySourceSpan "<standalone>" (pointSpan 1 1))))
        (sourceSpanStart <$> firstSecondarySpan warning)
    _ -> fail "expected the unused and shadowing warnings"

testLambdaShadowing :: IO ()
testLambdaShadowing = do
  result <- compileWith ["-Wshadowing-outer-scope"] "x = 1.\nf = \\(x) -> x. f."
  assertEqual "shadow subject" [Just "x"] (subjects (compileWarnings result))
  assertEqual
    "parameter location"
    [Just ((qualifySourceSpan "<standalone>" (pointSpan 2 7)))]
    (map (fmap sourceSpanStart . diagnosticPrimarySpan) (compileWarnings result))

testPatternShadowing :: IO ()
testPatternShadowing =
  mapM_
    check
    [ "x = 1. case 2 of { | x -> x. }.",
      "x = 1. case 2 of { | x@_ -> x. }.",
      "x = 1. case True of { | x@True | x@False -> x. }.",
      "x = 1. f = \\{ | (x) -> x. }. f 2."
    ]
  where
    check source = do
      disabled <- compileWith [] source
      enabled <- compileWith ["-Wshadowing-outer-scope"] source
      promoted <- compileWith ["-Werror=shadowing-outer-scope"] source
      assertEqual "disabled pattern warnings" [] (compileDiagnostics disabled)
      assertEqual "one warning per logical binder" [Just "x"] (subjects (compileWarnings enabled))
      assertEqual "valid pattern program" [] (compileErrors enabled)
      assertEqual
        "promoted pattern category"
        [Just ShadowingOuterScope]
        (map diagnosticWarningCategory (compileErrors promoted))

testImportedShadowing :: IO ()
testImportedShadowing = do
  warnings <- settings ["-Werror=shadowing-outer-scope"]
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      (defaultCompilerOptions {compilerWarnings = warnings})
      "filter = \\(x) -> x. filter 1."
  assertEqual "import has no local previous location" [] (compileDiagnostics result)

testPreludeUses :: IO ()
testPreludeUses = do
  warnings <- settings ["-Werror=unused-binding"]
  let options =
        noPreludeOptions
          { compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") "identity = \\(x) -> x.",
            compilerWarnings = warnings
          }
  used <- compileSource SourceIdentity.standaloneSourceFile options "identity 1."
  exported <-
    compileSource
      SourceIdentity.standaloneSourceFile
      options
      "module Main (entry) { entry = \\(x) -> helper x. helper = \\(x) -> identity x. }"
  unused <- compileSource SourceIdentity.standaloneSourceFile options "42."
  deadUse <- compileSource SourceIdentity.standaloneSourceFile options "dead = \\(x) -> identity x. 42."
  assertEqual "external execution uses prelude binding" [] (compileDiagnostics used)
  assertEqual "public functions root transitive Prelude dependencies" [] (compileDiagnostics exported)
  assertEqual "unreferenced prelude binding" [Just "identity"] (subjects (compileErrors unused))
  assertEqual
    "dead function does not root its prelude dependency"
    [Just "identity"]
    (subjects (compileErrors deadUse))

testCollisions :: IO ()
testCollisions = mapM_ check ["x = 1. x = 2.", "data A = Make. data B = Make."]
  where
    check source = do
      result <- compileWith ["-Wunused-binding", "-Wshadowing-outer-scope"] source
      assertEqual "one unconditional collision" [Nothing] (map diagnosticWarningCategory (compileErrors result))

testDiagnosticStreams :: IO ()
testDiagnosticStreams = do
  warnings <- settings ["-Wunused-binding"]
  result <-
    runSource
      SourceIdentity.standaloneSourceFile
      (defaultCompilerOptions {compilerWarnings = warnings})
      disabledRuntimeHost
      "unused = 1. 1 / 0."
  assertEqual "no compile errors" [] (runCompileErrors result)
  assertEqual "warning retained" [Just "unused"] (subjects (runWarnings result))
  assertEqual "runtime error retained" 1 (length (runRuntimeErrors result))
  assertEqual "warning precedes runtime error" (runWarnings result <> runRuntimeErrors result) (runDiagnostics result)
  failed <- compileWith [] "missing."
  assertEqual "native error stream" (compileErrors failed) (compileDiagnostics failed)
