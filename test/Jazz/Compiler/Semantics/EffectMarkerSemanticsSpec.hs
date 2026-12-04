{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Text (Text)
import Jazz.Compiler.BundledPrelude
  ( bundledPreludeSource,
  )
import Jazz.Compiler.Diagnostics (diagnosticCode)
import Jazz.Compiler.Diagnostics.Catalog (diagnosticCodeText)
import Jazz.Compiler.Driver
  ( CompileResult,
    CompilerOptions (..),
    PreludeSource (..),
    compileErrors,
    compileSource,
    defaultCompilerOptions,
  )
import Jazz.Compiler.EffectMarker
  ( EffectMarker (..),
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Name
  ( identifierEffectMarker,
    identifierText,
    mkIdentifier,
  )
import Jazz.Compiler.SourceSpan (pointSpan, qualifySourceSpan)
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    assertSingleDiagnosticPrimaryStart,
    assertSingleDiagnosticRelatedStart,
    assertSingleDiagnosticSubject,
    assertSingleErrorContains,
    runTestSuite,
  )

main :: IO ()
main = runTestSuite "EffectMarkerSemantics" tests

tests :: [NamedTest]
tests =
  [ ("direct callable aliases preserve effect markers", testDirectAliasMarkers),
    ("callable marker checks follow successful typing and cover nested bodies", testCallableOccurrences),
    ("unmarked binding cannot call marked builtin", testUnmarkedBindingCannotCallMarkedBuiltin),
    ("dollar follows ordinary higher-order marker checking", testDollarHigherOrderEffectMarker),
    ("unmarked binding cannot call marked qualified method", testUnmarkedBindingCannotCallMarkedQualifiedMethod),
    ("unmarked binding cannot call marked callee through explicit type application", testUnmarkedBindingCannotCallMarkedCalleeThroughExplicitTypeApplication),
    ("unmarked impl method cannot call marked callee", testUnmarkedImplMethodCannotCallMarkedCallee),
    ("marked impl method can call marked callee", testMarkedImplMethodCanCallMarkedCallee),
    ("marked binding can call marked builtin", testMarkedBindingCanCallMarkedBuiltin),
    ("unmarked binding cannot call marked callee", testUnmarkedBindingCannotCallMarkedCallee),
    ("nested marker diagnostics point to the inner declaration", testNestedEffectMarkerDeclarationSpan),
    ("marked binding can call marked callee", testMarkedBindingCanCallMarkedCallee),
    ("unmarked binding can call unmarked callee", testUnmarkedBindingCanCallUnmarkedCallee),
    ("mkIdentifier keeps source text", testMkIdentifierKeepsSourceText),
    ("mkIdentifier marks bang-suffixed names marked", testMkIdentifierMarksBangSuffixedNamesMarked),
    ("mkIdentifier marks plain names unmarked", testMkIdentifierMarksPlainNamesUnmarked),
    ("top-level expression may call marked builtin", testTopLevelExpressionCanCallMarkedBuiltin),
    ("unmarked bindings reject private host IO primitives", testUnmarkedBindingsRejectPrivateHostIOPrimitives),
    ("marked bindings accept private host IO primitives", testMarkedBindingsAcceptPrivateHostIOPrimitives),
    ("top-level expressions accept private host IO primitives", testTopLevelExpressionsAcceptPrivateHostIOPrimitives),
    ("top-level expression may call marked callee", testTopLevelExpressionCanCallMarkedCallee)
  ]

testDirectAliasMarkers :: IO ()
testDirectAliasMarkers = do
  mapM_
    reject
    [ "emit! = \\(x) -> x. alias = emit!.",
      "emit! = \\(x) -> x. alias = emit! @Int.",
      "class Action(a) { act! : a -> a. }. alias = act!.",
      "emit! = \\(x) -> x. class Action(a) { act : a -> a. }. impl Action(Int) { act = emit!. }."
    ]
  mapM_
    accept
    [ "emit! = \\(x) -> x. alias! = emit!. alias! 1.",
      "n! = 1. n = n!. n.",
      "emit! = \\(x) -> x. identity = \\(x) -> x. alias! = identity emit!. alias! 1."
    ]
  where
    reject source = do
      result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions source
      assertSingleErrorContains "unmarked callable alias" "E1010" (compileErrors result)
    accept source = do
      result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions source
      assertEqual "bounded alias rule" [] (compileErrors result)

testUnmarkedBindingCannotCallMarkedBuiltin :: IO ()
testUnmarkedBindingCannotCallMarkedBuiltin = do
  result <-
    compileWithBundledPrelude
      """
      x = __kernel_writeStdoutRaw! "out".
      x.
      """
  assertSingleErrorContains
    "unmarked binding calling marked builtin"
    "E1010"
    (compileErrors result)

testDollarHigherOrderEffectMarker :: IO ()
testDollarHigherOrderEffectMarker = do
  direct <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "x = apply __kernel_writeStdoutRaw! \"out\"."
  operator <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "x = __kernel_writeStdoutRaw! $ \"out\"."
  assertSingleErrorContains "ordinary higher-order marked occurrence" "E1010" (compileErrors direct)
  assertSingleErrorContains "dollar marked occurrence" "E1010" (compileErrors operator)

testUnmarkedBindingCannotCallMarkedQualifiedMethod :: IO ()
testUnmarkedBindingCannotCallMarkedQualifiedMethod = mapM_ check ["Effect::run! 1", "run! 1", "stored! 1"]
  where
    check invocation = do
      result <-
        compileSource
          SourceIdentity.standaloneSourceFile
          defaultCompilerOptions
          ("class Effect(a) { run! : a -> a. }. impl Effect(Int) { run! = \\(candidate) -> candidate. }. stored! = run!. x = " <> invocation <> ". x.")
      assertSingleErrorContains "unmarked binding calling an marked method or alias" "E1010" (compileErrors result)

testUnmarkedBindingCannotCallMarkedCalleeThroughExplicitTypeApplication :: IO ()
testUnmarkedBindingCannotCallMarkedCalleeThroughExplicitTypeApplication = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      class Need(a) { }.
      impl Need(Int) { }.
      f! : @{Need(a)}: a -> a.
      f! = \\(candidate) -> candidate.
      x = f! @Int 1.
      x.
      """
  assertSingleErrorContains
    "unmarked binding calling marked callee through explicit type application"
    "E1010"
    (compileErrors result)

testUnmarkedImplMethodCannotCallMarkedCallee :: IO ()
testUnmarkedImplMethodCannotCallMarkedCallee = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      class Runner(a) {
      run : a -> a.
      }.
      inc! = (+ 1).
      impl Runner(Int) {
      run = \\(candidate) -> inc! candidate.
      }.
      Runner::run 1.
      """
  assertSingleErrorContains
    "unmarked impl method calling marked callee code"
    "E1010"
    (compileErrors result)
  assertSingleErrorContains
    "unmarked impl method calling marked callee"
    "method 'run' cannot reference marked callable 'inc!'"
    (compileErrors result)
  assertSingleDiagnosticSubject
    "unmarked impl method diagnostic subject"
    "run"
    (compileErrors result)

testMarkedImplMethodCanCallMarkedCallee :: IO ()
testMarkedImplMethodCanCallMarkedCallee = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      class Runner(a) {
      run! : a -> a.
      }.
      inc! = (+ 1).
      impl Runner(Int) {
      run! = \\(candidate) -> inc! candidate.
      }.
      Runner::run! 1.
      """
  assertEqual "compile errors" [] (compileErrors result)

testMarkedBindingCanCallMarkedBuiltin :: IO ()
testMarkedBindingCanCallMarkedBuiltin = do
  result <-
    compileWithBundledPrelude
      """
      x! = __kernel_writeStdoutRaw! "out".
      x!.
      """
  assertEqual "compile errors" [] (compileErrors result)

testUnmarkedBindingCannotCallMarkedCallee :: IO ()
testUnmarkedBindingCannotCallMarkedCallee = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      inc! = (+ 1).
      x = inc! 1.
      x.
      """
  assertSingleErrorContains
    "unmarked binding calling marked callee"
    "E1010"
    (compileErrors result)
  assertSingleDiagnosticPrimaryStart
    "unmarked binding diagnostic primary span"
    ((qualifySourceSpan "<standalone>" (pointSpan 2 5)))
    (compileErrors result)
  assertSingleDiagnosticRelatedStart
    "unmarked binding diagnostic related span"
    ((qualifySourceSpan "<standalone>" (pointSpan 1 1)))
    (compileErrors result)
  assertSingleDiagnosticSubject
    "unmarked binding diagnostic subject"
    "x"
    (compileErrors result)

testNestedEffectMarkerDeclarationSpan :: IO ()
testNestedEffectMarkerDeclarationSpan = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      effect! = \\(x) -> x.
      { effect! = \\(x) -> { pure = effect! x. pure. }.
      effect!. }.
      """
  assertSingleErrorContains "nested unmarked context" "E1010" (compileErrors result)
  assertSingleDiagnosticRelatedStart
    "static provenance identifies the selected inner declaration"
    ((qualifySourceSpan "<standalone>" (pointSpan 2 3)))
    (compileErrors result)

testMarkedBindingCanCallMarkedCallee :: IO ()
testMarkedBindingCanCallMarkedCallee = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      inc! = (+ 1).
      x! = inc! 1.
      x!.
      """
  assertEqual "compile errors" [] (compileErrors result)

testUnmarkedBindingCanCallUnmarkedCallee :: IO ()
testUnmarkedBindingCanCallUnmarkedCallee = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      inc = (+ 1).
      x = inc 1.
      x.
      """
  assertEqual "compile errors" [] (compileErrors result)

testMkIdentifierKeepsSourceText :: IO ()
testMkIdentifierKeepsSourceText = do
  let identifier = mkIdentifier "inc!"
  assertEqual "identifier text" "inc!" (identifierText identifier)

testMkIdentifierMarksBangSuffixedNamesMarked :: IO ()
testMkIdentifierMarksBangSuffixedNamesMarked = do
  let identifier = mkIdentifier "inc!"
  assertEqual "identifier is marked" True (identifierEffectMarker identifier == Marked)

testMkIdentifierMarksPlainNamesUnmarked :: IO ()
testMkIdentifierMarksPlainNamesUnmarked = do
  let identifier = mkIdentifier "inc"
  assertEqual "identifier is unmarked" True (identifierEffectMarker identifier == Unmarked)

testTopLevelExpressionCanCallMarkedCallee :: IO ()
testTopLevelExpressionCanCallMarkedCallee = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      inc! = (+ 1).
      inc! 1.
      """
  assertEqual "compile errors" [] (compileErrors result)

testTopLevelExpressionCanCallMarkedBuiltin :: IO ()
testTopLevelExpressionCanCallMarkedBuiltin = do
  result <- compileWithBundledPrelude "__kernel_writeStdoutRaw! \"out\"."
  assertEqual "compile errors" [] (compileErrors result)

testUnmarkedBindingsRejectPrivateHostIOPrimitives :: IO ()
testUnmarkedBindingsRejectPrivateHostIOPrimitives =
  mapM_ assertRejected privateHostIOCalls
  where
    assertRejected call = do
      result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions ("result = " <> call <> ".")
      assertSingleErrorContains
        ("unmarked binding rejects " <> call)
        "E1010"
        (compileErrors result)

testMarkedBindingsAcceptPrivateHostIOPrimitives :: IO ()
testMarkedBindingsAcceptPrivateHostIOPrimitives =
  mapM_ assertAccepted privateHostIOCalls
  where
    assertAccepted call = do
      result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions ("result! = " <> call <> ".")
      assertEqual ("marked binding accepts " <> call) [] (compileErrors result)

testTopLevelExpressionsAcceptPrivateHostIOPrimitives :: IO ()
testTopLevelExpressionsAcceptPrivateHostIOPrimitives =
  mapM_ assertAccepted privateHostIOCalls
  where
    assertAccepted call = do
      result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions (call <> ".")
      assertEqual ("top-level expression accepts " <> call) [] (compileErrors result)

privateHostIOCalls :: [Text]
privateHostIOCalls =
  [ "__kernel_readTextRaw! \"source.jz\"",
    "__kernel_writeTextRaw! \"output.txt\" \"Jazz\"",
    "__kernel_readStdinRaw! ()",
    "__kernel_writeStdoutRaw! \"out\"",
    "__kernel_writeStderrRaw! \"err\"",
    "__kernel_arguments! ()",
    "__kernel_exit! 0"
  ]

compileWithBundledPrelude :: Text -> IO CompileResult
compileWithBundledPrelude =
  compileSource SourceIdentity.standaloneSourceFile (defaultCompilerOptions {compilerPrelude = PreludeExplicit (SourceIdentity.mkSourceFile "<explicit-prelude>") bundledPreludeSource})

testCallableOccurrences :: IO ()
testCallableOccurrences =
  mapM_
    check
    [ ("loop = \\(x) -> loop x. value! = loop (). scalar : Int. scalar = value!. outer : Int -> Int. outer = value!.", ["E1010"]),
      ("loop = \\(x) -> loop x. value! = loop (). scalar = value! @Int. outer = value! @(Int -> Int).", ["E1010"]),
      ("identity = \\(x) -> x. emit! = \\(x) -> x. alias = identity emit!.", ["E1010"]),
      ("identity = \\(x) -> x. emit! = \\(x) -> x. alias! = identity emit!.", []),
      ("outer = \\(f!) -> f! 1.", ["E1010"]),
      ("outer : (Int -> Int) -> (Int, Int). outer = \\(f!) -> (1 True, f! 1).", ["E2006"]),
      ("outer : (Int -> Int) -> (Int, Int). outer = \\(f!) -> (1, f! 1).", ["E1010"]),
      ("emit! = \\(x) -> x. outer = (emit!, emit!).", ["E1010"]),
      ("emit! = \\(x) -> x. outer = case True of { | 0 -> emit!. }.", ["E2011"]),
      ("n! = 1. outer = n! 0.", ["E2006"]),
      ("n! = 1. outer = n!.", []),
      ("outer = { ignored! = __kernel_writeStdoutRaw! \"effect\". 1. }.", ["E1010"]),
      ("emit! = \\(x) -> x. outer = { helper! = \\(x) -> emit! x. 1. }.", ["E1010"]),
      ("emit! = \\(x) -> x. outer = 1. sibling! = emit! 1.", []),
      ("invoke = \\(f, x) -> f x. emit! = \\(x) -> x. entry! = invoke emit! 1.", []),
      ("emit! = \\(x) -> x. outer = emit! missing. sibling = otherMissing.", ["E1001"]),
      ("outer = emit! missing. emit! = \\(x) -> x.", ["E1001"]),
      ("emit! = \\(x) -> x. outer = case missing of { | _ -> emit!. }.", ["E1001"])
    ]
  where
    check (source, expected) = do
      result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions source
      assertEqual
        ("marker policy: " <> source)
        expected
        (map (diagnosticCodeText . diagnosticCode) (compileErrors result))
