{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (forM_)
import Data.Foldable (toList)
import qualified Data.IntSet as IntSet
import Data.List (elemIndex)
import qualified Data.Map.Lazy as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.AST
import Jazz.Compiler.CheckedSyntax (CheckedScope (checkedActions))
import Jazz.Compiler.Checking (checkResolvedModule, checkedModuleScope)
import Jazz.Compiler.Checking.Result (CheckResult (..))
import Jazz.Compiler.Diagnostics (diagnosticSummary)
import Jazz.Compiler.Diagnostics.Render (renderDiagnostic)
import Jazz.Compiler.Diagnostics.Warnings (defaultWarningSettings)
import Jazz.Compiler.Driver (PreludeSource (PreludeAbsent), buildSourceProgram, compileErrors, compileSource, defaultCompilerOptions, runCompileErrors, runOutput, runRuntimeErrors, runSource)
import Jazz.Compiler.Identity (BinderId (..), Declaration (..), ResolvedBinder (..), ResolvedReference (..), binderIdentity, selectedReference)
import Jazz.Compiler.LexicalScope (ReferenceSummary (..), reachableScopeBindingIds, summarizeScope)
import Jazz.Compiler.Modules.Compiler (BuildResult (..))
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Modules.Interface (emptyCompileInputs)
import Jazz.Compiler.Modules.Resolved
  ( ResolvedModule,
    resolvedModuleScope,
  )
import Jazz.Compiler.Modules.Runtime (compiledExecutable)
import Jazz.Compiler.Name (identifierText, resolvedNameIdentifier)
import Jazz.Compiler.Parser (parseSourceUnit)
import Jazz.Compiler.Runtime.Executable
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.SourceSpan (pointSpan)
import Jazz.TestCore (SourceEntry (..), resolveFixture, sourceEntries)
import Jazz.TestHarness (NamedTest, assertContains, assertEqual, assertSingleDiagnosticCode, assertSingleDiagnosticContains, noPreludeOptions, runTestSuite)

main :: IO ()
main = runTestSuite "RecursiveBindings" tests

tests :: [NamedTest]
tests =
  [ ("scope-wide values support forward references, signatures, and automatic recursion", testScopeWideValues),
    ("scope preparation rejects duplicate declarations and orphan signatures", testScopeDeclarations),
    ("obvious initialization cycles fail statically while dynamic cycles use the runtime guard", testInitializationCycles),
    ("dictionary-backed initializers only participate when demanded", testDeferredInitializationCycles),
    ("scopes retain recursive groups and checked source execution order", testPreparedScope),
    ("closed scope uses answer covered queries without revisiting the graph", testClosedScopeUses),
    ("scope reachability retains only pending rows without forcing an unused graph", testRemainingScopeUses),
    ("identical statement spans retain distinct source actions", testIdenticalStatementSpans),
    ("prepared closures retain only their executable dependencies", testLambdaCapturePlans),
    ("recursive groups keep singleton self-recursive bindings", testRecursiveGroupsKeepSingletonSelfRecursion),
    ("recursive groups keep top-level self-recursive lambdas", testRecursiveGroupsKeepTopLevelSelfRecursiveLambda),
    ("recursive groups suppress singleton self edge when outer binding exists", testRecursiveGroupsPreferOuterBindingForSingletonName),
    ("recursive groups preserve declaration order", testRecursiveGroupsPreserveDeclarationOrder),
    ("nested aliases capture the enclosing recursive declaration", testNestedRecursiveCaptures),
    ("nested recursive uses keep enclosing and independent dictionaries", testNestedRecursiveEvidence),
    ("mutual recursion diagnoses missing dictionaries through recursive calls", testRecursiveDictionaryRequirements),
    ("recursive constraints follow unsigned calls and signed promises survive either checking order", testRecursiveConstraintOwnership),
    ("rebinding resolves the earlier declaration", testRebindingReference)
  ]

testClosedScopeUses :: IO ()
testClosedScopeUses = do
  let owner = SourceIdentity.StandaloneSourceUnit SourceIdentity.standaloneModulePath
      binder index = BinderId (owner, NodeId index)
      base = Set.fromList [binder 0, binder 1]
      closed = ResolvedScope [] [] Nothing (error "covered query revisited its graph") base [] IntSet.empty
      graph =
        Map.fromList
          [ (binder 0, error "late query revisited the closed base"),
            (binder 1, error "late query revisited the closed base"),
            (binder 2, Set.fromList [binder 1, binder 3]),
            (binder 3, Set.fromList [binder 0, binder 2])
          ]
  assertEqual "empty query reuses the closed base" base (reachableScopeBindingIds Set.empty closed)
  assertEqual
    "covered extra root reuses the closed base"
    base
    (reachableScopeBindingIds (Set.singleton (binder 0)) closed)
  assertEqual
    "late cyclic roots visit only the extension, including external leaves"
    (Set.fromList (map binder [0 .. 3] ++ [binder 99]))
    ( reachableScopeBindingIds
        (Set.fromList [binder 2, binder 99])
        (ResolvedScope [] [] Nothing graph base [] IntSet.empty)
    )

testRemainingScopeUses :: IO ()
testRemainingScopeUses = do
  let scope =
        resolvedModuleScope $
          resolveFixture $
            parsedProgram "used = \\(x) -> x. dormant = \\(y) -> used y. used True."
      selected name =
        Set.fromList
          [ selectedId
          | BindingGroup _ bindings <- scopeGroups scope,
            binding <- toList bindings,
            identifierText (resolvedNameIdentifier (resolvedBindingName binding)) == name,
            let selectedId = binderIdentity (resolvedBindingBinder binding)
          ]
      owner = SourceIdentity.StandaloneSourceUnit SourceIdentity.standaloneModulePath
      binder = BinderId (owner, NodeId 0)
      node = WorkSite (NodeId 0) (pointSpan 1 1)
      binderPayload = ResolvedBinder (Declaration (LexicalReference binder) (error "unused name")) Nothing
      function = EFunction (error "unused function node") (error "unused slots") (error "unused constructor view") (error "unused rows")
      fixtureBinding = ResolvedBinding node binderPayload Nothing function
      references = ReferenceSummary Set.empty (error "unused reachability graph") Set.empty mempty
      (_, unused, reachable, _) = summarizeScope (Set.singleton binder) mempty [(references, fixtureBinding)] [] Nothing
  assertEqual
    "only the unvisited declaration retains a graph row"
    (selected "dormant")
    (Map.keysSet (scopeBindingUses scope))
  assertEqual "empty base ignores unused graph rows" Set.empty reachable
  assertEqual "empty query keeps the graph unused" Set.empty (reachableScopeBindingIds Set.empty unused)

testPreparedScope :: IO ()
testPreparedScope = do
  assertEqual "recursive group" [[0, 1]] (recursiveGroups scope)
  assertEqual "explicit terminal result" True (isJust (scopeResult scope))
  assertEqual
    "checked initialization order"
    [ binder
    | SourceBinding binding <- sourceEntries scope,
      let binder = binderIdentity (resolvedBindingBinder binding)
    ]
    [binder | InitializeBinding binder <- checkedActions (checkedFixtureScope resolved)]
  where
    resolved = resolveFixture (parsedProgram "left = \\(item) -> right item. right = \\(item) -> left item. 0.")
    scope = resolvedModuleScope resolved

testIdenticalStatementSpans :: IO ()
testIdenticalStatementSpans = do
  let original = parsedProgram "first = 1. True. second = 2. first."
      parsed = original {parsedSourceBody = map sameSpan (parsedSourceBody original)}
      resolved = resolveFixture parsed
      binders =
        [ binder
        | SourceBinding binding <- sourceEntries (resolvedModuleScope resolved),
          let binder = binderIdentity (resolvedBindingBinder binding)
        ]
      actions = map actionKey (checkedActions (checkedFixtureScope resolved))
  case binders of
    [first, second] -> assertEqual "distinct statement actions" [Left first, Right (), Left second] actions
    _ -> error "expected two source bindings"
  where
    sameSpan (SLet _ name signature body) = SLet (pointSpan 1 1) name signature body
    sameSpan (SExpr _ body) = SExpr (pointSpan 1 1) body
    sameSpan other = other
    actionKey (InitializeBinding binder) = Left binder
    actionKey (Evaluate _) = Right ()

checkedFixtureScope :: ResolvedModule -> CheckedScope Maybe
checkedFixtureScope resolved = case checkResolvedModule (emptyCompileInputs defaultWarningSettings) False mempty resolved of
  CheckComplete _ checked -> checkedModuleScope checked
  CheckRejected diagnostics -> error (show diagnostics)

testLambdaCapturePlans :: IO ()
testLambdaCapturePlans = do
  scope <- preparedFixture "outside = 1. make = \\(outer) -> \\(inner) -> (outer, inner, outside). make."
  case scopeBindings scope of
    [(outside, _), (_, BindingCode (Code _ (Lambda outer)) _ _)] ->
      case functionBody outer of
        Code _ (Lambda inner) -> do
          assertEqual "outer captures only outside" (IntSet.singleton outside) (functionCaptures outer)
          assertEqual
            "inner captures outer parameter and outside"
            (IntSet.fromList [outside, functionParameter outer])
            (functionCaptures inner)
        _ -> fail "expected inner closure"
    _ -> fail "expected prepared binding closures"

preparedFixture :: Text -> IO ScopeCode
preparedFixture source = do
  result <- buildSourceProgram SourceIdentity.standaloneSourceFile defaultWarningSettings PreludeAbsent source
  case result of
    BuildSucceeded checked -> pure (executableScope (compiledExecutable checked))
    BuildRejected diagnostics -> fail (show diagnostics)

testRecursiveGroupsKeepSingletonSelfRecursion :: IO ()
testRecursiveGroupsKeepSingletonSelfRecursion = assertGroups "singleton self-recursive group" [[0]] "f = \\(x) -> f x."

testRecursiveGroupsKeepTopLevelSelfRecursiveLambda :: IO ()
testRecursiveGroupsKeepTopLevelSelfRecursiveLambda = assertGroups "top-level lambda self recursion" [[0]] "loop = \\(item) -> loop item."

testRecursiveGroupsPreferOuterBindingForSingletonName :: IO ()
testRecursiveGroupsPreferOuterBindingForSingletonName =
  case sourceEntries (resolvedModuleScope (resolveFixture (parsedProgram "f = \\(x) -> x. { f = \\(x) -> f x. }."))) of
    [SourceBinding {}, SourceExpression nested] ->
      assertEqual
        "inner binding selects itself"
        [[0]]
        (recursiveGroups (scopeFacts nested))
    _ -> error "expected nested rebinding fixture"

testNestedRecursiveCaptures :: IO ()
testNestedRecursiveCaptures = mapM_ check ["left", "if True then left else left", "{ prior = left. prior. }"]
  where
    check alias = do
      scope <- preparedFixture ("left = \\(item) -> right item. right = \\(item) -> { alias = " <> alias <> ". item. }. 0.")
      case scopeBindings scope of
        [(left, _), (_, BindingCode (Code _ (Lambda right)) _ _)] ->
          assertEqual "nested alias retains the enclosing left binding" True (IntSet.member left (functionCaptures right))
        _ -> fail "expected recursive alias fixture"

testNestedRecursiveEvidence :: IO ()
testNestedRecursiveEvidence = forM_ cases $ \(label, body) -> do
  result <-
    runSource SourceIdentity.standaloneSourceFile noPreludeOptions disabledRuntimeHost $
      Text.unlines
        [ "class C(a) { m : a -> Bool. }.",
          "impl C(Int) { m = \\(x) -> True. }.",
          "impl C(Bool) { m = \\(x) -> False. }.",
          body,
          "(outer 1 True, outer True True)."
        ]
  assertEqual (label <> " compiles") [] (runCompileErrors result)
  assertEqual (label <> " executes") [] (runRuntimeErrors result)
  assertEqual (label <> " dictionaries") (Just "(True, False)") (runOutput result)
  where
    cases =
      [ ( "one nested helper",
          "outer = \\(x, again) -> { helper = \\(ignored) -> "
            <> "if again then outer x False else C::m x. helper True. }."
        ),
        ( "two nested helpers",
          "outer = \\(x, again) -> { middle = \\(ignored) -> { inner = \\(alsoIgnored) -> "
            <> "if again then outer x False else C::m x. inner True. }. middle False. }."
        ),
        ( "signed helper with an independent given",
          "outer = \\(x, again) -> { inner : @{C(b)}: b -> Bool. inner = \\(y) -> "
            <> "if again then outer x False else if C::m y then C::m x else False. inner 1. }."
        ),
        ( "inner recursive component",
          "outer = \\(x, again) -> { first = \\(y) -> if again then outer x False else second y. "
            <> "second = \\(y) -> if True then C::m x else first y. first True. }."
        )
      ]

testRecursiveDictionaryRequirements :: IO ()
testRecursiveDictionaryRequirements = do
  forM_ failures $ \(body, message) -> do
    result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions (classSource <> body)
    assertSingleDiagnosticCode "missing recursive evidence" "E2009" (compileErrors result)
    assertSingleDiagnosticContains "missing recursive evidence" message (compileErrors result)
  supplied <-
    runSource SourceIdentity.standaloneSourceFile noPreludeOptions disabledRuntimeHost $
      classSource
        <> "impl Check(Bool) { check = \\(b) -> b. }.\n"
        <> "f : @{Check(a)}: a -> Bool.\n"
        <> peers
        <> "f True.\n"
  assertEqual "supplied recursive evidence compiles" [] (runCompileErrors supplied)
  assertEqual "supplied recursive evidence executes" [] (runRuntimeErrors supplied)
  assertEqual "supplied recursive evidence result" (Just "True") (runOutput supplied)
  where
    classSource = "class Check(a) { check : a -> Bool. }.\n"
    peers = "f = \\(x) -> g x.\ng = \\(x) -> if True then check x else f x.\n"
    failures =
      [ ("f : a -> Bool.\n" <> peers, "does not declare required constraint"),
        ( "f = \\(x) -> { unused = g. x. }.\ng = \\(y) -> (check y, f True).\nf True.",
          "ambiguous"
        )
      ]

testRecursiveConstraintOwnership :: IO ()
testRecursiveConstraintOwnership = do
  forM_ [signed, unsigned] $ \peer -> do
    result <-
      runSource SourceIdentity.standaloneSourceFile noPreludeOptions disabledRuntimeHost $
        Text.unlines
          [ "class Check(a) { check : a -> Bool. }.",
            "impl Check(Bool) { check = \\(x) -> True. }.",
            "s : @{Check(a)}: a -> Bool.",
            peer,
            "u = \\(run, x) -> if run then s False else True.",
            "u True \"text\"."
          ]
    assertEqual "specialized signed call compiles" [] (runCompileErrors result)
    assertEqual "only the Bool dictionary is needed" (Just "True") (runOutput result)
  forM_ [[f, g], [g, f]] $ \peers -> do
    let program signature =
          Text.unlines $
            [ "class Check(a) { check : a -> Bool. }.",
              "impl Check([a]) { check = \\(x) -> True. }.",
              signature
            ]
              <> peers
              <> ["f True."]
    rejected <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions (program "f : a -> Bool.")
    assertSingleDiagnosticContains "recursive signature promise" "does not declare required constraint" (compileErrors rejected)
    accepted <-
      runSource SourceIdentity.standaloneSourceFile noPreludeOptions disabledRuntimeHost $
        program "f : @{Check([a])}: a -> Bool."
    assertEqual "declared recursive constraint compiles" [] (runCompileErrors accepted)
    assertEqual "declared recursive constraint executes" (Just "True") (runOutput accepted)
  where
    signed = "s = \\(x) -> if Check::check x then u False x else False."
    unsigned = "s = \\(x) -> v x. v = \\(x) -> if Check::check x then u False x else False."
    f = "f = \\(x) -> g x."
    g = "g = \\(x) -> if True then Check::check [x] else f x."

testRebindingReference :: IO ()
testRebindingReference = case programWork "f = x. x = 0. result = f." of
  [SourceBinding (ResolvedBinding _ _ _ (EVar _ use)), SourceBinding (ResolvedBinding _ first _ _), SourceBinding {}] ->
    assertEqual
      "reference selects the later declaration"
      (Just (declarationReference (binderDeclaration first)))
      (Just (selectedReference use))
  _ -> error "expected rebinding fixture"

testRecursiveGroupsPreserveDeclarationOrder :: IO ()
testRecursiveGroupsPreserveDeclarationOrder = assertGroups "ordered recursive group" [[0, 1, 2]] "f = \\(x) -> h x. h = \\(x) -> g x. g = \\(x) -> f x."

assertGroups :: Text -> [[Int]] -> Text -> IO ()
assertGroups label expected source =
  assertEqual
    label
    expected
    (recursiveGroups (resolvedModuleScope resolved))
  where
    resolved = resolveFixture (parsedProgram source)

scopeFacts :: Expr 'Resolved -> ResolvedScope
scopeFacts (EBlock _ (ResolvedBlock scope)) = scope
scopeFacts _ = error "expected resolved scope"

recursiveGroups :: ResolvedScope -> [[Int]]
recursiveGroups scope =
  [ [fromMaybe (error "missing source binding") (elemIndex (resolvedBindingSite value) nodes) | value <- toList values]
  | BindingGroup True values <- scopeGroups scope
  ]
  where
    nodes = [resolvedBindingSite value | SourceBinding value <- sourceEntries scope]

programWork :: Text -> [SourceEntry]
programWork = sourceEntries . resolvedModuleScope . resolveFixture . parsedProgram

parsedProgram :: Text -> ParsedSource
parsedProgram source =
  case parseSourceUnit source of
    Left diagnostic -> error (Text.unpack (renderDiagnostic diagnostic))
    Right surface -> surface

testScopeWideValues :: IO ()
testScopeWideValues = forM_ cases $ \(source, expected) -> do
  result <- runSource SourceIdentity.standaloneSourceFile defaultCompilerOptions disabledRuntimeHost source
  assertEqual "compile errors" [] (runCompileErrors result)
  assertEqual "runtime errors" [] (runRuntimeErrors result)
  assertEqual "scope-wide result" (Just expected) (runOutput result)
  where
    cases =
      [ ("answer = base + 1. base = 41. answer.", "42"),
        ("answer = base. answer : Int. base : Int. base = 41. answer.", "41"),
        ("isEven = \\(n) -> if n == 0 then True else isOdd (n - 1). isOdd = \\(n) -> if n == 0 then False else isEven (n - 1). isEven 12.", "True"),
        ("x = 1. answer = { y = x. x = 42. y. }. answer.", "42"),
        ("a = if True then 1 else b. b = a. (a, b).", "(1, 1)")
      ]

testScopeDeclarations :: IO ()
testScopeDeclarations = forM_ cases $ \(source, expected) -> do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions source
  assertEqual "one preparation error" 1 (length (compileErrors result))
  assertContains "declaration error" expected (Text.unlines (map diagnosticSummary (compileErrors result)))
  where
    cases =
      [ ("x = 1. x = 2. x.", "duplicate value declaration"),
        ("x : Int. x = 1. x : Int. x.", "duplicate signature"),
        ("x = 1. { x : Int. 0. }.", "no binding")
      ]

testInitializationCycles :: IO ()
testInitializationCycles = do
  forM_
    [ "x = x. x.",
      "x = y. y = x. x.",
      "x = [x].",
      "x = __kernel_addInt64 x 1. x.",
      sectionCycle "(%% 1)",
      sectionCycle "(1 %%)"
    ]
    $ \source -> do
      result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions source
      assertContains
        "static initialization cycle"
        "initialization cycle"
        (Text.unlines (map diagnosticSummary (compileErrors result)))
  result <- runSource SourceIdentity.standaloneSourceFile noPreludeOptions disabledRuntimeHost "a = (\\(unit) -> b) (). b = a. a."
  assertEqual "dynamic cycle compiles" [] (runCompileErrors result)
  assertContains "dynamic cycle guard" "recursive binding" (Text.unlines (map diagnosticSummary (runRuntimeErrors result)))
  where
    sectionCycle section =
      "operator %% tier 2. (%%) = { partial = "
        <> section
        <> ". \\(a, b) -> if True then a else partial b. }. 1 %% 2."

testDeferredInitializationCycles :: IO ()
testDeferredInitializationCycles = do
  forM_ ["helper : @{C(t)}: t -> Bool.", ""] $ \signature -> do
    let run terminal =
          runSource SourceIdentity.standaloneSourceFile noPreludeOptions disabledRuntimeHost $
            Text.unlines
              [ "class C(a) { m : a -> Bool. }.",
                "impl C(Bool) { m = \\(x) -> x. }.",
                "result : Bool.",
                "result = {",
                signature,
                "helper = { result. \\(x) -> C::m x. }.",
                terminal,
                "}.",
                "result."
              ]
    unused <- run "True."
    assertEqual "unused specialization compiles" [] (runCompileErrors unused)
    assertEqual "unused specialization returns the independent result" (Just "True") (runOutput unused)
    demanded <- run "helper True."
    assertEqual "invoked specialization compiles" [] (runCompileErrors demanded)
    assertSingleDiagnosticCode "invoked specialization uses the runtime cycle guard" "E3021" (runRuntimeErrors demanded)
