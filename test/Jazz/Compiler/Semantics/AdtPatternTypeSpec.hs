{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Text
  ( Text,
  )
import Jazz.Compiler.Diagnostics
  ( diagnosticCode,
    diagnosticPrimarySpan,
  )
import Jazz.Compiler.Diagnostics.Catalog
  ( diagnosticCodeText,
  )
import Jazz.Compiler.Driver
  ( CompileResult,
    compileErrors,
    compileSource,
    defaultCompilerOptions,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.SourceSpan (spanLine)
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    assertSingleDiagnosticCode,
    assertSingleDiagnosticContains,
    noPreludeOptions,
    runTestSuite,
  )

main :: IO ()
main = runTestSuite "AdtPatternType" tests

tests :: [NamedTest]
tests =
  [ ("datatype preparation preserves forward kinds and rejects failed headers", testDatatypePreparation),
    ("failed nominal headers skip module bodies", testHeaderFailureSkipsBodies),
    ("class kind errors identify the failing header", testClassKindErrorOwner),
    accepts
      "source pipeline accepts variable pattern binders with the scrutinee type"
      "x = case 1 of { | item -> item + 1. }.",
    accepts
      "source pipeline accepts literal and wildcard case patterns"
      "x = case 1 of { | 0 -> False. | _ -> True. }.",
    ( "source pipeline rejects fractional literal case patterns",
      testSourcePipelineRejectsFractionalLiteralPatterns
    ),
    accepts
      "source pipeline accepts data constructor values"
      "data Maybe = Nothing | Just. x = Nothing.",
    accepts
      "source pipeline accepts data constructor application"
      "data Maybe a = Nothing | Just a. x = Just 1.",
    rejects
      "source pipeline rejects over-applied nullary constructors"
      "data Maybe = Nothing. x = Nothing 1."
      "E2006"
      "cannot apply function of type Maybe",
    accepts
      "source pipeline accepts data constructor patterns"
      "data Maybe a = Nothing | Just a. subject = Just 1. x = case subject of { | Just item -> item + 1. | Nothing -> 0. }.",
    rejects
      "source pipeline types constructor pattern binders as payload types"
      "data Maybe a = Nothing | Just a. subject = Just True. x = case subject of { | Just item -> item + 1. | Nothing -> 0. }."
      "E2006"
      "cannot apply function",
    rejects
      "source pipeline rejects constructor patterns for incompatible scrutinees"
      "data Maybe a = Nothing | Just a. subject = 1. x = case subject of { | Just item -> item. | _ -> 0. }."
      "E2011"
      "does not match scrutinee type Int64",
    rejects
      "source pipeline rejects unknown constructor patterns"
      "subject = [1]. x = case subject of { | Just item -> item + 1. | _ -> 0. }."
      "E1001"
      "unbound variable 'Just'",
    rejects
      "source pipeline rejects constructor pattern arity mismatches"
      "data Maybe a = Nothing | Just a. subject = Just 1. x = case subject of { | Just -> 1. | Nothing -> 0. }."
      "E2011"
      "constructor case pattern 'Just' expects 1 argument(s), found 0",
    rejects
      "source pipeline skips constructor subpatterns after scrutinee mismatch"
      "data Maybe a = Nothing | Just a. subject = 1. x = case subject of { | Just True -> 0. | _ -> 0. }. y = Just 1."
      "E2011"
      "does not match scrutinee type Int64",
    rejects
      "source pipeline stops constructor argument checks after payload mismatch"
      "data Pair a b = Pair a b. seed = Pair 1 []. x = case seed of { | Pair True [False] -> 0. | _ -> 0. }. ok = Pair 1 [1]."
      "E2011"
      "case pattern of type Bool does not match scrutinee type Int",
    rejects
      "source pipeline rolls back constructor payload constraints after payload mismatch"
      "data Pair a b = Pair a b. seed = Pair [] 1. x = case seed of { | Pair [False] True -> 0. | _ -> 0. }. ok = Pair [1] 1."
      "E2011"
      "case pattern of type Bool does not match scrutinee type Int",
    rejects
      "source pipeline rejects constructor arm result mismatches"
      "data Maybe a = Nothing | Just a. subject = Just 1. x = case subject of { | Just item -> 1. | Nothing -> False. }."
      "E2012"
      "case arms must have matching types",
    accepts
      "source pipeline instantiates generic constructor applications independently"
      "data Box a = Box a. first = Box 1. second = Box True.",
    ( "source pipeline enforces named generic constructor payload types",
      testSourcePipelineEnforcesNamedGenericConstructorPayloadTypes
    ),
    ( "source pipeline resolves earlier local named generic constructor payload types",
      testSourcePipelineResolvesEarlierLocalNamedGenericConstructorPayloadTypes
    ),
    ( "source pipeline rejects mismatched earlier local named generic constructor payloads",
      testSourcePipelineRejectsMismatchedEarlierLocalNamedGenericConstructorPayloadTypes
    ),
    rejects
      "source pipeline rejects unknown generic constructor payload type names"
      "data Box a = Box Foo. subject = Box 1."
      "E2013"
      "unknown constructor payload type 'Foo'",
    rejects
      "source pipeline links repeated generic constructor payload parameters"
      "data Pair a = Pair a a. bad = Pair 1 True."
      "E2006"
      "cannot apply function of type Int64 -> Pair",
    ( "source pipeline types recursive generic constructor fields",
      testSourcePipelineTypesRecursiveGenericConstructorFields
    ),
    ( "source pipeline types mutually recursive constructor fields",
      testSourcePipelineTypesMutuallyRecursiveConstructorFields
    ),
    ( "source pipeline rejects recursive generic constructor field mismatches",
      testSourcePipelineRejectsRecursiveGenericConstructorFieldMismatches
    ),
    accepts
      "source pipeline instantiates generic constructor values independently"
      "data Box a = Box a. makeInt = if True then Box else Box. makeBool = if False then Box else Box. first = makeInt 1. second = makeBool True.",
    accepts
      "source pipeline instantiates ordinary bindings that return generic constructors"
      "data Box a = Box a. make = \\(x) -> Box x. first = make 1. second = make True.",
    rejects
      "source pipeline treats constructor payloads as monomorphic"
      "data Box = Box Int. first = Box 1. second = Box True."
      "E2006"
      "cannot apply function of type Int64 -> Box to argument of type Bool",
    accepts
      "source pipeline accepts list patterns"
      "values = [1]. x = case values of { | [head] -> head + 1. | [] -> 0. | _ -> 0. }.",
    rejects
      "source pipeline types list pattern binders as element types"
      "values = [True]. x = case values of { | [head] -> head + 1. | _ -> 0. }."
      "E2006"
      "cannot apply function",
    rejects
      "source pipeline rejects list patterns for incompatible scrutinees"
      "subject = 1. x = case subject of { | [head] -> head. | _ -> 0. }."
      "E2011"
      "case pattern of list type does not match scrutinee type Int",
    rejects
      "source pipeline stops list element checks after payload mismatch"
      "data Box a = Empty | Box a. seed = [Empty]. x = case seed of { | [1, Box False] -> 0. | _ -> 0. }. ok = Box 1."
      "E2011"
      "case pattern of type Int64 does not match scrutinee type Box",
    rejects
      "source pipeline rolls back list element constraints after payload mismatch"
      "data Box a = Empty | Box a. seed = [Empty]. x = case seed of { | [Box False, 1] -> 0. | _ -> 0. }. ok = Box 1."
      "E2011"
      "case pattern of type Int64 does not match scrutinee type Box",
    ( "source pipeline rejects list arm result mismatches",
      testSourcePipelineRejectsListBranchMismatch
    ),
    accepts
      "source pipeline accepts cons-like list patterns"
      "values = [1, 2]. x = case values of { | [head | tail] -> head + hd tail. | [] -> 0. }.",
    rejects
      "source pipeline types cons-like head binders as element types"
      "values = [True]. x = case values of { | [head | tail] -> head + 1. | _ -> 0. }."
      "E2006"
      "cannot apply function",
    rejects
      "source pipeline types cons-like tail binders as list types"
      "values = [1]. x = case values of { | [head | tail] -> tail + 1. | _ -> 0. }."
      "E2006"
      "cannot apply function",
    rejects
      "source pipeline rejects cons-like list patterns for incompatible scrutinees"
      "subject = 1. x = case subject of { | [head | tail] -> head. | _ -> 0. }."
      "E2011"
      "case pattern of list type does not match scrutinee type Int",
    accepts
      "source pipeline accepts tuple patterns"
      "pair = (1, 2). x = case pair of { | (left, right) -> left + right. }.",
    rejects
      "source pipeline types tuple pattern binders as element types"
      "pair = (True, 1). x = case pair of { | (left, right) -> right + left. }."
      "E2006"
      "cannot apply function",
    accepts
      "source pipeline accepts as-pattern binders with the scrutinee type"
      "data Maybe a = Nothing | Just a. subject = Just 41. x = case subject of { | whole @ Just item -> case whole of { | Just nested -> item + nested. | Nothing -> 0. }. | Nothing -> 0. }.",
    accepts
      "source pipeline accepts pattern guard binders"
      "data Maybe a = Nothing | Just a. subject = Just 1. x = case subject of { | Just item if item > 0 -> item. | _ -> 0. }.",
    ( "source pipeline rejects non-Bool pattern guards",
      testSourcePipelineRejectsNonBoolPatternGuards
    ),
    rejects
      "source pipeline rejects duplicate as-pattern binders"
      "data Maybe a = Nothing | Just a. subject = Just 1. x = case subject of { | item @ Just item -> item. | Nothing -> 0. }."
      "E2011"
      "duplicate case pattern binder 'item'",
    accepts
      "source pipeline accepts or-patterns with common binders"
      "data Maybe a = Nothing | Just a | Also a. subject = Also 41. x = case subject of { | Just item | Also item -> item + 1. | Nothing -> 0. }.",
    accepts
      "source pipeline accepts lambda or-pattern parameters with common binders"
      "data Maybe a = Nothing | Just a | Also a. choose = \\{ | (Just item | Also item) -> item + 1. | (_) -> 0. }. x = choose (Also 41).",
    accepts
      "source pipeline accepts or-pattern guard binders"
      "data Maybe a = Nothing | Just a | Also a. subject = Just 4. x = case subject of { | Just item | Also item if item > 0 -> item. | Nothing -> 0. | _ -> 0. }.",
    rejects
      "source pipeline rejects or-pattern binder set mismatches"
      "data Maybe a = Nothing | Just a. subject = Nothing. x = case subject of { | Just item | Nothing -> 0. | _ -> 1. }."
      "E2011"
      "or-pattern alternatives must bind the same names",
    rejects
      "source pipeline rejects lambda or-pattern binder set mismatches"
      "data Maybe a = Nothing | Just a. choose = \\(Just item | Nothing) -> 0. x = choose Nothing."
      "E2011"
      "or-pattern alternatives must bind the same names",
    rejects
      "source pipeline does not expose one-sided or-pattern binders to arm bodies"
      "data Maybe a = Nothing | Just a. subject = Nothing. x = case subject of { | Just item | Nothing -> item. | _ -> 0. }."
      "E2011"
      "must bind the same names",
    rejects
      "source pipeline rejects incompatible or-pattern binder types"
      "pair = (True, 0). x = case pair of { | (item, 0) | (True, item) -> item. | _ -> 0. }."
      "E2011"
      "or-pattern binder 'item' has incompatible types",
    rejects
      "source pipeline rejects incompatible lambda or-pattern binder types"
      "pair = (True, 0). choose = \\((item, 0) | (True, item)) -> item. x = choose pair."
      "E2011"
      "or-pattern binder 'item' has incompatible types",
    rejects
      "source pipeline rejects duplicate binders inside one or-pattern alternative"
      "pair = (1, 2). x = case pair of { | (item, item) | (left, right) -> 0. | _ -> 1. }."
      "E2011"
      "duplicate case pattern binder 'item'",
    ( "source pipeline rejects duplicate binders inside matching or-pattern alternatives",
      testSourcePipelineRejectsDuplicateBindersInMatchedOrPatternAlternative
    ),
    ( "source pipeline rejects duplicate as-binders in or-pattern alternatives",
      testSourcePipelineRejectsDuplicateAsBinderInOrPattern
    ),
    rejects
      "source pipeline rejects tuple patterns for incompatible scrutinees"
      "subject = 1. x = case subject of { | (left, right) -> left. | _ -> 0. }."
      "E2011"
      "tuple case pattern does not match scrutinee type Int",
    rejects
      "source pipeline rejects tuple pattern arity mismatches"
      "pair = (1, 2). x = case pair of { | (left, right, extra) -> left. | _ -> 0. }."
      "E2011"
      "tuple case pattern expects 3 element(s), found 2",
    rejects
      "source pipeline rejects duplicate pattern binders"
      "values = [1, 2]. x = case values of { | [item, item] -> item. | _ -> 0. }."
      "E2011"
      "duplicate case pattern binder 'item'",
    rejects
      "source pipeline rolls back duplicate binder pattern constraints"
      "data Pair a b = Empty | Pair a b. seed = Empty. x = case seed of { | Pair [item] item -> 0. | _ -> 0. }. ok = Pair 1 1."
      "E2011"
      "duplicate case pattern binder 'item'",
    rejects
      "source pipeline rejects incompatible literal pattern types"
      "x = case True of { | 0 -> 1. | _ -> 2. }."
      "E2011"
      "does not match scrutinee type",
    rejects
      "source pipeline skips invalid pattern arm bodies"
      "x = case True of { | 0 -> 1 + False. | _ -> 0. }."
      "E2011"
      "case pattern of type Int64 does not match scrutinee type Bool",
    rejects
      "source pipeline rejects mismatched case arm result types"
      "x = case 1 of { | 0 -> True. | _ -> 2. }."
      "E2012"
      "case arms must have matching types"
  ]

testSourcePipelineRejectsFractionalLiteralPatterns :: IO ()
testSourcePipelineRejectsFractionalLiteralPatterns = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "x = case 1 of { | 1.5 -> True. | _ -> False. }."
  assertSingleDiagnosticContains
    "fractional literal pattern result"
    "E0001"
    (compileErrors result)

testSourcePipelineEnforcesNamedGenericConstructorPayloadTypes :: IO ()
testSourcePipelineEnforcesNamedGenericConstructorPayloadTypes = do
  acceptedResult <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "data Box a = Box Int. good = Box 1."
  assertCompiles "named generic constructor payload type" acceptedResult
  rejectedResult <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "data Box a = Box Int. bad = Box True."
  assertSingleDiagnosticCode
    "named generic constructor payload mismatch code"
    "E2006"
    (compileErrors rejectedResult)
  assertSingleDiagnosticContains
    "named generic constructor payload mismatch text"
    "cannot apply function of type Int64 -> Box"
    (compileErrors rejectedResult)

testSourcePipelineResolvesEarlierLocalNamedGenericConstructorPayloadTypes :: IO ()
testSourcePipelineResolvesEarlierLocalNamedGenericConstructorPayloadTypes = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      data Status = Ready.
      data Box a = Box Status.
      subject = Box Ready.
      """
  assertCompiles "earlier local named generic constructor payload type" result

testSourcePipelineRejectsMismatchedEarlierLocalNamedGenericConstructorPayloadTypes :: IO ()
testSourcePipelineRejectsMismatchedEarlierLocalNamedGenericConstructorPayloadTypes = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      data Status = Ready.
      data Box a = Box Status.
      subject = Box 1.
      """
  assertSingleDiagnosticCode
    "earlier local named generic constructor payload mismatch code"
    "E2006"
    (compileErrors result)
  assertSingleDiagnosticContains
    "earlier local named generic constructor payload mismatch text"
    "cannot apply function of type Status -> Box"
    (compileErrors result)

testSourcePipelineTypesRecursiveGenericConstructorFields :: IO ()
testSourcePipelineTypesRecursiveGenericConstructorFields = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      data Tree a
        = Leaf a
        | Branch Tree(a) Tree(a).
      leftmost : Tree(Bool) -> Bool.
      leftmost = \\(tree) ->
        case tree of {
          | Leaf item -> item.
          | Branch left _ -> leftmost left.
        }.
      answer = leftmost (Branch (Leaf True) (Leaf False)).
      """
  assertCompiles "recursive generic constructor fields" result

testSourcePipelineTypesMutuallyRecursiveConstructorFields :: IO ()
testSourcePipelineTypesMutuallyRecursiveConstructorFields = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      data Expression
        = Literal Int
        | Block [Statement].
      data Statement
        = ExpressionStatement Expression.
      program = Block [ExpressionStatement (Literal 42)].
      """
  assertCompiles "mutually recursive constructor fields" result

testSourcePipelineRejectsRecursiveGenericConstructorFieldMismatches :: IO ()
testSourcePipelineRejectsRecursiveGenericConstructorFieldMismatches = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      defaultCompilerOptions
      """
      data Tree a
        = Leaf a
        | Branch Tree(a) Tree(a).
      bad : Tree(Bool).
      bad = Branch (Leaf 1) (Leaf False).
      """
  assertSingleDiagnosticCode
    "recursive generic constructor field mismatch code"
    "E2005"
    (compileErrors result)
  assertSingleDiagnosticContains
    "recursive generic constructor field mismatch text"
    "binding 'bad' declared as"
    (compileErrors result)

testSourcePipelineRejectsNonBoolPatternGuards :: IO ()
testSourcePipelineRejectsNonBoolPatternGuards = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "data Maybe a = Nothing | Just a. subject = Just 1. x = case subject of { | Just item if item -> item. | _ -> 0. }."
  assertSingleDiagnosticContains
    "non-Bool pattern guard text"
    "case guard must have type Bool"
    (compileErrors result)

testSourcePipelineRejectsDuplicateBindersInMatchedOrPatternAlternative :: IO ()
testSourcePipelineRejectsDuplicateBindersInMatchedOrPatternAlternative = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions "case (1, 2) of { | (item, item) | (item, _) -> item. | _ -> 0. }."
  assertSingleDiagnosticCode
    "duplicate binder inside or-pattern alternative code"
    "E2011"
    (compileErrors result)
  assertSingleDiagnosticContains
    "duplicate binder inside or-pattern alternative text"
    "duplicate case pattern binder 'item'"
    (compileErrors result)

testSourcePipelineRejectsDuplicateAsBinderInOrPattern :: IO ()
testSourcePipelineRejectsDuplicateAsBinderInOrPattern = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions "case (1, 2) of { | item @ (item, _) | item @ (_, item) -> item. | _ -> 0. }."
  assertSingleDiagnosticCode
    "duplicate outer binder inside or-pattern code"
    "E2011"
    (compileErrors result)
  assertSingleDiagnosticContains
    "duplicate outer binder inside or-pattern text"
    "duplicate case pattern binder 'item'"
    (compileErrors result)

testSourcePipelineRejectsListBranchMismatch :: IO ()
testSourcePipelineRejectsListBranchMismatch = do
  result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions "values = [1]. x = case values of { | [head] -> 1. | [] -> False. }."
  assertEqual
    "body mismatch stops dependent coverage checking"
    ["E2012"]
    (map (diagnosticCodeText . diagnosticCode) (compileErrors result))

accepts :: Text -> Text -> NamedTest
accepts label source = (label, check)
  where
    check = compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions source >>= assertCompiles label

rejects :: Text -> Text -> Text -> Text -> NamedTest
rejects label source code message = (label, check)
  where
    check = do
      result <- compileSource SourceIdentity.standaloneSourceFile defaultCompilerOptions source
      assertSingleDiagnosticCode label code (compileErrors result)
      assertSingleDiagnosticContains label message (compileErrors result)

assertCompiles :: Text -> CompileResult -> IO ()
assertCompiles label result = do
  assertEqual (label <> " compile errors") [] (compileErrors result)

testClassKindErrorOwner :: IO ()
testClassKindErrorOwner = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      "class Good(a) { good : a -> a. }.\nclass Broken(f) { broken : f(Int) -> f. }."
  assertEqual
    "failing class source location"
    [Just 2]
    (map (fmap spanLine . diagnosticPrimarySpan) (compileErrors result))

testHeaderFailureSkipsBodies :: IO ()
testHeaderFailureSkipsBodies = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      "data Broken = Broken Missing. bad = True 1."
  assertSingleDiagnosticCode "only the failed header is checked" "E2013" (compileErrors result)

testDatatypePreparation :: IO ()
testDatatypePreparation = do
  mapM_
    check
    [ ("data Outer f = Outer Inner(f). data Inner f = Inner f(Int). x : Outer(List). x = Outer (Inner [1]).", []),
      ("data Broken = Broken Unknown. data Wrapped f a = Wrapped f(a). x : Wrapped(List, Int). x = Wrapped [1].", ["E2013"]),
      ("data Broken = Broken Missing. data Other = Other Unknown.", ["E2013"]),
      ("data Infinite f = Infinite f(f). data Inconsistent f = Inconsistent f(Int) f(Int, Int).", ["E2013"]),
      ("data Mixed f = Mixed Unknown f(f).", ["E2013"]),
      ("data Broken f = Broken f(f). data Dependent = Dependent Broken(Int). data Good = Good Int.", ["E2013"]),
      ("data Box a = Box a. data Wrong = Wrong Box(Int, Bool).", ["E2013"])
    ]
  future <-
    compileSource SourceIdentity.standaloneSourceFile noPreludeOptions "x : Future. x = Future. data Future = Future."
  assertCompiles "ordinary signatures resolve later datatype headers" future
  where
    check (source, codes) = do
      result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions source
      assertEqual source codes (map (diagnosticCodeText . diagnosticCode) (compileErrors result))
