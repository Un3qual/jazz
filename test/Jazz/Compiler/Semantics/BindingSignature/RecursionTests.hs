{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Semantics.BindingSignature.RecursionTests
  ( recursionTests,
  )
where

import Jazz.Compiler.Driver
  ( compileErrors,
    compileSource,
  )
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Semantics.BindingSignature.Shared
import Jazz.Compiler.SourceSpan (pointSpan, qualifySourceSpan)
import Jazz.TestHarness
  ( NamedTest,
    assertSingleDiagnosticContains,
    assertSingleDiagnosticRelatedStart,
    noPreludeOptions,
  )

recursionTests :: [NamedTest]
recursionTests =
  [ ("recursive components finish checking before literal defaulting", testComponentLiteralDefaulting),
    ("explicit signatures permit polymorphic recursive calls", testAnnotatedPolymorphicRecursion),
    ("computed functions support self recursion", testNonLambdaSelfReferences),
    ("direct lambdas retain implicit self recursion", testDirectLambdaSelfReferences),
    ("explicit recursive groups generalize together", assertSourceOk " left = \\(x) -> if True then x else right x. right = \\(x) -> left x.  a = left True. b = right 1."),
    ("mutual recursion is automatic", assertSourceOk "left = \\(x) -> right x. right = \\(x) -> left x."),
    ("explicit groups shadow prior bindings", withSourceFixture "recursion/explicit-group-shadows-prior-bindings.jz" assertSourceOk),
    ("explicit groups retain member signatures", withSourceFixture "recursion/explicit-group-signatures.jz" assertSourceOk),
    ("recursive groups reject duplicate bindings", withSourceFixture "recursion/rejects-duplicate-group-bindings.jz" (`assertSourceErrorContains` "duplicate value declaration")),
    ( "recursive definitions allow interleaved expressions",
      withSourceFixture "recursion/accepts-statements-between-recursive-bindings.jz" assertSourceOk
    ),
    ("direct self initialization is rejected", testSelfRecursiveBinding),
    ("mutual alias initialization is rejected", testMutualRecursionGroup),
    ("three-node mutual alias initialization is rejected", testThreeNodeMutualRecursionGroup),
    ("non-recursive forward references are accepted", testNonRecursiveForwardReference),
    ("explicit recursive peers shadow imported declarations", testImportedRecursivePeerProvenance),
    ("rebinding cannot retroactively create recursion group", testRebindingDoesNotCreateRetroactiveRecursion),
    ("source pipeline preserves inferred method constraints across mutual recursion", withSourceFixture "recursion/preserves-inferred-method-constraints-across-mutual-recursion.jz" assertSourceOkWithoutPrelude),
    ("source pipeline keeps nested recursive helper inferred method obligations scoped", withSourceFixture "recursion/keeps-nested-recursive-helper-inferred-method-obligations-scoped.jz" assertSourceOkWithoutPrelude),
    ("source pipeline instantiates recursive binding schemes per use", withSourceFixture "recursion/instantiates-recursive-binding-schemes-per-use.jz" assertSourceOk),
    ("source pipeline instantiates mutual recursive binding schemes per use", withSourceFixture "recursion/instantiates-mutual-recursive-binding-schemes-per-use.jz" assertSourceOk),
    ( "source pipeline accepts interleaved mutual recursion",
      withSourceFixture "recursion/accepts-interleaved-mutual-recursion.jz" assertSourceOk
    ),
    ( "source pipeline rejects rebinding a recursive member",
      withSourceFixture
        "recursion/rejects-rebinding-recursive-member.jz"
        (`assertSourceSingleErrorContains` "duplicate value declaration")
    ),
    ("source pipeline rejects implicit recursion before checking intervening uses", withSourceFixture "recursion/rejects-implicit-recursion-before-intervening-use.jz" (`assertSourceErrorContains` "E2006")),
    ("source pipeline types recursive guards against prior rebinding", withSourceFixture "recursion/types-recursive-guards-against-prior-rebinding.jz" assertSourceOk),
    ("source pipeline rejects implicit recursion across dependencies", withSourceFixture "recursion/rejects-implicit-recursion-across-dependencies.jz" (`assertSourceErrorContains` "E2006")),
    ( "source pipeline accepts three-member mutual recursion",
      withSourceFixture "recursion/accepts-three-member-mutual-recursion.jz" assertSourceOk
    ),
    ( "source pipeline accepts interleaved recursive components",
      withSourceFixture "recursion/accepts-interleaved-recursive-components.jz" assertSourceOk
    ),
    ( "source pipeline accepts a non-recursive forward reference",
      withSourceFixture "recursion/accepts-non-recursive-forward-reference.jz" assertSourceOk
    ),
    ("source pipeline rejects retroactive rebinding recursion", withSourceFixture "recursion/rejects-retroactive-rebinding-recursion.jz" (`assertSourceErrorContains` "duplicate value declaration")),
    ( "source pipeline rejects a mutual initialization cycle",
      withSourceFixture "recursion/rejects-mutual-initialization-cycle.jz" (`assertSourceErrorContains` "initialization cycle")
    ),
    ("source pipeline instantiates recursive constrained signatures per use", withSourceFixture "recursion/instantiates-recursive-constrained-signature-per-use.jz" assertSourceOkWithoutPrelude),
    ("source pipeline reports signed recursive rhs type errors", withSourceFixture "recursion/reports-signed-recursive-rhs-type-error.jz" (`assertSourceSingleErrorContains` "E2006"))
  ]

testNonLambdaSelfReferences :: IO ()
testNonLambdaSelfReferences =
  mapM_
    (\rhs -> assertSourceOk ("f = " <> rhs <> "."))
    [ "if True then \\(x) -> f x else \\(x) -> x",
      "case 0 of { | 0 -> \\(x) -> f x. | _ -> \\(x) -> x. }",
      "{ \\(x) -> f x. }",
      "{ alias = \\(x) -> f x. alias. }"
    ]

testDirectLambdaSelfReferences :: IO ()
testDirectLambdaSelfReferences = do
  assertSourceOk "f = \\(x) -> if True then x else f x. a = f True. b = f 1."
  assertSourceOk "f = (\\(x) -> if True then x else f x)."
  assertSourceOk "f : Int -> Int. f = \\(x) -> if True then x else f x."
  assertSourceOk "f : Int -> Int. f = if True then \\(x) -> f x else \\(x) -> x."
  assertSourceOk "outer = \\(x) -> { f = if True then \\(y) -> f y else \\(y) -> y. f x. }."

testSelfRecursiveBinding :: IO ()
testSelfRecursiveBinding = assertSourceErrorContains selfRecursiveProgram "initialization cycle"

testMutualRecursionGroup :: IO ()
testMutualRecursionGroup = assertSourceErrorContains mutualRecursionProgram "initialization cycle"

testThreeNodeMutualRecursionGroup :: IO ()
testThreeNodeMutualRecursionGroup = assertSourceErrorContains threeNodeMutualRecursionProgram "initialization cycle"

testNonRecursiveForwardReference :: IO ()
testNonRecursiveForwardReference = assertSourceOk nonRecursiveForwardReferenceProgram

testImportedRecursivePeerProvenance :: IO ()
testImportedRecursivePeerProvenance = do
  result <-
    compileSource
      SourceIdentity.standaloneSourceFile
      noPreludeOptions
      """
       left = \\(x) -> right! x.
      right! = \\(x) -> left x.
      left 1.
      """
  assertSingleDiagnosticRelatedStart
    "recursive peer declaration"
    (qualifySourceSpan "<standalone>" (pointSpan 2 1))
    (compileErrors result)

testRebindingDoesNotCreateRetroactiveRecursion :: IO ()
testRebindingDoesNotCreateRetroactiveRecursion = do
  result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions retroactiveRebindingProgram
  assertSingleDiagnosticContains
    "error text"
    "duplicate value declaration"
    (compileErrors result)

testAnnotatedPolymorphicRecursion :: IO ()
testAnnotatedPolymorphicRecursion = do
  mapM_
    assertSourceOkWithoutPrelude
    [ "f : a -> Int. f = \\(x) -> if True then 1 else f [x]. f True.",
      "f : a -> Int. g : a -> Int. f = \\(x) -> g [x]. g = \\(x) -> if True then 1 else f [x]. f True."
    ]
  assertSourceSingleErrorContainsWithoutPrelude
    "f = \\(x) -> if True then 1 else f [x]."
    "while checking binding 'f'"

-- Both source orders must let the concrete kernel in g constrain f's literal.
testComponentLiteralDefaulting :: IO ()
testComponentLiteralDefaulting =
  mapM_
    assertSourceOkWithoutPrelude
    [ first <> second <> result,
      second <> first <> result
    ]
  where
    first = "f = \\(x) -> if True then 1 else g x. "
    second = "g = \\(x) -> __kernel_addInt8 (f x) 1. "
    result = "result : Int8. result = f True. result."
