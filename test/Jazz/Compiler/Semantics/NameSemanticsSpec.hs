{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

module Main (main) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jazz.Compiler.AST
  ( Block (..),
    ClassMethodSignature (..),
    DataConstructor (..),
    Expr (..),
    MatchRow (..),
    NominalDeclaration (..),
    ParsedSource (..),
    Pattern (..),
    QualifiedName (..),
    ResolvedBinding (..),
    Statement (..),
    WorkSite (..),
  )
import Jazz.Compiler.BuiltinCatalog (renderNumericTypeName)
import Jazz.Compiler.Diagnostics (Diagnostic, diagnosticCode)
import Jazz.Compiler.Diagnostics.Catalog (diagnosticCodeText)
import Jazz.Compiler.Driver
  ( compileErrors,
    compileSource,
    runCompileErrors,
    runOutput,
    runRuntimeErrors,
    runSource,
  )
import Jazz.Compiler.EffectMarker (EffectMarker (..))
import Jazz.Compiler.Identity (BinderId (..), CapabilityId (..), Declaration (..), ResolvedBinder (..), ResolvedReference (..), SelectedOccurrence (..), binderIdentity, qualifiedMethodKey, renderCapabilityMethodKeyIn, selectedReference)
import Jazz.Compiler.Modules.Identity (SourceUnitOwner (..), mkModulePath)
import qualified Jazz.Compiler.Modules.Identity as SourceIdentity
import Jazz.Compiler.Modules.Resolved
  ( ResolvedModule,
    resolvedModuleDeclarations,
    resolvedModuleNamesContext,
    resolvedModuleRoot,
    resolvedModuleScope,
  )
import Jazz.Compiler.Modules.Resolver (resolveUnit)
import Jazz.Compiler.Modules.Resolver.Imports (emptyImportScope)
import Jazz.Compiler.Modules.Resolver.NameScope (patternConstructors)
import Jazz.Compiler.Modules.Resolver.Names (ResolutionContext (..))
import Jazz.Compiler.Name
  ( GeneratedNameKind (..),
    Name (..),
    NameNamespace (..),
    ResolvedName,
    ResolvedNameOrigin (..),
    ResolvedUserName (..),
    identifierText,
    mkIdentifier,
    nameEffectMarker,
    renderName,
    renderResolvedNameIn,
    resolveDeclarationOwner,
    resolvedAmbientName,
    resolvedImportedName,
    resolvedLocalName,
    resolvedNameMemberText,
  )
import Jazz.Compiler.Parser (parseSourceUnit)
import Jazz.Compiler.Runtime.Host (disabledRuntimeHost)
import Jazz.Compiler.SourceSpan (pointSpan)
import Jazz.Compiler.SourceUnit (SourceUnit (..))
import Jazz.TestCore (SourceEntry (..), sourceEntries)
import Jazz.TestHarness (NamedTest, assertEqual, assertRight, noPreludeOptions, runTestSuite)

main :: IO ()
main = runTestSuite "NameSemantics" tests

tests :: [NamedTest]
tests =
  [ ("source and resolved names render from distinct payloads", testSourceAndResolvedNamesRender),
    ("every name origin renders its stable spelling", testEveryNameOriginRenders),
    ("declaration views preserve source identity", testDeclarationViews),
    ("generated names do not acquire user markers", testGeneratedNamesDoNotAcquireUserMarkers),
    ("kernel builtin spelling does not specialize a shadowing callable", testKernelBuiltinShadowing),
    ("references select source-owned declarations across forward uses and nested shadowing", testDeclarationTargets),
    ("ordinary and qualified method uses preserve declaration identity and shadowing", testMethodDeclarationTargets),
    ("pattern constructor views survive nested value shadowing", testPatternConstructorViews),
    ("builtin names are reserved uniformly at declaration boundaries", testReservedBuiltinNames)
  ]

testSourceAndResolvedNamesRender :: IO ()
testSourceAndResolvedNamesRender = do
  let modulePath = mkModulePath (mkIdentifier "Lib" :| [])
      source = QualifiedName (mkIdentifier "answer") (pointSpan 1 1) [(mkIdentifier "Lib", pointSpan 1 1)]
      imported = resolvedImportedName modulePath ValueNamespace (mkIdentifier "answer")
  assertEqual "rendered source" "Lib::answer" (identifierText source)
  assertEqual "rendered imported" "Lib::answer" (renderName imported)
  assertEqual
    "imported origin retains nominal path"
    (UserName (ResolvedUserName (OwnedDeclaration (NamedSourceUnit modulePath)) ValueNamespace (mkIdentifier "answer")))
    imported

testEveryNameOriginRenders :: IO ()
testEveryNameOriginRenders = do
  let modulePath = mkModulePath (mkIdentifier "Lib" :| [])
      unqualified = QualifiedName (mkIdentifier "answer") (pointSpan 1 1) []
      qualified = QualifiedName (mkIdentifier "answer") (pointSpan 1 1) [(mkIdentifier "Lib", pointSpan 1 1)]
      local = resolvedLocalName ValueNamespace (mkIdentifier "answer")
      imported = resolvedImportedName modulePath ValueNamespace (mkIdentifier "answer")
      ambient = resolvedAmbientName ValueNamespace (mkIdentifier "answer")
      builtin = BuiltinName (mkIdentifier "print") :: ResolvedName
      generated = GeneratedName (OperatorSectionFunction 3) :: ResolvedName
  assertEqual "unqualified source" "answer" (identifierText unqualified)
  assertEqual "qualified source" "Lib::answer" (identifierText qualified)
  assertEqual "local resolved" "answer" (renderName local)
  assertEqual "imported resolved" "Lib::answer" (renderName imported)
  assertEqual "ambient resolved" "answer" (renderName ambient)
  assertEqual "builtin" "print" (renderName builtin)
  assertEqual "generated" "<generated:OperatorSectionFunction 3>" (renderName generated)

testDeclarationViews :: IO ()
testDeclarationViews = do
  let path = mkModulePath (mkIdentifier "Shared" :| [])
      declaration owner = resolveDeclarationOwner owner (resolvedLocalName TypeNamespace (mkIdentifier "Box"))
      local = declaration (NamedSourceUnit path)
      imported = resolvedImportedName path TypeNamespace (mkIdentifier "Box")
  assertEqual "canonical spelling" "Shared::Box" (renderName local)
  assertEqual "declaration-local diagnostic spelling" "Box" (renderResolvedNameIn (NamedSourceUnit path) local)
  assertEqual "import view has the same local spelling" "Box" (renderResolvedNameIn (NamedSourceUnit path) imported)
  assertEqual "external diagnostic spelling" "Shared::Box" (renderResolvedNameIn (StandaloneSourceUnit path) imported)
  assertEqual "semantic member spelling" "Box" (resolvedNameMemberText local)
  let capability = resolveDeclarationOwner (NamedSourceUnit path) (resolvedLocalName CapabilityNamespace (mkIdentifier "Convert"))
      method = qualifiedMethodKey capability (resolvedLocalName ValueNamespace (mkIdentifier "convert"))
  assertEqual "method key retains class identity and member" (CapabilityId capability, mkIdentifier "convert") method
  assertEqual "method canonical display retains its module qualifier" "Shared::Convert::convert" (renderCapabilityMethodKeyIn (StandaloneSourceUnit path) method)
  assertEqual "import view retains nominal identity" local imported
  assertEqual "ordered keys agree with nominal equality" (Just True) (Map.lookup imported (Map.singleton local True))
  assertEqual
    "same path in distinct source units remains distinct"
    3
    (Set.size (Set.fromList (map declaration [NamedSourceUnit path, StandaloneSourceUnit path, PreludeSourceUnit path])))

testGeneratedNamesDoNotAcquireUserMarkers :: IO ()
testGeneratedNamesDoNotAcquireUserMarkers = do
  let generated = GeneratedName (OperatorSectionFunction 0) :: ResolvedName
  assertEqual "generated constructor" (GeneratedName (OperatorSectionFunction 0)) generated
  assertEqual "generated name is unmarked" True (nameEffectMarker generated == Unmarked)

testKernelBuiltinShadowing :: IO ()
testKernelBuiltinShadowing = mapM_ check ["f", "__kernel_listPrependRaw"]
  where
    check name = do
      let source = "invoke = \\(" <> name <> ") -> " <> name <> " 1 [True]. __kernel_addInt64 (invoke (\\(n, xs) -> n)) 1."
      result <- runSource SourceIdentity.standaloneSourceFile noPreludeOptions disabledRuntimeHost source
      assertEqual "shadowed callable compile errors" [] (runCompileErrors result)
      assertEqual "shadowed callable runtime errors" [] (runRuntimeErrors result)
      assertEqual "shadowed callable arithmetic result" (Just "2") (runOutput result)

testDeclarationTargets :: IO ()
testDeclarationTargets =
  assertRight "lower forward references and shadowing" (parseSourceUnit Nothing source) $ \lowered ->
    mapM_ (check lowered) [StandaloneSourceUnit path, NamedSourceUnit path, PreludeSourceUnit path]
  where
    source = "x = 1. { saved = x. x = 2. f = \\(x) -> x. saved. }. x."
    path = mkModulePath (mkIdentifier "SamePath" :| [])
    check lowered owner =
      let resolved = either (error . show) id (resolveWith (context owner) lowered)
       in case sourceEntries (resolvedModuleScope resolved) of
            [ SourceBinding (ResolvedBinding outerNode outer _ _),
              SourceExpression (EBlock _ (ResolvedBlock (sourceEntries -> statements))),
              SourceExpression (EVar _ finalUse)
              ] ->
                case statements of
                  [ SourceBinding (ResolvedBinding _ _ _ (EVar _ forwardUse)),
                    SourceBinding (ResolvedBinding innerNode inner _ _),
                    SourceBinding
                      ( ResolvedBinding
                          _
                          _
                          _
                          ( EFunction
                              _
                              _
                              (MatchRow _ (PVariable _ parameter :| []) _ (EVar _ parameterUse) :| [])
                            )
                        ),
                    SourceExpression _
                    ] -> do
                      let outerBinder = BinderId (owner, workIdentity outerNode)
                          innerBinder = BinderId (owner, workIdentity innerNode)
                          parameterBinder@(BinderId (parameterOwner, _)) = binderIdentity parameter
                      assertEqual
                        "declaration carries its source owner"
                        (Just outerBinder)
                        (Just (binderIdentity outer))
                      assertEqual
                        "inner binding shadows outer declaration"
                        (Just (LexicalReference outerBinder))
                        (binderShadowedReference inner)
                      assertEqual
                        "lambda shadows the inner declaration"
                        (Just (LexicalReference innerBinder))
                        (binderShadowedReference parameter)
                      assertEqual
                        "forward use selects inner declaration"
                        (Just (LexicalReference innerBinder))
                        (Just (selectedReference forwardUse))
                      assertEqual
                        "outer use retains outer declaration"
                        (Just (LexicalReference outerBinder))
                        (Just (selectedReference finalUse))
                      assertEqual
                        "lambda parameter has its own identity"
                        True
                        (parameterBinder `notElem` [outerBinder, innerBinder])
                      assertEqual "lambda parameter has the source owner" owner parameterOwner
                      assertEqual
                        "lambda use selects parameter"
                        (Just (LexicalReference parameterBinder))
                        (Just (selectedReference parameterUse))
                  _ ->
                    fail $
                      "unexpected nested core: "
                        <> show (resolvedModuleRoot resolved, resolvedModuleScope resolved)
            _ -> fail ("unexpected scope core: " <> show (resolvedModuleRoot resolved, resolvedModuleScope resolved))
    context owner = ResolutionContext owner mempty emptyImportScope

testMethodDeclarationTargets :: IO ()
testMethodDeclarationTargets =
  assertRight "lower class method shadowing" (parseSourceUnit Nothing source) $ \lowered ->
    mapM_ (check lowered) [StandaloneSourceUnit path, NamedSourceUnit path, PreludeSourceUnit path]
  where
    source =
      "class C(a) { method : a -> a. }. method. C::method. "
        <> "{ method = \\(x) -> x. method. C::method. }."
    path = mkModulePath (mkIdentifier "SamePath" :| [])
    check lowered owner =
      assertRight "resolve class method shadowing" (resolveWith (context owner) lowered) $ \resolved ->
        case (resolvedModuleDeclarations resolved, sourceEntries (resolvedModuleScope resolved)) of
          ( [(_, NominalClass capability _ [ClassMethodSignature {}] _ _)],
            [ SourceExpression (EVar _ ordinaryUse),
              SourceExpression (EVar _ qualifiedUse),
              SourceExpression (EBlock _ (ResolvedBlock (sourceEntries -> statements)))
              ]
            ) -> do
              let reference = Just (CapabilityMethodReference (CapabilityId capability) (mkIdentifier "method"))
              assertEqual "ordinary method reference" reference (Just (selectedReference ordinaryUse))
              assertEqual "qualified method reference" reference (Just (selectedReference qualifiedUse))
              assertEqual
                "method declarations share the selected handle"
                (selectedDeclaration ordinaryUse)
                (selectedDeclaration qualifiedUse)
              case statements of
                [ SourceBinding (ResolvedBinding innerNode inner _ _),
                  SourceExpression (EVar _ innerUse),
                  SourceExpression (EVar _ innerQualifiedUse)
                  ] -> do
                    let binder = Just (LexicalReference (BinderId (owner, workIdentity innerNode)))
                    assertEqual "inner callable shadows the method" reference (binderShadowedReference inner)
                    assertEqual
                      "inner ordinary reference selects the callable"
                      binder
                      (Just (selectedReference innerUse))
                    assertEqual
                      "inner qualified reference retains the method"
                      reference
                      (Just (selectedReference innerQualifiedUse))
                _ ->
                  fail ("unexpected method scope: " <> show (resolvedModuleRoot resolved, resolvedModuleScope resolved))
          _ ->
            fail ("unexpected method declarations: " <> show (resolvedModuleRoot resolved, resolvedModuleScope resolved))
    context owner =
      ResolutionContext
        owner
        mempty
        emptyImportScope

testPatternConstructorViews :: IO ()
testPatternConstructorViews =
  assertRight "lower constructor visibility scopes" (parseSourceUnit Nothing source) $ \lowered ->
    case parsedSourceBody lowered of
      [ SLet
          bindingNode
          bindingName
          signature
          (EFunction function slots (row@MatchRow {rowPatterns = PVariable parameter _ :| []} :| [])),
        block,
        SExpr
          statement
          (ECase node value (MatchRow arm (PAs alias _ nested :| []) guard body :| [])),
        declared,
        final
        ] ->
          -- Value binders can shadow constructor expressions while constructor
          -- patterns retain their own namespace.
          let shadow = mkIdentifier "A"
              shadowed = row {rowPatterns = PVariable parameter shadow :| []}
              binding = SLet bindingNode bindingName signature (EFunction function slots (shadowed :| []))
              armMatching = ECase node value (MatchRow arm (PAs alias shadow nested :| []) guard body :| [])
              scoped = lowered {parsedSourceBody = [binding, block, SExpr statement armMatching, declared, final]}
           in mapM_ (check scoped) [StandaloneSourceUnit path, NamedSourceUnit path, PreludeSourceUnit path]
      _ -> fail ("unexpected lowered visibility scopes: " <> show lowered)
  where
    matching = "case A of { | (A) -> 1. }"
    source =
      "f = \\(a) -> "
        <> matching
        <> ". { A = 1. "
        <> matching
        <> ". }. "
        <> "case A of { | (x@A) if ("
        <> matching
        <> ") -> "
        <> matching
        <> ". }. "
        <> "data Choice = A | B. "
        <> matching
        <> "."
    path = mkModulePath (mkIdentifier "SamePath" :| [])
    check lowered owner =
      let context = ResolutionContext owner mempty emptyImportScope
       in assertRight "resolve constructor visibility scopes" (resolveWith context lowered) $ \resolved ->
            case (resolvedModuleDeclarations resolved, sourceEntries (resolvedModuleScope resolved)) of
              ( [(_, NominalData _ _ [DataConstructor _ (first, _), DataConstructor _ (second, _)])],
                [ SourceBinding (ResolvedBinding _ _ _ (EFunction _ _ (MatchRow _ _ _ lambdaView :| []))),
                  SourceExpression
                    (EBlock _ (ResolvedBlock (sourceEntries -> [SourceBinding {}, SourceExpression blockView]))),
                  SourceExpression
                    (ECase _ _ (MatchRow _ (selectedPattern :| []) (Just guardView) bodyView :| [])),
                  SourceExpression finalView
                  ]
                ) -> do
                  let reference = declarationReference
                      both = Set.fromList [reference first, reference second]
                      selected (ECase _ _ (MatchRow _ (PConstructor _ constructor [] :| []) _ _ :| [])) =
                        Just (reference constructor)
                      selected _ = Nothing
                  assertEqual
                    "coverage sees both constructors in the unit"
                    both
                    (patternConstructors (resolvedModuleNamesContext resolved))
                  assertEqual
                    "constructor namespace is stable throughout the unit"
                    (replicate 5 (Just (reference first)))
                    (map selected [lambdaView, blockView, guardView, bodyView, finalView])
                  case selectedPattern of
                    PAs _ _ (PConstructor _ occurrence []) ->
                      assertEqual
                        "the arm resolves the constructor beside a same-spelled binder"
                        (Just (reference first))
                        (Just (declarationReference occurrence))
                    _ -> fail ("unexpected selected arm pattern: " <> show selectedPattern)
              _ ->
                fail $
                  "unexpected resolved visibility scopes: "
                    <> show (resolvedModuleRoot resolved, resolvedModuleScope resolved)

testReservedBuiltinNames :: IO ()
testReservedBuiltinNames =
  mapM_
    check
    [ source
    | name <- ["True", "False", "Int", "Float", "Bool", "Char", "Text", "List"] <> map renderNumericTypeName [minBound .. maxBound],
      source <-
        [ name <> " = 1.",
          "{ " <> name <> " = 1. 2. }.",
          "data " <> name <> " = Box.",
          "data Box = " <> name <> ".",
          "class " <> name <> "(a) { method : a -> Bool. }.",
          "class C(a) { " <> name <> " : a -> Bool. }."
        ]
    ]
  where
    check source = do
      result <- compileSource SourceIdentity.standaloneSourceFile noPreludeOptions source
      assertEqual
        ("reserved declaration " <> source)
        ["E1011"]
        (map (diagnosticCodeText . diagnosticCode) (compileErrors result))

-- Owner-sensitive fixtures retain unqualified authored positions and their chosen
-- declaration owner while using the same prepared source-unit resolver.
resolveWith :: ResolutionContext -> ParsedSource -> Either Diagnostic ResolvedModule
resolveWith context parsed = do
  let unit =
        SourceUnit
          (SourceIdentity.moduleIdentity (resolutionSourceOwnerPath context) SourceIdentity.standaloneSourceFile)
          (parsedSourceHeader parsed)
          (parsedSourceSpan parsed)
          (parsedSourceImports parsed)
          (parsedSourceBody parsed)
  resolveUnit context unit
  where
    resolutionSourceOwnerPath = SourceIdentity.sourceUnitOwnerPath . resolutionSourceOwner
