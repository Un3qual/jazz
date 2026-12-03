{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (evaluate)
import Control.Monad.Trans.Writer.Strict (WriterT (..))
import Data.Bifunctor (bimap)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Void (Void, absurd)
import Jazz.Compiler.Checking (checkResolvedModule)
import Jazz.Compiler.Checking.Result (checkDiagnostics)
import Jazz.Compiler.Diagnostics
  ( isErrorDiagnostic,
  )
import Jazz.Compiler.Diagnostics.Warnings
  ( defaultWarningSettings,
  )
import Jazz.Compiler.Identity (CapabilityId (..), ImplId (..), NodeId (..))
import Jazz.Compiler.Modules.Exports
  ( ExportTable,
    ModuleExport (ModuleExport),
    exportInventoryEntries,
    exportTable,
  )
import Jazz.Compiler.Modules.Identity (SourceUnitOwner (StandaloneSourceUnit), mkModulePath, standaloneModulePath, standaloneSourceFile)
import Jazz.Compiler.Modules.Interface (ModuleEntry (ModuleNominal), emptyCompileInputs, interfaceEnvironment, interfaceNames)
import Jazz.Compiler.Modules.Resolver (resolveStandaloneModule)
import Jazz.Compiler.Name
  ( NameNamespace (CapabilityNamespace, TypeNamespace, ValueNamespace),
    ResolvedName,
    mkIdentifier,
    resolveDeclarationOwner,
    resolvedImportedName,
    resolvedLocalName,
  )
import Jazz.Compiler.NominalFixtures (nominalFixtures)
import Jazz.Compiler.SemanticDeclarations
  ( ClassDefinition (..),
    ClassMethodType (ClassMethodScheme),
    DeclarationEnvironment (..),
    ImplementationTemplate (..),
    NominalType,
    SchemeBinder (..),
    ScopeCapabilityFacts (..),
    quantifiedScheme,
  )
import Jazz.Compiler.SourceSpan (pointSpan)
import Jazz.Compiler.SourceUnit (SourceInput (StandaloneInput), prepareSource)
import Jazz.Compiler.TypeInference.Capabilities (registerImplementation)
import Jazz.Compiler.TypeRepresentation
  ( Kind (..),
    SemanticType (..),
  )
import qualified Jazz.Compiler.TypeRepresentation as TypeRep
import qualified Jazz.Compiler.TypeRepresentation as TypeRepresentation
import Jazz.TestCore (inventoryFixture, publishClosedFixture)
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    runTestSuite,
  )

main :: IO ()
main = runTestSuite "Haskell typeclass contracts" tests

tests :: [NamedTest]
tests =
  [ ("scope capability facts preserve collision order", testScopeCapabilityFacts),
    ("inference accepts imported TypeName facts for source-origin constraints", testInferenceAcceptsImportedTypeNameFact),
    ("inference accepts imported TypeApplication facts for source-origin constraints", testInferenceAcceptsImportedTypeApplicationFact),
    ("signature types traverse constructor names and variables exactly once", testSignatureTypeBitraversal),
    ("semantic types obey bifunctor laws and traverse both identities exactly once", testSemanticTypeBitraversal),
    ("type leaf expansion preserves order without revisiting replacements", testTypeLeafExpansion),
    ("module export inventories union without duplicates", testModuleExportInventory)
  ]

testSignatureTypeBitraversal :: IO ()
testSignatureTypeBitraversal =
  assertEqual
    "constructor names and variables are transformed throughout a nested signature"
    ( TypeRepresentation.SemanticData
        "RESULT"
        [ TypeRepresentation.SemanticVariable 11,
          TypeRepresentation.SemanticList
            ( TypeRepresentation.SemanticFunction
                (TypeRepresentation.SemanticNamedConstructor "ITEM")
                ( TypeRepresentation.SemanticTuple
                    [ TypeRepresentation.SemanticVariable 12,
                      TypeRepresentation.SemanticData "MAYBE" [TypeRepresentation.SemanticVariable 13]
                    ]
                )
            )
        ]
    )
    (bimap Text.toUpper (+ 10) signature)
  where
    signature :: TypeRepresentation.SignatureType Text Int
    signature =
      TypeRepresentation.SemanticData
        "result"
        [ TypeRepresentation.SemanticVariable 1,
          TypeRepresentation.SemanticList
            ( TypeRepresentation.SemanticFunction
                (TypeRepresentation.SemanticNamedConstructor "item")
                ( TypeRepresentation.SemanticTuple
                    [ TypeRepresentation.SemanticVariable 2,
                      TypeRepresentation.SemanticData "maybe" [TypeRepresentation.SemanticVariable 3]
                    ]
                )
            )
        ]

testSemanticTypeBitraversal :: IO ()
testSemanticTypeBitraversal = do
  assertEqual "bimap identity" semanticType (bimap id id semanticType)
  assertEqual
    "bimap composition"
    (bimap (Text.reverse . Text.toUpper) ((* 2) . (+ 10)) semanticType)
    (bimap Text.reverse (* 2) (bimap Text.toUpper (+ 10) semanticType))
  assertEqual
    "type names and variables are transformed throughout a nested semantic type"
    ( TypeRepresentation.SemanticData
        "RESULT"
        [ TypeRepresentation.SemanticVariable 11,
          TypeRepresentation.SemanticFunction
            (TypeRepresentation.SemanticData "ITEM" [])
            ( TypeRepresentation.SemanticTuple
                [ TypeRepresentation.SemanticVariable 12,
                  TypeRepresentation.SemanticList
                    (TypeRepresentation.SemanticData "MAYBE" [TypeRepresentation.SemanticVariable 13])
                ]
            )
        ]
    )
    (bimap Text.toUpper (+ 10) semanticType)
  where
    semanticType :: TypeRepresentation.SemanticType Text Int
    semanticType =
      TypeRepresentation.SemanticData
        "result"
        [ TypeRepresentation.SemanticVariable 1,
          TypeRepresentation.SemanticFunction
            (TypeRepresentation.SemanticData "item" [])
            ( TypeRepresentation.SemanticTuple
                [ TypeRepresentation.SemanticVariable 2,
                  TypeRepresentation.SemanticList
                    (TypeRepresentation.SemanticData "maybe" [TypeRepresentation.SemanticVariable 3])
                ]
            )
        ]

testTypeLeafExpansion :: IO ()
testTypeLeafExpansion = do
  let input :: TypeRep.SemanticType Text Int
      input = SemanticFunction (SemanticNamedConstructor "input") (SemanticVariable 1)
      visitName "input" = WriterT (Right (SemanticVariable 99, ["name"]))
      visitName _ = WriterT (Left "inserted name was visited")
      visitVariable 1 = WriterT (Right (SemanticNamedConstructor "replacement", ["variable"]))
      visitVariable _ = WriterT (Left "inserted variable was visited")
      result :: Either Text (TypeRep.SemanticType Text Int, [Text])
      result = runWriterT (TypeRep.traverseTypeLeaves visitName visitVariable input)
  assertEqual
    "both leaf forms expand once, in source order"
    (Right (SemanticFunction (SemanticVariable 99) (SemanticNamedConstructor "replacement"), ["name", "variable"]))
    result

assertMonoidLaws :: (Eq value, Show value, Monoid value) => Text -> value -> value -> value -> IO ()
assertMonoidLaws label first second third = do
  assertEqual (label <> " left identity") first (mempty <> first)
  assertEqual (label <> " right identity") first (first <> mempty)
  assertEqual
    (label <> " associativity")
    ((first <> second) <> third)
    (first <> (second <> third))

testScopeCapabilityFacts :: IO ()
testScopeCapabilityFacts = do
  assertMonoidLaws "scope capability facts" first second third
  assertEqual
    "class facts remain left-biased"
    (Map.lookup comparable (scopeClassFacts first))
    (Map.lookup comparable (scopeClassFacts combined))
  assertEqual
    "method facts remain left-biased"
    (Just (method (TypeRepresentation.SemanticNumeric TypeRepresentation.NumericInt64)))
    (Map.lookup comparable (scopeClassFacts combined) >>= Map.lookup (snd compareMethod) . classMethods)
  assertEqual "distinct implementations are retained" 2 (Map.size (scopeImplementations combined))
  assertEqual
    "repeated implementation identities deduplicate with left bias"
    (scopeImplementations combined)
    (scopeImplementations (first <> second <> third))
  where
    comparable = CapabilityId (localCapabilityName "Comparable")
    compareMethod = (comparable, mkIdentifier "compare")
    method result = ClassMethodScheme 0 (quantifiedScheme [SchemeBinder 0 TypeKind Nothing] [] result) False
    combined = first <> second
    first =
      mempty
        { scopeClassFacts = Map.singleton comparable (ClassDefinition TypeRepresentation.TypeKind [] (Map.singleton (snd compareMethod) (method (TypeRepresentation.SemanticNumeric TypeRepresentation.NumericInt64)))),
          scopeImplementations =
            Map.singleton (fixtureImplId 0) (fixtureImplementation 0 comparable (TypeRepresentation.SemanticNumeric TypeRepresentation.NumericInt64))
        }
    second =
      mempty
        { scopeClassFacts = Map.singleton comparable (ClassDefinition (TypeRepresentation.FunctionKind TypeRepresentation.TypeKind TypeRepresentation.TypeKind) [] (Map.singleton (snd compareMethod) (method TypeRepresentation.SemanticBool))),
          scopeImplementations =
            Map.singleton (fixtureImplId 1) (fixtureImplementation 1 comparable TypeRepresentation.SemanticBool)
        }
    third =
      mempty
        { scopeClassFacts = Map.singleton comparable (ClassDefinition (TypeRepresentation.FunctionKind TypeRepresentation.TypeKind (TypeRepresentation.FunctionKind TypeRepresentation.TypeKind TypeRepresentation.TypeKind)) [] (Map.singleton (snd compareMethod) (method (TypeRepresentation.SemanticNumeric TypeRepresentation.NumericInt64)))),
          scopeImplementations =
            Map.singleton (fixtureImplId 1) (fixtureImplementation 1 comparable (TypeRepresentation.SemanticNumeric TypeRepresentation.NumericInt64))
        }

testInferenceAcceptsImportedTypeNameFact :: IO ()
testInferenceAcceptsImportedTypeNameFact =
  assertImportedConstraintFactAccepted
    "TypeName imported fact"
    (TypeRepresentation.SemanticData (importedNominal "Tagged") [])
    "Tagged"

testInferenceAcceptsImportedTypeApplicationFact :: IO ()
testInferenceAcceptsImportedTypeApplicationFact =
  assertImportedConstraintFactAccepted
    "TypeApplication imported fact"
    (TypeRepresentation.SemanticData (importedNominal "Box") [TypeRepresentation.SemanticData (importedNominal "Tagged") []])
    "Box(Tagged)"

assertImportedConstraintFactAccepted ::
  Text -> TypeRepresentation.SemanticType NominalType Void -> Text -> IO ()
assertImportedConstraintFactAccepted label importedTarget argument = do
  interface <-
    either (fail . show) pure $
      publishClosedFixture
        names
        (DeclarationEnvironment mempty types capabilities)
        mempty
  unit <-
    either (fail . show) pure $
      prepareSource
        (StandaloneInput standaloneSourceFile)
        ("checkedItem : @{Marked(" <> argument <> ")}: Int64. checkedItem = 1.")
  resolved <- either (fail . show) pure (resolveStandaloneModule (interfaceNames interface) unit)
  importedResult <-
    evaluate $
      checkResolvedModule
        (emptyCompileInputs defaultWarningSettings)
        False
        (interfaceEnvironment interface)
        resolved
  assertEqual (label <> " imported-origin errors") [] (filter isErrorDiagnostic (checkDiagnostics importedResult))
  where
    capability = resolveDeclarationOwner fixtureOwner (localCapabilityName "Marked")
    types = Map.fromList [(importedTypeName member, importedNominal member) | member <- ["Box", "Tagged"]]
    names =
      exportTable $
        Map.fromList
          ( [(ModuleExport TypeNamespace member, ModuleNominal (importedTypeName member)) | member <- ["Box", "Tagged"]]
              <> [(ModuleExport CapabilityNamespace "Marked", ModuleNominal capability)]
          )
    capabilities =
      registerImplementation (fixtureImplementation 0 (CapabilityId capability) importedTarget) $
        mempty
          { scopeClassFacts = Map.singleton (CapabilityId capability) (ClassDefinition TypeRepresentation.TypeKind [] Map.empty),
            scopeSuperclassRoutes = Map.singleton (CapabilityId capability) (Map.singleton (CapabilityId capability) [])
          }

fixtureOwner :: SourceUnitOwner
fixtureOwner = StandaloneSourceUnit standaloneModulePath

localCapabilityName :: Text -> ResolvedName
localCapabilityName = resolvedLocalName CapabilityNamespace . mkIdentifier

importedNominal :: Text -> NominalType
importedNominal member = importedNominals Map.! importedTypeName member
  where
    importedNominals =
      nominalFixtures
        [ (importedTypeName "Box", [SchemeBinder 0 TypeKind Nothing], []),
          (importedTypeName "Tagged", [], [])
        ]

importedTypeName :: Text -> ResolvedName
importedTypeName name =
  resolvedImportedName
    (mkModulePath (mkIdentifier "Lib" :| [mkIdentifier "Types"]))
    TypeNamespace
    (mkIdentifier name)

testModuleExportInventory :: IO ()
testModuleExportInventory = do
  assertMonoidLaws "module export inventory" first second third
  assertEqual
    "module export inventory union"
    ( Set.fromList
        [ ModuleExport ValueNamespace "answer",
          ModuleExport TypeNamespace "Answer"
        ]
    )
    (exportInventoryEntries (first <> second))
  where
    first = inventoryFixture [ModuleExport ValueNamespace "answer"]
    second =
      inventoryFixture
        [ ModuleExport ValueNamespace "answer",
          ModuleExport TypeNamespace "Answer"
        ]
    third :: ExportTable ()
    third = inventoryFixture [ModuleExport ValueNamespace "other"]

fixtureImplId :: Int -> ImplId
fixtureImplId index = ImplId (StandaloneSourceUnit standaloneModulePath, NodeId index)

fixtureImplementation :: Int -> CapabilityId -> TypeRepresentation.SemanticType NominalType Void -> ImplementationTemplate
fixtureImplementation index capability target =
  ImplementationTemplate
    identity
    (pointSpan 1 1)
    capability
    (quantifiedScheme [] [] (fmap absurd target))
    (Just [])
  where
    identity = fixtureImplId index
