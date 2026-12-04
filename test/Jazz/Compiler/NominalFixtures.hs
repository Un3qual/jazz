{-# LANGUAGE OverloadedStrings #-}

-- | Raw semantic fixtures and finite snapshots for recursive nominal declarations.
module Jazz.Compiler.NominalFixtures (nominalFixtures, nominalSnapshot) where

import Data.Bifoldable (bifoldMap)
import Data.Bifunctor (first)
import Data.List (mapAccumL)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Jazz.Compiler.Identity (BinderId (..), Declaration (..), NodeId (..), ResolvedReference (..))
import Jazz.Compiler.Modules.Identity (SourceUnitOwner (..), mkModulePath)
import Jazz.Compiler.Name (ResolvedName)
import Jazz.Compiler.SemanticDeclarations
import Jazz.Compiler.TypeRepresentation (SemanticType)

nominalFixtures ::
  [(ResolvedName, [SchemeBinder SchemeBinderId], [(ResolvedName, [SemanticType ResolvedName SchemeBinderId])])] ->
  Map ResolvedName NominalType
nominalFixtures declarations =
  Map.fromList [(nominalName nominal, nominal) | nominal <- linkNominalGroup Map.empty selected]
  where
    selected = snd (mapAccumL select 0 declarations)
    owner = StandaloneSourceUnit (mkModulePath ("NominalFixtures" :| []))
    select next (name, binders, members) =
      ( next + length members,
        ( name,
          binders,
          [ (Declaration (LexicalReference (BinderId (owner, NodeId index))) member, fields)
          | (index, (member, fields)) <- zip [next ..] members
          ]
        )
      )

-- Compare payloads as well as identities without following a cycle indefinitely.
nominalSnapshot ::
  [NominalType] ->
  Map ResolvedName ([SchemeBinder SchemeBinderId], [(ResolvedName, [SemanticType ResolvedName SchemeBinderId])])
nominalSnapshot = visit Map.empty
  where
    visit seen [] = seen
    visit seen (nominal : remaining)
      | Map.member (nominalName nominal) seen = visit seen remaining
      | otherwise =
          let constructors = nominalConstructors nominal
              fields = foldMap constructorFields constructors
              payload =
                ( nominalBinders nominal,
                  map constructorSnapshot constructors
                )
              dependencies = foldMap (bifoldMap pure (const [])) fields
           in visit (Map.insert (nominalName nominal) payload seen) (dependencies <> remaining)

constructorSnapshot :: ConstructorDefinition -> (ResolvedName, [SemanticType ResolvedName SchemeBinderId])
constructorSnapshot member =
  (constructorDefinitionName member, map (first nominalName) (constructorFields member))
