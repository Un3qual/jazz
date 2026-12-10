{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Phase-safe names used by canonical core.
module Jazz.Compiler.Name
  ( Identifier,
    QualifiedIdentifier,
    QualifiedName (..),
    nameKey,
    IdentifierLike (..),
    isIdentifierContinuationCharacter,
    isIdentifierStartCharacter,
    mkIdentifier,
    mkOperatorIdentifier,
    isOperatorIdentifier,
    GeneratedNameKind (..),
    Name (..),
    ResolvedUserName (..),
    ResolvedName,
    NameNamespace (..),
    ResolvedNameOrigin (..),
    sourceUnitOwnerOrigin,
    nameEffectMarker,
    renderName,
    renderResolvedNameIn,
    resolvedNameMemberText,
    resolvedNameIdentifier,
    resolvedAmbientName,
    resolveDeclarationOwner,
    resolvedImportedName,
    resolvedLocalName,
  )
where

import Control.DeepSeq (NFData)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Jazz.Compiler.EffectMarker (EffectMarker (..))
import Jazz.Compiler.Identifier
  ( Identifier,
    IdentifierLike (..),
    QualifiedIdentifier,
    QualifiedName (..),
    isIdentifierContinuationCharacter,
    isIdentifierStartCharacter,
    isOperatorIdentifier,
    mkIdentifier,
    mkOperatorIdentifier,
    nameKey,
  )
import Jazz.Compiler.Modules.Identity
  ( ModulePath,
    SourceUnitOwner (..),
    preludeModulePath,
    renderModulePath,
  )

data NameNamespace
  = ValueNamespace
  | ConstructorNamespace
  | TypeNamespace
  | CapabilityNamespace
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- | Provisional lexical names stay distinct from declarations with a fixed owner.
data ResolvedNameOrigin
  = CurrentModule
  | OwnedDeclaration SourceUnitOwner
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

sourceUnitOwnerOrigin :: SourceUnitOwner -> ResolvedNameOrigin
sourceUnitOwnerOrigin owner = case owner of
  StandaloneSourceUnit _ -> CurrentModule
  _ -> OwnedDeclaration owner

-- | Attach nominal ownership; diagnostic context determines local spelling.
resolveDeclarationOwner :: SourceUnitOwner -> ResolvedName -> ResolvedName
resolveDeclarationOwner owner name = case name of
  UserName (ResolvedUserName CurrentModule ConstructorNamespace identifier) ->
    UserName (ResolvedUserName (sourceUnitOwnerOrigin owner) ConstructorNamespace identifier)
  UserName (ResolvedUserName CurrentModule namespace identifier)
    | namespace == TypeNamespace || namespace == CapabilityNamespace ->
        UserName (ResolvedUserName (OwnedDeclaration owner) namespace identifier)
  _ -> name

-- | Identities introduced by elaboration, never authored names.
data GeneratedNameKind
  = OperatorSectionFunction Int
  | OperatorSectionLeft Int
  | OperatorSectionRight Int
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

data ResolvedUserName = ResolvedUserName ResolvedNameOrigin NameNamespace Identifier
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- | Selected names retain their namespace and defining owner.
data Name
  = UserName ResolvedUserName
  | BuiltinName Identifier
  | GeneratedName GeneratedNameKind
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

type ResolvedName = Name

renderUserName :: ResolvedUserName -> Text
renderUserName (ResolvedUserName origin _ member) = case origin of
  CurrentModule -> identifierText member
  OwnedDeclaration (NamedSourceUnit path) -> renderModulePath path <> "::" <> identifierText member
  OwnedDeclaration _ -> identifierText member

instance IdentifierLike Name where
  identifierText = renderName
  identifierEffectMarker = nameEffectMarker

resolvedLocalName :: NameNamespace -> Identifier -> ResolvedName
resolvedLocalName namespace = UserName . ResolvedUserName CurrentModule namespace

resolvedImportedName :: ModulePath -> NameNamespace -> Identifier -> ResolvedName
resolvedImportedName modulePath namespace =
  UserName . ResolvedUserName (OwnedDeclaration (NamedSourceUnit modulePath)) namespace

resolvedAmbientName :: NameNamespace -> Identifier -> ResolvedName
resolvedAmbientName namespace =
  UserName . ResolvedUserName (OwnedDeclaration (PreludeSourceUnit preludeModulePath)) namespace

renderName :: Name -> Text
renderName name =
  case name of
    UserName user -> renderUserName user
    BuiltinName identifier -> identifierText identifier
    GeneratedName generated -> "<generated:" <> Text.pack (show generated) <> ">"

-- | Render a declaration relative to the source unit reporting it. Canonical
-- names retain their defining owner across publication and imports.
renderResolvedNameIn :: SourceUnitOwner -> ResolvedName -> Text
renderResolvedNameIn owner name = case name of
  UserName (ResolvedUserName (OwnedDeclaration definingOwner) _ member)
    | owner == definingOwner -> identifierText member
  _ -> renderName name

-- | The stored member spelling used by semantic keys, without an owner's module
-- qualifier. A class method member can itself contain its class qualifier.
resolvedNameMemberText :: ResolvedName -> Text
resolvedNameMemberText = identifierText . resolvedNameIdentifier

resolvedNameIdentifier :: ResolvedName -> Identifier
resolvedNameIdentifier name = case name of
  UserName (ResolvedUserName _ _ member) -> member
  BuiltinName member -> member
  GeneratedName {} -> mkIdentifier (renderName name)

nameEffectMarker :: Name -> EffectMarker
nameEffectMarker name =
  case name of
    UserName (ResolvedUserName _ _ member) -> identifierEffectMarker member
    BuiltinName identifier -> identifierEffectMarker identifier
    GeneratedName _ -> Unmarked
