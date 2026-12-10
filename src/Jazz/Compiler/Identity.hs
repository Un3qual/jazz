{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Declaration and reference identities shared from resolution onwards.
module Jazz.Compiler.Identity
  ( NodeId (..),
    BinderId (..),
    CapabilityId (..),
    CapabilityMethodKey,
    qualifiedMethodKey,
    renderCapabilityIdIn,
    renderCapabilityMethodKeyIn,
    ImplId (..),
    ResolvedReference (..),
    DeclarationKind (..),
    DeclarationSite (..),
    ResolvedWarning (..),
    Declaration (..),
    SelectedOccurrence (..),
    selectedName,
    selectedReference,
    ResolvedBinder (..),
    binderIdentity,
    declarationBinder,
  )
where

import Control.DeepSeq (NFData (..))
import Data.Text (Text)
import GHC.Generics (Generic)
import Jazz.Compiler.BuiltinCatalog (BuiltinSymbol)
import Jazz.Compiler.Diagnostics (Diagnostic)
import Jazz.Compiler.Invariant (invariantFailure)
import Jazz.Compiler.Modules.Identity (SourceUnitOwner)
import Jazz.Compiler.Name (Identifier, ResolvedName, identifierText, renderResolvedNameIn, resolvedNameIdentifier)
import Jazz.Compiler.SourceSpan (SourceSpan)

newtype NodeId = NodeId Int
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

newtype BinderId = BinderId (SourceUnitOwner, NodeId)
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

newtype CapabilityId = CapabilityId {capabilityResolvedName :: ResolvedName}
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

type CapabilityMethodKey = (CapabilityId, Identifier)

renderCapabilityIdIn :: SourceUnitOwner -> CapabilityId -> Text
renderCapabilityIdIn owner = renderResolvedNameIn owner . capabilityResolvedName

renderCapabilityMethodKeyIn :: SourceUnitOwner -> CapabilityMethodKey -> Text
renderCapabilityMethodKeyIn owner (capability, method) =
  renderCapabilityIdIn owner capability <> "::" <> identifierText method

newtype ImplId = ImplId (SourceUnitOwner, NodeId)
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

data ResolvedReference
  = LexicalReference BinderId
  | BuiltinReference BuiltinSymbol
  | CapabilityMethodReference CapabilityId Identifier
  | ImplementationDictionaryReference ImplId
  | EvidenceParameterReference BinderId Int
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- | Small source-owned declaration provenance. These records deliberately keep
-- no syntax subtree, visibility environment, or diagnostic policy.
data DeclarationKind
  = ValueDeclaration
  | ConstructorDeclaration
  | ClassMethodDeclaration
  | ClassDeclaration
  | ParameterDeclaration
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

data DeclarationSite = DeclarationSite
  { declarationScope :: !NodeId,
    declarationKind :: !DeclarationKind,
    declarationSpan :: !SourceSpan
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

-- Warning eligibility finishes after external export/Prelude roots are known.
data ResolvedWarning
  = ShadowingWarning DeclarationSite Diagnostic
  | UnusedWarning NodeId BinderId Diagnostic
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

-- Shared canonical identity and spelling; source views keep their own provenance.
data Declaration = Declaration
  { declarationReference :: ResolvedReference,
    declarationName :: ResolvedName
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

data SelectedOccurrence = SelectedOccurrence
  { selectedDeclaration :: Declaration,
    selectedDeclarationSite :: Maybe DeclarationSite,
    selectedOperatorSpelling :: Maybe Text
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

selectedName :: SelectedOccurrence -> ResolvedName
selectedName = declarationName . selectedDeclaration

selectedReference :: SelectedOccurrence -> ResolvedReference
selectedReference = declarationReference . selectedDeclaration

-- Actual binders carry their identity and the outer binding they shadow.
data ResolvedBinder = ResolvedBinder
  { binderDeclaration :: Declaration,
    binderShadowedReference :: Maybe ResolvedReference
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

binderIdentity :: ResolvedBinder -> BinderId
binderIdentity = declarationBinder . binderDeclaration

declarationBinder :: Declaration -> BinderId
declarationBinder declaration = case declarationReference declaration of
  LexicalReference identity -> identity
  _ -> invariantFailure "non-lexical declaration used as a binder"

qualifiedMethodKey :: ResolvedName -> ResolvedName -> CapabilityMethodKey
qualifiedMethodKey capabilityName methodName =
  (CapabilityId capabilityName, resolvedNameIdentifier methodName)
