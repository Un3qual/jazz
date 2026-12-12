{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Shared source syntax before and after normalizing name resolution.
module Jazz.Compiler.AST
  ( FrontendPhase (..),
    WorkSite (..),
    NodeId (..),
    SurfaceName,
    QualifiedName (..),
    nameKey,
    VariableAt,
    ConstructorAt,
    BinderAt,
    NominalNameAt,
    FunctionSlotsAt,
    SourceType,
    SourceSignature,
    SourceParameterConstraint,
    SurfaceFixity (..),
    ParsedSource (..),
    SourceHeader (..),
    DeclaredImportExposure (..),
    ModuleImport (..),
    importAlias,
    MatchRow (..),
    Pattern (..),
    Expr (..),
    DataConstructor (..),
    ClassMethodSignature (..),
    Method (..),
    Statement (..),
    Block (..),
    NominalDeclaration (..),
    ResolvedNominal,
    ResolvedBinding (..),
    resolvedBindingName,
    ResolvedScope (..),
    BindingGroup (..),
    ScopeAction (..),
    Literal (..),
    FrontendConstraints,
    expressionNode,
    exprNodeL,
    patternNode,
    patternNodeL,
    statementNode,
    statementNodeL,
  )
where

import Control.DeepSeq (NFData (..))
import Data.Functor.Const (Const (..))
import Data.IntSet (IntSet)
import Data.Kind (Constraint, Type)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import GHC.Generics (Generic)
import Jazz.Compiler.Identifier (Identifier, QualifiedName (..), nameKey)
import Jazz.Compiler.Identity
  ( BinderId,
    Declaration (..),
    NodeId (..),
    ResolvedBinder (..),
    ResolvedWarning,
    SelectedOccurrence,
  )
import Jazz.Compiler.Literal (Literal (..), PatternLiteral)
import Jazz.Compiler.Modules.Exports (LocatedModuleExportName, ModuleExportSelector)
import Jazz.Compiler.Modules.Identity (ModulePath, ModuleQualifier)
import Jazz.Compiler.Name (ResolvedName)
import Jazz.Compiler.Operator (Associativity)
import Jazz.Compiler.SourceSpan (SourceSpan)
import qualified Jazz.Compiler.TypeRepresentation as TypeRepresentation

data FrontendPhase = Parsed | Resolved

-- Source order/identity belongs to work entries, not ordinary syntax.
data WorkSite = WorkSite
  { workIdentity :: !NodeId,
    workLocation :: !SourceSpan
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

type SurfaceName = QualifiedName SourceSpan

type family At (phase :: FrontendPhase) parsed resolved where
  At 'Parsed parsed resolved = parsed
  At 'Resolved parsed resolved = resolved

type VariableAt phase = At phase SurfaceName SelectedOccurrence

type ConstructorAt phase = At phase SurfaceName Declaration

type BinderAt phase = At phase Identifier ResolvedBinder

type NominalNameAt phase = At phase Identifier ResolvedName

type DataParameterAt phase = At phase SurfaceName Identifier

type FunctionSlotsAt phase = At phase () (NonEmpty BinderId)

type SourceType = TypeRepresentation.SignatureType SurfaceName Identifier

type SourceSignature = TypeRepresentation.SignaturePayload SurfaceName Identifier

type SourceParameterConstraint = TypeRepresentation.Constraint SurfaceName Identifier

data SurfaceFixity
  = SurfaceTier (Integer, SourceSpan) (Maybe Associativity)
  | SurfacePrecedence (Integer, SourceSpan) (Maybe Associativity)
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

-- Files own module metadata; expressions own only lexical blocks.
data ParsedSource = ParsedSource
  { parsedSourceSpan :: SourceSpan,
    parsedSourceHeader :: Maybe SourceHeader,
    parsedSourceImports :: [ModuleImport],
    parsedSourceBody :: [Statement]
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

data SourceHeader = SourceHeader
  { sourceHeaderSpan :: SourceSpan,
    sourceHeaderPath :: ModulePath,
    sourceHeaderExports :: Maybe [ModuleExportSelector]
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

data DeclaredImportExposure
  = DeclaredImportAll (Maybe ModuleQualifier)
  | DeclaredImportOnly (NonEmpty LocatedModuleExportName)
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

data ModuleImport = ModuleImport
  { importedModule :: ModulePath,
    moduleImportSpan :: SourceSpan,
    importExposure :: DeclaredImportExposure
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

importAlias :: ModuleImport -> Maybe ModuleQualifier
importAlias declaration = case importExposure declaration of
  DeclaredImportAll alias -> alias
  DeclaredImportOnly _ -> Nothing

data MatchRow phase = MatchRow
  { rowNode :: SourceSpan,
    rowPatterns :: NonEmpty (Pattern phase),
    rowGuard :: Maybe (Expr phase),
    rowBody :: Expr phase
  }
  deriving stock (Generic)

type role MatchRow nominal

data Pattern phase
  = PWildcard SourceSpan
  | PVariable SourceSpan (BinderAt phase)
  | PLiteral SourceSpan PatternLiteral
  | PConstructor SourceSpan (ConstructorAt phase) [Pattern phase]
  | PList SourceSpan [Pattern phase]
  | PConsList SourceSpan (Pattern phase) (Pattern phase)
  | PTuple SourceSpan [Pattern phase]
  | PAs SourceSpan (BinderAt phase) (Pattern phase)
  | POr SourceSpan [Pattern phase]

type role Pattern nominal

data Expr phase
  = ELit SourceSpan Literal
  | EVar SourceSpan (VariableAt phase)
  | EFunction SourceSpan (FunctionSlotsAt phase) (NonEmpty (MatchRow phase))
  | EList SourceSpan [Expr phase]
  | ETuple SourceSpan [Expr phase]
  | EApply SourceSpan (Expr phase) (Expr phase)
  | ETypeApplication SourceSpan (Expr phase) SourceSpan SourceType
  | EIf SourceSpan (Expr phase) (Expr phase) (Expr phase)
  | ECase SourceSpan (Expr phase) (NonEmpty (MatchRow phase))
  | EBlock SourceSpan (Block phase)
  | EGrouped SourceSpan (Expr phase)
  | EOperatorValue SourceSpan SurfaceName
  | EChain SourceSpan (Expr phase) (NonEmpty (SurfaceName, Expr phase))
  | ESectionLeft SourceSpan (Expr phase) SurfaceName
  | ESectionRight SourceSpan SurfaceName (Expr phase)
  deriving stock (Generic)

type role Expr nominal

data DataConstructor phase
  = DataConstructor
      SourceSpan
      (ConstructorAt phase, [SourceType])
  deriving stock (Generic)

type role DataConstructor nominal

data ClassMethodSignature phase
  = ClassMethodSignature
      SourceSpan
      (NominalNameAt phase)
      SourceSignature
  deriving stock (Generic)

type role ClassMethodSignature nominal

data Method phase = Method SourceSpan (BinderAt phase) (Expr phase)
  deriving stock (Generic)

type role Method nominal

-- Parsed statements become module declarations and explicit lexical scope products.
data Statement
  = SLet SourceSpan Identifier (Expr 'Parsed)
  | SNominal SourceSpan (NominalDeclaration 'Parsed)
  | SExpr SourceSpan (Expr 'Parsed)
  | SSignature SourceSpan Identifier SourceSignature
  | SOperator SourceSpan SurfaceName SurfaceFixity
  deriving stock (Eq, Show)

-- Explicit forcing for statements and patterns avoids allocating generic
-- wrappers for every node when closing a parsed module.
instance NFData Statement where
  rnf node = case node of
    SLet at name expr -> rnf at `seq` rnf name `seq` rnf expr
    SNominal at decl -> rnf at `seq` rnf decl
    SExpr at expr -> rnf at `seq` rnf expr
    SSignature at name sig -> rnf at `seq` rnf name `seq` rnf sig
    SOperator at op fixity -> rnf at `seq` rnf op `seq` rnf fixity

data NominalDeclaration phase
  = NominalData (NominalNameAt phase) [DataParameterAt phase] [DataConstructor phase]
  | NominalClass
      (NominalNameAt phase)
      Identifier
      [ClassMethodSignature phase]
      [SourceParameterConstraint]
      [Method phase]
  | NominalImplementation
      SurfaceName
      (SourceType, [SourceParameterConstraint])
      [Method phase]
  deriving stock (Generic)

type role NominalDeclaration nominal

data Block phase where
  ParsedBlock :: [Statement] -> Block 'Parsed
  ResolvedBlock :: ResolvedScope -> Block 'Resolved

deriving stock instance Eq (Block phase)

deriving stock instance Show (Block phase)

instance NFData (Block phase) where
  rnf (ParsedBlock statements) = rnf statements
  rnf (ResolvedBlock scope) = rnf scope

data ResolvedBinding = ResolvedBinding
  { resolvedBindingSite :: WorkSite,
    resolvedBindingBinder :: ResolvedBinder,
    resolvedBindingSignature :: Maybe (SourceSpan, SourceSignature),
    resolvedBindingExpression :: Expr 'Resolved
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

resolvedBindingName :: ResolvedBinding -> ResolvedName
resolvedBindingName = declarationName . binderDeclaration . resolvedBindingBinder

type ResolvedNominal = (WorkSite, NominalDeclaration 'Resolved)

data BindingGroup = BindingGroup Bool (NonEmpty ResolvedBinding)
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

-- The action sequence is source-ordered independently of inference dependencies.
data ScopeAction expression = InitializeBinding !BinderId | Evaluate !expression
  deriving stock (Eq, Generic, Show, Functor, Foldable, Traversable)
  deriving anyclass (NFData)

data ResolvedScope = ResolvedScope
  { scopeGroups :: [BindingGroup],
    scopeSteps :: [ScopeAction (Expr 'Resolved)],
    scopeResult :: Maybe (Expr 'Resolved),
    scopeBindingUses :: Map BinderId (Set BinderId),
    scopeReachableUses :: Set BinderId,
    scopeWarnings :: [ResolvedWarning],
    scopeInitializationCandidates :: !IntSet
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

-- Match the root directly so reading or replacing a span never demands a
-- child or relies on GHC inlining a generic traversal of the entire sum.
expressionNode :: Expr phase -> SourceSpan
expressionNode = getConst . exprNodeL Const

exprNodeL :: (Functor f) => (SourceSpan -> f SourceSpan) -> Expr phase -> f (Expr phase)
exprNodeL f node = case node of
  ELit at value -> (\newAt -> ELit newAt value) <$> f at
  EVar at name -> (\newAt -> EVar newAt name) <$> f at
  EFunction at slots rows -> (\newAt -> EFunction newAt slots rows) <$> f at
  EList at items -> (\newAt -> EList newAt items) <$> f at
  ETuple at items -> (\newAt -> ETuple newAt items) <$> f at
  EApply at fn arg -> (\newAt -> EApply newAt fn arg) <$> f at
  ETypeApplication at fn site arg -> (\newAt -> ETypeApplication newAt fn site arg) <$> f at
  EIf at test yes no -> (\newAt -> EIf newAt test yes no) <$> f at
  ECase at value rows -> (\newAt -> ECase newAt value rows) <$> f at
  EBlock at block -> (\newAt -> EBlock newAt block) <$> f at
  EGrouped at expr -> (\newAt -> EGrouped newAt expr) <$> f at
  EOperatorValue at op -> (\newAt -> EOperatorValue newAt op) <$> f at
  EChain at first rest -> (\newAt -> EChain newAt first rest) <$> f at
  ESectionLeft at lhs op -> (\newAt -> ESectionLeft newAt lhs op) <$> f at
  ESectionRight at op rhs -> (\newAt -> ESectionRight newAt op rhs) <$> f at
{-# INLINE exprNodeL #-}

patternNode :: Pattern phase -> SourceSpan
patternNode = getConst . patternNodeL Const
{-# INLINE patternNode #-}

patternNodeL :: (Functor f) => (SourceSpan -> f SourceSpan) -> Pattern phase -> f (Pattern phase)
patternNodeL f node = case node of
  PWildcard at -> PWildcard <$> f at
  PVariable at name -> (\newAt -> PVariable newAt name) <$> f at
  PLiteral at value -> (\newAt -> PLiteral newAt value) <$> f at
  PConstructor at name args -> (\newAt -> PConstructor newAt name args) <$> f at
  PList at items -> (\newAt -> PList newAt items) <$> f at
  PConsList at item rest -> (\newAt -> PConsList newAt item rest) <$> f at
  PTuple at items -> (\newAt -> PTuple newAt items) <$> f at
  PAs at name pat -> (\newAt -> PAs newAt name pat) <$> f at
  POr at options -> (\newAt -> POr newAt options) <$> f at
{-# INLINE patternNodeL #-}

statementNode :: Statement -> SourceSpan
statementNode = getConst . statementNodeL Const

statementNodeL :: (Functor f) => (SourceSpan -> f SourceSpan) -> Statement -> f Statement
statementNodeL f node = case node of
  SLet at name expr -> (\newAt -> SLet newAt name expr) <$> f at
  SNominal at decl -> (\newAt -> SNominal newAt decl) <$> f at
  SExpr at expr -> (\newAt -> SExpr newAt expr) <$> f at
  SSignature at name sig -> (\newAt -> SSignature newAt name sig) <$> f at
  SOperator at op fixity -> (\newAt -> SOperator newAt op fixity) <$> f at
{-# INLINE statementNodeL #-}

type FrontendConstraints (c :: Type -> Constraint) phase =
  ( c (VariableAt phase),
    c (ConstructorAt phase),
    c (BinderAt phase),
    c (NominalNameAt phase),
    c (FunctionSlotsAt phase)
  )

deriving stock instance (FrontendConstraints Eq phase) => Eq (Expr phase)

deriving stock instance (FrontendConstraints Show phase) => Show (Expr phase)

instance (FrontendConstraints NFData phase) => NFData (Expr phase)

deriving stock instance (FrontendConstraints Eq phase) => Eq (Pattern phase)

deriving stock instance (FrontendConstraints Show phase) => Show (Pattern phase)

instance (FrontendConstraints NFData phase) => NFData (Pattern phase) where
  rnf node = case node of
    PWildcard at -> rnf at
    PVariable at name -> rnf at `seq` rnf name
    PLiteral at value -> rnf at `seq` rnf value
    PConstructor at name args -> rnf at `seq` rnf name `seq` rnf args
    PList at items -> rnf at `seq` rnf items
    PConsList at item rest -> rnf at `seq` rnf item `seq` rnf rest
    PTuple at items -> rnf at `seq` rnf items
    PAs at name pat -> rnf at `seq` rnf name `seq` rnf pat
    POr at options -> rnf at `seq` rnf options

deriving stock instance (FrontendConstraints Eq phase) => Eq (MatchRow phase)

deriving stock instance (FrontendConstraints Show phase) => Show (MatchRow phase)

instance (FrontendConstraints NFData phase) => NFData (MatchRow phase)

deriving stock instance (FrontendConstraints Eq phase) => Eq (Method phase)

deriving stock instance (FrontendConstraints Show phase) => Show (Method phase)

instance (FrontendConstraints NFData phase) => NFData (Method phase)

deriving stock instance (FrontendConstraints Eq phase) => Eq (DataConstructor phase)

deriving stock instance (FrontendConstraints Show phase) => Show (DataConstructor phase)

instance (FrontendConstraints NFData phase) => NFData (DataConstructor phase)

deriving stock instance (FrontendConstraints Eq phase) => Eq (ClassMethodSignature phase)

deriving stock instance (FrontendConstraints Show phase) => Show (ClassMethodSignature phase)

instance (FrontendConstraints NFData phase) => NFData (ClassMethodSignature phase)

type NominalConstraints c phase = (FrontendConstraints c phase, c (DataParameterAt phase))

deriving stock instance (NominalConstraints Eq phase) => Eq (NominalDeclaration phase)

deriving stock instance (NominalConstraints Show phase) => Show (NominalDeclaration phase)

instance (NominalConstraints NFData phase) => NFData (NominalDeclaration phase)
