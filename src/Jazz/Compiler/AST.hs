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
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -funfolding-use-threshold=500 #-}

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
    PatternConstructorsAt,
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
import Control.Lens.Getter (view)
import Control.Lens.Type (Lens')
import Data.Generics.Product.Positions (position')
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
    ResolvedReference,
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

type family VariableAt phase where
  VariableAt 'Parsed = SurfaceName
  VariableAt 'Resolved = SelectedOccurrence

type family ConstructorAt phase where
  ConstructorAt 'Parsed = SurfaceName
  ConstructorAt 'Resolved = Declaration

type family BinderAt phase where
  BinderAt 'Parsed = Identifier
  BinderAt 'Resolved = ResolvedBinder

type family NominalNameAt phase where
  NominalNameAt 'Parsed = Identifier
  NominalNameAt 'Resolved = ResolvedName

type family DataParameterAt phase where
  DataParameterAt 'Parsed = SurfaceName
  DataParameterAt 'Resolved = Identifier

type family PatternConstructorsAt phase where
  PatternConstructorsAt 'Parsed = ()
  PatternConstructorsAt 'Resolved = Set ResolvedReference

type family FunctionSlotsAt phase where
  FunctionSlotsAt 'Parsed = ()
  FunctionSlotsAt 'Resolved = NonEmpty BinderId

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
  deriving stock (Generic)

type role Pattern nominal

data Expr phase
  = ELit SourceSpan Literal
  | EVar SourceSpan (VariableAt phase)
  | EFunction
      SourceSpan
      (FunctionSlotsAt phase)
      (PatternConstructorsAt phase)
      (NonEmpty (MatchRow phase))
  | EList SourceSpan [Expr phase]
  | ETuple SourceSpan [Expr phase]
  | EApply SourceSpan (Expr phase) (Expr phase)
  | ETypeApplication SourceSpan (Expr phase) SourceSpan SourceType
  | EIf SourceSpan (Expr phase) (Expr phase) (Expr phase)
  | ECase SourceSpan (PatternConstructorsAt phase) (Expr phase) (NonEmpty (MatchRow phase))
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
  = SLet SourceSpan Identifier (Maybe (SourceSpan, SourceSignature)) (Expr 'Parsed)
  | SNominal SourceSpan (NominalDeclaration 'Parsed)
  | SExpr SourceSpan (Expr 'Parsed)
  | SSignature SourceSpan Identifier SourceSignature
  | SOperator SourceSpan SurfaceName SurfaceFixity
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)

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

instance Eq (Block phase) where
  ParsedBlock left == ParsedBlock right = left == right
  ResolvedBlock left == ResolvedBlock right = left == right

instance Show (Block phase) where
  showsPrec d (ParsedBlock statements) =
    showParen (d > 10) (showString "ParsedBlock " . showsPrec 11 statements)
  showsPrec d (ResolvedBlock scope) =
    showParen (d > 10) (showString "ResolvedBlock " . showsPrec 11 scope)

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

-- Preserve the measured generic-accessor inlining policy.
expressionNode :: Expr phase -> SourceSpan
expressionNode = view exprNodeL

exprNodeL :: Lens' (Expr phase) SourceSpan
exprNodeL = position' @1
{-# INLINE exprNodeL #-}

patternNode :: Pattern phase -> SourceSpan
patternNode = view patternNodeL
{-# INLINE patternNode #-}

patternNodeL :: Lens' (Pattern phase) SourceSpan
patternNodeL = position' @1
{-# INLINE patternNodeL #-}

statementNode :: Statement -> SourceSpan
statementNode = view statementNodeL

statementNodeL :: Lens' Statement SourceSpan
statementNodeL = position' @1
{-# INLINE statementNodeL #-}

type FrontendConstraints (c :: Type -> Constraint) phase =
  ( c (VariableAt phase),
    c (ConstructorAt phase),
    c (BinderAt phase),
    c (NominalNameAt phase),
    c (PatternConstructorsAt phase),
    c (FunctionSlotsAt phase)
  )

deriving stock instance (FrontendConstraints Eq phase) => Eq (Expr phase)

deriving stock instance (FrontendConstraints Show phase) => Show (Expr phase)

instance (FrontendConstraints NFData phase) => NFData (Expr phase)

deriving stock instance (FrontendConstraints Eq phase) => Eq (Pattern phase)

deriving stock instance (FrontendConstraints Show phase) => Show (Pattern phase)

instance (FrontendConstraints NFData phase) => NFData (Pattern phase)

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
