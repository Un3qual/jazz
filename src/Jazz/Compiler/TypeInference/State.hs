{-# LANGUAGE DataKinds #-}

-- | Read-only checking context, mutable solver, and owned checking output.
module Jazz.Compiler.TypeInference.State
  ( CheckContext (..),
    CheckState (..),
    EvidenceTerm,
    EvidenceState (..),
    SolverState (..),
    checkedClass,
    lookupClassMethod,
    initialCheckState,
    initialSolverState,
    setRigidTypeVariables,
    restoreRigidTypeVariables,
  )
where

import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import Data.Void (Void)
import Jazz.Compiler.Diagnostics (SourceSpan)
import Jazz.Compiler.Identity (CapabilityId, CapabilityMethodKey)
import Jazz.Compiler.Invariant (invariantFailure)
import Jazz.Compiler.Modules.Identity (SourceUnitOwner)
import Jazz.Compiler.Modules.Resolver.NameScope (NameResolution)
import Jazz.Compiler.SemanticDeclarations
  ( ClassDefinition (classMethods),
    ClassMethodType,
    DeclarationEnvironment (..),
    IntegerLiteralRange,
    ScopeCapabilityFacts (scopeClassFacts),
  )
import Jazz.Compiler.TypeInference.Evidence (EvidenceTerm)
import Jazz.Compiler.TypeInference.Types (ExpressionType)
import Jazz.Compiler.TypeRepresentation (InferenceVariable, Kind)
import Jazz.Compiler.Validation (ValidationFacts, emptyValidationFacts)
import Jazz.Compiler.Validation.PatternCoverage (ConstructorInventory)
import Jazz.Compiler.Validation.Purity (UnmarkedDeclaration)

data SolverState = SolverState
  { solverNextTypeVar :: InferenceVariable,
    solverSubstitution :: IntMap ExpressionType,
    solverLiteralRanges :: IntMap (SourceSpan, IntegerLiteralRange),
    solverVariableKinds :: IntMap (Kind Void),
    solverRigidTypeVars :: IntSet.IntSet,
    solverVariableLevels :: IntMap Int
  }

data CheckContext = CheckContext
  { contextOwner :: SourceUnitOwner,
    contextNames :: NameResolution,
    contextDeclarations :: DeclarationEnvironment InferenceVariable,
    contextConstructors :: ConstructorInventory,
    contextUnmarkedDeclaration :: Maybe UnmarkedDeclaration
  }

data EvidenceState = EvidenceState
  { evidenceNextHole :: Int,
    evidenceTerms :: IntMap [EvidenceTerm]
  }

data CheckState = CheckState
  { checkSolver :: SolverState,
    checkEvidence :: EvidenceState,
    checkValidation :: ValidationFacts
  }

initialSolverState :: SolverState
initialSolverState =
  SolverState
    { solverNextTypeVar = 0,
      solverSubstitution = IntMap.empty,
      solverLiteralRanges = IntMap.empty,
      solverVariableKinds = IntMap.empty,
      solverRigidTypeVars = IntSet.empty,
      solverVariableLevels = IntMap.empty
    }

initialCheckState :: CheckState
initialCheckState =
  CheckState
    initialSolverState
    EvidenceState
      { evidenceNextHole = 0,
        evidenceTerms = IntMap.empty
      }
    emptyValidationFacts

lookupClassMethod :: ScopeCapabilityFacts -> CapabilityMethodKey -> Maybe ClassMethodType
lookupClassMethod facts (capability, member) =
  Map.lookup capability (scopeClassFacts facts) >>= Map.lookup member . classMethods

-- Only checked headers reach evidence selection and method instantiation.
checkedClass :: ScopeCapabilityFacts -> CapabilityId -> ClassDefinition
checkedClass facts capability = case Map.lookup capability (scopeClassFacts facts) of
  Just definition -> definition
  Nothing -> invariantFailure ("internal declaration invariant: missing checked class " <> show capability)

-- Callers choose the snapshot to restore at each speculation boundary.
setRigidTypeVariables :: IntSet.IntSet -> SolverState -> SolverState
setRigidTypeVariables variables state = state {solverRigidTypeVars = variables}

restoreRigidTypeVariables :: SolverState -> SolverState -> SolverState
restoreRigidTypeVariables previous = setRigidTypeVariables (solverRigidTypeVars previous)
