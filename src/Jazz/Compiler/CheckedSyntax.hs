-- | Source-shaped checked decisions consumed by structural lowering.
-- Checking has chosen types and evidence; this tree retains neither source
-- resolution registries nor executable address/capture layouts.
module Jazz.Compiler.CheckedSyntax where

import Data.Functor.Identity (Identity)
import Data.IntMap.Strict (IntMap)
import Data.List.NonEmpty (NonEmpty)
import Jazz.Compiler.AST (ScopeAction)
import Jazz.Compiler.Diagnostics (SourceSpan)
import Jazz.Compiler.Identity
import Jazz.Compiler.Literal (Literal, PatternLiteral)
import Jazz.Compiler.Modules.Identity (SourceUnitOwner)
import Jazz.Compiler.Name (ResolvedName)
import Jazz.Compiler.TypeInference.Evidence (EvidenceHoleId, EvidenceTerm)

data CheckedExpr = CheckedExpr
  { checkedLocation :: !SourceSpan,
    checkedForm :: !CheckedForm
  }

data CheckedForm
  = CheckedLiteral Literal
  | CheckedReference ResolvedReference [EvidenceHoleId]
  | CheckedFunction (NonEmpty CheckedParameter) (NonEmpty CheckedRow)
  | CheckedList ![CheckedExpr]
  | CheckedTuple ![CheckedExpr]
  | CheckedApply !CheckedExpr !CheckedExpr
  | CheckedIf !CheckedExpr !CheckedExpr !CheckedExpr
  | CheckedCase !CheckedExpr (NonEmpty CheckedRow)
  | CheckedBlock (CheckedScope Identity)

data CheckedParameter = CheckedParameter
  { checkedParameterBinder :: BinderId,
    checkedParameterSpan :: SourceSpan,
    checkedParameterName :: Maybe ResolvedName
  }

data CheckedRow = CheckedRow (NonEmpty CheckedPattern) (Maybe CheckedExpr) !CheckedExpr

data CheckedPattern
  = CheckedWildcard
  | CheckedVariable BinderId
  | CheckedPatternLiteral PatternLiteral
  | CheckedConstructor ResolvedName [CheckedPattern]
  | CheckedPatternList [CheckedPattern]
  | CheckedCons CheckedPattern CheckedPattern
  | CheckedPatternTuple [CheckedPattern]
  | CheckedAs BinderId CheckedPattern
  | CheckedOr [CheckedPattern]

data CheckedBinding = CheckedBinding
  { checkedBinder :: BinderId,
    checkedBindingName :: ResolvedName,
    checkedIncomingEvidence :: [Int],
    checkedBindingBody :: !CheckedExpr
  }

data CheckedConstructorHeader = CheckedConstructorHeader BinderId ResolvedName Int

data CheckedMethodBody
  = CheckedSuppliedMethod !CheckedBinding
  | CheckedDefaultMethod !CapabilityMethodKey

data CheckedDeclaration
  = CheckedData [CheckedConstructorHeader]
  | CheckedClass SourceUnitOwner [(CapabilityMethodKey, Int)] [(CapabilityMethodKey, CheckedBinding)]
  | CheckedImplementation ImplId [Int] [CheckedMethodBody]

type CheckedAction = ScopeAction CheckedExpr

data CheckedScope terminal = CheckedScope
  { checkedBindings :: [CheckedBinding],
    checkedActions :: [CheckedAction],
    checkedResult :: terminal CheckedExpr
  }

-- | Immutable solutions shared by lowering; no checker allocation or history.
type CheckedEvidence = IntMap [EvidenceTerm]
