{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Immutable code shared by invocations. Values, environments and cells are
-- allocated separately; no executable node retains an analyzed syntax tree.
module Jazz.Compiler.Runtime.Executable where

import Control.DeepSeq (NFData)
import Data.IntSet (IntSet)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import GHC.Generics (Generic)
import Jazz.Compiler.BuiltinCatalog (BuiltinSymbol)
import Jazz.Compiler.Diagnostics (SourceSpan)
import Jazz.Compiler.DictionaryRecipe (DictionaryRecipe)
import Jazz.Compiler.Literal (PatternLiteral)
import Jazz.Compiler.Name (ResolvedName)
import Jazz.Compiler.Runtime.Callable (RuntimeCallableIdentity)

type RuntimeAddress = Int

data Code = Code
  { codeLocation :: SourceSpan,
    codeInstruction :: Instruction
  }
  deriving stock (Generic)
  deriving anyclass (NFData)

data Instruction
  = Constant PreparedLiteral
  | Reference RuntimeAddress
  | Kernel BuiltinSymbol
  | Lambda FunctionCode
  | List [Code]
  | Tuple [Code]
  | Apply Code Code
  | SupplyDictionaries RuntimeAddress (NonEmpty DictionaryCode)
  | Branch Code Code Code
  | Match Code [ArmCode]
  | Block (ScopeRecipe Code)
  deriving stock (Generic)
  deriving anyclass (NFData)

data PreparedLiteral
  = IntegerConstant Integer
  | FloatConstant Double
  | BooleanConstant Bool
  | CharacterConstant Char
  | TextConstant Text
  deriving stock (Generic)
  deriving anyclass (NFData)

data FunctionCode = FunctionCode
  { functionParameter :: RuntimeAddress,
    functionCaptures :: IntSet,
    functionBody :: Code,
    functionIdentity :: RuntimeCallableIdentity
  }
  deriving stock (Generic)
  deriving anyclass (NFData)

type ScopeCode = ScopeRecipe (Maybe Code)

data ScopeRecipe terminal = ScopeCode
  { scopeBindings :: [(RuntimeAddress, BindingCode)],
    scopeDeclarations :: [DeclarationCode],
    scopeActions :: [ActionCode],
    scopeFinal :: terminal
  }
  deriving stock (Generic)
  deriving anyclass (NFData)

-- Selection recipes share the immutable body/capture representation, while
-- their constructor makes first-demand recursion behavior explicit.
data BindingCode
  = BindingCode
      { bindingBody :: Code,
        bindingDictionaries :: Maybe DictionaryParameters,
        bindingCaptures :: IntSet
      }
  | SelectionCode
      { bindingBody :: Code,
        bindingDictionaries :: Maybe DictionaryParameters,
        bindingCaptures :: IntSet
      }
  deriving stock (Generic)
  deriving anyclass (NFData)

type DictionaryParameters = [(RuntimeAddress, Int)]

data ActionCode = Initialize RuntimeAddress | Execute Code
  deriving stock (Generic)
  deriving anyclass (NFData)

data DeclarationCode
  = Constructor RuntimeAddress RuntimeConstructorShape
  | MethodReference RuntimeAddress RuntimeCallableIdentity Int
  | Implementation RuntimeAddress [Int] [BindingCode]
  deriving stock (Generic)
  deriving anyclass (NFData)

data ArmCode = ArmCode PatternCode (Maybe Code) Code
  deriving stock (Generic)
  deriving anyclass (NFData)

data PatternCode
  = Ignore
  | Bind RuntimeAddress
  | MatchLiteral PatternLiteral
  | MatchConstructor ResolvedName [PatternCode]
  | MatchList [PatternCode]
  | MatchCons PatternCode PatternCode
  | MatchTuple [PatternCode]
  | BindAs RuntimeAddress PatternCode
  | Alternatives [PatternCode]
  deriving stock (Generic)
  deriving anyclass (NFData)

-- Prepared nominal identity and application arity.
data RuntimeConstructorShape = RuntimeConstructorShape
  { runtimeConstructorName :: ResolvedName,
    runtimeConstructorArity :: !Int
  }
  deriving stock (Generic)
  deriving anyclass (NFData)

-- Only addresses and superclass paths survive in executable recipe leaves.
type DictionaryCode = DictionaryRecipe RuntimeAddress RuntimeAddress [Int]

-- A completed program retains only its immutable executable scope.
newtype ExecutableProgram = ExecutableProgram
  { executableScope :: ScopeCode
  }
  deriving stock (Generic)
  deriving anyclass (NFData)
