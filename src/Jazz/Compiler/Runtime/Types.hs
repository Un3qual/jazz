-- | Cycle-breaking runtime data shared by the evaluator and pure semantics.
module Jazz.Compiler.Runtime.Types
  ( RuntimeDictionary (..),
    MemoAllocator (..),
    MemoOwner (..),
    MemoEntry (..),
    RuntimeControl (..),
    DeferredRecipe (..),
    DeferredCell,
    RuntimeClosure (..),
    RuntimeValue (..),
    RuntimeEntry (..),
    RuntimeConstructorShape,
    constructorRuntimeValue,
    runtimeConstructorArity,
    runtimeConstructorName,
    ExecutionEnv,
  )
where

import qualified Data.Foldable as Foldable
import Data.IORef (IORef)
import Data.IntMap.Strict (IntMap)
import Data.Map.Strict (Map)
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Data.Text (Text)
import Data.Unique (Unique)
import Data.Vector (Vector)
import Jazz.Compiler.BuiltinCatalog (BuiltinSymbol)
import Jazz.Compiler.Diagnostics (Diagnostic)
import Jazz.Compiler.Runtime.Callable (RuntimeCallableIdentity, runtimeCallableDisplayName)
import Jazz.Compiler.Runtime.Cell (Cell)
import Jazz.Compiler.Runtime.Executable (Code, FunctionCode (..), RuntimeConstructorShape (..))
import Jazz.Compiler.Runtime.Outcome (RuntimeControl (..))

-- A dictionary closes over its selected method cells and prerequisite
-- dictionaries, so a caller's instances remain available in imported closures.
data RuntimeDictionary = RuntimeDictionary
  { runtimeDictionaryIdentity :: Unique,
    runtimeDictionaryOwner :: MemoOwner,
    runtimeDictionaryMethods :: Seq RuntimeEntry,
    runtimeDictionarySuperclasses :: Vector RuntimeDictionary,
    runtimeDictionaryPrerequisites :: [RuntimeDictionary]
  }

-- Allocator equality identifies the shared order; the counter holds no owners.
newtype MemoAllocator = MemoAllocator (IORef Integer)
  deriving (Eq)

-- A specialization is owned by the newest participating recipe or dictionary
-- within one allocator. Unrelated allocation orders must never be compared.
-- Global recipes cannot retain a stream of younger invocation-local recipes.
-- Dictionary factories inherit ownership from their arguments and definition;
-- allocating a dictionary later does not make a global recipe a younger owner.
data MemoOwner = MemoOwner
  { memoAllocator :: !MemoAllocator,
    memoIdentity :: !Integer,
    memoEntries :: IORef (Map (Integer, [Unique]) MemoEntry)
  }

data MemoEntry = MemoDictionary RuntimeDictionary | MemoBinding DeferredCell

data RuntimeClosure = RuntimeClosure
  { runtimeClosureEnvironment :: ExecutionEnv,
    runtimeClosureFunction :: FunctionCode
  }

data RuntimeValue
  = VInt Integer
  | VFloat Double
  | VBool Bool
  | VChar Char
  | VText Text
  | VList [RuntimeValue]
  | VTuple [RuntimeValue]
  | VClosure RuntimeClosure
  | VBuiltin BuiltinSymbol [RuntimeValue]
  | -- Curried arguments append in source order; Seq.length supplies the count.
    VConstructorApplication RuntimeConstructorShape (Seq RuntimeValue)
  | VData RuntimeConstructorShape [RuntimeValue]
  | -- A selected method keeps its attribution through storage and partial application.
    VAnnotated RuntimeCallableIdentity RuntimeValue

-- Source values never contain dictionary arguments, factories or suspended
-- definitions. Only environment entries and explicit machine controls do.
data RuntimeEntry
  = ValueEntry RuntimeValue
  | DeferredEntry DeferredCell
  | AnnotatedEntry RuntimeCallableIdentity RuntimeEntry
  | MethodEntry RuntimeCallableIdentity Int
  | DictionaryFunction
      { recipeMemo :: MemoOwner,
        recipeParameters :: [(Int, Int)],
        recipeBody :: Code,
        recipeEnvironment :: ExecutionEnv
      }
  | DictionaryEntry RuntimeDictionary
  | ImplementationEntry MemoOwner [Int] (Seq RuntimeEntry)

type DeferredCell = Cell DeferredRecipe (Either RuntimeControl RuntimeValue)

data DeferredRecipe = DeferredRecipe
  { deferredRecursionDiagnostic :: Diagnostic,
    deferredExpression :: Code,
    deferredEnvironment :: ExecutionEnv
  }

instance Show RuntimeValue where
  show value =
    case value of
      VInt intValue -> "VInt " <> show intValue
      VFloat floatValue -> "VFloat " <> show floatValue
      VBool boolValue -> "VBool " <> show boolValue
      VChar charValue -> "VChar " <> show charValue
      VText textValue -> "VText " <> show textValue
      VList elements -> "VList " <> show elements
      VTuple elements -> "VTuple " <> show elements
      VClosure closure -> "VClosure " <> show (functionIdentity (runtimeClosureFunction closure))
      VBuiltin builtinSymbol capturedArgs ->
        "VBuiltin " <> show builtinSymbol <> " " <> show capturedArgs
      VConstructorApplication {} -> "VConstructor <function>"
      VData shape capturedArgs ->
        "VData "
          <> show (runtimeConstructorName shape)
          <> " "
          <> show capturedArgs
      VAnnotated name innerValue ->
        "VMethodCall " <> show (runtimeCallableDisplayName name) <> " " <> show innerValue

type ExecutionEnv = IntMap RuntimeEntry

constructorRuntimeValue :: RuntimeConstructorShape -> Seq RuntimeValue -> RuntimeValue
constructorRuntimeValue shape arguments
  | Seq.length arguments == runtimeConstructorArity shape =
      VData shape (Foldable.toList arguments)
  | otherwise = VConstructorApplication shape arguments
