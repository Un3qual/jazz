-- | Pure type-scheme algebra shared by inference owners.
module Jazz.Compiler.TypeInference.TypeOps
  ( applySubstitution,
    applyHeadSubstitution,
    freeTypeVariables,
  )
where

import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Jazz.Compiler.TypeInference.Types
  ( ExpressionType,
  )
import Jazz.Compiler.TypeRepresentation
  ( SemanticType (..),
    substituteSemanticVariables,
  )

-- | Follow solved variable links without depending on inference state.
applySubstitution :: IntMap ExpressionType -> ExpressionType -> ExpressionType
applySubstitution substitution = resolve
  where
    resolve = substituteSemanticVariables replace
    replace variable =
      maybe (SemanticVariable variable) resolve (IntMap.lookup (fromEnum variable) substitution)

freeTypeVariables :: ExpressionType -> IntSet.IntSet
freeTypeVariables = foldMap (IntSet.singleton . fromEnum)

-- Follow heads without traversing arguments or fields.
applyHeadSubstitution :: IntMap ExpressionType -> ExpressionType -> ExpressionType
applyHeadSubstitution substitution = go
  where
    go target@(SemanticVariable variable) =
      maybe target go (IntMap.lookup (fromEnum variable) substitution)
    go (SemanticApplication constructor argument) =
      SemanticApplication (go constructor) argument
    go target = target
