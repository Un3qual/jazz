{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

-- | Shared recursive type syntax used across compiler stages.
module Jazz.Compiler.TypeRepresentation
  ( InferenceVariable (..),
    NumericType (..),
    SchemeBinderId (..),
    SemanticType (.., SemanticList, SemanticData),
    Kind (..),
    semanticApplicationSpine,
    sharedTypeNode,
    substituteSemanticVariables,
    traverseSemanticSubstitution,
    traverseTypeLeaves,
    Constraint (..),
    SignaturePayload (..),
    SignatureType,
  )
where

import Control.DeepSeq (NFData)
import Data.Bifoldable (Bifoldable (bifoldMap))
import Data.Bifunctor (Bifunctor (bimap))
import Data.Bitraversable
  ( Bitraversable (bitraverse),
    bifoldMapDefault,
    bimapDefault,
  )
import Data.Functor.Identity (Identity (..))
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)
import GHC.Generics (Generic)

-- | Nominal identity for a solver-owned type variable.
--
-- Keeping this distinct from incidental counters and source positions makes
-- inference state ownership explicit while preserving concise numeric
-- construction at solver call sites.
newtype InferenceVariable = InferenceVariable Int
  deriving stock (Eq, Generic, Ord)
  deriving newtype (Enum, Num)
  deriving anyclass (NFData)

instance Show InferenceVariable where
  show (InferenceVariable variable) = show variable

-- | A binder within one declaration, distinct from solver metavariables.
newtype SchemeBinderId = SchemeBinderId Int
  deriving stock (Eq, Generic, Ord, Show)
  deriving newtype (Enum, Num)
  deriving anyclass (NFData)

-- | Fixed-width numeric types supported throughout the compiler pipeline.
data NumericType
  = NumericInt8
  | NumericInt16
  | NumericInt32
  | NumericInt64
  | NumericUInt8
  | NumericUInt16
  | NumericUInt32
  | NumericUInt64
  | NumericFloat16
  | NumericFloat32
  | NumericFloat64
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- | Implicit constructor kinds. Inference variables are local to declaration
-- checking; published declarations use Kind Void.
data Kind variable
  = TypeKind
  | FunctionKind (Kind variable) (Kind variable)
  | KindVariable variable
  deriving stock (Eq, Ord, Show, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData)

-- | Recursive type shape shared by signatures and inference.
-- Parameters distinguish source names, nominal identities and variable domains.
data SemanticType typeName variable
  = SemanticNumeric NumericType
  | SemanticBool
  | SemanticChar
  | SemanticText
  | SemanticListConstructor
  | SemanticNamedConstructor typeName
  | SemanticApplication (SemanticType typeName variable) (SemanticType typeName variable)
  | SemanticTuple [SemanticType typeName variable]
  | SemanticFunction
      (SemanticType typeName variable)
      (SemanticType typeName variable)
  | SemanticVariable variable
  deriving stock (Eq, Foldable, Functor, Generic, Ord, Show, Traversable)
  deriving anyclass (NFData)

-- Lists and named data share the same application representation as f(a).
pattern SemanticList :: SemanticType name variable -> SemanticType name variable
pattern SemanticList element = SemanticApplication SemanticListConstructor element

pattern SemanticData :: name -> [SemanticType name variable] -> SemanticType name variable
pattern SemanticData name arguments <- (semanticApplicationSpine -> (SemanticNamedConstructor name, arguments))
  where
    SemanticData name arguments = foldl SemanticApplication (SemanticNamedConstructor name) arguments

semanticApplicationSpine ::
  SemanticType name variable ->
  (SemanticType name variable, [SemanticType name variable])
semanticApplicationSpine = go []
  where
    go arguments (SemanticApplication constructor argument) = go (argument : arguments) constructor
    go arguments constructor = (constructor, arguments)

instance Bifunctor SemanticType where
  bimap = bimapDefault

instance Bifoldable SemanticType where
  bifoldMap = bifoldMapDefault

instance Bitraversable SemanticType where
  bitraverse names variables =
    traverseTypeLeaves (fmap SemanticNamedConstructor . names) (fmap SemanticVariable . variables)

-- | Substitute variables without changing semantic type names or structure.
substituteSemanticVariables ::
  (variable -> SemanticType name replacement) ->
  SemanticType name variable ->
  SemanticType name replacement
substituteSemanticVariables replace = runIdentity . traverseSemanticSubstitution (Identity . replace)

-- | Insert replacements as-is, with effects owned by the variable callback.
traverseSemanticSubstitution ::
  (Applicative f) =>
  (variable -> f (SemanticType name replacement)) ->
  SemanticType name variable ->
  f (SemanticType name replacement)
traverseSemanticSubstitution = traverseLeavesSharing sharedTypeNode (pure . SemanticNamedConstructor)

-- | Replace either leaf with a complete type; inserted trees are not revisited.
traverseTypeLeaves ::
  (Applicative f) =>
  (name -> f (SemanticType replacementName replacementVariable)) ->
  (variable -> f (SemanticType replacementName replacementVariable)) ->
  SemanticType name variable ->
  f (SemanticType replacementName replacementVariable)
traverseTypeLeaves = traverseLeavesSharing sameNode
{-# INLINE traverseTypeLeaves #-}

-- Only a positive result proves that we can reuse work. A miss just costs
-- another traversal. Structural Eq can ignore data a callback observes.
-- General traversals must leave both fields lazy.
sameNode :: SemanticType name variable -> SemanticType name variable -> Bool
sameNode a b = isTrue# (reallyUnsafePtrEquality# a b)
{-# INLINE sameNode #-}

-- | Substitution and diagnostics already inspect both fields. Expose the
-- nodes first so separate thunks that return the same tree can share work.
sharedTypeNode :: SemanticType name variable -> SemanticType name variable -> Bool
sharedTypeNode a b = a `seq` b `seq` sameNode a b
{-# INLINE sharedTypeNode #-}

traverseLeavesSharing ::
  (Applicative f) =>
  (SemanticType name variable -> SemanticType name variable -> Bool) ->
  (name -> f (SemanticType replacementName replacementVariable)) ->
  (variable -> f (SemanticType replacementName replacementVariable)) ->
  SemanticType name variable ->
  f (SemanticType replacementName replacementVariable)
traverseLeavesSharing same names variables typeValue = case typeValue of
  SemanticNumeric numeric -> pure (SemanticNumeric numeric)
  SemanticBool -> pure SemanticBool
  SemanticChar -> pure SemanticChar
  SemanticText -> pure SemanticText
  SemanticListConstructor -> pure SemanticListConstructor
  SemanticNamedConstructor name -> names name
  SemanticApplication constructor argument -> SemanticApplication <$> recur constructor <*> recur argument
  -- A function that pairs its argument with itself doubles the expanded
  -- type at each use. Share substitution work, still sequencing both fields.
  SemanticTuple [left, right] ->
    let first = recur left
        second = if same left right then first else recur right
     in (\a b -> SemanticTuple [a, b]) <$> first <*> second
  SemanticTuple elements -> SemanticTuple <$> traverse recur elements
  SemanticFunction argument result -> SemanticFunction <$> recur argument <*> recur result
  SemanticVariable variable -> variables variable
  where
    recur = traverseLeavesSharing same names variables
{-# INLINEABLE traverseLeavesSharing #-}

-- | Authored signature payloads use the same tree with source-name variables.
type SignatureType = SemanticType

-- | A capability name applied to signature arguments.
data Constraint className argument
  = Constraint className argument
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- | Syntactically valid signatures, checked semantically during inference.
data SignaturePayload typeName variable
  = SignatureType (SignatureType typeName variable)
  | ConstrainedSignature
      [Constraint typeName (SignatureType typeName variable)]
      (SignatureType typeName variable)
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)
