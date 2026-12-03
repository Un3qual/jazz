-- | Internal type model shared by inference subsystems.
module Jazz.Compiler.TypeInference.Types
  ( ExpressionType,
    TypeBinding,
    TypeScheme,
    TypeSchemeConstraint,
    TypeEnv,
    insertResolvedTypeBinding,
  )
where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Jazz.Compiler.Identity (Declaration (..), ResolvedBinder (..), ResolvedReference)
import Jazz.Compiler.SemanticDeclarations (NominalType, SchemeConstraint, SemanticBinding, SemanticScheme)
import Jazz.Compiler.TypeRepresentation (InferenceVariable, SemanticType)

type ExpressionType = SemanticType NominalType InferenceVariable

type TypeBinding = SemanticBinding InferenceVariable

type TypeScheme = SemanticScheme InferenceVariable

type TypeSchemeConstraint = SchemeConstraint ExpressionType

type TypeEnv = Map ResolvedReference TypeBinding

-- Publish a binding while removing its shadowed identity.
insertResolvedTypeBinding :: ResolvedBinder -> TypeBinding -> TypeEnv -> TypeEnv
insertResolvedTypeBinding binder binding =
  Map.insert (declarationReference (binderDeclaration binder)) binding
    . maybe id Map.delete (binderShadowedReference binder)
