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
import Jazz.Compiler.SemanticDeclarations
  ( NominalType,
    SchemeConstraint,
    SemanticBinding (ConstructorTypeBinding),
    SemanticScheme,
  )
import Jazz.Compiler.TypeRepresentation (InferenceVariable, SemanticType)

type ExpressionType = SemanticType NominalType InferenceVariable

type TypeBinding = SemanticBinding InferenceVariable

type TypeScheme = SemanticScheme InferenceVariable

type TypeSchemeConstraint = SchemeConstraint ExpressionType

type TypeEnv = Map ResolvedReference TypeBinding

-- Shadowed values leave the type environment. A constructor can still be named
-- by a pattern even when a nested value shadows its expression name.
insertResolvedTypeBinding :: ResolvedBinder -> TypeBinding -> TypeEnv -> TypeEnv
insertResolvedTypeBinding binder binding =
  Map.insert (declarationReference (binderDeclaration binder)) binding
    . maybe id (Map.update retainConstructor) (binderShadowedReference binder)
  where
    retainConstructor constructor@ConstructorTypeBinding {} = Just constructor
    retainConstructor _ = Nothing
