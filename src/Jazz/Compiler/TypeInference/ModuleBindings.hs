-- | Module interfaces contain closed schemes; imports never allocate solver state.
module Jazz.Compiler.TypeInference.ModuleBindings
  ( closeModuleBinding,
  )
where

import Control.DeepSeq (deepseq)
import Data.Void (Void)
import Jazz.Compiler.Identity (ResolvedReference)
import Jazz.Compiler.SemanticDeclarations
  ( SchemeVariable (..),
    SemanticBinding (..),
    SemanticScheme (..),
  )
import Jazz.Compiler.SemanticFacts (SemanticFactInvariantFailure (..))
import Jazz.Compiler.TypeInference.Solver (resolveType)
import Jazz.Compiler.TypeInference.State (SolverState)
import Jazz.Compiler.TypeInference.Types
  ( TypeBinding,
  )
import Jazz.Compiler.TypeRepresentation
  ( SemanticType (..),
    traverseSemanticSubstitution,
  )

closeModuleBinding ::
  SolverState -> ResolvedReference -> TypeBinding -> Either SemanticFactInvariantFailure (SemanticBinding Void)
closeModuleBinding state key binding = do
  resolved <- case binding of
    SchemeTypeBinding scheme ->
      let variable (BoundVariable parameter) = pure (SemanticVariable (BoundVariable parameter))
          variable (FreeVariable free) =
            fmap FreeVariable
              <$> traverse
                (const (Left (UnclosedExportScheme key)))
                (resolveType state (SemanticVariable free))
          close = traverseSemanticSubstitution variable
       in SchemeTypeBinding
            <$> ( SemanticScheme (schemeBinders scheme)
                    <$> traverse (traverse close) (schemeClassConstraints scheme)
                    <*> close (schemeResultType scheme)
                )
    RecursiveTypeBinding _ -> Left (UnclosedExportScheme key)
    MethodTypeBinding method -> pure (MethodTypeBinding method)
    ConstructorTypeBinding definition -> pure (ConstructorTypeBinding definition)
  -- Close one local payload without keeping the solver behind a field thunk.
  key `deepseq` resolved `deepseq` pure resolved
