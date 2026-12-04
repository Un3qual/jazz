-- | Occurrence identities and completed dictionary recipes.
module Jazz.Compiler.TypeInference.Evidence
  ( EvidenceHoleId (..),
    EvidenceTerm,
    BindingExecution,
    bindingExecution,
  )
where

import Jazz.Compiler.DictionaryRecipe (DictionaryRecipe)
import Jazz.Compiler.Identity (ImplId, ResolvedReference)
import Jazz.Compiler.SemanticDeclarations (SemanticScheme (..))

newtype EvidenceHoleId = EvidenceHoleId Int

type EvidenceTerm = DictionaryRecipe ImplId ResolvedReference [Int]

type BindingExecution = [Int]

bindingExecution :: SemanticScheme variable -> BindingExecution
bindingExecution scheme
  | null (schemeBinders scheme) = []
  | otherwise = [0 .. length (schemeClassConstraints scheme) - 1]
