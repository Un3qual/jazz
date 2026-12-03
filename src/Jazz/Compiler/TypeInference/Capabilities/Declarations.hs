{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE TupleSections #-}

-- | Capability declaration registration, implementation indexing, and coherence.
module Jazz.Compiler.TypeInference.Capabilities.Declarations
  ( freshImplementation,
    implementationCandidates,
    implementationsOverlap,
    matchImplementationHead,
    registerImplementation,
    validateImplementationCoherence,
  )
where

import Control.Monad (void)
import qualified Control.Monad.Trans.State.Strict as Trial
import qualified Data.IntMap.Strict as IntMap
import Data.List (tails)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Void (absurd)
import Jazz.Compiler.Diagnostics (Diagnostic)
import Jazz.Compiler.Diagnostics.Cause (TypeErrorCause (OverlappingImplementations))
import Jazz.Compiler.Identity
  ( CapabilityId,
    renderCapabilityIdIn,
  )
import Jazz.Compiler.Modules.Identity (SourceUnitOwner)
import Jazz.Compiler.SemanticDeclarations
  ( ImplementationTemplate
      ( implementationCapability,
        implementationIdentity,
        implementationScheme,
        implementationSpan
      ),
    NominalType,
    ScopeCapabilityFacts
      ( scopeImplementationIndex,
        scopeImplementations
      ),
    implementationTarget,
  )
import Jazz.Compiler.TypeInference.Computation
  ( mkInvalidCapabilityDeclarationError,
  )
import Jazz.Compiler.TypeInference.Schemes
  ( InstantiatedScheme (..),
    instantiateScheme,
  )
import Jazz.Compiler.TypeInference.Solver (unifyTypes)
import Jazz.Compiler.TypeInference.State (SolverState, initialSolverState)
import Jazz.Compiler.TypeInference.Types (ExpressionType)
import Jazz.Compiler.TypeRepresentation
  ( SemanticType (SemanticFunction, SemanticTuple, SemanticVariable),
    semanticApplicationSpine,
  )

registerImplementation :: ImplementationTemplate -> ScopeCapabilityFacts -> ScopeCapabilityFacts
registerImplementation template facts =
  facts
    { scopeImplementations = Map.insert identity template (scopeImplementations facts),
      scopeImplementationIndex = case key of
        Nothing -> scopeImplementationIndex facts
        Just indexed ->
          Map.insertWith Map.union indexed (Map.singleton identity template) (scopeImplementationIndex facts)
    }
  where
    identity = implementationIdentity template
    key = implementationKey (implementationCapability template) (implementationTarget template)

implementationKey ::
  CapabilityId ->
  SemanticType NominalType variable ->
  Maybe (CapabilityId, SemanticType NominalType ())
implementationKey capability target =
  (capability,) <$> case fst (semanticApplicationSpine target) of
    SemanticVariable {} -> Nothing
    SemanticTuple fields -> Just (SemanticTuple (replicate (length fields) (SemanticVariable ())))
    SemanticFunction {} -> Just (SemanticFunction (SemanticVariable ()) (SemanticVariable ()))
    constructor -> Just (void constructor)

implementationCandidates ::
  ScopeCapabilityFacts ->
  CapabilityId ->
  SemanticType NominalType variable ->
  [ImplementationTemplate]
implementationCandidates facts capability target =
  case implementationKey capability target of
    Nothing -> []
    Just key -> Map.elems (Map.findWithDefault Map.empty key (scopeImplementationIndex facts))

freshImplementation ::
  (Monad m) =>
  ImplementationTemplate ->
  Trial.StateT SolverState m InstantiatedScheme
freshImplementation template = Trial.state (instantiateScheme absurd IntMap.empty (implementationScheme template))

matchImplementationHead ::
  ExpressionType ->
  ImplementationTemplate ->
  Trial.StateT SolverState Maybe InstantiatedScheme
matchImplementationHead target template = do
  result <- freshImplementation template
  Trial.StateT (either (const Nothing) (Just . ((),)) . unifyTypes (instantiatedType result) target)
  pure result

implementationsOverlap :: SolverState -> ImplementationTemplate -> ImplementationTemplate -> Bool
implementationsOverlap state left right =
  implementationCapability left == implementationCapability right
    && isJust (Trial.execStateT trial state)
  where
    trial = do
      leftInstance <- freshImplementation left
      _ <- matchImplementationHead (instantiatedType leftInstance) right
      pure ()

-- All transitively imported implementation support is co-visible at the entry.
-- Check each distinct pair once there, retaining per-module lookup visibility.
validateImplementationCoherence :: SourceUnitOwner -> ScopeCapabilityFacts -> Either Diagnostic ()
validateImplementationCoherence owner facts =
  {-# SCC "jazz-stage:implementation-coherence" #-}
  case collisions of
    [] -> Right ()
    right : _ ->
      Left $
        mkInvalidCapabilityDeclarationError
          (implementationSpan right)
          (OverlappingImplementations (renderCapabilityIdIn owner (implementationCapability right)))
  where
    collisions =
      [ right
      | bucket <- Map.elems (scopeImplementationIndex facts),
        left : rest <- tails (Map.elems bucket),
        right <- rest,
        implementationsOverlap initialSolverState left right
      ]
