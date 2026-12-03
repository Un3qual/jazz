{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

-- | Build explicit lexical scopes once; retain base reachability for late roots.
-- Name resolution supplies identities once; these helpers never look up names.
module Jazz.Compiler.LexicalScope
  ( ReferenceSummary (..),
    captureReference,
    withoutCaptureBinders,
    withoutStrictReferences,
    summarizeScope,
    reachableScopeBindingIds,
  )
where

import Data.Graph (SCC (..), stronglyConnComp)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Data.List (sort)
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Monoid (Endo)
import Data.Set (Set)
import qualified Data.Set as Set
import Jazz.Compiler.AST
import Jazz.Compiler.Identity
  ( BinderId,
    ResolvedReference (..),
    ResolvedWarning,
    SelectedOccurrence (..),
    binderIdentity,
    selectedReference,
  )
import Jazz.Compiler.Invariant (requireInvariant)

-- Captures/type dependencies include every lexical occurrence; reachable uses
-- omit dead nested closures. Strict demands are the bounded initialization rule,
-- not a call graph. Resolution rejects strict initialization cycles from this same summary.
data ReferenceSummary = ReferenceSummary
  { lexicalReferences :: Set BinderId,
    reachableReferences :: Set BinderId,
    strictReferences :: Set BinderId,
    referenceWarnings :: Endo [ResolvedWarning]
  }

instance Semigroup ReferenceSummary where
  ReferenceSummary lc lr ls ld <> ReferenceSummary rc rr rs rd =
    ReferenceSummary (lc <> rc) (lr <> rr) (ls <> rs) (ld <> rd)

instance Monoid ReferenceSummary where
  mempty = ReferenceSummary mempty Set.empty Set.empty mempty

captureReference :: SelectedOccurrence -> ReferenceSummary
captureReference occurrence = case selectedReference occurrence of
  LexicalReference binder ->
    let references = Set.singleton binder
     in ReferenceSummary references references references mempty
  _ -> mempty

withoutCaptureBinders :: Set BinderId -> ReferenceSummary -> ReferenceSummary
withoutCaptureBinders bound summary =
  summary
    { lexicalReferences = lexicalReferences summary Set.\\ bound,
      reachableReferences = reachableReferences summary Set.\\ bound,
      strictReferences = strictReferences summary Set.\\ bound
    }

withoutStrictReferences :: ReferenceSummary -> ReferenceSummary
withoutStrictReferences summary = summary {strictReferences = Set.empty}

-- Only value bindings enter dependency analysis; actions already retain source order.
summarizeScope ::
  Set BinderId ->
  ReferenceSummary ->
  [(ReferenceSummary, ResolvedBinding)] ->
  [ScopeAction (Expr 'Resolved)] ->
  Maybe (Expr 'Resolved) ->
  (ReferenceSummary, ResolvedScope, Set BinderId, IntSet)
summarizeScope allLocalBinders additional results actions terminal = (free, scope, reachable, cycles)
  where
    entries = IntMap.fromList [(bindingKey binding, binding) | (_, binding) <- results]
    indices = Map.fromList [(bindingId binding, bindingKey binding) | (_, binding) <- results]
    references select = IntMap.fromList [(bindingKey binding, select refs) | (refs, binding) <- results]
    localDependencies = IntMap.map $ \binders ->
      IntSet.fromList [key | binder <- Set.toList binders, Just key <- [Map.lookup binder indices]]
    group (recursive, keys) =
      BindingGroup recursive $
        NonEmpty.fromList
          [requireInvariant "missing scope binding" (IntMap.lookup key entries) | key <- keys]
    scope =
      ResolvedScope
        { scopeGroups = map group (dependencySCCs (localDependencies (references lexicalReferences))),
          scopeSteps = actions,
          scopeResult = terminal,
          scopeBindingUses = remainingUses,
          scopeWarnings = [],
          scopeReachableUses = reachable
        }
    bindingUses = Map.fromList [(bindingId binding, reachableReferences refs) | (refs, binding) <- results]
    roots =
      reachableReferences additional
        <> Set.unions [reachableReferences refs | (refs, binding) <- results, executes binding]
    closed = closeBindingUses bindingUses Set.empty roots
    remainingUses = Map.withoutKeys bindingUses closed
    -- Force pruning with a demanded nonempty base; leave an unused graph lazy.
    reachable
      | Set.null closed = closed
      | otherwise = remainingUses `seq` closed
    free =
      (withoutCaptureBinders allLocalBinders (additional <> foldMap fst results))
        { reachableReferences = reachable Set.\\ Map.keysSet indices
        }
    strictDependencies = localDependencies (references strictReferences)
    cycles = IntSet.fromList [first | (True, first : _) <- dependencySCCs strictDependencies]
    executes binding = case resolvedBindingExpression binding of
      EFunction {} -> False
      _ -> True

bindingKey :: ResolvedBinding -> Int
bindingKey = (\(NodeId key) -> key) . workIdentity . resolvedBindingSite

bindingId :: ResolvedBinding -> BinderId
bindingId = binderIdentity . resolvedBindingBinder

-- The SCC library orders dependencies before their users. Independent checking
-- order has no language meaning; source execution order is retained separately.
dependencySCCs :: IntMap IntSet -> [(Bool, [Int])]
dependencySCCs dependencies =
  map
    members
    (stronglyConnComp [(index, index, IntSet.toList deps) | (index, deps) <- IntMap.toList dependencies])
  where
    members (AcyclicSCC index) = (False, [index])
    members (CyclicSCC indices) = (True, sort indices)

-- The base is closed; only unvisited bindings remain for late roots.
reachableScopeBindingIds :: Set BinderId -> ResolvedScope -> Set BinderId
reachableScopeBindingIds externalUses scope =
  let base = scopeReachableUses scope
   in closeBindingUses (scopeBindingUses scope) base (externalUses Set.\\ base)

closeBindingUses ::
  Map.Map BinderId (Set BinderId) -> Set BinderId -> Set BinderId -> Set BinderId
closeBindingUses uses = visit
  where
    visit seen pending = case Set.minView pending of
      Nothing -> seen
      Just (binder, rest) ->
        let visited = Set.insert binder seen
         in visit visited (rest <> (Map.findWithDefault Set.empty binder uses Set.\\ visited))
