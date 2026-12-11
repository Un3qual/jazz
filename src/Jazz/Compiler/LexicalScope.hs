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
    checkInitializationCycles,
    reachableScopeBindingIds,
    closeBindingUses,
  )
where

import Data.Foldable (find)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import Data.Monoid (Endo)
import Data.Set (Set)
import qualified Data.Set as Set
import Jazz.Compiler.AST
import Jazz.Compiler.CheckedSyntax
import Jazz.Compiler.Diagnostics (Diagnostic, mkDeclarationDiagnostic, setDiagnosticPrimarySpan)
import Jazz.Compiler.Diagnostics.Cause (DeclarationErrorCause (InitializationCycle))
import Jazz.Compiler.Identity
  ( BinderId,
    ResolvedReference (..),
    ResolvedWarning,
    SelectedOccurrence (..),
    binderIdentity,
    selectedReference,
  )
import Jazz.Compiler.Invariant (requireInvariant)
import Jazz.Compiler.Name (Name (GeneratedName), identifierText)

-- Captures/type dependencies include every lexical occurrence; reachable uses
-- omit dead nested closures. Strict demands identify candidate initialization
-- cycles; checking knows which binding bodies need dictionary arguments.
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
  (ReferenceSummary, ResolvedScope, Set BinderId, Maybe Diagnostic)
summarizeScope allLocalBinders additional results actions terminal = (free, scope, reachable, definiteCycle)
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
          scopeReachableUses = reachable,
          scopeInitializationCandidates = cycles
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
    strictComponents = [keys | (True, keys) <- dependencySCCs strictDependencies]
    cycles = IntSet.fromList [first | first : _ <- strictComponents]
    -- Cycles of unsigned expressions with only internal references and
    -- constructors such as lists/tuples cannot acquire dictionary parameters.
    definiteCycle =
      case IntSet.lookupMin cycles of
        Just earliest
          | keys : _ <- [keys | keys@(first : _) <- strictComponents, first == earliest],
            let local = Set.fromList (map (bindingId . bindingAt) keys),
            all (isUnconstrained local . bindingAt) keys ->
              Just (initializationCycleDiagnostic (bindingAt earliest))
        _ -> Nothing
    bindingAt key = requireInvariant "missing cycle binding" (IntMap.lookup key entries)
    isUnconstrained local binding =
      isNothing (resolvedBindingSignature binding) && needsNoEvidence local (resolvedBindingExpression binding)
    needsNoEvidence local expression = case expression of
      EVar _ occurrence
        | LexicalReference binder <- selectedReference occurrence -> Set.member binder local
      ELit {} -> True
      EList _ values -> all (needsNoEvidence local) values
      ETuple _ values -> all (needsNoEvidence local) values
      _ -> False
    executes binding = case resolvedBindingExpression binding of
      EFunction {} -> False
      _ -> True

checkInitializationCycles ::
  IntSet -> NonEmpty ResolvedBinding -> [(NodeId, CheckedBinding)] -> Maybe Diagnostic
checkInitializationCycles candidates members checked
  | IntSet.null candidates = Nothing
  | not (any ((`IntSet.member` candidates) . bindingKey) members) = Nothing
  | otherwise = initializationCycleDiagnostic <$> find ((`Set.member` cyclic) . bindingId) members
  where
    cyclic =
      Set.fromList
        [ binder
        | CyclicSCC component <- stronglyConnComp dependencies,
          binder <- component
        ]
    dependencies =
      [ (binder, binder, Set.toList (eagerBindingReferences binding))
      | (_, binding) <- checked,
        let binder = checkedBinder binding
      ]

initializationCycleDiagnostic :: ResolvedBinding -> Diagnostic
initializationCycleDiagnostic binding =
  setDiagnosticPrimarySpan (workLocation (resolvedBindingSite binding)) $
    mkDeclarationDiagnostic (InitializationCycle (identifierText (resolvedBindingName binding)))

eagerBindingReferences :: CheckedBinding -> Set BinderId
eagerBindingReferences binding
  | null (checkedIncomingEvidence binding) = eagerReferences (checkedBindingBody binding)
  | otherwise = Set.empty

-- Revisit only candidate cycles. Keep the same bounded demand rule as resolution:
-- branch bodies and ordinary function calls may reenter a cell at runtime.
eagerReferences :: CheckedExpr -> Set BinderId
eagerReferences expression = case checkedForm expression of
  CheckedReference (LexicalReference binder) _ -> Set.singleton binder
  CheckedApply function argument -> appliedReferences function <> eagerReferences argument
  CheckedList values -> foldMap eagerReferences values
  CheckedTuple values -> foldMap eagerReferences values
  CheckedIf condition _ _ -> eagerReferences condition
  CheckedCase scrutinee _ -> eagerReferences scrutinee
  CheckedBlock scope ->
    foldMap eagerBindingReferences (checkedBindings scope)
      <> foldMap (foldMap eagerReferences) (checkedActions scope)
      <> foldMap eagerReferences (checkedResult scope)
  _ -> Set.empty
  where
    -- A generated section capture applies one parameter immediately.
    appliedReferences function = case checkedForm function of
      CheckedFunction (CheckedParameter _ _ (Just (GeneratedName _)) :| []) (CheckedRow _ Nothing body :| []) ->
        eagerReferences body
      _ -> eagerReferences function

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
