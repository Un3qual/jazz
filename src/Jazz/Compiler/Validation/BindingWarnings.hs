-- | Build binding warning facts during resolution and finish late use eligibility.
module Jazz.Compiler.Validation.BindingWarnings
  ( bindingWarnings,
    shadowingWarnings,
    unusedBindingWarnings,
    PendingUnused,
    pendingUnused,
    applyExternalUses,
    remainingWarnings,
  )
where

import Control.DeepSeq (deepseq)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Jazz.Compiler.AST
  ( ResolvedBinding (..),
    ResolvedScope (scopeBindingUses, scopeWarnings),
    WorkSite (workLocation),
  )
import Jazz.Compiler.Diagnostics
import Jazz.Compiler.Diagnostics.Catalog (WarningCategory (..))
import Jazz.Compiler.Diagnostics.Warnings (WarningSettings, isWarningEnabled)
import Jazz.Compiler.Identity
import Jazz.Compiler.LexicalScope (closeBindingUses, reachableScopeBindingIds)
import Jazz.Compiler.Name (ResolvedName, resolvedNameMemberText)

bindingWarnings ::
  WarningSettings ->
  Maybe (Set BinderId) ->
  Maybe NodeId ->
  NodeId ->
  ResolvedScope ->
  [Diagnostic]
bindingWarnings settings externalUses hiddenRoot root scope
  | unused || shadowing = sortWarnings (mapMaybe finish (scopeWarnings scope))
  | otherwise = []
  where
    unused = isWarningEnabled settings UnusedBinding
    shadowing = isWarningEnabled settings ShadowingOuterScope
    rootUses = fmap closeRoots externalUses
    closeRoots uses
      | Set.null uses = Set.empty
      | otherwise = reachableScopeBindingIds uses scope
    finish warning = case warning of
      ShadowingWarning previous diagnostic
        | shadowing,
          declarationKind previous /= ParameterDeclaration,
          Just (declarationScope previous) /= hiddenRoot ->
            Just diagnostic
        | otherwise -> Nothing
      UnusedWarning warningScope binder diagnostic
        | unused,
          not (warningScope == root && (Just root == hiddenRoot || maybe True (Set.member binder) rootUses)) ->
            Just diagnostic
        | otherwise -> Nothing

-- Keep only the pruned use graph and candidate reports while checking consumers.
-- The base uses were already closed when resolution created UnusedWarning.
data PendingUnused = PendingUnused !(Map.Map BinderId (Set BinderId)) !(Map.Map BinderId Diagnostic)

pendingUnused :: NodeId -> ResolvedScope -> Maybe PendingUnused
pendingUnused root scope
  | Map.null reports = Nothing
  | otherwise = (graph, reports) `deepseq` Just (PendingUnused graph reports)
  where
    graph = scopeBindingUses scope
    reports = Map.fromList [(binder, d) | UnusedWarning site binder d <- scopeWarnings scope, site == root]

applyExternalUses :: Set BinderId -> PendingUnused -> Maybe PendingUnused
applyExternalUses uses (PendingUnused graph reports)
  | Map.null remaining = Nothing
  | otherwise = Just $! PendingUnused (Map.withoutKeys graph reached) remaining
  where
    roots = Set.filter (`Map.member` reports) uses
    reached = closeBindingUses graph Set.empty roots
    remaining = Map.withoutKeys reports reached

remainingWarnings :: PendingUnused -> [Diagnostic]
remainingWarnings (PendingUnused _ reports) = Map.elems reports

unusedBindingWarnings ::
  NodeId -> Set BinderId -> ResolvedBinding -> [ResolvedWarning]
unusedBindingWarnings scope reachable (ResolvedBinding node target _ _) =
  [ UnusedWarning scope binder $
      setDiagnosticPrimaryLabel (workLocation node) BindingDeclaration $
        setDiagnosticSubject text $
          mkDeclarationDiagnostic (UnusedDeclaration text)
  | let binder = binderIdentity target,
    Set.notMember binder reachable
  ]
  where
    text = resolvedNameMemberText (declarationName (binderDeclaration target))

shadowingWarnings :: SourceSpan -> DeclarationSite -> Maybe DeclarationSite -> ResolvedName -> [ResolvedWarning]
shadowingWarnings at current previous name = case previous of
  Just prior
    | declarationScope current /= declarationScope prior ->
        [ ShadowingWarning prior $
            appendDiagnosticSecondaryLabel (declarationSpan prior) Previous $
              setDiagnosticPrimaryLabel at WarningSite $
                setDiagnosticSubject (resolvedNameMemberText name) $
                  mkDeclarationDiagnostic (OuterScopeShadowing (resolvedNameMemberText name))
        ]
  _ -> []
