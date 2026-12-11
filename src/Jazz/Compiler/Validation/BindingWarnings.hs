-- | Build binding warning facts during resolution and finish late use eligibility.
module Jazz.Compiler.Validation.BindingWarnings (bindingWarnings, shadowingWarnings, unusedBindingWarnings) where

import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Jazz.Compiler.AST
  ( ResolvedBinding (..),
    ResolvedScope (scopeWarnings),
    WorkSite (workLocation),
  )
import Jazz.Compiler.Diagnostics
import Jazz.Compiler.Diagnostics.Catalog (WarningCategory (..))
import Jazz.Compiler.Diagnostics.Warnings (WarningSettings, isWarningEnabled)
import Jazz.Compiler.Identity
import Jazz.Compiler.LexicalScope (reachableScopeBindingIds)
import Jazz.Compiler.Name (ResolvedName, resolvedNameMemberText)

bindingWarnings ::
  WarningSettings ->
  Set BinderId ->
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
    rootUses
      | Set.null externalUses = Set.empty
      | otherwise = reachableScopeBindingIds externalUses scope
    finish warning = case warning of
      ShadowingWarning previous diagnostic
        | shadowing,
          declarationKind previous /= ParameterDeclaration,
          Just (declarationScope previous) /= hiddenRoot ->
            Just diagnostic
        | otherwise -> Nothing
      UnusedWarning warningScope binder diagnostic
        | unused,
          not (warningScope == root && (Just root == hiddenRoot || Set.member binder rootUses)) ->
            Just diagnostic
        | otherwise -> Nothing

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
