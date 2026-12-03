-- | Semantic checking and publication, completed before structural lowering.
module Jazz.Compiler.Checking
  ( CheckedModule,
    checkedModuleScope,
    checkedModuleDeclarations,
    checkedModuleEvidence,
    checkedModuleInterface,
    checkResolvedModule,
    validateModuleCoherence,
  )
where

import Control.DeepSeq (rnf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Void (Void, absurd)
import Jazz.Compiler.AST
  ( BindingGroup (..),
    ResolvedNominal,
    ResolvedScope (..),
  )
import Jazz.Compiler.CheckedSyntax
  ( CheckedDeclaration,
    CheckedEvidence,
    CheckedScope,
  )
import Jazz.Compiler.Checking.Result (CheckResult (..))
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    isErrorDiagnostic,
  )
import Jazz.Compiler.Diagnostics.Warnings (applyWarningPolicy)
import Jazz.Compiler.Identity
  ( BinderId (..),
    Declaration (..),
    ResolvedReference (CapabilityMethodReference, LexicalReference),
  )
import Jazz.Compiler.Invariant (invariantFailure)
import Jazz.Compiler.Modules.Exports (exportTargets)
import Jazz.Compiler.Modules.Identity
  ( ModulePath,
    SourceUnitOwner (NamedSourceUnit),
    renderModulePath,
    sourceUnitOwnerPath,
  )
import Jazz.Compiler.Modules.Interface
  ( CompileInputs (..),
    ModuleEntry (..),
    ModuleInterface,
    interfaceCapabilities,
    publishModuleInterface,
  )
import Jazz.Compiler.Modules.Resolved
  ( ResolvedModule,
    resolvedModuleDeclarations,
    resolvedModuleNames,
    resolvedModuleNamesContext,
    resolvedModuleOwner,
    resolvedModuleRoot,
    resolvedModuleScope,
  )
import Jazz.Compiler.Modules.Resolver.NameScope (NameResolution (nameResolutionSourceOwner))
import Jazz.Compiler.SemanticDeclarations (DeclarationEnvironment (..), ScopeCapabilityFacts, SemanticBinding (MethodTypeBinding))
import Jazz.Compiler.SemanticFacts
  ( SemanticFactInvariantFailure (MissingExportScheme),
  )
import Jazz.Compiler.TypeInference.Capabilities
  ( validateImplementationCoherence,
  )
import Jazz.Compiler.TypeInference.Computation (runCheck)
import Jazz.Compiler.TypeInference.DeclarationHeaders (prepareModuleDeclarations)
import Jazz.Compiler.TypeInference.ModuleBindings
  ( closeModuleBinding,
  )
import Jazz.Compiler.TypeInference.State
  ( CheckContext (CheckContext),
    CheckState (..),
    EvidenceState (evidenceTerms),
    SolverState (solverSubstitution),
    initialCheckState,
    lookupClassMethod,
  )
import Jazz.Compiler.TypeInference.Terms (inferModuleScope)
import Jazz.Compiler.TypeInference.Types
  ( TypeEnv,
  )
import Jazz.Compiler.TypeRepresentation (InferenceVariable)
import Jazz.Compiler.Validation (firstValidationError)
import Jazz.Compiler.Validation.BindingWarnings (bindingWarnings)
import Jazz.Compiler.Validation.PatternCoverage (constructorInventoryFromBindings)

-- The constructor stays private; projections cannot forge or update a completed unit.
data CheckedModule = CheckedModule !(CheckedScope Maybe) ![CheckedDeclaration] !CheckedEvidence !ModuleInterface

checkedModuleScope :: CheckedModule -> CheckedScope Maybe
checkedModuleScope (CheckedModule scope _ _ _) = scope

checkedModuleDeclarations :: CheckedModule -> [CheckedDeclaration]
checkedModuleDeclarations (CheckedModule _ declarations _ _) = declarations

checkedModuleEvidence :: CheckedModule -> CheckedEvidence
checkedModuleEvidence (CheckedModule _ _ inputs _) = inputs

checkedModuleInterface :: CheckedModule -> ModuleInterface
checkedModuleInterface (CheckedModule _ _ _ interface) = interface

checkResolvedModule ::
  CompileInputs -> Bool -> DeclarationEnvironment Void -> ResolvedModule -> CheckResult CheckedModule
checkResolvedModule inputs hidden imported resolved =
  case forceScopeStructure scope `seq` inferModuleWork imported names (resolvedModuleDeclarations resolved) scope of
    -- Header checks run before runCheck; close their diagnostics here as well.
    Left diagnostic -> rnf diagnostic `seq` CheckRejected [diagnostic]
    Right ((body, nominal, environment), declarations, finalState)
      | Just diagnostic <-
          firstValidationError
            hiddenRoot
            (solverSubstitution (checkSolver finalState))
            (checkValidation finalState) ->
          rnf diagnostic `seq` CheckRejected [diagnostic]
      | otherwise ->
          let reports =
                {-# SCC "jazz-stage:validation" #-}
                map (applyWarningPolicy settings) $
                  bindingWarnings settings externalUses hiddenRoot node scope
           in rnf reports `seq`
                if any isErrorDiagnostic reports
                  then CheckRejected reports
                  else
                    let solver = checkSolver finalState
                        evidence = checkEvidence finalState
                        interface =
                          checkedSemanticFacts (sourceUnitOwnerPath owner) $
                            publishModuleInterface
                              facts
                              declarations
                              (declarationCapabilities imported)
                              ( closeExportValue
                                  (declarationValues imported)
                                  (declarationCapabilities declarations)
                                  environment
                                  solver
                              )
                        completedEvidence = evidenceTerms evidence
                        completed = rnf completedEvidence `seq` CheckedModule body nominal completedEvidence interface
                     in completed `seq` CheckComplete reports completed
  where
    node = resolvedModuleRoot resolved
    scope = resolvedModuleScope resolved
    facts = resolvedModuleNames resolved
    names = resolvedModuleNamesContext resolved
    owner = resolvedModuleOwner resolved
    settings = compileInputWarningSettings inputs
    hiddenRoot = if hidden then Just node else Nothing
    externalUses =
      compileInputExternalUses inputs
        <> Set.fromList
          [ binder
          | ModuleTerm key _ <- Map.elems (exportTargets (facts)),
            LexicalReference binder@(BinderId (binderOwner, _)) <- [declarationReference key],
            binderOwner == owner,
            NamedSourceUnit _ <- [owner]
          ]

-- Close owned scope views, without walking shared constructor inventories or bodies.
forceScopeStructure :: ResolvedScope -> ()
forceScopeStructure scope =
  foldr forceGroup () (scopeGroups scope) `seq`
    foldr seq () (scopeSteps scope) `seq`
      foldr seq () (scopeResult scope) `seq`
        rnf (scopeBindingUses scope, scopeReachableUses scope) `seq`
          foldr seq () (scopeWarnings scope)
  where
    forceGroup (BindingGroup _ members) rest = foldr seq rest members

checkedSemanticFacts :: (Show failure) => ModulePath -> Either failure value -> value
checkedSemanticFacts owner result = case result of
  Left failure ->
    invariantFailure
      ("semantic fact invariant failure in " <> Text.unpack (renderModulePath owner) <> ": " <> show failure)
  Right value -> value

inferModuleWork ::
  DeclarationEnvironment Void ->
  NameResolution ->
  [ResolvedNominal] ->
  ResolvedScope ->
  Either
    Diagnostic
    ((CheckedScope Maybe, [CheckedDeclaration], TypeEnv), DeclarationEnvironment InferenceVariable, CheckState)
inferModuleWork inputs names nominal scope =
  {-# SCC "jazz-stage:type-inference" #-}
  do
    prepared <-
      prepareModuleDeclarations
        names
        nominal
        (fmap absurd inputs)
    let preparedEnvironment = declarationValues prepared
        declarations = prepared {declarationValues = Map.empty}
        context =
          CheckContext
            (nameResolutionSourceOwner names)
            names
            declarations
            (constructorInventoryFromBindings preparedEnvironment)
            Nothing
        action = inferModuleScope preparedEnvironment nominal scope
    (value, wanted, final) <- runCheck context initialCheckState action
    if Seq.null wanted
      then pure (value, declarations, final)
      else invariantFailure "internal inference invariant: unclosed root requirements"

-- Whole-program assembly validates all co-visible implementation support.
validateModuleCoherence :: SourceUnitOwner -> ModuleInterface -> Either Diagnostic ()
validateModuleCoherence owner interface =
  validateImplementationCoherence owner (interfaceCapabilities interface)

closeExportValue ::
  Map ResolvedReference (SemanticBinding Void) ->
  ScopeCapabilityFacts ->
  TypeEnv ->
  SolverState ->
  Declaration ->
  Either SemanticFactInvariantFailure (SemanticBinding Void)
closeExportValue imported capabilities environment solver declaration =
  case declarationReference declaration of
    reference@(CapabilityMethodReference capability method) ->
      case lookupClassMethod capabilities (capability, method) of
        Just _ -> Right (MethodTypeBinding (capability, method))
        Nothing -> Left (MissingExportScheme reference)
    reference -> case Map.lookup reference imported of
      Just closed -> Right closed
      Nothing ->
        maybe
          (Left (MissingExportScheme reference))
          (closeModuleBinding solver reference)
          (Map.lookup reference environment)
