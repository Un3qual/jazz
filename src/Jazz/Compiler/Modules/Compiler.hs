{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Jazz.Compiler.Modules.Compiler
  ( buildModuleProgram,
    buildSourceProgram,
    diagnoseModuleProgram,
    diagnoseSourceProgram,
    BuildResult (..),
    buildDiagnostics,
    CompiledProgram,
    compiledExecutable,
    compiledDiagnostics,
    lowerChecked,
  )
where

import Control.DeepSeq (NFData (..))
import Control.Exception (evaluate)
import Control.Monad (foldM, void)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE, withExceptT)
import Control.Monad.Trans.State.Strict (State, runState)
import Data.Bifunctor (first)
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import Data.Maybe (maybeToList)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Void (Void)
import GHC.Generics (Generic)
import Jazz.Compiler.CheckedSyntax (CheckedDeclaration, CheckedEvidence, CheckedScope)
import Jazz.Compiler.Checking
  ( CheckedModule,
    checkResolvedModule,
    checkedModuleDeclarations,
    checkedModuleEvidence,
    checkedModuleInterface,
    checkedModuleScope,
    validateModuleCoherence,
  )
import Jazz.Compiler.Checking.Result (CheckResult (..), checkDiagnostics)
import Jazz.Compiler.Diagnostics
import Jazz.Compiler.Diagnostics.Catalog (WarningCategory (UnusedBinding))
import Jazz.Compiler.Diagnostics.Warnings (WarningSettings, applyWarningPolicy, isWarningEnabled)
import Jazz.Compiler.Identity (ResolvedReference)
import Jazz.Compiler.Invariant (invariantFailure, requireInvariant)
import Jazz.Compiler.LexicalScope (reachableScopeBindingIds)
import Jazz.Compiler.Lowering
import Jazz.Compiler.Modules.Identity
  ( ModulePath,
    SourceFile,
    SourceUnitOwner (..),
    mkSourceFile,
    moduleIdentity,
    sourceUnitOwnerPath,
  )
import Jazz.Compiler.Modules.ImportScope (dependencyImportInterface)
import Jazz.Compiler.Modules.Interface
import Jazz.Compiler.Modules.Resolved
import qualified Jazz.Compiler.Modules.Resolver as Resolver
import Jazz.Compiler.Prelude (PreludeSource, preparePrelude)
import Jazz.Compiler.Profiling (CompilerStage (..), withCompilerStage, withCompilerStageResult)
import Jazz.Compiler.Runtime.Executable
import Jazz.Compiler.SemanticDeclarations (DeclarationEnvironment (..))
import Jazz.Compiler.SourceRead (SourceRead (..))
import Jazz.Compiler.SourceUnit
import Jazz.Compiler.Validation.BindingWarnings (PendingUnused, applyExternalUses, pendingUnused, remainingWarnings)

type ModuleLowering =
  CheckedEvidence -> [CheckedDeclaration] -> CheckedScope Maybe -> State ProgramLoweringState LoweredScope

lowerChecked :: ModuleLowering -> CheckedModule -> State ProgramLoweringState LoweredScope
lowerChecked lower checked =
  lower (checkedModuleEvidence checked) (checkedModuleDeclarations checked) (checkedModuleScope checked)

-- Solver, frontend and per-module linking work never escape publication.
data CompiledProgram
  = CompiledProgram
      [Diagnostic]
      ExecutableProgram
  deriving stock (Generic)
  deriving anyclass (NFData)

compiledDiagnostics :: CompiledProgram -> [Diagnostic]
compiledDiagnostics (CompiledProgram diagnostics _) = diagnostics

compiledExecutable :: CompiledProgram -> ExecutableProgram
compiledExecutable (CompiledProgram _ executable) = executable

instance Show CompiledProgram where
  showsPrec _ _ = showString "CompiledProgram"

data BuildResult = BuildRejected [Diagnostic] | BuildSucceeded CompiledProgram
  deriving stock (Generic, Show)
  deriving anyclass (NFData)

buildDiagnostics :: BuildResult -> [Diagnostic]
buildDiagnostics (BuildRejected diagnostics) = diagnostics
buildDiagnostics (BuildSucceeded compiled) = compiledDiagnostics compiled

data BuildState = BuildState
  { builtModules :: Map.Map ModulePath (Maybe ModuleInterface),
    builtOrderRev :: [LoweredScope],
    builtDiagnosticsRev :: [[Diagnostic]],
    builtLowering :: Maybe ProgramLoweringState,
    builtPendingUnused :: !(Maybe PendingUnused)
  }

data Ambient = Ambient !ModuleNames !(DeclarationEnvironment Void)

type Build = ExceptT [Diagnostic] IO

type ProgramBuild = BuildState -> Build (SourceUnitOwner, BuildState)

buildModuleProgram ::
  WarningSettings ->
  PreludeSource ->
  Resolver.ModuleResolutionConfig ->
  ModulePath ->
  (FilePath -> IO SourceRead) ->
  IO BuildResult
buildModuleProgram settings source config entry load =
  runBuild (Just initialLoweringState) BuildRejected completeExecutable (moduleProgram settings source config entry load)

diagnoseModuleProgram ::
  WarningSettings ->
  PreludeSource ->
  Resolver.ModuleResolutionConfig ->
  ModulePath ->
  (FilePath -> IO SourceRead) ->
  IO [Diagnostic]
diagnoseModuleProgram settings source config entry load =
  runBuild Nothing id (\_ reports -> reports) (moduleProgram settings source config entry load)

moduleProgram ::
  WarningSettings ->
  PreludeSource ->
  Resolver.ModuleResolutionConfig ->
  ModulePath ->
  (FilePath -> IO SourceRead) ->
  ProgramBuild
moduleProgram settings source config entry load initial = do
  prepared <- exceptOne (preparePrelude source)
  let inputs = (emptyCompileInputs settings) {compileInputExternalUses = Nothing}
  (ambient, initialized) <- compilePrelude lowerScopeDefinitions inputs prepared initial
  let pending = case prepared of
        ResolvedPrelude False resolved
          | isWarningEnabled settings UnusedBinding ->
              pendingUnused (resolvedModuleRoot resolved) (resolvedModuleScope resolved)
        _ -> Nothing
      ready = initialized {builtPendingUnused = pending}
  finished <- visitModule settings config ambient load Nothing Set.empty [] entry ready
  pure (NamedSourceUnit entry, finished)

-- Once the entry resolves, every consumer is known, even if checking the
-- entry subsequently fails. Incomplete graphs never reach this point.
finishPreludeWarnings :: WarningSettings -> BuildState -> BuildState
finishPreludeWarnings settings state
  | Just pending <- builtPendingUnused state,
    prelude : modules <- reverse (builtDiagnosticsRev state) =
      let late = map (applyWarningPolicy settings) (remainingWarnings pending)
          reports = sortWarnings (prelude <> late)
       in state {builtDiagnosticsRev = reverse (reports : modules), builtPendingUnused = Nothing}
  | otherwise = state

buildSourceProgram :: SourceFile -> WarningSettings -> PreludeSource -> Text -> IO BuildResult
buildSourceProgram file settings source text =
  runBuild (Just initialLoweringState) BuildRejected completeExecutable (sourceProgram file settings source text)

diagnoseSourceProgram :: SourceFile -> WarningSettings -> PreludeSource -> Text -> IO [Diagnostic]
diagnoseSourceProgram file settings source text =
  runBuild Nothing id (\_ reports -> reports) (sourceProgram file settings source text)

sourceProgram :: SourceFile -> WarningSettings -> PreludeSource -> Text -> ProgramBuild
sourceProgram file settings source text initial = do
  prepared <- exceptOne (preparePrelude source)
  unit <- exceptOne (prepareSource (StandaloneInput file) text)
  resolved <- resolve (Resolver.resolveStandaloneModule (preludeNames prepared) unit)
  let inputs = emptyCompileInputs settings
      used = reachableScopeBindingIds (resolvedModuleExportedBindings resolved) (resolvedModuleScope resolved)
  (ambient, initialized) <-
    compilePrelude lowerScope (inputs {compileInputExternalUses = Just used}) prepared initial
  let Ambient _ imported = ambient
  (interface, checked) <- compileModule lowerScope inputs False imported resolved initialized
  let finished = publishModule (resolvedModulePath resolved) interface checked
  pure (StandaloneSourceUnit (resolvedModulePath resolved), finished)

runBuild ::
  Maybe ProgramLoweringState ->
  ([Diagnostic] -> result) ->
  (BuildState -> [Diagnostic] -> result) ->
  ProgramBuild ->
  IO result
runBuild emission rejected completed action =
  either rejected (uncurry (finishProgram rejected completed))
    <$> runExceptT (action (BuildState Map.empty [] [] emission Nothing))

exceptOne :: Either Diagnostic value -> Build value
exceptOne = except . first (: [])

buildReports :: BuildState -> [Diagnostic]
buildReports = concat . reverse . builtDiagnosticsRev

preserveBuildReports :: BuildState -> Build value -> Build value
preserveBuildReports state = withExceptT (buildReports state <>)

resolve :: Either Diagnostic ResolvedModule -> Build ResolvedModule
resolve action =
  ExceptT $
    first (: [])
      <$> withCompilerStageResult ModuleResolutionStage (evaluate . rnf) (pure action)

compilePrelude :: ModuleLowering -> CompileInputs -> ResolvedPrelude -> BuildState -> Build (Ambient, BuildState)
compilePrelude lower inputs prepared state = case prepared of
  NoResolvedPrelude -> pure (Ambient mempty mempty, state)
  ResolvedPrelude bundled resolved -> do
    (result, checked) <- compileModule lower inputs bundled mempty resolved state
    case result of
      Nothing -> throwE (buildReports checked)
      Just interface ->
        pure
          ( Ambient (resolvedModuleNames resolved) (interfaceEnvironment interface),
            checked
          )

-- Only public facts and successful code escape; no whole-interface deep force.
compileModule ::
  ModuleLowering ->
  CompileInputs ->
  Bool ->
  DeclarationEnvironment Void ->
  ResolvedModule ->
  BuildState ->
  Build (Maybe ModuleInterface, BuildState)
compileModule lower inputs hidden imported resolved state@BuildState {builtOrderRev = earlier} = lift $
  withCompilerStage ModuleCompilationStage $ do
    let result = checkResolvedModule inputs hidden imported resolved
        reports = checkDiagnostics result
        next = state {builtDiagnosticsRev = reports : builtDiagnosticsRev state}
    rnf reports `seq` case result of
      CheckRejected _ -> pure (Nothing, next)
      CheckComplete _ checked -> do
        let interface = checkedModuleInterface checked
        interface `seq` case builtLowering state of
          Nothing -> pure (Just interface, next)
          Just initial -> do
            let (scope, final) = runState (lowerChecked lower checked) initial
                links = (loweredScopeBoundReferences scope, loweredScopeRequiredReferences scope)
            -- The entry is emitted last. Every earlier scope contributes only
            -- the definitions and actions that lowering actually prepared.
            loweredScopeCode scope `seq`
              rnf links `seq`
                pure (Just interface, next {builtLowering = Just final, builtOrderRev = scope : earlier})

visitModule ::
  WarningSettings ->
  Resolver.ModuleResolutionConfig ->
  Ambient ->
  (FilePath -> IO SourceRead) ->
  Maybe SourceSpan ->
  Set.Set ModulePath ->
  [(ModulePath, Maybe SourceSpan)] ->
  ModulePath ->
  BuildState ->
  Build BuildState
visitModule settings config ambient@(Ambient facts imported) load at active stack path state
  | Map.member path (builtModules state) = pure state
  | Set.member path active =
      preserveBuildReports state (exceptOne (Left (Resolver.mkCycleError path stack at)))
  | otherwise = do
      unit <- preserveBuildReports state $ do
        (sourcePath, text) <-
          ExceptT $
            first (\diagnostic -> [maybe id setDiagnosticPrimarySpan at diagnostic])
              <$> Resolver.loadModuleSource config profiledLoad (map fst stack) path
        exceptOne (prepareSource (ModuleInput (moduleIdentity path (mkSourceFile sourcePath))) text)
      let (spans, dependenciesRev) = foldl' rememberDependency (Map.empty, []) (sourceUnitImports unit)
      checked <- foldM visitDependency state (Map.toAscList spans)
      let lookupDependency dependency =
            (,) dependency
              <$> requireInvariant
                "dependency has no build outcome"
                (Map.lookup dependency (builtModules checked))
      case traverse lookupDependency (reverse dependenciesRev) of
        Nothing -> pure (checked {builtModules = Map.insert path Nothing (builtModules checked)})
        Just available -> do
          resolved <-
            preserveBuildReports checked $
              resolve $
                Resolver.resolveModule
                  facts
                  ( Map.fromList
                      [(dependency, interfaceNames value) | (dependency, value) <- available]
                  )
                  unit
          let scope = resolvedModuleImportScope resolved
              selected = imported <> foldMap (uncurry (dependencyImportInterface scope)) available
              uses = reachableScopeBindingIds (resolvedModuleExportedBindings resolved) (resolvedModuleScope resolved)
              pending = builtPendingUnused checked >>= applyExternalUses uses
              updated = checked {builtPendingUnused = pending}
              (lower, ready) = case stack of
                [] -> (lowerScope, finishPreludeWarnings settings updated)
                _ -> (lowerScopeDefinitions, updated)
          (interface, finished) <- compileModule lower (emptyCompileInputs settings) False selected resolved ready
          pure (publishModule path interface finished)
  where
    childActive = Set.insert path active
    childStack = (path, at) : stack
    visitDependency current (dependency, spanValue) =
      visitModule settings config ambient load (Just spanValue) childActive childStack dependency current

    profiledLoad sourcePath =
      withCompilerStageResult SourceLoadingStage forceSource (load sourcePath)
    forceSource (SourceLoaded source) = void (evaluate source)
    forceSource _ = pure ()

-- Visit structurally, then merge interfaces in first-authored order.
rememberDependency ::
  (Map.Map ModulePath SourceSpan, [ModulePath]) ->
  ModuleImport ->
  (Map.Map ModulePath SourceSpan, [ModulePath])
rememberDependency previous@(spans, dependencies) declaration =
  case Map.insertLookupWithKey (\_ _ earlier -> earlier) dependency (moduleImportSpan declaration) spans of
    (Nothing, updated) -> (updated, dependency : dependencies)
    (Just _, _) -> previous
  where
    dependency = importedModule declaration

publishModule :: ModulePath -> Maybe ModuleInterface -> BuildState -> BuildState
publishModule path result state@BuildState {builtModules = modules} =
  state {builtModules = Map.insert path result modules}

finishProgram ::
  ([Diagnostic] -> result) ->
  (BuildState -> [Diagnostic] -> result) ->
  SourceUnitOwner ->
  BuildState ->
  result
finishProgram rejected completed owner state
  | any isErrorDiagnostic diagnostics = rejected diagnostics
  | otherwise = case Map.lookup entry (builtModules state) of
      Just (Just entryInterface)
        | Left diagnostic <- validateModuleCoherence owner entryInterface ->
            rnf diagnostic `seq` rejected (diagnostics <> [diagnostic])
        | otherwise -> rnf diagnostics `seq` completed state diagnostics
      _ -> invariantFailure "successful compilation has no checked entry"
  where
    entry = sourceUnitOwnerPath owner
    diagnostics = buildReports state

completeExecutable :: BuildState -> [Diagnostic] -> BuildResult
completeExecutable state diagnostics = case builtOrderRev state of
  [] -> invariantFailure "missing executable entry scope"
  entry : earlier ->
    let lowering = requireInvariant "missing program lowering state" (builtLowering state)
        executable = assembleProgram (loweringAddresses lowering) (reverse earlier) entry
     in executable `seq` BuildSucceeded (CompiledProgram diagnostics executable)

assembleProgram ::
  Map.Map ResolvedReference RuntimeAddress ->
  [LoweredScope] ->
  LoweredScope ->
  ExecutableProgram
assembleProgram addresses earlier entry =
  let scopes = earlier <> [entry]
      code = map loweredScopeCode scopes
      entryCode = loweredScopeCode entry
      actions = concatMap (scopeWork . loweredScopeCode) earlier <> scopeActions entryCode
      final = scopeFinal entryCode
      scope = ScopeCode (concatMap scopeBindings code) (concatMap scopeDeclarations code) actions final
      available = foldMap loweredScopeBoundReferences scopes
      required = foldMap loweredScopeRequiredReferences scopes
      missing = required IntSet.\\ available
   in if IntSet.null missing
        then
          -- Each emitted element is already closed. Materialize the new
          -- containers so their concat/projection thunks cannot retain modules.
          let containers =
                spine (scopeBindings scope) `seq`
                  spine (scopeDeclarations scope) `seq`
                    foldr closeAction () actions `seq`
                      maybe () (\body -> body `seq` ()) final
           in containers `seq` ExecutableProgram scope
        else
          invariantFailure
            ( "missing executable module link: "
                <> show (missing, Map.keysSet (Map.filter (`IntSet.member` missing) addresses))
            )
  where
    spine = foldr (\value rest -> value `seq` rest) ()
    closeAction action rest = case action of
      Initialize reference -> reference `seq` rest
      Execute body -> body `seq` rest
    scopeWork scope = scopeActions scope <> map Execute (maybeToList (scopeFinal scope))
