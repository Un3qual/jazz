{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Source fixtures use the same normalization and resolution as the driver.
module Jazz.TestCore
  ( CompiledModule (..),
    compileResolvedModule,
    resolveFixture,
    resolveSourceFixture,
    resolveParsedModule,
    resolveModuleFixture,
    fixturePatternLiteral,
    moduleSpans,
    moduleReferences,
    moduleBinders,
    SourceEntry (..),
    sourceEntries,
    inventoryFixture,
    publishClosedFixture,
    fixtureNames,
  )
where

import Control.Monad.Trans.State.Strict (State)
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Void (Void)
import Jazz.Compiler.AST
import Jazz.Compiler.Checking (checkResolvedModule, checkedModuleInterface)
import Jazz.Compiler.Checking.Result (CheckResult (..))
import Jazz.Compiler.Diagnostics (Diagnostic, SourceSpan)
import Jazz.Compiler.Diagnostics.Render (renderDiagnostic)
import Jazz.Compiler.Diagnostics.Warnings (defaultWarningSettings)
import Jazz.Compiler.Identity (BinderId, Declaration (..), ResolvedBinder (..), ResolvedReference, declarationBinder, selectedReference)
import Jazz.Compiler.Literal (PatternLiteral)
import Jazz.Compiler.Lowering (LoweredScope, ProgramLoweringState, lowerScope)
import Jazz.Compiler.Modules.Compiler (lowerChecked)
import Jazz.Compiler.Modules.Exports (ExportTable, ModuleExport, exportTable)
import Jazz.Compiler.Modules.Identity
import Jazz.Compiler.Modules.Interface (ModuleInterface, emptyCompileInputs, publishModuleInterface)
import Jazz.Compiler.Modules.Resolved
import Jazz.Compiler.Modules.Resolver (resolveModule, resolveStandaloneModule, resolveUnit)
import Jazz.Compiler.Modules.Resolver.Imports (emptyImportScope)
import Jazz.Compiler.Modules.Resolver.NameScope (NameResolution, ResolutionContext (..), prepareNameResolution)
import Jazz.Compiler.SemanticDeclarations (DeclarationEnvironment (..), ScopeCapabilityFacts)
import Jazz.Compiler.SemanticFacts (SemanticFactInvariantFailure (MissingExportScheme))
import Jazz.Compiler.SourceUnit

-- Inspection fixtures keep both products of a single fully lowered unit.
data CompiledModule = CompiledModule
  { compiledModuleInterface :: !ModuleInterface,
    compiledModuleScope :: !LoweredScope
  }

compileResolvedModule ::
  DeclarationEnvironment Void -> ResolvedModule -> State ProgramLoweringState (CheckResult CompiledModule)
compileResolvedModule imported resolved =
  case checkResolvedModule (emptyCompileInputs defaultWarningSettings) False imported resolved of
    CheckRejected reports -> pure (CheckRejected reports)
    CheckComplete reports checked ->
      CheckComplete reports . CompiledModule (checkedModuleInterface checked) <$> lowerChecked lowerScope checked

fixtureNames :: SourceUnitOwner -> ModuleNames -> NameResolution
fixtureNames owner ambient =
  prepareNameResolution (ResolutionContext owner ambient emptyImportScope)

-- Fixtures supply already closed values; the production publisher still checks
-- every selected name and owns all materialization and private-support rules.
publishClosedFixture ::
  ModuleNames ->
  DeclarationEnvironment Void ->
  ScopeCapabilityFacts ->
  Either SemanticFactInvariantFailure ModuleInterface
publishClosedFixture names environment inherited =
  publishModuleInterface names environment inherited $ \declaration ->
    let reference = declarationReference declaration
     in maybe
          (Left (MissingExportScheme reference))
          Right
          (Map.lookup reference (declarationValues environment))

resolveFixture :: ParsedSource -> ResolvedModule
resolveFixture parsed =
  either (error . Text.unpack . renderDiagnostic) id $ do
    let unit =
          SourceUnit
            (moduleIdentity standaloneModulePath standaloneSourceFile)
            (parsedSourceHeader parsed)
            (parsedSourceSpan parsed)
            (parsedSourceImports parsed)
            (parsedSourceBody parsed)
        context =
          ResolutionContext
            (StandaloneSourceUnit standaloneModulePath)
            mempty
            emptyImportScope
    resolveUnit context unit

resolveSourceFixture :: Text -> Either Diagnostic ResolvedModule
resolveSourceFixture source = do
  unit <- prepareSource (StandaloneInput standaloneSourceFile) source
  resolveStandaloneModule mempty unit

resolveParsedModule :: ModuleIdentity -> ParsedSource -> Either Diagnostic ResolvedModule
resolveParsedModule identity surface = do
  unit <- prepareSourceUnit identity surface
  let owner = NamedSourceUnit (moduleIdentityPath identity)
      context = ResolutionContext owner mempty emptyImportScope
  resolveUnit context unit

-- Dependencies are already resolved by each focused fixture; no graph traversal.
resolveModuleFixture :: ModuleIdentity -> [ResolvedModule] -> Text -> Either Diagnostic ResolvedModule
resolveModuleFixture identity dependencies source = do
  unit <- prepareSource (ModuleInput identity) source
  resolveModule
    mempty
    (Map.fromList [(resolvedModulePath value, resolvedModuleNames value) | value <- dependencies])
    unit

fixturePatternLiteral :: Literal -> PatternLiteral
fixturePatternLiteral literal = case literal of
  LBool value -> Left value
  LAtom atom -> Right atom
  LFloat {} -> error "fractional patterns are not accepted"

-- Walk source locations and explicit declarations for fixture contracts. No post-checking
-- source tree exists: executable contracts inspect Runtime.Executable instead.
foldResolvedSyntax ::
  forall value.
  (Monoid value) =>
  (SourceSpan -> Maybe ResolvedReference -> Maybe Declaration -> value) -> Expr 'Resolved -> value
foldResolvedSyntax visit expression =
  visit (expressionNode expression) reference Nothing <> case expression of
    ELit {} -> mempty
    EVar {} -> mempty
    EFunction _ _ _ rows -> foldMap row rows
    EList _ values -> foldMap (foldResolvedSyntax visit) values
    ETuple _ values -> foldMap (foldResolvedSyntax visit) values
    EApply _ function argument -> foldResolvedSyntax visit function <> foldResolvedSyntax visit argument
    ETypeApplication _ function _ _ -> foldResolvedSyntax visit function
    EIf _ condition yes no -> foldMap (foldResolvedSyntax visit) [condition, yes, no]
    ECase _ _ subject rows -> foldResolvedSyntax visit subject <> foldMap row rows
    EBlock _ (ResolvedBlock scope) -> foldScopeSyntax visit scope
    _ -> error "source sugar survived normalizing resolution"
  where
    reference = case expression of
      EVar _ occurrence -> Just (selectedReference occurrence)
      _ -> Nothing
    node :: SourceSpan -> value
    node current = visit current Nothing Nothing
    row (MatchRow at patterns guard body) =
      node at
        <> foldMap pattern patterns
        <> foldMap (foldResolvedSyntax visit) guard
        <> foldResolvedSyntax visit body
    pattern value =
      visit
        (patternNode value)
        ( case value of
            PConstructor _ declaration _ -> Just (declarationReference declaration)
            _ -> Nothing
        )
        ( case value of
            PVariable _ binder -> Just (binderDeclaration binder)
            PAs _ binder _ -> Just (binderDeclaration binder)
            _ -> Nothing
        )
        <> case value of
          PConstructor _ _ fields -> foldMap pattern fields
          PList _ fields -> foldMap pattern fields
          PConsList _ first rest -> pattern first <> pattern rest
          PTuple _ fields -> foldMap pattern fields
          PAs _ _ nested -> pattern nested
          POr _ alternatives -> foldMap pattern alternatives
          _ -> mempty

moduleSpans :: ResolvedModule -> [SourceSpan]
moduleSpans = foldModuleSyntax (\at _ _ -> [at])

moduleReferences :: ResolvedModule -> [(SourceSpan, ResolvedReference)]
moduleReferences = foldModuleSyntax (\at target _ -> [(at, reference) | Just reference <- [target]])

moduleBinders :: ResolvedModule -> [BinderId]
moduleBinders = foldModuleSyntax (\_ _ declaration -> maybe [] (pure . declarationBinder) declaration)

foldModuleSyntax ::
  (Monoid value) =>
  (SourceSpan -> Maybe ResolvedReference -> Maybe Declaration -> value) -> ResolvedModule -> value
foldModuleSyntax visit resolved =
  foldMap nominal (resolvedModuleDeclarations resolved) <> foldScopeSyntax visit (resolvedModuleScope resolved)
  where
    node current = visit current Nothing Nothing
    method (Method at binder body) =
      visit at Nothing (Just (binderDeclaration binder)) <> foldResolvedSyntax visit body
    nominal (at, declaration) =
      node (workLocation at) <> case declaration of
        NominalData _ _ constructors -> foldMap constructor constructors
        NominalClass _ _ signatures _ defaults ->
          foldMap (\(ClassMethodSignature member _ _) -> node member) signatures <> foldMap method defaults
        NominalImplementation _ _ methods -> foldMap method methods
    constructor (DataConstructor at (declaration, _)) = visit at Nothing (Just declaration)

foldScopeSyntax ::
  (Monoid value) =>
  (SourceSpan -> Maybe ResolvedReference -> Maybe Declaration -> value) -> ResolvedScope -> value
foldScopeSyntax visit = foldMap entry . sourceEntries
  where
    entry (SourceExpression body) =
      visit (expressionNode body) Nothing Nothing <> foldResolvedSyntax visit body
    entry (SourceBinding binding) =
      visit
        (workLocation (resolvedBindingSite binding))
        Nothing
        (Just (binderDeclaration (resolvedBindingBinder binding)))
        <> foldResolvedSyntax visit (resolvedBindingExpression binding)

-- A fixture view follows the actual execution plan even when authored spans coincide.
-- Module-only declarations are inspected through resolvedModuleDeclarations.
data SourceEntry = SourceBinding ResolvedBinding | SourceExpression (Expr 'Resolved)

sourceEntries :: ResolvedScope -> [SourceEntry]
sourceEntries scope = map step (scopeSteps scope) <> map SourceExpression (maybe [] pure (scopeResult scope))
  where
    bindings =
      Map.fromList
        [ (declarationBinder (binderDeclaration (resolvedBindingBinder binding)), binding)
        | BindingGroup _ members <- scopeGroups scope,
          binding <- NonEmpty.toList members
        ]
    step (InitializeBinding binder) =
      SourceBinding (fromMaybe (error "missing fixture initialization binding") (Map.lookup binder bindings))
    step (Evaluate expression) = SourceExpression expression

inventoryFixture :: [ModuleExport] -> ExportTable ()
inventoryFixture = exportTable . Map.fromSet (const ()) . Set.fromList
