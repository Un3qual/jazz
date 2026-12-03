{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

-- | One source traversal normalizes syntax, selects names and records references.
module Jazz.Compiler.Modules.Resolver.Names (ResolutionContext (..), resolveSourceUnitBody) where

import Control.DeepSeq (deepseq)
import Control.Monad (foldM, unless, void)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (evalStateT)
import Control.Monad.Trans.Writer.Strict (censor, runWriterT, tell)
import Data.Bifunctor (first)
import qualified Data.IntSet as IntSet
import Data.List (unsnoc)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Monoid (Endo (..))
import Data.Sequence (Seq)
import qualified Data.Set as Set
import Jazz.Compiler.AST
import Jazz.Compiler.Diagnostics
import Jazz.Compiler.Diagnostics.Cause (DuplicateKind (..), TypeErrorCause (..))
import Jazz.Compiler.Diagnostics.Declarations (checkDuplicateNames)
import Jazz.Compiler.Diagnostics.Syntax (SyntaxErrorCause (..))
import Jazz.Compiler.Identity
import Jazz.Compiler.LexicalScope
import Jazz.Compiler.Modules.Exports
import Jazz.Compiler.Modules.Interface (ModuleEntry (..), moduleOperators)
import Jazz.Compiler.Modules.Resolver.NameScope
import qualified Jazz.Compiler.Modules.Resolver.Syntax as Syntax
import Jazz.Compiler.Name
import Jazz.Compiler.Operator (OperatorInfo, builtinOperatorFunction)
import Jazz.Compiler.SourceUnit
import Jazz.Compiler.Validation.BindingWarnings (shadowingWarnings, unusedBindingWarnings)

-- The constructor view is shared by every row in a lexical environment.
type LexicalEnvironment = (BoundNames, Set.Set ResolvedReference)

lexicalEnvironment :: NameResolution -> BoundNames -> LexicalEnvironment
lexicalEnvironment context bound = (bound, patternConstructors context bound)

runResolution :: ResolutionContext -> SourceSpan -> (NameResolution -> Resolution value) -> Either Diagnostic (value, ReferenceSummary)
runResolution inputs at action =
  first (maybe id qualifyDiagnosticSpans (spanSourcePath at)) $
    evalStateT (runWriterT (action context)) (NodeId 0)
  where
    context = (prepareNameResolution inputs) {nameResolutionSpan = at, nameResolutionPath = spanSourcePath at}

resolveSourceUnitBody ::
  ResolutionContext ->
  Seq (SourceSpan, QualifiedIdentifier, OperatorInfo) ->
  SourceUnit ->
  Either Diagnostic (NodeId, ResolvedScope, [ResolvedNominal], ExportTable ModuleEntry, NameResolution)
resolveSourceUnitBody inputs imported unit = do
  let ambient = Map.elems (moduleOperators (resolutionAmbientEntries inputs))
  ((node, body, declarations, local, names), summary) <- runResolution inputs (sourceUnitSpan unit) $ \context -> do
    initial <- checkResolution $ do
      starting <- Syntax.initialFixities ambient
      foldM
        ( \visible (at, name, info) ->
            Syntax.publishOperator (Syntax.ImportedOperatorOrigin at) name info visible
        )
        starting
        imported
    node <- lift freshIdentity
    (body, declarations, local) <-
      resolveScope context (lexicalEnvironment context Map.empty) True initial node (sourceUnitBody unit)
    -- Term lookup is complete; inference needs only type/class membership.
    let typeNames =
          Set.filter
            ((`elem` [TypeNamespace, CapabilityNamespace]) . moduleExportNamespace)
            (exportInventoryEntries local)
        completed =
          context
            { localNames = typeNames,
              visibleMethods = Map.empty,
              visiblePatternConstructors = Map.empty
            }
    void local `deepseq` pure (node, body, declarations, local, completed)
  let warnings = appEndo (referenceWarnings summary) []
  pure (node, body {scopeWarnings = warnings}, declarations, local, names)

resolveExpr :: NameResolution -> LexicalEnvironment -> Syntax.Fixities -> Expr 'Parsed -> Resolution (Expr 'Resolved)
resolveExpr context environment fixities source = do
  let node = locate context (expressionNode source)
  -- Store the owned span without retaining its lookup context.
  node `seq` resolveAt context environment fixities node source

resolveAt ::
  NameResolution ->
  LexicalEnvironment ->
  Syntax.Fixities ->
  SourceSpan ->
  Expr 'Parsed ->
  Resolution (Expr 'Resolved)
resolveAt outer environment@(bound, constructors) fixities node source = case source of
  ELit _ literal -> pure (ELit node literal)
  EVar _ name -> resolveVariable context bound node name
  EFunction _ () () rows -> do
    let arity = NonEmpty.length (rowPatterns (NonEmpty.head rows))
    checkResolution $
      mapM_
        ( \row ->
            unless
              (NonEmpty.length (rowPatterns row) == arity)
              (Syntax.invalid (rowNode row) (PatternLambdaArity arity))
        )
        rows
    resolved <- censor withoutStrictReferences (traverse (resolveRow context environment fixities) rows)
    slots <- case resolved of
      MatchRow _ patterns _ _ :| [] -> traverse parameterSlot patterns
      _ -> sequenceA (NonEmpty.fromList (replicate arity privateSlot))
    pure (EFunction node slots constructors resolved)
  EList _ values -> EList node <$> traverse recur values
  ETuple _ values -> ETuple node <$> traverse recur values
  EApply _ function argument -> EApply node <$> recur function <*> recur argument
  ETypeApplication _ function at signature ->
    ETypeApplication node
      <$> recur function
      <*> pure (locate context at)
      <*> pure signature
  EIf _ condition yes no ->
    EIf node
      <$> recur condition
      <*> censor withoutStrictReferences (recur yes)
      <*> censor withoutStrictReferences (recur no)
  ECase _ () scrutinee rows ->
    ECase node constructors
      <$> recur scrutinee
      <*> censor withoutStrictReferences (traverse (resolveRow context environment fixities) rows)
  EBlock _ (ParsedBlock statements) -> do
    scopeIdentity <- lift freshIdentity
    (scope, _, _) <- resolveScope context environment False fixities scopeIdentity statements
    scope `seq` pure (EBlock node (ResolvedBlock scope))
  EGrouped _ inner -> resolveAt context environment fixities node inner
  EOperatorValue _ symbol -> do
    _ <- operatorFixity symbol
    resolveOperatorOccurrence symbol
  EChain _ operand pairs -> Syntax.associateChain node recur resolveChainOperator operand pairs
  ESectionLeft _ operand symbol -> do
    _ <- operatorFixity symbol
    supplied <- recur operand
    Syntax.capture context node OperatorSectionLeft supplied $ \left -> do
      operator <- resolveOperatorOccurrence symbol
      pure (EApply node operator left)
  ESectionRight _ symbol operand -> do
    _ <- operatorFixity symbol
    supplied <- recur operand
    Syntax.capture context node OperatorSectionRight supplied $ \right -> do
      operator <- resolveOperatorOccurrence symbol
      Syntax.capture context node OperatorSectionFunction operator $ \function -> do
        Syntax.abstract context node OperatorSectionLeft $ \left ->
          pure (EApply node (EApply node function left) right)
  where
    context = outer {nameResolutionSpan = node}
    recur = resolveExpr context environment fixities
    privateSlot = do
      identity <- lift freshIdentity
      pure (BinderId (nameResolutionSourceOwner context, identity))
    parameterSlot (PVariable _ binder) = pure (binderIdentity binder)
    parameterSlot _ = privateSlot
    operatorFixity symbol = checkResolution (Syntax.requireOperator fixities symbol)
    resolveOperatorOccurrence symbol = resolveVariable context bound (locate context (nameLocation symbol)) symbol
    resolveChainOperator symbol = (,) <$> operatorFixity symbol <*> resolveOperatorOccurrence symbol

locate :: NameResolution -> SourceSpan -> SourceSpan
locate context = maybe id qualifySourceSpan (nameResolutionPath context)

resolveVariable ::
  NameResolution -> BoundNames -> SourceSpan -> SurfaceName -> Resolution (Expr 'Resolved)
resolveVariable context bound node source = do
  let symbol = if isOperatorIdentifier (nameMember source) then Just (identifierText source) else Nothing
      builtin = symbol >>= builtinOperatorFunction
      name = maybe source (\function -> QualifiedName (mkIdentifier function) (nameLocation source) []) builtin
      namespaces = case builtin of
        Just _ -> ValueNamespace :| []
        Nothing -> ValueNamespace :| [ConstructorNamespace]
  selected <- checkResolution (resolveOccurrence context bound namespaces name)
  let spelling = case builtin of
        Just _ -> Nothing
        Nothing -> symbol
      occurrence = selected {selectedOperatorSpelling = spelling}
  tell (captureReference occurrence)
  pure (EVar node occurrence)

resolveRow :: NameResolution -> LexicalEnvironment -> Syntax.Fixities -> MatchRow 'Parsed -> Resolution (MatchRow 'Resolved)
resolveRow context (bound, constructors) fixities (MatchRow at patterns guard body) = do
  scopeIdentity <- lift freshIdentity
  let node = locate context at
  (values, declarations) <- resolvePatterns context bound scopeIdentity Map.empty Map.empty (NonEmpty.toList patterns)
  let scopedConstructors =
        foldr (maybe id Set.delete . binderShadowedReference . valueBinder) constructors declarations
      environment = (Map.union declarations bound, scopedConstructors)
      binders = foldMap (referenceBinderSet . valueReference) declarations
  censor (withoutCaptureBinders binders) $
    MatchRow node (NonEmpty.fromList values)
      <$> traverse (resolveExpr context environment fixities) guard
      <*> resolveExpr context environment fixities body

resolvePatterns ::
  NameResolution ->
  BoundNames ->
  NodeId ->
  BoundNames ->
  BoundNames ->
  [Pattern 'Parsed] ->
  Resolution ([Pattern 'Resolved], BoundNames)
resolvePatterns context bound scope reserved initial patterns = do
  (reversed, names) <- foldM step ([], initial) patterns
  pure (reverse reversed, names)
  where
    step (values, names) patternValue = do
      (value, next) <- resolvePattern context bound scope reserved names patternValue
      pure (value : values, next)

resolvePattern ::
  NameResolution ->
  BoundNames ->
  NodeId ->
  BoundNames ->
  BoundNames ->
  Pattern 'Parsed ->
  Resolution (Pattern 'Resolved, BoundNames)
resolvePattern context bound scope reserved seen source = do
  let node = locate context (patternNode source)
  let children build patterns = do
        (values, names) <- resolvePatterns context bound scope reserved seen patterns
        pure (build values, names)
      bind name = do
        checkResolution (Syntax.validateDeclarationName name node)
        case Map.lookup (Left (identifierText name)) seen of
          Just earlier ->
            checkResolution $
              Left $
                appendDiagnosticSecondaryLabel (declarationSpan (valueSite earlier)) FirstPatternBinding $
                  setDiagnosticPrimarySpan node $
                    mkSyntaxError (DuplicatePatternBinder (identifierText name))
          Nothing -> pure ()
        entry <- case Map.lookup (Left (identifierText name)) reserved of
          Just value -> pure value
          Nothing -> do
            identity <- lift freshIdentity
            pure $
              newValueDeclaration context (Map.lookup (Left (identifierText name)) bound) scope ParameterDeclaration ValueNamespace (WorkSite identity node) name
        tellWarnings $
          shadowingWarnings node (valueSite entry) (valuePrevious entry) (valueName entry)
        pure (node, valueBinder entry, Map.insert (Left (identifierText name)) entry seen)
  case source of
    PWildcard _ -> pure (PWildcard node, seen)
    PVariable _ name -> do
      (selected, target, names) <- bind name
      pure (PVariable selected target, names)
    PLiteral _ literal -> pure (PLiteral node literal, seen)
    PConstructor _ name patterns -> do
      selected <- checkResolution (resolveOccurrence context bound (ConstructorNamespace :| []) name)
      children (PConstructor node (selectedDeclaration selected)) patterns
    PList _ patterns -> children (PList node) patterns
    PConsList _ headPattern tailPattern -> do
      (headValue, names) <- resolvePattern context bound scope reserved seen headPattern
      first (PConsList node headValue) <$> resolvePattern context bound scope reserved names tailPattern
    PTuple _ patterns -> children (PTuple node) patterns
    PAs _ name nested -> do
      (selected, target, names) <- bind name
      first (PAs selected target) <$> resolvePattern context bound scope reserved names nested
    POr _ [] -> checkResolution $ Left (setDiagnosticPrimarySpan node (mkTypeErrorDiagnostic EmptyOrPattern))
    POr _ (firstPattern : alternatives) -> do
      (firstValue, expected) <- resolvePattern context bound scope reserved seen firstPattern
      rest <- traverse (alternative expected) alternatives
      pure (POr node (firstValue : rest), expected)
  where
    alternative expected patternValue = censor (\summary -> summary {referenceWarnings = mempty}) $ do
      (value, found) <- resolvePattern context bound scope (Map.union expected reserved) seen patternValue
      checkResolution $
        unless (Map.keysSet expected == Map.keysSet found) $
          Syntax.invalid (patternNode patternValue) OrPatternBindersMismatch
      pure value

data ResolvedStatement
  = ValueStatement ResolvedBinding
  | NominalStatement ResolvedNominal
  | ExpressionStatement (Expr 'Resolved)

resolveScope ::
  NameResolution ->
  LexicalEnvironment ->
  Bool ->
  Syntax.Fixities ->
  NodeId ->
  [Statement] ->
  Resolution (ResolvedScope, [ResolvedNominal], ExportTable ModuleEntry)
resolveScope outer (bound, _) topLevel initial node statements = do
  prepared <- lift (prepareDeclarations topLevel outer bound node statements)
  let visible = preparedBindings prepared
      local = foldMap (foldMap (referenceBinderSet . valueReference) . entryMembers) (preparedEntries prepared)
      context = if topLevel then withLocalDeclarations (preparedNames prepared) outer else outer
      environment = lexicalEnvironment context visible
  (_, reversed, public) <-
    foldM (visit context environment) (initial, [], preparedNames prepared) (preparedEntries prepared)
  let results = reverse reversed
      (steps, terminal) = case unsnoc results of
        Just (earlier, (ExpressionStatement expression, _)) -> (earlier, Just expression)
        _ -> (results, Nothing)
      bindings = [(refs, binding) | (ValueStatement binding, refs) <- results]
      additional = foldMap extra results
      extra (ValueStatement _, _) = mempty
      extra (_, refs) = refs
      actions = concatMap action steps
      action (ValueStatement binding, _) = [InitializeBinding (binderIdentity (resolvedBindingBinder binding))]
      action (ExpressionStatement expression, _) = [Evaluate expression]
      action _ = []
      (summary, scope, reachable, cycles) = summarizeScope local additional bindings actions terminal
  rejectInitializationCycle cycles bindings
  let warnings = foldMap (\(_, binding) -> Endo (unusedBindingWarnings node reachable binding ++)) bindings
  tell (summary {referenceWarnings = referenceWarnings summary <> warnings})
  pure (scope, [declaration | (NominalStatement declaration, _) <- results], public)
  where
    visit context environment (fixities, results, public) entry = do
      checkResolution (Syntax.validatePlacement topLevel (entrySource entry))
      case entrySource entry of
        SOperator at symbol raw -> do
          info <- checkResolution (Syntax.checkFixity at symbol raw)
          next <-
            checkResolution
              (Syntax.publishOperator (Syntax.LocalOperator at) (nameKey symbol) info fixities)
          let attach (ModuleTerm declaration _) = ModuleTerm declaration (Just info)
              attach value = value
              key = ModuleExport ValueNamespace (identifierText symbol)
          pure (next, results, adjustExportTarget key attach public)
        _ -> do
          result <- lift (runWriterT (resolveStatement context environment fixities entry))
          pure (fixities, result : results, public)

resolveStatement ::
  NameResolution ->
  LexicalEnvironment ->
  Syntax.Fixities ->
  ScopeEntry ->
  Resolution ResolvedStatement
resolveStatement outer environment fixities (ScopeEntry node statement members) = case (statement, members) of
  (SLet _ name signature body, [entry]) -> do
    checkResolution (Syntax.validateBinder fixities name (workLocation node))
    let target = valueName entry
    let annotation = first (locate context) <$> signature
    value <- resolveExpr context environment fixities body
    tellWarnings (shadowingWarnings (workLocation node) (valueSite entry) (valuePrevious entry) target)
    pure (ValueStatement (ResolvedBinding node (valueBinder entry) annotation value))
  (SNominal _ (NominalData name parameters constructors), _) -> do
    checkResolution $ do
      Syntax.validateDeclarationName name (workLocation node)
      checkDuplicateNames DuplicateDataParameter $
        [(identifierText parameter, workLocation node) | parameter <- parameters]
    values <- traverse resolveConstructor (zip members constructors)
    pure (NominalStatement (node, NominalData (nominal TypeNamespace name) parameters values))
  (SNominal _ (NominalClass name parameter methods parents defaults), _) -> do
    checkResolution $ Syntax.validateDeclarationName name (workLocation node) >> Syntax.validateClass methods defaults
    signatures <- traverse resolveClassSignature (zip members methods)
    let capability = nominal CapabilityNamespace name
    bodies <- censor withoutStrictReferences (traverse resolveMethod defaults)
    pure (NominalStatement (node, NominalClass capability parameter signatures parents bodies))
  (SNominal _ (NominalImplementation name (arguments, prerequisites) methods), _) -> do
    checkResolution (Syntax.checkDuplicateMethods DuplicateImplementationMethod methods)
    bodies <- censor withoutStrictReferences (traverse resolveMethod methods)
    pure (NominalStatement (node, NominalImplementation name (arguments, prerequisites) bodies))
  (SExpr _ body, _) -> ExpressionStatement <$> resolveExpr context environment fixities body
  _ -> checkResolution (Syntax.invalid (workLocation node) SignatureWithoutDeclarationScope)
  where
    context = outer {nameResolutionSpan = workLocation node}
    owner = nameResolutionSourceOwner context
    nominal namespace = resolveDeclarationOwner owner . resolvedLocalName namespace
    resolveConstructor (entry, DataConstructor _ (source, fields)) = do
      let at = declarationSpan (valueSite entry)
      checkResolution (Syntax.validateDeclarationName (nameMember source) at)
      pure (DataConstructor at (binderDeclaration (valueBinder entry), fields))
    resolveClassSignature (entry, ClassMethodSignature _ name payload) = do
      let at = declarationSpan (valueSite entry)
      checkResolution (Syntax.validateDeclarationName name at)
      pure (ClassMethodSignature at (resolvedLocalName ValueNamespace name) payload)
    resolveMethod (Method at name body) = do
      checkResolution (Syntax.validateDeclarationName name at)
      methodNode <- lift (freshWorkSite context at)
      let entry =
            newValueDeclaration context Nothing (workIdentity node) ValueDeclaration ValueNamespace methodNode name
          target = valueBinder entry
      Method (workLocation methodNode) target <$> resolveExpr context environment fixities body

rejectInitializationCycle :: IntSet.IntSet -> [(ReferenceSummary, ResolvedBinding)] -> Resolution ()
rejectInitializationCycle cycles results = case [ binding
                                                | (_, binding) <- results,
                                                  let NodeId index = workIdentity (resolvedBindingSite binding),
                                                  IntSet.member index cycles
                                                ] of
  binding : _ ->
    checkResolution $
      Left $
        setDiagnosticPrimarySpan (workLocation (resolvedBindingSite binding)) $
          mkDeclarationDiagnostic (InitializationCycle (identifierText (resolvedBindingName binding)))
  [] -> pure ()

tellWarnings :: [ResolvedWarning] -> Resolution ()
tellWarnings reports = tell (mempty {referenceWarnings = Endo (reports ++)})
