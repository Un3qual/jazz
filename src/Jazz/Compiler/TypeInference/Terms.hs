{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

-- | One recursive source-checking kernel. Synthesis returns a type and tree; checking returns a tree.
-- Preparation, generalization and completion keep their existing ownership.
module Jazz.Compiler.TypeInference.Terms (inferModuleScope) where

import Control.DeepSeq (deepseq)
import Control.Monad (foldM, unless, zipWithM)
import Control.Monad.Trans.Except (withExceptT)
import Data.Foldable (traverse_)
import Data.Functor.Identity (Identity (..))
import qualified Data.IntSet as IntSet
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Void (Void)
import Jazz.Compiler.AST
import Jazz.Compiler.CheckedSyntax
import Jazz.Compiler.Diagnostics
  ( DeclarationRole (..),
    DiagnosticContext (..),
    DiagnosticLabelRole (DeclaredSignature, MethodDeclaration, RecursiveBinding),
    SourceSpan,
    appendDiagnosticSecondaryLabel,
    mkTypeErrorDiagnostic,
    setDiagnosticPrimarySpan,
  )
import Jazz.Compiler.Diagnostics.Cause (TypeErrorCause (..))
import Jazz.Compiler.Identity
import Jazz.Compiler.Invariant (invariantFailure, requireInvariant)
import Jazz.Compiler.LexicalScope (checkInitializationCycles)
import Jazz.Compiler.Name (ResolvedName, resolvedNameIdentifier, resolvedNameMemberText)
import Jazz.Compiler.SemanticDeclarations
  ( ClassDefinition (..),
    ClassMethodType (..),
    DeclarationEnvironment (declarationCapabilities),
    ImplementationTemplate (..),
    SchemeBinder (..),
    ScopeCapabilityFacts (..),
    SemanticScheme (..),
    normalizedConstraintArguments,
    quantifiedScheme,
  )
import Jazz.Compiler.TypeInference.BindingGroups
  ( BindingCheck (..),
    BindingExpectation (..),
    BindingPlan (..),
    completeComponent,
    componentBindings,
    plannedName,
    prepareComponent,
  )
import Jazz.Compiler.TypeInference.Capabilities
  ( solveRequirements,
  )
import Jazz.Compiler.TypeInference.Computation
import Jazz.Compiler.TypeInference.Instantiation (inferValueUse)
import Jazz.Compiler.TypeInference.Pattern
import Jazz.Compiler.TypeInference.Schemes (InstantiatedScheme (..), instantiateMethodSignature)
import Jazz.Compiler.TypeInference.Solver
  ( freshTypeVar,
    freshTypeVars,
    literalExpressionType,
    resolveType,
    resolveTypeHead,
    resolvedVariableFreeVariables,
    variableIsOuter,
  )
import Jazz.Compiler.TypeInference.State
import Jazz.Compiler.TypeInference.TypeElaboration (CheckedSignature (..))
import qualified Jazz.Compiler.TypeInference.TypeElaboration as Signature
import Jazz.Compiler.TypeInference.Types (ExpressionType, TypeEnv)
import Jazz.Compiler.TypeRepresentation (SemanticType (..))
import Jazz.Compiler.Validation (recordPatternCoverageSite)
import Jazz.Compiler.Validation.PatternCoverage

-- Expression synthesis and checking have separate result contracts.

inferExpression :: TypeEnv -> Expr 'Resolved -> Check TypedExpr
inferExpression env source = case source of
  ELit node literal -> withLiteralType node literal $ \target ->
    pure (target, checked source (CheckedLiteral literal))
  EVar node _ -> withDiagnosticSpan node (inferValueUse env source)
  ETypeApplication node _ _ _ -> withDiagnosticSpan node (inferValueUse env source)
  EIf _ condition yes no -> do
    conditionTree <- checkExpression env (ExpectedType SemanticBool (const IfConditionTypeMismatch)) condition
    (target, yesTree) <- inferExpression env yes
    noTree <- checkExpression env (ExpectedType target IfBranchTypeMismatch) no
    result <- gets (`resolveType` target)
    pure (result, checked source (CheckedIf conditionTree yesTree noTree))
  EList _ elements -> do
    element <- step freshTypeVar
    trees <- traverse (checkExpression env (ExpectedType element ListElementTypeMismatch)) elements
    target <- gets (SemanticList . flip resolveType element)
    foldr seq () trees `seq` pure (target, checked source (CheckedList trees))
  ETuple _ elements -> do
    children <- traverse (inferExpression env) elements
    final <- get
    let trees = map snd children
    foldr seq () trees `seq`
      pure (SemanticTuple (map (resolveType final . fst) children), checked source (CheckedTuple trees))
  EApply _ function argument -> do
    (callable, tree) <- inferExpression env function
    inferApplication env source callable tree argument
  EFunction _ slots _ _ -> do
    (arguments, result) <- freshFunctionShape (length slots)
    tree <- checkFunction env source arguments (ExpectedType result PatternBranchTypeMismatch)
    target <- gets (\state -> resolveType state (foldr SemanticFunction result arguments))
    pure (target, tree)
  ECase node constructors scrutinee rows -> do
    (argument, value) <- inferExpression env scrutinee
    result <- step freshTypeVar
    rowsChecked <- checkRows env node constructors [argument] (ExpectedType result PatternBranchTypeMismatch) rows
    target <- gets (`resolveType` result)
    pure (target, checked source (CheckedCase value rowsChecked))
  EBlock node (ResolvedBlock scope) -> do
    (target, tree) <- checkNestedScope env node InferResult scope
    pure (target, checked source (CheckedBlock tree))
  _ -> invariantFailure "normalizing resolution left source sugar in checked input"

withLiteralType :: SourceSpan -> Literal -> (ExpressionType -> Check a) -> Check a
withLiteralType node literal action = case floatLiteralDiagnostic literal of
  Just diagnostic -> typeError (setDiagnosticPrimarySpan node diagnostic)
  Nothing -> step (literalExpressionType node literal) >>= action
{-# INLINE withLiteralType #-}

checkExpression :: TypeEnv -> ExpectedType -> Expr 'Resolved -> Check CheckedExpr
checkExpression env expected source = case source of
  ELit node literal -> withLiteralType node literal $ \actual -> do
    requireType expected node actual
    pure (checked source (CheckedLiteral literal))
  EIf _ condition yes no -> do
    conditionTree <- checkExpression env (ExpectedType SemanticBool (const IfConditionTypeMismatch)) condition
    yesTree <- checkExpression env expected yes
    noTree <- checkExpression env expected no
    pure (checked source (CheckedIf conditionTree yesTree noTree))
  EList _ elements -> do
    state <- get
    case resolveTypeHead state (expectedTarget expected) of
      SemanticList element -> do
        trees <- traverse (checkExpression env (projectExpected expected element)) elements
        foldr seq () trees `seq` pure (checked source (CheckedList trees))
      _ -> inferred
  ETuple _ elements -> do
    state <- get
    case resolveTypeHead state (expectedTarget expected) of
      SemanticTuple targets | length targets == length elements -> do
        trees <- zipWithM (checkExpression env . projectExpected expected) targets elements
        foldr seq () trees `seq` pure (checked source (CheckedTuple trees))
      _ -> inferred
  EApply node function argument -> do
    (callable, functionTree) <- inferExpression env function
    state <- get
    argumentTree <- case resolveTypeHead state callable of
      SemanticFunction parameter result -> do
        requireType expected node result
        checkExpression env (ExpectedType parameter (const (ApplicationTypeMismatch callable))) argument
      _ -> do
        (result, tree) <- inferUnknownApplication env node callable argument
        target <- gets (`resolveType` result)
        requireType expected node target
        pure tree
    pure (checked source (CheckedApply functionTree argumentTree))
  EFunction node slots _ _ -> do
    (arguments, result) <- functionShape node expected (length slots)
    checkFunction env source arguments (projectExpected expected result)
  ECase {} -> checkCase env expected source
  EBlock node (ResolvedBlock scope) -> do
    (_, tree) <- checkNestedScope env node (CheckResultAs expected) scope
    pure (checked source (CheckedBlock tree))
  _ -> inferred
  where
    inferred = do
      (actual, tree) <- inferExpression env source
      requireType expected (expressionNode source) actual
      pure tree

projectExpected :: ExpectedType -> ExpressionType -> ExpectedType
projectExpected expected target = ExpectedType target $ \wanted actual ->
  case expectedMismatch expected wanted actual of
    cause@SignatureTypeMismatch {} -> ProjectedTypeMismatch cause
    cause@MethodTypeMismatch {} -> ProjectedTypeMismatch cause
    cause@RecursiveBindingTypeMismatch {} -> ProjectedTypeMismatch cause
    ApplicationTypeMismatch {} -> ApplicationArgumentComponentMismatch wanted actual
    cause -> cause

requireType :: ExpectedType -> SourceSpan -> ExpressionType -> Check ()
requireType expected at actual =
  withDiagnosticSpan at $
    checkRelation
      (Just (expectedMismatch expected (expectedTarget expected) actual))
      (expectedTarget expected)
      actual

inferApplication :: TypeEnv -> Expr 'Resolved -> ExpressionType -> CheckedExpr -> Expr 'Resolved -> Check TypedExpr
inferApplication env source callable functionTree argument = do
  state <- get
  (result, argumentTree) <- case resolveTypeHead state callable of
    SemanticFunction parameter target -> do
      tree <- checkExpression env (ExpectedType parameter (const (ApplicationTypeMismatch callable))) argument
      pure (target, tree)
    _ -> inferUnknownApplication env (expressionNode source) callable argument
  target <- gets (`resolveType` result)
  pure (target, checked source (CheckedApply functionTree argumentTree))

-- Synthesize the argument before constraining a callee without a known function shape.
inferUnknownApplication ::
  TypeEnv -> SourceSpan -> ExpressionType -> Expr 'Resolved -> Check (ExpressionType, CheckedExpr)
inferUnknownApplication env node callable argument = do
  (argumentType, argumentTree) <- inferExpression env argument
  result <- step freshTypeVar
  withDiagnosticSpan node $
    checkRelation
      (Just (ApplicationTypeMismatch callable argumentType))
      callable
      (SemanticFunction argumentType result)
  pure (result, argumentTree)

-- Functions, cases and their shared row checking.

freshFunctionShape :: Int -> Check ([ExpressionType], ExpressionType)
freshFunctionShape arity = do
  arguments <- step (freshTypeVars arity)
  result <- step freshTypeVar
  pure (arguments, result)

-- Existing arrows are borrowed; only an unknown suffix needs fresh slots.
functionShape :: SourceSpan -> ExpectedType -> Int -> Check ([ExpressionType], ExpressionType)
functionShape node expected arity = shape (expectedTarget expected) arity
  where
    shape target 0 = pure ([], target)
    shape target count = do
      state <- get
      case resolveTypeHead state target of
        SemanticFunction argument result -> do
          (rest, final) <- shape result (count - 1)
          pure (argument : rest, final)
        _ -> do
          (arguments, result) <- freshFunctionShape count
          let suffix
                | count == arity = expected
                | otherwise = projectExpected expected target
          requireType suffix node (foldr SemanticFunction result arguments)
          pure (arguments, result)

checkFunction :: TypeEnv -> Expr 'Resolved -> [ExpressionType] -> ExpectedType -> Check CheckedExpr
checkFunction environment source@(EFunction node slots constructors rows) arguments expected = do
  rowsChecked <- checkRows environment node constructors arguments expected rows
  let parameter (binder, patternValue) =
        CheckedParameter binder (patternNode patternValue) $ case patternValue of
          PVariable _ selected -> Just (declarationName (binderDeclaration selected))
          _ -> Nothing
      -- Close the row projection while leaving the parameter nodes lazy.
      patterns = rowPatterns (NonEmpty.head rows)
      parameters = fmap parameter (NonEmpty.zip slots patterns)
  patterns `seq` pure (checked source (CheckedFunction parameters rowsChecked))
checkFunction _ _ _ _ = invariantFailure "function checking requires resolved function syntax"

checkCase :: TypeEnv -> ExpectedType -> Expr 'Resolved -> Check CheckedExpr
checkCase environment expected source@(ECase node constructors scrutinee rows) = do
  (argument, value) <- inferExpression environment scrutinee
  rowsChecked <- checkRows environment node constructors [argument] expected rows
  pure (checked source (CheckedCase value rowsChecked))
checkCase _ _ _ = invariantFailure "case checking requires resolved case syntax"

checkRows ::
  TypeEnv ->
  SourceSpan ->
  Set.Set ResolvedReference ->
  [ExpressionType] ->
  ExpectedType ->
  NonEmpty (MatchRow 'Resolved) ->
  Check (NonEmpty CheckedRow)
checkRows environment node nameable arguments expected rows = do
  unless (all ((== length arguments) . length . rowPatterns) rows) (invariantFailure "resolved row arity mismatch")
  rowProducts <- traverse checkRow rows
  let completed = NonEmpty.toList rowProducts
  case completed of
    [(_, CoverageArm _ False _, True)] -> pure ()
    _ -> do
      constructors <- context contextConstructors
      let inventory = withPatternConstructors nameable constructors
          site = PatternCoverageSite inventory (combinedType arguments) node [arm | (_, arm, _) <- completed]
      modifyValidation (recordPatternCoverageSite site)
  let trees = fmap (\(row, _, _) -> row) rowProducts
  foldr seq () trees `seq` pure trees
  where
    checkRow (MatchRow armNode patterns guard body) = do
      (bindings, children) <- inferPatterns environment arguments (NonEmpty.toList patterns)
      let scoped = extendTypeEnvWithPatternBindings bindings environment
          trees = map fst children
          coverage = map snd children
      checkedGuard <- traverse (checkExpression scoped (ExpectedType SemanticBool (const CaseGuardTypeMismatch))) guard
      checkedBody <- checkExpression scoped expected body
      maybe () (\tree -> tree `seq` ()) checkedGuard `seq`
        pure
          ( CheckedRow
              (requireInvariant "checked row has no patterns" (NonEmpty.nonEmpty trees))
              checkedGuard
              checkedBody,
            CoverageArm (combinedCoverage coverage) (isJust guard) armNode,
            all wildcard coverage
          )
    wildcard CoverageWildcard = True
    wildcard _ = False

combinedType :: [ExpressionType] -> ExpressionType
combinedType [one] = one
combinedType values = SemanticTuple values

combinedCoverage :: [CoveragePattern] -> CoveragePattern
combinedCoverage [one] = one
combinedCoverage values = CoverageConstructor (CoverageTuple (length values)) values

-- Binding inference order and source execution order are explicit separate products.

-- Only nested block results can carry open requirements into their enclosing expression.
data ResultContext = CompleteResult | InferResult | CheckResultAs ExpectedType

-- Headers are available before values; module method bodies use completed value schemes.
inferModuleScope :: TypeEnv -> [ResolvedNominal] -> ResolvedScope -> Check (CheckedScope Maybe, [CheckedDeclaration], TypeEnv)
inferModuleScope environment declarations scope = do
  (_, body, completed) <- checkScope environment CompleteResult scope (scopeResult scope)
  nominal <- traverse (uncurry (inferNominal completed)) declarations
  foldr seq () nominal `seq` pure (body, nominal, completed)

checkNestedScope ::
  TypeEnv -> SourceSpan -> ResultContext -> ResolvedScope -> Check (ExpressionType, CheckedScope Identity)
checkNestedScope environment at resultContext scope = case scopeResult scope of
  Nothing -> typeError (setDiagnosticPrimarySpan at (mkTypeErrorDiagnostic MissingBlockResult))
  Just terminal -> do
    (Identity target, tree, _) <- checkScope environment resultContext scope (Identity terminal)
    pure (target, tree)

-- Nested results retain open requirements; module checking completes them locally.
checkScope ::
  (Traversable terminal) =>
  TypeEnv ->
  ResultContext ->
  ResolvedScope ->
  terminal (Expr 'Resolved) ->
  Check (terminal ExpressionType, CheckedScope terminal, TypeEnv)
checkScope initial resultContext scope result = do
  (environment, reversed) <- foldM checkGroup (initial, []) (scopeGroups scope)
  actions <- traverse (traverse (fmap snd . inferScopeAction environment CompleteResult)) (scopeSteps scope)
  terminal <- traverse (inferScopeAction environment resultContext) result
  let bindings = map snd (sortOn fst (concat reversed))
      tree = CheckedScope bindings actions (snd <$> terminal)
  -- Select the checked roots now, so their lazy lists do not retain products.
  foldr seq () bindings `seq`
    foldr seq () actions `seq`
      foldr (\(_, expression) rest -> expression `seq` rest) () terminal `seq`
        pure (fst <$> terminal, tree, environment)
  where
    checkGroup (environment, products) (BindingGroup recursive members) = do
      (completed, bindings) <- checkComponent environment recursive members
      traverse_ typeError (checkInitializationCycles (scopeInitializationCandidates scope) members bindings)
      -- Materialize this component's environment update and checked roots.
      completed `seq`
        foldr (\(key, binding) rest -> key `seq` binding `seq` rest) () bindings `seq`
          pure (completed, bindings : products)

inferScopeAction :: TypeEnv -> ResultContext -> Expr 'Resolved -> Check TypedExpr
inferScopeAction env resultContext value = do
  boundary <- gets (fromEnum . solverNextTypeVar)
  (typed@(target, _), owned) <-
    capture $ withDiagnosticSpan (expressionNode value) $ case resultContext of
      CheckResultAs expected -> (,) (expectedTarget expected) <$> checkExpression env expected value
      _ -> inferExpression env value
  checkedState <- get
  let variables = case resultContext of
        CompleteResult -> IntSet.empty
        _ -> foldMap (resolvedVariableFreeVariables checkedState) target
      captured variable = IntSet.member (fromEnum variable) variables || variableIsOuter boundary checkedState variable
  defaultIntegerLiterals boundary (\variable -> IntSet.member (fromEnum variable) variables)
  remaining <- solveRequirements Nothing Map.empty [] captured owned
  emit remaining
  pure typed

-- Recursive binding groups and ordinary bodies.

-- One owner prepares promises/seeds, checks every body and publishes the completed group.
checkComponent ::
  TypeEnv ->
  Bool ->
  NonEmpty ResolvedBinding ->
  Check (TypeEnv, [(NodeId, CheckedBinding)])
checkComponent environment recursive members = do
  (component, preparedEnv) <- prepareComponent recursive members environment
  checkedMembers <-
    NonEmpty.toList
      <$> traverse (uncurry (checkMember preparedEnv)) (NonEmpty.zip (componentBindings component) members)
  completeComponent preparedEnv component checkedMembers
  where
    checkMember env plan binding =
      withDiagnosticContext
        (CheckingBinding (resolvedNameMemberText (plannedName plan)))
        (workLocation (plannedSite plan))
        $ do
          (value, owned) <- capture (checkBindingValue plan env (resolvedBindingExpression binding))
          pure (BindingCheck plan value owned)

checkBindingValue :: BindingPlan -> TypeEnv -> Expr 'Resolved -> Check TypedExpr
checkBindingValue plan env expression =
  withUnmarkedDeclaration BindingRole at (plannedName plan) $
    withExceptT relatedBinding $
      withDiagnosticSpan at $
        case plannedExpectation plan of
          InferBinding -> inferExpression env expression
          CheckSignature signature -> against (signatureType signature) (SignatureTypeMismatch nameText)
          CheckRecursiveSeed target -> against target (RecursiveBindingTypeMismatch nameText)
  where
    nameText = resolvedNameMemberText (plannedName plan)
    at = workLocation (plannedSite plan)
    against target mismatch = (,) target <$> checkExpression env (ExpectedType target mismatch) expression
    relatedBinding diagnostic = case plannedExpectation plan of
      CheckSignature signature -> appendDiagnosticSecondaryLabel (signatureSpan signature) DeclaredSignature diagnostic
      CheckRecursiveSeed _ -> appendDiagnosticSecondaryLabel at RecursiveBinding diagnostic
      InferBinding -> diagnostic

-- Nominal declarations and method bodies.

-- Nominal checking returns checked groups without executable declarations.
inferNominal ::
  TypeEnv ->
  WorkSite ->
  NominalDeclaration 'Resolved ->
  Check CheckedDeclaration
inferNominal env node declaration = do
  facts <- context contextDeclarations
  owner <- context contextOwner
  case declaration of
    NominalClass capability _ _ _ defaults -> do
      let definition = checkedClass (declarationCapabilities facts) (CapabilityId capability)
          target =
            quantifiedScheme
              [SchemeBinder 0 (classParameterKind definition) (Just (workLocation node))]
              []
              (SemanticVariable 0)
          key name = (CapabilityId capability, resolvedNameIdentifier name)
      bodies <- checkMethodBodies env (CapabilityId capability) target defaults
      let slots =
            [ ((CapabilityId capability, member), slot)
            | (slot, member) <- zip [0 ..] (Map.keys (classMethods definition))
            ]
      slots `deepseq`
        pure (CheckedClass owner slots [(key name, body) | (name, body) <- bodies])
    NominalImplementation _ _ methods -> do
      let identity = ImplId (owner, workIdentity node)
          template =
            requireInvariant
              "missing checked implementation"
              (Map.lookup identity (scopeImplementations (declarationCapabilities facts)))
      bodies <-
        checkMethodBodies
          env
          (implementationCapability template)
          (implementationScheme template)
          methods
      let capability = implementationCapability template
          supplied = Map.fromList [(resolvedNameIdentifier name, CheckedSuppliedMethod body) | (name, body) <- bodies]
          method member = Map.findWithDefault (CheckedDefaultMethod (capability, member)) member supplied
          definition = checkedClass (declarationCapabilities facts) capability
          plan = map method (Map.keys (classMethods definition))
          offset = length (schemeClassConstraints (implementationScheme template))
          projections = [offset .. offset + length (classSuperclasses definition) - 1]
      -- Detach the finite choices from the checker before handing them to lowering.
      projections `deepseq`
        foldr (\body rest -> body `seq` rest) () plan `seq`
          pure (CheckedImplementation identity projections plan)
    NominalData _ _ constructors ->
      pure $
        CheckedData
          [ CheckedConstructorHeader (declarationBinder selected) (declarationName selected) (length fields)
          | DataConstructor _ (selected, fields) <- constructors
          ]

checkMethodBodies ::
  TypeEnv ->
  CapabilityId ->
  SemanticScheme Void ->
  [Method 'Resolved] ->
  Check [(ResolvedName, CheckedBinding)]
checkMethodBodies env (CapabilityId capabilityName) targetScheme methods =
  traverse checkMethod methods
  where
    checkMethod (Method node binder expression) = do
      let name = declarationName (binderDeclaration binder)
      initial <- get
      inputs <- context id
      let facts = declarationCapabilities (contextDeclarations inputs)
          methodKey = qualifiedMethodKey capabilityName name
          label = renderCapabilityMethodKeyIn (contextOwner inputs) methodKey
          at = node
      withDiagnosticContext (CheckingMethod label) at $
        withExceptT (appendDiagnosticSecondaryLabel at MethodDeclaration) $ do
          methodType <- case lookupClassMethod facts methodKey of
            Just definition -> pure definition
            Nothing -> invariantFailure "internal declaration invariant: checked method lacks a signature"
          (rawScheme, variables) <-
            step
              ( instantiateMethodSignature
                  targetScheme
                  (classMethodParameter methodType)
                  (classMethodScheme methodType)
              )
          let retained = normalizedConstraintArguments (scopeSuperclassRoutes facts) (instantiatedConstraints rawScheme)
              assumptions = map snd retained
          (tree, owned) <-
            capture
              ( withUnmarkedDeclaration MethodRole node name $
                  checkExpression
                    env
                    (ExpectedType (instantiatedType rawScheme) (MethodTypeMismatch label))
                    expression
              )
          defaultIntegerLiterals (fromEnum (solverNextTypeVar initial)) (const False)
          checkedState <- get
          unless (Signature.universalVariablesValid variables (fromEnum (solverNextTypeVar initial)) checkedState) $
            typeError (setDiagnosticPrimarySpan at (mkTypeErrorDiagnostic (InvalidUniversalSignature label)))
          residual <- solveRequirements (Just (binderIdentity binder)) Map.empty assumptions (const False) owned
          emit residual
          let binding = checkedBinding binder (map fst retained) tree
          binding `seq` pure (name, binding)
