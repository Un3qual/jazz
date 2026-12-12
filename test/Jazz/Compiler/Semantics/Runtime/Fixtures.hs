{-# LANGUAGE OverloadedStrings #-}

-- | Small executable builders for runtime tests, independent of type inference.
module Jazz.Compiler.Semantics.Runtime.Fixtures
  ( FixtureExpr (ExecutableFixture),
    fixtureScope,
    compileFixture,
    expressionLiteral,
    expressionVariable,
    expressionConstructor,
    expressionLambda,
    expressionList,
    expressionTuple,
    expressionApply,
    expressionIf,
    expressionPatternCase,
    expressionBlock,
    expressionKernelBinary,
    expressionKernelFunction,
    expressionUnselectedMethod,
    patternWildcard,
    patternVariable,
    patternLiteral,
    patternList,
    patternTuple,
    patternConstructor,
    caseArm,
    statementLet,
    statementExpression,
    dataConstructor,
    statementData,
    fixtureValueName,
  )
where

import Control.Monad (foldM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (State, runState, state)
import Control.Monad.Trans.Writer.CPS (WriterT, censor, listen, runWriterT, tell)
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Data.List (unsnoc)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Jazz.Compiler.BuiltinCatalog (lookupKernelBuiltinSymbol)
import Jazz.Compiler.Diagnostics (SourceSpan)
import Jazz.Compiler.Identity
import Jazz.Compiler.Invariant (invariantFailure)
import Jazz.Compiler.Literal (Literal (..))
import Jazz.Compiler.Lowering (prepareLiteral)
import Jazz.Compiler.MatchPattern (MatchPattern (..))
import Jazz.Compiler.Modules.Identity
import Jazz.Compiler.Name
import Jazz.Compiler.Operator (builtinOperatorFunction)
import Jazz.Compiler.Runtime.Callable (RuntimeCallableIdentity (..))
import Jazz.Compiler.Runtime.Executable
import Jazz.Compiler.SourceSpan (pointSpan)
import Jazz.Compiler.TypeRepresentation (SignatureType)
import Jazz.TestCore (fixturePatternLiteral)

type Environment = Map.Map ResolvedName RuntimeAddress

type Build = WriterT IntSet (State Int)

data Context = Context SourceUnitOwner Environment (Maybe Text) Int

data FixtureExpr
  = ExpressionFixture (Context -> Build Code)
  | ScopeFixture [FixtureStatement]
  | ExecutableFixture ScopeCode Environment

data FixtureStatement
  = LetFixture Identifier SourceSpan FixtureExpr
  | DataFixture [(Identifier, Int)]
  | ActionFixture FixtureExpr

newtype FixturePattern = FixturePattern (Context -> Build (PatternCode, Environment))

data FixtureArm = FixtureArm FixturePattern (Maybe FixtureExpr) FixtureExpr

fresh :: Build Int
fresh = lift (state (\next -> (next, next + 1)))

fixtureValueName :: Identifier -> ResolvedName
fixtureValueName = resolvedLocalName ValueNamespace

expressionLiteral :: Literal -> FixtureExpr
expressionLiteral literal = ExpressionFixture (const (pure (code (Constant (prepareLiteral literal)))))

expressionVariable :: Identifier -> FixtureExpr
expressionVariable name = ExpressionFixture $ \(Context _ environment _ _) ->
  case lookupKernelBuiltinSymbol (identifierText name) of
    Just symbol -> pure (code (Kernel symbol))
    Nothing -> do
      let address = Map.findWithDefault maxBound (fixtureValueName name) environment
      tell (IntSet.singleton address)
      pure (code (Reference address))

expressionConstructor :: Identifier -> FixtureExpr
expressionConstructor name = ExpressionFixture $ \(Context owner environment _ _) -> do
  let target = resolveDeclarationOwner owner (resolvedLocalName ConstructorNamespace name)
      address = fromMaybe (error "unbound fixture constructor") (Map.lookup target environment)
  tell (IntSet.singleton address)
  pure (code (Reference address))

expressionLambda :: Identifier -> FixtureExpr -> FixtureExpr
expressionLambda name body = ExpressionFixture $ \(Context owner environment origin stage) -> do
  address <- fresh
  let nested = Context owner (Map.insert (fixtureValueName name) address environment) origin (stage + 1)
  (result, captures) <- listen $ censor (IntSet.delete address) (buildExpression nested body)
  let identity = ClosureCallable (BinderId (owner, NodeId address)) (fromMaybe "<lambda <standalone>:1:1>" origin) stage (identifierText name)
  pure (code (Lambda (FunctionCode address captures result identity)))

expressionList, expressionTuple :: [FixtureExpr] -> FixtureExpr
expressionList = expressions List
expressionTuple = expressions Tuple

expressions :: ([Code] -> Instruction) -> [FixtureExpr] -> FixtureExpr
expressions constructor values = ExpressionFixture $ \context -> code . constructor <$> traverse (buildExpression (anonymous context)) values

expressionApply :: FixtureExpr -> FixtureExpr -> FixtureExpr
expressionApply function argument = ExpressionFixture $ \context ->
  code <$> (Apply <$> buildExpression (anonymous context) function <*> buildExpression (anonymous context) argument)

expressionIf :: FixtureExpr -> FixtureExpr -> FixtureExpr -> FixtureExpr
expressionIf condition yes no = ExpressionFixture $ \context ->
  code <$> (Branch <$> buildExpression (anonymous context) condition <*> buildExpression context yes <*> buildExpression context no)

expressionPatternCase :: FixtureExpr -> [FixtureArm] -> FixtureExpr
expressionPatternCase subject arms = ExpressionFixture $ \context ->
  code <$> (Match <$> buildExpression (anonymous context) subject <*> traverse (buildArm context) arms)

expressionBlock :: [FixtureStatement] -> FixtureExpr
expressionBlock = ScopeFixture

expressionKernelBinary :: Text -> FixtureExpr -> FixtureExpr -> FixtureExpr
expressionKernelBinary symbol left right = expressionApply (expressionApply (expressionKernelFunction symbol) left) right

expressionKernelFunction :: Text -> FixtureExpr
expressionKernelFunction symbol = case symbol of
  "$" -> expressionLambda "function" (expressionLambda "argument" (expressionApply (expressionVariable "function") (expressionVariable "argument")))
  "!=" -> negated "=="
  "<=" -> negated ">"
  ">=" -> negated "<"
  _ -> expressionVariable (mkIdentifier ("__kernel_" <> fromMaybe (error "unknown fixture operator") (builtinOperatorFunction symbol) <> "Int64"))
  where
    negated positive =
      expressionLambda "left" $
        expressionLambda "right" $
          expressionIf (expressionKernelBinary positive (expressionVariable "left") (expressionVariable "right")) (expressionLiteral (LBool False)) (expressionLiteral (LBool True))

-- Deliberately unselected method for runtime evidence-invariant tests.
expressionUnselectedMethod :: FixtureExpr
expressionUnselectedMethod = ExpressionFixture $ \(Context owner _ _ _) -> do
  address <- fresh
  let key = (CapabilityId (resolveDeclarationOwner owner (resolvedLocalName CapabilityNamespace (mkIdentifier "Fixture"))), mkIdentifier "method")
      scope = ScopeCode [] [MethodReference address (MethodCallable key "fixture method") 0] [] (code (Reference address))
  pure (code (Block scope))

patternWildcard :: FixturePattern
patternWildcard = FixturePattern (const (pure (Ignore, Map.empty)))

patternVariable :: Identifier -> FixturePattern
patternVariable name = FixturePattern $ \Context {} -> do
  address <- fresh
  pure (Bind address, Map.singleton (fixtureValueName name) address)

patternLiteral :: Literal -> FixturePattern
patternLiteral literal = FixturePattern (const (pure (MatchLiteral (fixturePatternLiteral literal), Map.empty)))

patternList, patternTuple :: [FixturePattern] -> FixturePattern
patternList = patterns MatchList
patternTuple = patterns MatchTuple

patternConstructor :: Identifier -> [FixturePattern] -> FixturePattern
patternConstructor name fields = FixturePattern $ \context@(Context owner _ _ _) ->
  buildPattern context (patterns (MatchConstructor (resolveDeclarationOwner owner (resolvedLocalName ConstructorNamespace name))) fields)

patterns :: ([PatternCode] -> PatternCode) -> [FixturePattern] -> FixturePattern
patterns constructor fields = FixturePattern $ \context -> do
  children <- traverse (buildPattern context) fields
  pure (constructor (map fst children), foldMap snd children)

buildPattern :: Context -> FixturePattern -> Build (PatternCode, Environment)
buildPattern context (FixturePattern build) = build context

caseArm :: FixturePattern -> Maybe FixtureExpr -> FixtureExpr -> FixtureArm
caseArm = FixtureArm

buildArm :: Context -> FixtureArm -> Build ArmCode
buildArm (Context owner environment origin stage) (FixtureArm patternValue guard body) = do
  (patternCode, bindings) <- buildPattern (Context owner environment origin stage) patternValue
  let context = Context owner (bindings <> environment) origin stage
      bound = IntSet.fromList (Map.elems bindings)
  censor (IntSet.\\ bound) $ ArmCode patternCode <$> traverse (buildExpression (anonymous context)) guard <*> buildExpression context body

statementLet :: Identifier -> SourceSpan -> FixtureExpr -> FixtureStatement
statementLet = LetFixture

statementExpression :: SourceSpan -> FixtureExpr -> FixtureStatement
statementExpression _ = ActionFixture

dataConstructor :: Identifier -> [SignatureType ResolvedName Identifier] -> (Identifier, Int)
dataConstructor name fields = (name, length fields)

statementData :: SourceSpan -> Identifier -> [Identifier] -> [(Identifier, Int)] -> FixtureStatement
statementData _ _ _ = DataFixture

code :: Instruction -> Code
code = Code (pointSpan 1 1)

anonymous :: Context -> Context
anonymous (Context owner environment _ _) = Context owner environment Nothing 1

buildExpression :: Context -> FixtureExpr -> Build Code
buildExpression context (ExpressionFixture build) = build context
buildExpression context (ScopeFixture statements) = do
  (scope, _) <- buildScope context statements
  pure (code (Block (scope {scopeFinal = fromMaybe (invariantFailure "expression scope has no terminal") (scopeFinal scope)})))
buildExpression _ ExecutableFixture {} = error "compiled fixture used as an expression"

buildScope :: Context -> [FixtureStatement] -> Build (ScopeCode, Environment)
buildScope (Context owner outer origin stage) statements = do
  reserved <- traverse reserve statements
  let local = Map.unions reserved
      allBindings = local <> outer
      bound = IntSet.fromList (concatMap Map.elems reserved)
      step (bindings, declarations, actions, environment) (statement, sites) = do
        let next = sites <> environment
            context = Context owner next origin stage
        case statement of
          LetFixture name at body -> do
            (value, captures) <- listen (buildExpression (Context owner next (Just (identifierText name)) 1) body)
            let address = sites Map.! fixtureValueName name
                binding = BindingCode (value {codeLocation = at}) Ordinary captures
            pure ((address, binding) : bindings, declarations, Initialize address : actions, next)
          DataFixture constructors ->
            pure (bindings, [Constructor (sites Map.! target name) (RuntimeConstructorShape (target name) arity) | (name, arity) <- constructors] <> declarations, actions, next)
          ActionFixture body -> do
            value <- buildExpression context body
            pure (bindings, declarations, Execute value : actions, next)
  (bindings, declarations, actions, _) <-
    censor (IntSet.\\ bound) $
      foldM step ([], [], [], allBindings) (zip statements reserved)
  let (prefix, terminal) = case unsnoc (reverse actions) of
        Just (rest, Execute value) -> (rest, Just value)
        _ -> (reverse actions, Nothing)
  pure (ScopeCode (reverse bindings) (reverse declarations) prefix terminal, local)
  where
    target = resolveDeclarationOwner owner . resolvedLocalName ConstructorNamespace
    reserve statement = case statement of
      LetFixture name _ _ -> one (fixtureValueName name)
      DataFixture constructors -> Map.unions <$> traverse (one . target . fst) constructors
      ActionFixture _ -> pure Map.empty
    one name = Map.singleton name <$> fresh

compileFixture :: SourceUnitOwner -> FixtureExpr -> FixtureExpr
compileFixture _ fixture@ExecutableFixture {} = fixture
compileFixture owner expression =
  let context = Context owner Map.empty Nothing 1
      statements = case expression of ScopeFixture values -> values; _ -> [ActionFixture expression]
      (((scope, declarations), _), _) = runState (runWriterT (buildScope context statements)) 0
   in ExecutableFixture scope declarations

fixtureScope :: FixtureExpr -> ScopeCode
fixtureScope fixture = case compileFixture (StandaloneSourceUnit standaloneModulePath) fixture of
  ExecutableFixture scope _ -> scope
  _ -> error "fixture did not compile"
