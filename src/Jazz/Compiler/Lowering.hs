{-# LANGUAGE OverloadedStrings #-}

-- | Lower checked source structure once. Execution receives fixed references,
-- declaration recipes, capture plans and prepared patterns.
module Jazz.Compiler.Lowering
  ( LoweredScope,
    loweredScopeCode,
    linkedDefinitions,
    loweredScopeBoundReferences,
    loweredScopeRequiredReferences,
    ProgramLoweringState,
    initialLoweringState,
    loweringAddresses,
    lowerScope,
    lowerScopeDefinitions,
    prepareLiteral,
    runtimeDefinitionName,
  )
where

import Control.DeepSeq (deepseq, force)
import Control.Monad (forM_)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (State, get, gets, modify', runState)
import qualified Control.Monad.Trans.State.Strict as State
import Control.Monad.Trans.Writer.CPS (WriterT, censor, listen, runWriterT, tell)
import Data.Functor.Identity (runIdentity)
import qualified Data.IntMap.Strict as IntMap
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Text as Text
import Jazz.Compiler.AST (ScopeAction (..))
import Jazz.Compiler.CheckedSyntax
import Jazz.Compiler.Diagnostics (SourceSpan (..))
import Jazz.Compiler.DictionaryRecipe (DictionaryRecipe (..), traverseDictionaryRecipe)
import Jazz.Compiler.Identity
import Jazz.Compiler.Invariant (requireInvariant)
import Jazz.Compiler.Literal (Literal (..))
import Jazz.Compiler.MatchPattern (MatchPattern (..))
import Jazz.Compiler.Modules.Identity (SourceUnitOwner (..), renderModulePath, sourceUnitOwnerPath)
import Jazz.Compiler.Name
import Jazz.Compiler.Runtime.Callable (RuntimeCallableIdentity (ClosureCallable, MethodCallable))
import Jazz.Compiler.Runtime.Executable
import Jazz.Compiler.SourceSpan (sourcePathFilePath)
import Jazz.Compiler.TypeInference.Evidence (EvidenceHoleId (..), EvidenceTerm)

-- Linking and enclosing capture planning consume these facts during preparation.
-- Executable nested blocks retain only their bindings, declarations and actions.
-- The constructor is private: public code can consume, but cannot forge or
-- update, the materialized product returned by lowerScope.
type LoweredScope = LoweredRecipe (Maybe Code)

data LoweredRecipe terminal = LoweredScope (ScopeRecipe terminal) IntSet IntSet

loweredScopeCode :: LoweredRecipe terminal -> ScopeRecipe terminal
loweredScopeCode (LoweredScope code _ _) = code

loweredScopeBoundReferences :: LoweredRecipe terminal -> IntSet
loweredScopeBoundReferences (LoweredScope _ references _) = references

loweredScopeRequiredReferences :: LoweredRecipe terminal -> IntSet
loweredScopeRequiredReferences (LoweredScope _ _ references) = references

-- Entry work and all entry definitions survive intact. Dependency scopes
-- have no work of their own in module mode. Follow captures from the entry,
-- including private selections and methods of any reachable implementations.
linkedDefinitions ::
  [LoweredScope] ->
  LoweredScope ->
  ([(RuntimeAddress, BindingCode)], [DeclarationCode])
linkedDefinitions dependencies entry
  -- Standalone source can run a Prelude before the entry. Its initializers
  -- and terminal expression are additional roots, so retain it intact.
  | any hasWork earlier = (bindings <> scopeBindings mainScope, declarations <> scopeDeclarations mainScope)
  | otherwise =
      ( filter (live . fst) bindings <> scopeBindings mainScope,
        filter (live . declarationAddress) declarations <> scopeDeclarations mainScope
      )
  where
    mainScope = loweredScopeCode entry
    earlier = map loweredScopeCode dependencies
    hasWork part = not (null (scopeActions part) && null (scopeFinal part))
    bindings = concatMap scopeBindings earlier
    declarations = concatMap scopeDeclarations earlier
    captures =
      IntMap.fromList
        ( [(address, bindingCaptures body) | (address, body) <- bindings]
            <> [(declarationAddress item, declarationCaptures item) | item <- declarations]
        )
    live address = IntSet.member address reachable
    reachable = visit IntSet.empty (IntSet.toList (loweredScopeRequiredReferences entry))
    visit seen [] = seen
    visit seen (address : pending)
      | IntSet.member address seen = visit seen pending
      | Just next <- IntMap.lookup address captures =
          visit (IntSet.insert address seen) (IntSet.foldr (:) pending next)
      | otherwise = visit seen pending

data ProgramLoweringState = ProgramLoweringState
  { loweringAddresses :: Map ResolvedReference RuntimeAddress,
    compiledDefaults :: Map CapabilityMethodKey BindingCode,
    nextSelectedAddress :: RuntimeAddress
  }

initialLoweringState :: ProgramLoweringState
initialLoweringState = ProgramLoweringState Map.empty Map.empty (-1)

type AddressPreparation = State ProgramLoweringState

type PrivateBindings = [(RuntimeAddress, BindingCode)]

data LocalLowering = LocalLowering !ProgramLoweringState PrivateBindings

type Preparation = WriterT IntSet (State LocalLowering)

withAddressState :: AddressPreparation value -> State LocalLowering value
withAddressState action = State.state $ \(LocalLowering program bindings) ->
  case runState action program of
    (value, next) -> (value, LocalLowering next bindings)

liftAddress :: AddressPreparation value -> Preparation value
liftAddress = lift . withAddressState

-- Each binding body or active scope owns its first-demand cells.
prepareLocal :: Preparation value -> AddressPreparation ((value, IntSet), PrivateBindings)
prepareLocal action = State.state $ \program ->
  case runState (runWriterT action) (LocalLowering program []) of
    (result, LocalLowering next reversed) -> ((result, reverse reversed), next)

lowerScope :: CheckedEvidence -> [CheckedDeclaration] -> CheckedScope Maybe -> AddressPreparation LoweredScope
lowerScope = lowerModuleScope True

lowerScopeDefinitions :: CheckedEvidence -> [CheckedDeclaration] -> CheckedScope Maybe -> AddressPreparation LoweredScope
lowerScopeDefinitions = lowerModuleScope False

lowerModuleScope :: Bool -> CheckedEvidence -> [CheckedDeclaration] -> CheckedScope Maybe -> AddressPreparation LoweredScope
lowerModuleScope includeWork inputs declarations statements =
  {-# SCC "jazz-stage:core-emission" #-}
  do
    -- Defaults become closed immutable recipes in their defining module.
    forM_ [(key, body) | CheckedClass _ _ defaults <- declarations, (key, body) <- defaults] $
      \(key, binding) -> do
        body <- prepareBinding inputs binding
        let closed = force body
        closed `seq` modify' (\state -> state {compiledDefaults = Map.insert key closed (compiledDefaults state)})
    nominal <- concat <$> traverse (prepareDeclaration inputs) declarations
    let work
          | includeWork = PrepareWork (traverse (prepareExpression inputs IntSet.empty Nothing 1) (checkedResult statements))
          | otherwise = DefinitionsOnly Nothing
    emitted <- prepareScope inputs nominal statements work
    -- Code must not retain a closing context through a delayed field.
    loweredScopeCode emitted `deepseq` pure emitted

-- Assign an address when a checked reference first enters executable code.
-- The book is preparation-only; boundary links retain just their needed names.
prepareAddress :: ResolvedReference -> AddressPreparation RuntimeAddress
prepareAddress reference = do
  state <- get
  let addresses = loweringAddresses state
  case Map.lookup reference addresses of
    Just address -> pure address
    Nothing -> do
      let address = Map.size addresses
      modify' (\current -> current {loweringAddresses = Map.insert reference address addresses})
      pure address

-- A used reference is both addressed and reported to enclosing capture planning.
useReference :: (Monad m) => m RuntimeAddress -> WriterT IntSet m RuntimeAddress
useReference allocate = do
  address <- lift allocate
  tell (IntSet.singleton address)
  pure address
{-# INLINE useReference #-}

captureReference :: ResolvedReference -> Preparation RuntimeAddress
captureReference = useReference . withAddressState . prepareAddress

occurrenceEvidence :: CheckedEvidence -> [EvidenceHoleId] -> [EvidenceTerm]
occurrenceEvidence context holes =
  [ proof
  | EvidenceHoleId hole <- holes,
    proof <- requireInvariant "missing checked evidence hole" (IntMap.lookup hole context)
  ]

prepareDictionary :: EvidenceTerm -> WriterT IntSet AddressPreparation DictionaryCode
prepareDictionary =
  traverseDictionaryRecipe
    (useReference . prepareAddress . ImplementationDictionaryReference)
    (\reference path -> DictionaryParameter <$> useReference (prepareAddress reference) <*> pure path)
{-# INLINE prepareDictionary #-}

-- A lambda parameter or arm binder is unavailable to cells allocated before it.
prepareSelection ::
  IntSet -> SourceSpan -> ResolvedReference -> EvidenceTerm -> [EvidenceTerm] -> Preparation Instruction
prepareSelection unavailable at reference proof proofs = do
  (instruction, references) <-
    liftAddress $
      runWriterT $ do
        address <- useReference (prepareAddress reference)
        first <- prepareDictionary proof
        rest <- traverse prepareDictionary proofs
        pure (SupplyDictionaries address (first NonEmpty.:| rest))
  if IntSet.disjoint references unavailable
    then do
      address <- lift $ State.state $ \(LocalLowering program bindings) ->
        let next = nextSelectedAddress program
            binding = BindingCode (Code at instruction) Selection references
            allocated = program {nextSelectedAddress = next - 1}
         in (next, LocalLowering allocated ((next, binding) : bindings))
      tell (IntSet.singleton address)
      pure (Reference address)
    else tell references >> pure instruction

prepareExpression :: CheckedEvidence -> IntSet -> Maybe Text.Text -> Int -> CheckedExpr -> Preparation Code
prepareExpression context unavailable origin stage expression =
  Code (checkedLocation expression) <$> case checkedForm expression of
    CheckedLiteral literal -> pure (Constant (prepareLiteral literal))
    CheckedReference (BuiltinReference symbol) _ -> pure (Kernel symbol)
    CheckedReference reference holes -> case occurrenceEvidence context holes of
      [] -> Reference <$> captureReference reference
      proof : proofs -> prepareSelection unavailable (checkedLocation expression) reference proof proofs
    CheckedFunction parameters rows ->
      lowerFunction context unavailable origin stage (checkedLocation expression) parameters rows
    CheckedList elements -> List <$> traverse prepare elements
    CheckedTuple elements -> Tuple <$> traverse prepare elements
    CheckedApply function argument -> Apply <$> prepare function <*> prepare argument
    CheckedIf condition yes no -> Branch <$> prepare condition <*> prepareResult yes <*> prepareResult no
    CheckedCase scrutinee rows ->
      Match <$> prepare scrutinee <*> traverse (lowerRow context unavailable origin stage) (NonEmpty.toList rows)
    CheckedBlock statements -> do
      let terminal = prepareExpression context IntSet.empty origin stage (runIdentity (checkedResult statements))
      emitted <- liftAddress (prepareScope context [] statements (PrepareWork terminal))
      tell (loweredScopeRequiredReferences emitted IntSet.\\ loweredScopeBoundReferences emitted)
      pure (Block (loweredScopeCode emitted))
  where
    prepare = prepareExpression context unavailable Nothing 1
    prepareResult = prepareExpression context unavailable origin stage

-- A single unguarded row matches each parameter before the next lambda is
-- returned. Guarded/multiple rows select only after all arguments have arrived.
lowerFunction ::
  CheckedEvidence ->
  IntSet ->
  Maybe Text.Text ->
  Int ->
  SourceSpan ->
  NonEmpty CheckedParameter ->
  NonEmpty CheckedRow ->
  Preparation Instruction
lowerFunction context unavailable origin stage at parameters rows = case rows of
  CheckedRow patterns Nothing body NonEmpty.:| [] -> single unavailable stage (NonEmpty.zip parameters patterns)
    where
      single blocked index ((parameter, patternValue) NonEmpty.:| rest) =
        lowerLambda blocked origin index at parameter $ \inside -> do
          let continuation unavailableHere = case rest of
                [] -> prepareExpression context unavailableHere origin (index + 1) body
                next : remaining -> Code at <$> single unavailableHere (index + 1) (next NonEmpty.:| remaining)
          case patternValue of
            Ignore -> continuation inside
            Bind same | same == checkedParameterBinder parameter -> continuation inside
            _ -> do
              scrutinee <- parameterReference at parameter
              arm <- lowerArm context inside patternValue Nothing continuation
              pure (Code (checkedParameterSpan parameter) (Match scrutinee [arm]))
  _ -> multiple unavailable stage parameters
    where
      multiple blocked index (parameter NonEmpty.:| rest) =
        lowerLambda blocked origin index at parameter $ \inside ->
          case rest of
            [] -> do
              arguments <- traverse (parameterReference at) (NonEmpty.toList parameters)
              let scrutinee = case arguments of
                    [one] -> one
                    values -> Code at (Tuple values)
              arms <- traverse (lowerRow context inside origin (index + 1)) (NonEmpty.toList rows)
              pure (Code at (Match scrutinee arms))
            next : remaining -> Code at <$> multiple inside (index + 1) (next NonEmpty.:| remaining)

lowerLambda ::
  IntSet ->
  Maybe Text.Text ->
  Int ->
  SourceSpan ->
  CheckedParameter ->
  (IntSet -> Preparation Code) ->
  Preparation Instruction
lowerLambda unavailable origin stage at parameter body = do
  let binder@(BinderId (owner, _)) = checkedParameterBinder parameter
  address <- liftAddress (prepareAddress (LexicalReference binder))
  (executable, captures) <-
    listen $
      censor (IntSet.delete address) $
        body (IntSet.insert address unavailable)
  let label = maybe "<argument>" (renderResolvedNameIn owner) (checkedParameterName parameter)
      identity = ClosureCallable binder (fromMaybe (lambdaIdentity owner at) origin) stage label
  pure (Lambda (FunctionCode address captures executable identity))

parameterReference :: SourceSpan -> CheckedParameter -> Preparation Code
parameterReference at parameter = do
  address <- captureReference (LexicalReference (checkedParameterBinder parameter))
  pure (Code at (Reference address))

lowerRow :: CheckedEvidence -> IntSet -> Maybe Text.Text -> Int -> CheckedRow -> Preparation ArmCode
lowerRow context unavailable origin stage (CheckedRow patterns guard body) =
  lowerArm context unavailable combined guard (\bound -> prepareExpression context bound origin stage body)
  where
    combined = case NonEmpty.toList patterns of
      [one] -> one
      values -> MatchTuple values

lowerArm ::
  CheckedEvidence ->
  IntSet ->
  CheckedPattern ->
  Maybe CheckedExpr ->
  (IntSet -> Preparation Code) ->
  Preparation ArmCode
lowerArm context unavailable patternValue guard body = do
  (patternCode, bound) <- liftAddress (preparePattern patternValue)
  let inside = bound <> unavailable
  censor (IntSet.\\ bound) $
    ArmCode patternCode <$> traverse (prepareExpression context inside Nothing 1) guard <*> body inside

prepareLiteral :: Literal -> PreparedLiteral
prepareLiteral literal = case literal of
  LInt value -> IntegerConstant value
  LFloat value _ _ -> FloatConstant value
  LBool value -> BooleanConstant value
  LChar value -> CharacterConstant value
  LText value -> TextConstant value

preparePattern :: CheckedPattern -> AddressPreparation (PatternCode, IntSet)
preparePattern = runWriterT . traverse (useReference . prepareAddress . LexicalReference)

data ScopeWork terminal = PrepareWork (Preparation terminal) | DefinitionsOnly terminal

prepareScope ::
  CheckedEvidence ->
  [DeclarationCode] ->
  CheckedScope shape ->
  ScopeWork terminal ->
  AddressPreparation (LoweredRecipe terminal)
prepareScope context nominal scope work = do
  definitions <- traverse prepareValue (checkedBindings scope)
  (((actions, final), workReferences), selected) <-
    case work of
      DefinitionsOnly result -> pure ((([], result), IntSet.empty), [])
      PrepareWork result ->
        prepareLocal ((,) <$> traverse prepareAction (checkedActions scope) <*> result)
  let bindings = selected <> definitions
      bound = IntSet.fromList (map fst bindings <> map declarationAddress nominal)
      required = foldMap (bindingCaptures . snd) bindings <> foldMap declarationCaptures nominal
  pure (LoweredScope (ScopeCode bindings nominal actions final) bound (required <> workReferences))
  where
    prepareValue binding =
      (,) <$> prepareAddress (LexicalReference (checkedBinder binding)) <*> prepareBinding context binding
    prepareAction (InitializeBinding binder) = Initialize <$> captureReference (LexicalReference binder)
    prepareAction (Evaluate expression) = Execute <$> prepareExpression context IntSet.empty Nothing 1 expression

prepareDeclaration ::
  CheckedEvidence ->
  CheckedDeclaration ->
  AddressPreparation [DeclarationCode]
prepareDeclaration context declaration = case declaration of
  CheckedData constructors -> traverse constructor constructors
  CheckedClass owner methods _ -> traverse (method owner) methods
  CheckedImplementation identity projections plan -> do
    reference <- prepareAddress (ImplementationDictionaryReference identity)
    let prepareMethod choice = case choice of
          CheckedDefaultMethod key ->
            gets
              ( requireInvariant "missing compiled class default"
                  . Map.lookup key
                  . compiledDefaults
              )
          CheckedSuppliedMethod body -> prepareBinding context body
    bodies <- traverse prepareMethod plan
    pure [Implementation reference projections bodies]
  where
    constructor (CheckedConstructorHeader binder name arity) = do
      address <- prepareAddress (LexicalReference binder)
      pure (Constructor address (RuntimeConstructorShape name arity))
    method owner (key@(capability, member), slot) = do
      address <- prepareAddress (CapabilityMethodReference capability member)
      pure (MethodReference address (MethodCallable key (renderCapabilityMethodKeyIn owner key)) slot)

prepareBinding :: CheckedEvidence -> CheckedBinding -> AddressPreparation BindingCode
prepareBinding context binding = do
  ((executable, references), selected) <-
    prepareLocal (prepareExpression context IntSet.empty (Just label) 1 (checkedBindingBody binding))
  bindings <- traverse prepareParameter (zip [0 ..] (checkedIncomingEvidence binding))
  let mode = maybe Ordinary WithDictionaries (NonEmpty.nonEmpty bindings)
      parametersSet = IntSet.fromList (map fst bindings)
      selectedSet = IntSet.fromList (map fst selected)
      captures = (references <> foldMap (bindingCaptures . snd) selected) IntSet.\\ selectedSet
      retained = case selected of
        [] -> executable
        _ -> Code (codeLocation executable) (Block (ScopeCode selected [] [] executable))
  pure (BindingCode retained mode (captures IntSet.\\ parametersSet))
  where
    BinderId (owner, _) = checkedBinder binding
    label = renderName (runtimeDefinitionName owner (checkedBindingName binding))
    prepareParameter (index, incoming) = do
      address <- prepareAddress (EvidenceParameterReference (checkedBinder binding) index)
      pure (address, incoming)

declarationAddress :: DeclarationCode -> RuntimeAddress
declarationAddress declaration = case declaration of
  Constructor reference _ -> reference
  MethodReference reference _ _ -> reference
  Implementation reference _ _ -> reference

declarationCaptures :: DeclarationCode -> IntSet
declarationCaptures (Implementation _ _ methods) = foldMap bindingCaptures methods
declarationCaptures _ = IntSet.empty

lambdaIdentity :: SourceUnitOwner -> SourceSpan -> Text.Text
lambdaIdentity owner location =
  "<lambda "
    <> path
    <> ":"
    <> Text.pack (show (spanLine location))
    <> ":"
    <> Text.pack (show (spanColumn location))
    <> ">"
  where
    path =
      maybe
        (renderModulePath (sourceUnitOwnerPath owner))
        (Text.pack . sourcePathFilePath)
        (spanSourcePath location)

runtimeDefinitionName :: SourceUnitOwner -> ResolvedName -> ResolvedName
runtimeDefinitionName owner name = case name of
  UserName (ResolvedUserName CurrentModule namespace identifier) ->
    UserName (ResolvedUserName (sourceUnitOwnerOrigin owner) namespace identifier)
  _ -> name
