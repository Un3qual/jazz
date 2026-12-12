{-# LANGUAGE OverloadedStrings #-}

-- | Opaque execution state and its language transitions. The driver supplies
-- interruption/Boolean-demand policy and owns the masking boundary.
module Jazz.Compiler.Runtime.Engine.Machine
  ( EvaluationMachine,
    EvaluationContext (..),
    EvaluationProgress (..),
    scopeMachine,
    advanceEvaluationMachine,
    abandonEvaluation,
    failEvaluation,
  )
where

import Control.Monad (replicateM_, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except
  ( ExceptT (..),
    except,
    runExceptT,
    throwE,
    withExceptT,
  )
import Control.Monad.Trans.State.Strict (StateT, modify', runStateT)
import Data.Bifunctor (first)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Sequence as Seq
import Data.Word (Word64)
import Jazz.Compiler.BuiltinCatalog
  ( BuiltinSymbol (..),
    builtinSymbolArity,
  )
import Jazz.Compiler.Diagnostics (Diagnostic, SourceSpan, diagnosticPrimarySpan, setDiagnosticPrimarySpan)
import Jazz.Compiler.Diagnostics.Runtime (BooleanContext (..), RuntimeErrorCause (..))
import Jazz.Compiler.Runtime.Callable (RuntimeCallableIdentity (..))
import Jazz.Compiler.Runtime.Cell (CellState (..), abandonCell, beginCell, completeCell, readCell)
import Jazz.Compiler.Runtime.Dictionaries
  ( applyDictionaryArguments,
    invalidDictionaryCode,
  )
import Jazz.Compiler.Runtime.Executable
import Jazz.Compiler.Runtime.Host
  ( HostIOCategory,
    RuntimeHost (..),
    hostIOCategoryToken,
    hostIOFailureMessage,
  )
import Jazz.Compiler.Runtime.Observation
  ( RuntimeApplicationKind (..),
    RuntimeConstructionKind (..),
    RuntimeDeferredCacheKind (..),
    RuntimeObservationState,
    recordRuntimeApplication,
    recordRuntimeBuiltinCall,
    recordRuntimeClosureCreation,
    recordRuntimeConstruction,
    recordRuntimeDeferredCacheOutcome,
    recordRuntimeForcedValue,
    recordRuntimeHostOperation,
    recordRuntimePatternAttempt,
    recordRuntimePatternMatch,
    recordRuntimeProfileClose,
    recordRuntimeProfileOpen,
    recordRuntimeTransition,
  )
import Jazz.Compiler.Runtime.Outcome
  ( RuntimeControl (..),
  )
import Jazz.Compiler.Runtime.Primitives (evalBuiltin)
import Jazz.Compiler.Runtime.Rendering (renderRuntimeType, runtimeDiagnostic, runtimeInvariant)
import Jazz.Compiler.Runtime.ScopeCells (allocateScope)
import Jazz.Compiler.Runtime.Semantics
  ( isFunctionValue,
    matchCaseArm,
    preparedLiteralValue,
  )
import Jazz.Compiler.Runtime.Types
  ( DeferredCell,
    DeferredRecipe (..),
    ExecutionEnv,
    MemoAllocator,
    RuntimeClosure (..),
    RuntimeEntry (..),
    RuntimeValue (..),
    constructorRuntimeValue,
  )

-- Observation is the only threaded state; live cells remain in IO.
type Evaluation = ExceptT RuntimeControl (StateT RuntimeObservationState IO)

data EvaluationControl
  = EvaluateExpression ExecutionEnv Code
  | ApplyCallable RuntimeValue RuntimeValue
  | ApplyMethodBody RuntimeValue RuntimeValue
  | ForceEntry RuntimeEntry
  | ReturnRuntimeValue RuntimeValue
  | EvaluateScope ExecutionEnv [ActionCode] (Maybe Code)
  | FinishEmptyScope

-- | First-order continuation frames make evaluation order inspectable and
-- keep Jazz recursion on the heap instead of the Haskell call stack.
data EvaluationFrame
  = EvaluateApplicationArgument ExecutionEnv Code
  | ApplyEvaluatedFunction RuntimeValue
  | EvaluateSequence RuntimeConstructionKind ExecutionEnv [RuntimeValue] [Code]
  | ResumeScope ExecutionEnv [ActionCode] (Maybe Code)
  | CompleteBinding DeferredCell
  | RestoreAnnotation RuntimeCallableIdentity
  | CollectMapped RuntimeValue [RuntimeValue] [RuntimeValue]
  | CollectFiltered RuntimeValue RuntimeValue [RuntimeValue] [RuntimeValue]
  | EvaluateIfBranch ExecutionEnv Code Code
  | EvaluateCaseArms ExecutionEnv [ArmCode]
  | EvaluateCaseGuard ExecutionEnv RuntimeValue ExecutionEnv Code [ArmCode]
  | ForceReturnedValue

data EvaluationContinuation
  = NoContinuation
  | EvaluationContinuation !Int !(Maybe SourceSpan) !EvaluationFrame EvaluationContinuation

-- | 'evaluationContinuationDepth' is the cached length of
-- 'evaluationContinuations'. All frame pushes and pops must update both fields
-- together so observation can read the depth in constant time.
data EvaluationMachine = EvaluationMachine
  { evaluationControl :: !EvaluationControl,
    evaluationLocation :: !(Maybe SourceSpan),
    evaluationContinuations :: !EvaluationContinuation,
    evaluationContinuationDepth :: !Word64,
    evaluationProfileFrames :: !Int
  }

data TransitionProgress
  = TransitionFinished (Maybe RuntimeValue)
  | TransitionContinues !EvaluationMachine

data EvaluationContext = EvaluationContext
  { evaluationAllocator :: MemoAllocator,
    evaluationHost :: RuntimeHost,
    evaluationCheckpoint :: IO (),
    observationTransitionsEnabled :: !Bool,
    observationStatisticsEnabled :: Bool,
    observationProfileEnabled :: Bool,
    demandBoolean :: BooleanContext -> RuntimeValue -> Evaluation Bool
  }

-- The driver can start a scope, but cannot forge continuation/depth state.
scopeMachine :: ExecutionEnv -> [ActionCode] -> Maybe Code -> EvaluationMachine
scopeMachine env actions final =
  EvaluationMachine (EvaluateScope env actions final) Nothing NoContinuation 0 0

abandonEvaluation :: EvaluationMachine -> IO ()
abandonEvaluation = traversePendingCells abandonCell

failEvaluation :: RuntimeControl -> EvaluationMachine -> IO RuntimeControl
failEvaluation raw machine = do
  let failure = locateFailure (evaluationLocation machine) raw
  traversePendingCells (\cell -> completeCell cell (Left failure)) machine
  pure failure

locateFailure :: Maybe SourceSpan -> RuntimeControl -> RuntimeControl
locateFailure (Just location) (RuntimeDiagnostic diagnostic)
  | Nothing <- diagnosticPrimarySpan diagnostic =
      RuntimeDiagnostic (setDiagnosticPrimarySpan location diagnostic)
locateFailure _ failure = failure

traversePendingCells :: (DeferredCell -> IO ()) -> EvaluationMachine -> IO ()
traversePendingCells visit = collect . evaluationContinuations
  where
    collect NoContinuation = pure ()
    collect (EvaluationContinuation _ _ frame rest) = case frame of
      CompleteBinding cell -> visit cell >> collect rest
      _ -> collect rest

throwRuntimeDiagnostic :: (Monad m) => Diagnostic -> ExceptT RuntimeControl m value
throwRuntimeDiagnostic = throwE . RuntimeDiagnostic

liftRuntimeResult :: (Monad m) => Either Diagnostic value -> ExceptT RuntimeControl m value
liftRuntimeResult = withExceptT RuntimeDiagnostic . except

observeWhen :: Bool -> (RuntimeObservationState -> RuntimeObservationState) -> Evaluation ()
observeWhen enabled update = when enabled (lift (modify' update))

recordEvaluationTransition ::
  EvaluationContext -> EvaluationMachine -> Evaluation ()
recordEvaluationTransition context machine =
  observeWhen
    (observationTransitionsEnabled context)
    (recordRuntimeTransition (evaluationContinuationDepth machine))

checkpointTransition ::
  EvaluationContext -> EvaluationMachine -> Evaluation ()
checkpointTransition context machine = do
  liftIO (evaluationCheckpoint context)
  recordEvaluationTransition context machine

-- Keep the flat driver result, without a session or allocator state wrapper.
data EvaluationProgress
  = EvaluationFailed RuntimeControl RuntimeObservationState
  | EvaluationFinished (Maybe RuntimeValue) RuntimeObservationState
  | EvaluationContinues EvaluationMachine RuntimeObservationState

advanceEvaluationMachine ::
  EvaluationContext -> EvaluationMachine -> RuntimeObservationState -> IO EvaluationProgress
advanceEvaluationMachine context machine initial = do
  (progress, observed) <-
    runStateT
      (runExceptT (recordEvaluationTransition context machine >> stepEvaluationMachine context machine))
      initial
  pure $ case progress of
    Left failure -> EvaluationFailed failure observed
    Right (TransitionFinished value) -> EvaluationFinished value observed
    Right (TransitionContinues next) -> EvaluationContinues next observed

stepEvaluationMachine ::
  EvaluationContext ->
  EvaluationMachine ->
  Evaluation TransitionProgress
stepEvaluationMachine context machine =
  case evaluationControl machine of
    EvaluateExpression env expression ->
      stepExpression context machine env expression
    ApplyCallable functionValue argumentValue ->
      stepCallable True context machine functionValue argumentValue
    ApplyMethodBody functionValue argumentValue ->
      stepCallable False context machine functionValue argumentValue
    ForceEntry runtimeValue -> stepForce context machine runtimeValue
    ReturnRuntimeValue runtimeValue -> resumeRuntimeValue context machine runtimeValue
    EvaluateScope env actions final -> stepScope machine env actions final
    FinishEmptyScope -> pure (TransitionFinished Nothing)

-- Fuse value production with one return step. Frame resumption selects its
-- next control without evaluating it, so nested returns stay on the heap trampoline.
-- No producer starts a cell before this checkpoint; the driver's cleanup frame
-- snapshot therefore still owns every pending cell.
{-# INLINE deliverRuntimeValue #-}
deliverRuntimeValue ::
  EvaluationContext ->
  EvaluationMachine ->
  RuntimeValue ->
  Evaluation TransitionProgress
deliverRuntimeValue context machine runtimeValue = do
  checkpointTransition context machine
  resumeRuntimeValue context machine runtimeValue

resumeRuntimeValue ::
  EvaluationContext ->
  EvaluationMachine ->
  RuntimeValue ->
  Evaluation TransitionProgress
resumeRuntimeValue context machine runtimeValue =
  {-# SCC "runtime:resume-continuation" #-}
  do
    closeActiveProfiles machine
    case evaluationContinuations machine of
      NoContinuation -> pure (TransitionFinished (Just runtimeValue))
      EvaluationContinuation parentProfiles parentLocation frame rest ->
        resumeEvaluationFrame
          context
          machine
            { evaluationContinuations = rest,
              evaluationContinuationDepth = evaluationContinuationDepth machine - 1,
              evaluationProfileFrames = parentProfiles,
              evaluationLocation = parentLocation
            }
          frame
          runtimeValue

{-# INLINE stepScope #-}
stepScope ::
  EvaluationMachine ->
  ExecutionEnv ->
  [ActionCode] ->
  Maybe Code ->
  Evaluation TransitionProgress
stepScope machine env actions final = case actions of
  [] -> continueWith (maybe FinishEmptyScope (EvaluateExpression env) final) machine
  Initialize reference : rest -> do
    entry <- lookupCell env reference
    case entry of
      DictionaryFunction {} -> continueWith (EvaluateScope env rest final) machine
      _ -> suspendEvaluation machine (ResumeScope env rest final) (ForceEntry entry)
  Execute code : rest ->
    suspendEvaluation machine (ResumeScope env rest final) (EvaluateExpression env code)

lookupCell :: ExecutionEnv -> Int -> Evaluation RuntimeEntry
lookupCell env reference =
  {-# SCC "runtime:lookup-binding" #-}
  case IntMap.lookup reference env of
    Just cell -> pure cell
    Nothing -> throwRuntimeDiagnostic (runtimeInvariant "missing prepared reference")

stepForce ::
  EvaluationContext ->
  EvaluationMachine ->
  RuntimeEntry ->
  Evaluation TransitionProgress
stepForce context machine value =
  {-# SCC "runtime:force-binding" #-}
  do
    observeWhen (observationStatisticsEnabled context) recordRuntimeForcedValue
    case value of
      DeferredEntry cell -> do
        status <- liftIO (readCell cell)
        let observe =
              observeWhen (observationStatisticsEnabled context) . recordRuntimeDeferredCacheOutcome
        case status of
          Completed result -> do
            observe DeferredCacheHit
            forced <- except result
            deliverRuntimeValue context machine forced
          Evaluating diagnostic -> do
            observe DeferredCacheRecursiveEvaluation
            throwRuntimeDiagnostic diagnostic
          Abandoned ->
            throwRuntimeDiagnostic
              (runtimeDiagnostic AbandonedRuntimeCell)
          Suspended recipe -> do
            liftIO (beginCell cell (deferredRecursionDiagnostic recipe))
            observe DeferredCacheMiss
            suspendEvaluation
              machine
              (CompleteBinding cell)
              ( EvaluateExpression
                  (deferredEnvironment recipe)
                  (deferredExpression recipe)
              )
      AnnotatedEntry annotation inner -> suspendEvaluation machine (RestoreAnnotation annotation) (ForceEntry inner)
      ValueEntry actual -> deliverRuntimeValue context machine actual
      _ -> throwRuntimeDiagnostic invalidDictionaryCode

stepExpression ::
  EvaluationContext ->
  EvaluationMachine ->
  ExecutionEnv ->
  Code ->
  Evaluation TransitionProgress
stepExpression context machine env code =
  {-# SCC "runtime:evaluate-expression" #-}
  case codeInstruction code of
    Constant literal -> deliverRuntimeValue context machine (preparedLiteralValue literal)
    Reference reference -> do
      value <- lookupCell env reference
      checkpointTransition context machine
      stepForce context machine value
    Kernel symbol -> deliverRuntimeValue context machine (VBuiltin symbol [])
    Lambda function -> do
      closure <- pure $! closureForFunction env function
      observeWhen
        (observationStatisticsEnabled context)
        (recordRuntimeClosureCreation (IntMap.size (runtimeClosureEnvironment closure)))
      deliverRuntimeValue context machine (VClosure closure)
    List [] -> deliverRuntimeValue context machine (VList [])
    List (element : rest) ->
      suspendEvaluation
        machine
        (EvaluateSequence ListCellConstruction env [] rest)
        (EvaluateExpression env element)
    Tuple [] -> do
      observeWhen (observationStatisticsEnabled context) (recordRuntimeConstruction TupleConstruction 1)
      deliverRuntimeValue context machine (VTuple [])
    Tuple (element : rest) ->
      suspendEvaluation
        machine
        (EvaluateSequence TupleConstruction env [] rest)
        (EvaluateExpression env element)
    Apply function argument ->
      suspendEvaluation
        machine
        (EvaluateApplicationArgument env argument)
        (EvaluateExpression env function)
    SupplyDictionaries reference dictionaries -> do
      value <- lookupCell env reference
      case value of
        DeferredEntry {} -> suspendEvaluation machine ForceReturnedValue (ForceEntry value)
        _ -> supply dictionaries value
    Branch condition yes no ->
      suspendEvaluation
        machine
        (EvaluateIfBranch env yes no)
        (EvaluateExpression env condition)
    Match scrutinee arms ->
      suspendEvaluation
        machine
        (EvaluateCaseArms env arms)
        (EvaluateExpression env scrutinee)
    Block scope -> do
      environment <- liftIO (allocateScope (evaluationAllocator context) env scope)
      continueWith
        (EvaluateScope environment (scopeActions scope) (Just (scopeFinal scope)))
        machine
  where
    supply dictionaries value = do
      prepared <- liftDictionaryResult (applyDictionaryArguments env dictionaries value)
      checkpointTransition context machine
      stepForce context machine prepared

stepCallable ::
  Bool ->
  EvaluationContext ->
  EvaluationMachine ->
  RuntimeValue ->
  RuntimeValue ->
  Evaluation TransitionProgress
stepCallable tailTransfer context machine functionValue argumentValue =
  {-# SCC "runtime:enter-callable" #-}
  case functionValue of
    VAnnotated identity innerFunctionValue ->
      begin MethodApplication identity
        >>= continueWith (ApplyMethodBody innerFunctionValue argumentValue)
    VClosure closure -> do
      profiledMachine <- begin ClosureApplication (functionIdentity (runtimeClosureFunction closure))
      enterClosure profiledMachine closure argumentValue
    VBuiltin builtinFunction capturedArgs -> do
      profiledMachine <- begin BuiltinApplication (BuiltinCallable builtinFunction)
      stepBuiltin context profiledMachine builtinFunction (capturedArgs <> [argumentValue])
    VConstructorApplication shape capturedArgs -> do
      profiledMachine <- begin ConstructorApplication (ConstructorCallable (runtimeConstructorName shape))
      let value = constructorRuntimeValue shape (capturedArgs Seq.|> argumentValue)
      case value of
        VData {} ->
          observeWhen
            (observationStatisticsEnabled context)
            (recordRuntimeConstruction SaturatedAdtConstruction 1)
        _ -> pure ()
      deliverRuntimeValue context profiledMachine value
    _ -> do
      when (tailTransfer && observationProfileEnabled context) (closeActiveProfiles machine)
      throwRuntimeDiagnostic . runtimeDiagnostic . NonFunctionApplication $!
        renderRuntimeType functionValue
  where
    begin = beginCallable tailTransfer context machine

{-# INLINE beginCallable #-}
beginCallable ::
  Bool ->
  EvaluationContext ->
  EvaluationMachine ->
  RuntimeApplicationKind ->
  RuntimeCallableIdentity ->
  Evaluation EvaluationMachine
beginCallable tailTransfer context machine kind identity = do
  observeWhen (observationStatisticsEnabled context) (recordRuntimeApplication kind)
  let observed = observationProfileEnabled context
  when (tailTransfer && observed) (closeActiveProfiles machine)
  observeWhen observed (recordRuntimeProfileOpen identity)
  pure
    machine
      { evaluationProfileFrames =
          (if tailTransfer then 0 else evaluationProfileFrames machine)
            + if observed then 1 else 0
      }

enterClosure ::
  EvaluationMachine ->
  RuntimeClosure ->
  RuntimeValue ->
  Evaluation TransitionProgress
enterClosure machine closure argumentValue =
  {-# SCC "runtime:enter-closure" #-}
  continueWith
    (EvaluateExpression (environmentForClosure closure argumentValue) (functionBody (runtimeClosureFunction closure)))
    machine

resumeEvaluationFrame ::
  EvaluationContext ->
  EvaluationMachine ->
  EvaluationFrame ->
  RuntimeValue ->
  Evaluation TransitionProgress
resumeEvaluationFrame context machine frame runtimeValue =
  case frame of
    EvaluateApplicationArgument env argumentExpr ->
      suspendEvaluation
        machine
        (ApplyEvaluatedFunction runtimeValue)
        (EvaluateExpression env argumentExpr)
    -- Supplying the first argument cannot run an unsaturated primitive.
    -- Observed calls still need the method and builtin application boundaries.
    ApplyEvaluatedFunction functionValue
      | not (observationTransitionsEnabled context),
        Just symbol <- unappliedBuiltin functionValue,
        builtinSymbolArity symbol > 1 ->
          continueWith (ReturnRuntimeValue (VBuiltin symbol [runtimeValue])) machine
    ApplyEvaluatedFunction functionValue -> case functionValue of
      VClosure closure -> do
        -- Preserve the application boundary, then yield before evaluating the body.
        checkpointTransition context machine
        profiledMachine <-
          beginCallable True context machine ClosureApplication (functionIdentity (runtimeClosureFunction closure))
        enterClosure profiledMachine closure runtimeValue
      _ -> continueWith (ApplyCallable functionValue runtimeValue) machine
    EvaluateSequence kind env reversedElements remainingElements ->
      resumeSequence context machine kind env reversedElements remainingElements runtimeValue
    ResumeScope env actions final -> case actions of
      -- Initialization retains its driver boundary for lookup failures and cell ownership.
      Initialize _ : _ -> continueWith (EvaluateScope env actions final) machine
      _ -> do
        checkpointTransition context machine
        stepScope machine env actions final
    CompleteBinding cell -> do
      liftIO (completeCell cell (Right runtimeValue))
      continueWith (ReturnRuntimeValue runtimeValue) machine
    RestoreAnnotation annotation ->
      let value = if isFunctionValue runtimeValue then VAnnotated annotation runtimeValue else runtimeValue
       in continueWith (ReturnRuntimeValue value) machine
    CollectMapped function reversed rest -> do
      observeWhen observeStatistics (recordRuntimeConstruction ListCellConstruction 1)
      case rest of
        [] -> continueWith (ReturnRuntimeValue (VList (reverse (runtimeValue : reversed)))) machine
        element : remaining ->
          suspendEvaluation
            machine
            (CollectMapped function (runtimeValue : reversed) remaining)
            (ApplyCallable function element)
    CollectFiltered function element reversed rest -> do
      keep <- demandBoolean context FilterPredicate runtimeValue
      when keep $ observeWhen observeStatistics (recordRuntimeConstruction ListCellConstruction 1)
      let selected = if keep then element : reversed else reversed
      case rest of
        [] -> continueWith (ReturnRuntimeValue (VList (reverse selected))) machine
        next : remaining ->
          suspendEvaluation
            machine
            (CollectFiltered function next selected remaining)
            (ApplyCallable function next)
    EvaluateIfBranch env thenExpr elseExpr -> do
      condition <- demandBoolean context BranchCondition runtimeValue
      continueWith (EvaluateExpression env (if condition then thenExpr else elseExpr)) machine
    EvaluateCaseArms env caseArms ->
      continueCaseEvaluation context machine env runtimeValue caseArms
    EvaluateCaseGuard env scrutineeValue armEnv bodyExpr remainingArms -> do
      condition <- demandBoolean context CaseGuard runtimeValue
      if condition
        then continueWith (EvaluateExpression armEnv bodyExpr) machine
        else continueCaseEvaluation context machine env scrutineeValue remainingArms
    ForceReturnedValue -> continueWith (ForceEntry (ValueEntry runtimeValue)) machine
  where
    observeStatistics = observationStatisticsEnabled context
    unappliedBuiltin (VAnnotated _ (VBuiltin symbol [])) = Just symbol
    unappliedBuiltin (VBuiltin symbol []) = Just symbol
    unappliedBuiltin _ = Nothing

resumeSequence ::
  EvaluationContext ->
  EvaluationMachine ->
  RuntimeConstructionKind ->
  ExecutionEnv ->
  [RuntimeValue] ->
  [Code] ->
  RuntimeValue ->
  Evaluation TransitionProgress
resumeSequence context machine kind env reversedElements remainingElements runtimeValue = do
  observeWhen (observeStatistics && kind == ListCellConstruction) $
    recordRuntimeConstruction ListCellConstruction 1
  case remainingElements of
    [] -> do
      let elements = reverse (runtimeValue : reversedElements)
      when (kind == TupleConstruction) $
        observeWhen observeStatistics (recordRuntimeConstruction TupleConstruction 1)
      continueWith
        (ReturnRuntimeValue (if kind == ListCellConstruction then VList elements else VTuple elements))
        machine
    nextElement : rest ->
      suspendEvaluation
        machine
        (EvaluateSequence kind env (runtimeValue : reversedElements) rest)
        (EvaluateExpression env nextElement)
  where
    observeStatistics = observationStatisticsEnabled context

continueCaseEvaluation ::
  EvaluationContext ->
  EvaluationMachine ->
  ExecutionEnv ->
  RuntimeValue ->
  [ArmCode] ->
  Evaluation TransitionProgress
continueCaseEvaluation context machine env scrutineeValue =
  {-# SCC "runtime:match-case" #-}
  chooseArm
  where
    observeStatistics = observationStatisticsEnabled context
    chooseArm remainingArms =
      case remainingArms of
        [] ->
          throwRuntimeDiagnostic (runtimeDiagnostic UnmatchedPatternCase)
        caseArm : rest -> do
          observeWhen observeStatistics recordRuntimePatternAttempt
          case matchCaseArm scrutineeValue caseArm of
            Nothing -> chooseArm rest
            Just (patternBindings, guardExpr, bodyExpr) -> do
              observeWhen
                observeStatistics
                (recordRuntimePatternMatch (IntMap.size patternBindings))
              let armEnv =
                    {-# SCC "runtime:extend-pattern-environment" #-}
                    IntMap.union patternBindings env
              case guardExpr of
                Nothing -> continueWith (EvaluateExpression armEnv bodyExpr) machine
                Just conditionExpr ->
                  suspendEvaluation
                    machine
                    (EvaluateCaseGuard env scrutineeValue armEnv bodyExpr rest)
                    (EvaluateExpression armEnv conditionExpr)

continueWith ::
  EvaluationControl ->
  EvaluationMachine ->
  Evaluation TransitionProgress
continueWith control machine =
  {-# SCC "runtime:advance-control" #-}
  pure
    ( TransitionContinues
        machine
          { evaluationControl = control,
            evaluationLocation = case control of
              EvaluateExpression _ code -> Just (codeLocation code)
              _ -> evaluationLocation machine
          }
    )

suspendEvaluation ::
  EvaluationMachine ->
  EvaluationFrame ->
  EvaluationControl ->
  Evaluation TransitionProgress
suspendEvaluation machine frame nestedControl =
  {-# SCC "runtime:push-continuation" #-}
  continueWith
    nestedControl
    machine
      { evaluationContinuations =
          EvaluationContinuation
            (evaluationProfileFrames machine)
            (evaluationLocation machine)
            frame
            (evaluationContinuations machine),
        evaluationContinuationDepth = evaluationContinuationDepth machine + 1,
        evaluationProfileFrames = 0
      }

closeActiveProfiles :: EvaluationMachine -> Evaluation ()
closeActiveProfiles machine =
  replicateM_ (evaluationProfileFrames machine) (observeWhen True recordRuntimeProfileClose)

stepBuiltin ::
  EvaluationContext ->
  EvaluationMachine ->
  BuiltinSymbol ->
  [RuntimeValue] ->
  Evaluation TransitionProgress
stepBuiltin context machine builtin arguments = case (builtin, arguments) of
  (BuiltinMap, [function, VList elements]) -> complete $
    case elements of
      [] -> deliverRuntimeValue context machine (VList [])
      element : rest -> suspendEvaluation machine (CollectMapped function [] rest) (ApplyCallable function element)
  (BuiltinFilter, [function, VList elements]) -> complete $
    case elements of
      [] -> deliverRuntimeValue context machine (VList [])
      element : rest ->
        suspendEvaluation machine (CollectFiltered function element [] rest) (ApplyCallable function element)
  _
    | length arguments < builtinSymbolArity builtin ->
        deliverRuntimeValue context machine (VBuiltin builtin arguments)
    | otherwise -> complete $ do
        value <- executeBuiltin context builtin arguments
        deliverRuntimeValue context machine value
  where
    {-# INLINE complete #-}
    complete action = do
      observeWhen (observationStatisticsEnabled context) recordRuntimeBuiltinCall
      action

executeBuiltin ::
  EvaluationContext ->
  BuiltinSymbol ->
  [RuntimeValue] ->
  Evaluation RuntimeValue
executeBuiltin context builtinFunction arguments =
  case (builtinFunction, arguments) of
    (BuiltinReadTextRaw, [VText path]) ->
      hostResult VText "readText" (runtimeHostReadText host path)
    (BuiltinWriteTextRaw, [VText path, VText contents]) ->
      hostResult (const (VText "")) "writeText" (runtimeHostWriteText host path contents)
    (BuiltinReadStdinRaw, [VTuple []]) ->
      hostResult VText "readStdin" (runtimeHostReadStdin host)
    (BuiltinWriteStdoutRaw, [VText contents]) ->
      hostResult (const (VText "")) "writeStdout" (runtimeHostWriteStdout host contents)
    (BuiltinWriteStderrRaw, [VText contents]) ->
      hostResult (const (VText "")) "writeStderr" (runtimeHostWriteStderr host contents)
    (BuiltinArguments, [VTuple []]) -> do
      argumentsText <- observeHostOperation "arguments" (runtimeHostArguments host)
      let values = map VText argumentsText
      observeWhen
        (observationStatisticsEnabled context)
        (recordRuntimeConstruction ListCellConstruction (fromIntegral (length argumentsText)))
      pure (VList values)
    (BuiltinExit, [VInt status])
      | status >= 0 && status <= 255 -> do
          exitResult <- observeHostOperation "exit" (runtimeHostExit host status)
          case exitResult of
            Right () ->
              throwE (RuntimeExitRequested status)
            Left failure ->
              throwRuntimeDiagnostic
                (runtimeDiagnostic (HostExitFailure (hostIOFailureMessage failure)))
      | otherwise ->
          throwRuntimeDiagnostic
            (runtimeDiagnostic (InvalidExitStatus status))
    _ ->
      do
        (value, events) <-
          liftRuntimeResult (evalBuiltin (observationStatisticsEnabled context) builtinFunction arguments)
        mapM_ (\(kind, count) -> observeWhen True (recordRuntimeConstruction kind count)) events
        pure value
  where
    host = evaluationHost context
    hostResult render operation action = do
      outcome <- observeHostOperation operation action
      observeWhen (observationStatisticsEnabled context) (recordRuntimeConstruction TupleConstruction 1)
      pure (rawHostOutcome render outcome)
    observeHostOperation operation action = do
      observeWhen (observationStatisticsEnabled context) recordRuntimeHostOperation
      observeWhen (observationProfileEnabled context) (recordRuntimeProfileOpen (HostCallable operation))
      outcome <- liftIO action
      observeWhen (observationProfileEnabled context) recordRuntimeProfileClose
      pure outcome

rawHostOutcome :: (success -> RuntimeValue) -> Either HostIOCategory success -> RuntimeValue
rawHostOutcome renderSuccess outcome =
  case outcome of
    Right value ->
      VTuple [VBool True, renderSuccess value, VText "", VText ""]
    Left category ->
      VTuple
        [ VBool False,
          VText "",
          VText (hostIOCategoryToken category),
          VText (hostIOFailureMessage category)
        ]

environmentForClosure :: RuntimeClosure -> RuntimeValue -> ExecutionEnv
environmentForClosure (RuntimeClosure environment function) argument =
  {-# SCC "runtime:extend-call-environment" #-}
  IntMap.insert (functionParameter function) (ValueEntry argument) environment

closureForFunction :: ExecutionEnv -> FunctionCode -> RuntimeClosure
closureForFunction env function =
  {-# SCC "runtime:capture-closure" #-}
  let captured = IntMap.restrictKeys env (functionCaptures function)
   in captured `seq` RuntimeClosure captured function

liftDictionaryResult :: ExceptT Diagnostic IO value -> Evaluation value
liftDictionaryResult action = ExceptT (liftIO (first RuntimeDiagnostic <$> runExceptT action))
