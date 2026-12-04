{-# LANGUAGE DerivingStrategies #-}

module Jazz.Compiler.Runtime.Observation
  ( RuntimeApplicationKind (..),
    RuntimeCallableIdentity (..),
    RuntimeConstructionKind (..),
    RuntimeDeferredCacheKind (..),
    RuntimeObservationReport (..),
    RuntimeObservationRequest (..),
    RuntimeObservationResult (..),
    RuntimeOutcome (..),
    RuntimeProfileEvent (..),
    RuntimeSemanticProfile (..),
    RuntimeObservationState,
    RuntimeStatistics (..),
    RuntimeTermination (..),
    emptyRuntimeStatistics,
    finishRuntimeObservationResult,
    initialRuntimeObservationState,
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
    runtimeObservationEnabled,
    runtimeObservationProfileEnabled,
    runtimeObservationStatisticsEnabled,
    runtimeCallableDisplayName,
  )
where

import qualified Data.Foldable as Foldable
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Data.Word (Word64)
import Jazz.Compiler.Runtime.Callable (RuntimeCallableIdentity (..), runtimeCallableDisplayName)
import Jazz.Compiler.Runtime.Outcome (RuntimeOutcome (..))

data RuntimeObservationRequest
  = RuntimeObservationDisabled
  | RuntimeObservationStatistics
  | RuntimeObservationProfile
  | RuntimeObservationStatisticsAndProfile
  deriving (Bounded, Enum, Eq, Ord, Show)

data RuntimeTermination
  = RuntimeSucceeded
  | RuntimeFailed
  deriving (Eq, Ord, Show)

data RuntimeApplicationKind
  = ClosureApplication
  | BuiltinApplication
  | ConstructorApplication
  | MethodApplication
  deriving (Bounded, Enum, Eq, Ord, Show)

data RuntimeConstructionKind
  = ListCellConstruction
  | TupleConstruction
  | SaturatedAdtConstruction
  deriving (Bounded, Enum, Eq, Ord, Show)

data RuntimeDeferredCacheKind
  = DeferredCacheHit
  | DeferredCacheMiss
  | DeferredCacheRecursiveEvaluation
  deriving (Bounded, Enum, Eq, Ord, Show)

data RuntimeProfileEvent
  = RuntimeProfileOpen Int Word64
  | RuntimeProfileClose Int Word64
  deriving (Eq, Ord, Show)

data RuntimeSemanticProfile = RuntimeSemanticProfile
  { runtimeSemanticProfileTermination :: RuntimeTermination,
    runtimeSemanticProfileEndValue :: Word64,
    runtimeSemanticProfileFrames :: [RuntimeCallableIdentity],
    runtimeSemanticProfileEvents :: [RuntimeProfileEvent]
  }
  deriving (Eq, Show)

-- | Deterministic counts of semantic Jazz work, not Haskell allocations.
--
-- An evaluator transition is one logical control step, including fused value
-- delivery; forcing and application totals count the corresponding controls.
-- Application-kind totals include partial applications, while builtin calls
-- increment only when a builtin reaches its declared arity. Closure capture
-- width counts the retained environment references in a materialized closure.
-- Each reference counts once, including a dictionary or factory reference;
-- counting never inspects method tables, cells or captured environments.
--
-- List cells and tuples increment when source syntax or an allocating builtin
-- completes the corresponding Jazz value; operations that return an existing
-- list tail do not construct cells. Saturated ADT values increment when a
-- constructor application reaches its arity. Nullary constructors are shared
-- constants and do not represent per-use construction work.
--
-- A pattern attempt is one case arm considered. A match is a structurally
-- successful pattern even when its guard later rejects the arm, and bindings
-- count the names introduced by that pattern. Host operations increment only
-- when a validated builtin dispatch invokes the host. Deferred-cache outcomes
-- are recorded at the cache lookup that returns, begins, or rejects evaluation.
-- Continuation depth counts pending frames in the shared execution machine.
data RuntimeStatistics = RuntimeStatistics
  { runtimeEvaluatorTransitions :: !Word64,
    runtimeForcedValues :: !Word64,
    runtimeApplications :: !Word64,
    runtimeClosureApplications :: !Word64,
    runtimeBuiltinApplications :: !Word64,
    runtimeConstructorApplications :: !Word64,
    runtimeMethodApplications :: !Word64,
    runtimeCurrentContinuationDepth :: !Word64,
    runtimeMaximumContinuationDepth :: !Word64,
    runtimeClosuresCreated :: !Word64,
    runtimeBindingsCaptured :: !Word64,
    runtimeMaximumCaptureWidth :: !Word64,
    runtimeListCellsConstructed :: !Word64,
    runtimeTuplesConstructed :: !Word64,
    runtimeSaturatedAdtValuesConstructed :: !Word64,
    runtimePatternAttempts :: !Word64,
    runtimePatternMatches :: !Word64,
    runtimePatternBindings :: !Word64,
    runtimeBuiltinCalls :: !Word64,
    runtimeHostOperations :: !Word64,
    runtimeDeferredCacheHits :: !Word64,
    runtimeDeferredCacheMisses :: !Word64,
    runtimeDeferredCacheRecursiveEvaluations :: !Word64
  }
  deriving (Eq, Show)

data RuntimeObservationReport = RuntimeObservationReport
  { runtimeObservationTermination :: RuntimeTermination,
    runtimeObservationStatistics :: RuntimeStatistics,
    runtimeObservationProfile :: Maybe RuntimeSemanticProfile
  }
  deriving (Eq, Show)

data RuntimeObservationResult value = RuntimeObservationResult
  { runtimeObservationOutcome :: RuntimeOutcome value,
    runtimeObservationReport :: Maybe RuntimeObservationReport
  }
  deriving (Eq, Show)

data RuntimeObservationState = RuntimeObservationState
  { observationRequest :: !RuntimeObservationRequest,
    observationStatistics :: !RuntimeStatistics,
    observationProfile :: !(Maybe RuntimeProfileState)
  }

data RuntimeProfileState = RuntimeProfileState
  { profileFrameIndices :: !(Map RuntimeCallableIdentity Int),
    profileFrames :: !(Seq RuntimeCallableIdentity),
    profileEventsReversed :: ![RuntimeProfileEvent],
    profileOpenFrames :: ![Int]
  }

emptyRuntimeStatistics :: RuntimeStatistics
emptyRuntimeStatistics =
  RuntimeStatistics
    { runtimeEvaluatorTransitions = 0,
      runtimeForcedValues = 0,
      runtimeApplications = 0,
      runtimeClosureApplications = 0,
      runtimeBuiltinApplications = 0,
      runtimeConstructorApplications = 0,
      runtimeMethodApplications = 0,
      runtimeCurrentContinuationDepth = 0,
      runtimeMaximumContinuationDepth = 0,
      runtimeClosuresCreated = 0,
      runtimeBindingsCaptured = 0,
      runtimeMaximumCaptureWidth = 0,
      runtimeListCellsConstructed = 0,
      runtimeTuplesConstructed = 0,
      runtimeSaturatedAdtValuesConstructed = 0,
      runtimePatternAttempts = 0,
      runtimePatternMatches = 0,
      runtimePatternBindings = 0,
      runtimeBuiltinCalls = 0,
      runtimeHostOperations = 0,
      runtimeDeferredCacheHits = 0,
      runtimeDeferredCacheMisses = 0,
      runtimeDeferredCacheRecursiveEvaluations = 0
    }

initialRuntimeObservationState :: RuntimeObservationRequest -> RuntimeObservationState
initialRuntimeObservationState request =
  RuntimeObservationState
    { observationRequest = request,
      observationStatistics = emptyRuntimeStatistics,
      observationProfile =
        if requestProfiles request
          then Just initialRuntimeProfileState
          else Nothing
    }

runtimeObservationEnabled :: RuntimeObservationState -> Bool
runtimeObservationEnabled = (/= RuntimeObservationDisabled) . observationRequest

runtimeObservationProfileEnabled :: RuntimeObservationState -> Bool
runtimeObservationProfileEnabled = isJust . observationProfile

recordRuntimeTransition :: Word64 -> RuntimeObservationState -> RuntimeObservationState
recordRuntimeTransition continuationDepth observationState
  | not (runtimeObservationEnabled observationState) = observationState
  | otherwise =
      observationState
        { observationStatistics =
            statistics
              { runtimeEvaluatorTransitions = runtimeEvaluatorTransitions statistics + 1,
                runtimeCurrentContinuationDepth = depth,
                runtimeMaximumContinuationDepth = max depth (runtimeMaximumContinuationDepth statistics)
              }
        }
  where
    statistics = observationStatistics observationState
    depth = continuationDepth

recordRuntimeForcedValue :: RuntimeObservationState -> RuntimeObservationState
recordRuntimeForcedValue =
  updateRuntimeStatistics $ \statistics ->
    statistics {runtimeForcedValues = runtimeForcedValues statistics + 1}

recordRuntimeApplication ::
  RuntimeApplicationKind ->
  RuntimeObservationState ->
  RuntimeObservationState
recordRuntimeApplication applicationKind =
  updateRuntimeStatistics $ \statistics ->
    incrementApplicationKind
      applicationKind
      statistics {runtimeApplications = runtimeApplications statistics + 1}

recordRuntimeClosureCreation :: Int -> RuntimeObservationState -> RuntimeObservationState
recordRuntimeClosureCreation captureWidth =
  updateRuntimeStatistics $ \statistics ->
    statistics
      { runtimeClosuresCreated = runtimeClosuresCreated statistics + 1,
        runtimeBindingsCaptured = runtimeBindingsCaptured statistics + width,
        runtimeMaximumCaptureWidth = max width (runtimeMaximumCaptureWidth statistics)
      }
  where
    width = fromIntegral (max 0 captureWidth)

recordRuntimeConstruction ::
  RuntimeConstructionKind ->
  Word64 ->
  RuntimeObservationState ->
  RuntimeObservationState
recordRuntimeConstruction constructionKind amount =
  updateRuntimeStatistics (incrementConstruction constructionKind amount)

recordRuntimePatternAttempt :: RuntimeObservationState -> RuntimeObservationState
recordRuntimePatternAttempt =
  updateRuntimeStatistics $ \statistics ->
    statistics {runtimePatternAttempts = runtimePatternAttempts statistics + 1}

recordRuntimePatternMatch :: Int -> RuntimeObservationState -> RuntimeObservationState
recordRuntimePatternMatch bindingCount =
  updateRuntimeStatistics $ \statistics ->
    statistics
      { runtimePatternMatches = runtimePatternMatches statistics + 1,
        runtimePatternBindings = runtimePatternBindings statistics + fromIntegral (max 0 bindingCount)
      }

recordRuntimeBuiltinCall :: RuntimeObservationState -> RuntimeObservationState
recordRuntimeBuiltinCall =
  updateRuntimeStatistics $ \statistics ->
    statistics {runtimeBuiltinCalls = runtimeBuiltinCalls statistics + 1}

recordRuntimeHostOperation :: RuntimeObservationState -> RuntimeObservationState
recordRuntimeHostOperation =
  updateRuntimeStatistics $ \statistics ->
    statistics {runtimeHostOperations = runtimeHostOperations statistics + 1}

recordRuntimeDeferredCacheOutcome ::
  RuntimeDeferredCacheKind ->
  RuntimeObservationState ->
  RuntimeObservationState
recordRuntimeDeferredCacheOutcome cacheKind =
  updateRuntimeStatistics (incrementDeferredCacheKind cacheKind)

updateRuntimeStatistics ::
  (RuntimeStatistics -> RuntimeStatistics) ->
  RuntimeObservationState ->
  RuntimeObservationState
updateRuntimeStatistics update observationState =
  observationState {observationStatistics = update (observationStatistics observationState)}

recordRuntimeProfileOpen ::
  RuntimeCallableIdentity ->
  RuntimeObservationState ->
  RuntimeObservationState
recordRuntimeProfileOpen callableIdentity =
  updateRuntimeProfile (openProfileFrame callableIdentity)

recordRuntimeProfileClose :: RuntimeObservationState -> RuntimeObservationState
recordRuntimeProfileClose = updateRuntimeProfile closeProfileFrame

updateRuntimeProfile ::
  (Word64 -> RuntimeProfileState -> RuntimeProfileState) ->
  RuntimeObservationState ->
  RuntimeObservationState
updateRuntimeProfile update observationState =
  case observationProfile observationState of
    Nothing -> observationState
    Just profile ->
      -- Keep the event history, but release the previous observation snapshot.
      let logicalTime = runtimeEvaluatorTransitions (observationStatistics observationState)
          next = update logicalTime profile
       in logicalTime `seq` next `seq` observationState {observationProfile = Just next}

openProfileFrame :: RuntimeCallableIdentity -> Word64 -> RuntimeProfileState -> RuntimeProfileState
openProfileFrame callableIdentity logicalTime profileState =
  profileWithFrame
    { profileEventsReversed = RuntimeProfileOpen frameIndex logicalTime : profileEventsReversed profileWithFrame,
      profileOpenFrames = frameIndex : profileOpenFrames profileWithFrame
    }
  where
    (frameIndex, profileWithFrame) = internProfileFrame callableIdentity profileState

closeProfileFrame :: Word64 -> RuntimeProfileState -> RuntimeProfileState
closeProfileFrame logicalTime profileState =
  case profileOpenFrames profileState of
    frameIndex : remaining@(_ : _) ->
      profileState
        { profileEventsReversed = RuntimeProfileClose frameIndex logicalTime : profileEventsReversed profileState,
          profileOpenFrames = remaining
        }
    _ -> profileState

finishRuntimeObservationResult ::
  RuntimeOutcome value ->
  RuntimeObservationState ->
  RuntimeObservationResult value
finishRuntimeObservationResult outcome observationState =
  RuntimeObservationResult
    { runtimeObservationOutcome = outcome,
      runtimeObservationReport =
        if runtimeObservationEnabled observationState
          then
            Just
              RuntimeObservationReport
                { runtimeObservationTermination = termination,
                  runtimeObservationStatistics = finalStatistics,
                  runtimeObservationProfile =
                    finalizeRuntimeProfile termination finalStatistics
                      <$> observationProfile observationState
                }
          else Nothing
    }
  where
    termination =
      case outcome of
        RuntimeOutcomeFailed _ -> RuntimeFailed
        RuntimeOutcomeCompleted _ -> RuntimeSucceeded
        RuntimeOutcomeExited _ -> RuntimeSucceeded
    finalStatistics =
      (observationStatistics observationState)
        { runtimeCurrentContinuationDepth = 0
        }

runtimeObservationStatisticsEnabled :: RuntimeObservationState -> Bool
runtimeObservationStatisticsEnabled observationState =
  case observationRequest observationState of
    RuntimeObservationStatistics -> True
    RuntimeObservationStatisticsAndProfile -> True
    RuntimeObservationDisabled -> False
    RuntimeObservationProfile -> False

requestProfiles :: RuntimeObservationRequest -> Bool
requestProfiles request =
  case request of
    RuntimeObservationProfile -> True
    RuntimeObservationStatisticsAndProfile -> True
    RuntimeObservationDisabled -> False
    RuntimeObservationStatistics -> False

initialRuntimeProfileState :: RuntimeProfileState
initialRuntimeProfileState =
  RuntimeProfileState
    { profileFrameIndices = Map.singleton RootCallable 0,
      profileFrames = Seq.singleton RootCallable,
      profileEventsReversed = [RuntimeProfileOpen 0 0],
      profileOpenFrames = [0]
    }

internProfileFrame :: RuntimeCallableIdentity -> RuntimeProfileState -> (Int, RuntimeProfileState)
internProfileFrame callableIdentity profileState =
  case Map.lookup callableIdentity (profileFrameIndices profileState) of
    Just frameIndex -> (frameIndex, profileState)
    Nothing ->
      let frameIndex = Seq.length (profileFrames profileState)
       in ( frameIndex,
            profileState
              { profileFrameIndices =
                  Map.insert callableIdentity frameIndex (profileFrameIndices profileState),
                profileFrames =
                  profileFrames profileState Seq.|> callableIdentity
              }
          )

finalizeRuntimeProfile ::
  RuntimeTermination ->
  RuntimeStatistics ->
  RuntimeProfileState ->
  RuntimeSemanticProfile
finalizeRuntimeProfile termination statistics profileState =
  RuntimeSemanticProfile
    { runtimeSemanticProfileTermination = termination,
      runtimeSemanticProfileEndValue = logicalTime,
      runtimeSemanticProfileFrames = Foldable.toList (profileFrames profileState),
      runtimeSemanticProfileEvents =
        foldl
          (flip (:))
          (map (`RuntimeProfileClose` logicalTime) (profileOpenFrames profileState))
          (profileEventsReversed profileState)
    }
  where
    logicalTime = runtimeEvaluatorTransitions statistics

incrementApplicationKind :: RuntimeApplicationKind -> RuntimeStatistics -> RuntimeStatistics
incrementApplicationKind applicationKind statistics =
  case applicationKind of
    ClosureApplication ->
      statistics {runtimeClosureApplications = runtimeClosureApplications statistics + 1}
    BuiltinApplication ->
      statistics {runtimeBuiltinApplications = runtimeBuiltinApplications statistics + 1}
    ConstructorApplication ->
      statistics {runtimeConstructorApplications = runtimeConstructorApplications statistics + 1}
    MethodApplication ->
      statistics {runtimeMethodApplications = runtimeMethodApplications statistics + 1}

incrementConstruction :: RuntimeConstructionKind -> Word64 -> RuntimeStatistics -> RuntimeStatistics
incrementConstruction constructionKind amount statistics =
  case constructionKind of
    ListCellConstruction ->
      statistics {runtimeListCellsConstructed = runtimeListCellsConstructed statistics + amount}
    TupleConstruction ->
      statistics {runtimeTuplesConstructed = runtimeTuplesConstructed statistics + amount}
    SaturatedAdtConstruction ->
      statistics {runtimeSaturatedAdtValuesConstructed = runtimeSaturatedAdtValuesConstructed statistics + amount}

incrementDeferredCacheKind :: RuntimeDeferredCacheKind -> RuntimeStatistics -> RuntimeStatistics
incrementDeferredCacheKind cacheKind statistics =
  case cacheKind of
    DeferredCacheHit ->
      statistics {runtimeDeferredCacheHits = runtimeDeferredCacheHits statistics + 1}
    DeferredCacheMiss ->
      statistics {runtimeDeferredCacheMisses = runtimeDeferredCacheMisses statistics + 1}
    DeferredCacheRecursiveEvaluation ->
      statistics
        { runtimeDeferredCacheRecursiveEvaluations =
            runtimeDeferredCacheRecursiveEvaluations statistics + 1
        }
