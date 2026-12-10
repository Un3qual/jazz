{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Runtime.Observation.Render
  ( encodeRuntimeObservationJson,
    renderRuntimeObservationHuman,
  )
where

import Data.Aeson (Key)
import Data.Aeson.Encoding
  ( Encoding,
    encodingToLazyByteString,
    int,
    pair,
    pairs,
    text,
    word64,
  )
import Data.ByteString.Lazy (ByteString)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Word (Word64)
import Jazz.Compiler.Runtime.Observation
  ( RuntimeObservationReport (..),
    RuntimeStatistics (..),
    RuntimeTermination (..),
  )

runtimeObservationSchemaVersion :: Int
runtimeObservationSchemaVersion = 2

renderRuntimeObservationHuman :: RuntimeObservationReport -> Text
renderRuntimeObservationHuman report =
  Text.unlines
    ( ["Jazz runtime statistics", "termination: " <> terminationName (runtimeObservationTermination report)]
        <> statisticLines (runtimeObservationStatistics report)
    )

encodeRuntimeObservationJson :: RuntimeObservationReport -> ByteString
encodeRuntimeObservationJson = encodingToLazyByteString . reportEncoding

reportEncoding :: RuntimeObservationReport -> Encoding
reportEncoding report =
  pairs
    ( pair "schemaVersion" (int runtimeObservationSchemaVersion)
        <> pair "termination" (text (terminationName (runtimeObservationTermination report)))
        <> pair "statistics" (statisticsEncoding (runtimeObservationStatistics report))
    )

statisticsEncoding :: RuntimeStatistics -> Encoding
statisticsEncoding statistics =
  pairs (foldMap (\(key, _, value) -> pair key (word64 value)) (statisticFields statistics))

statisticLines :: RuntimeStatistics -> [Text]
statisticLines =
  map (\(_, label, value) -> label <> ": " <> Text.pack (show value)) . statisticFields

statisticFields :: RuntimeStatistics -> [(Key, Text, Word64)]
statisticFields statistics =
  [ ("evaluatorTransitions", "evaluator transitions", runtimeEvaluatorTransitions statistics),
    ("forcedValues", "forced values", runtimeForcedValues statistics),
    ("applications", "applications", runtimeApplications statistics),
    ("closureApplications", "closure applications", runtimeClosureApplications statistics),
    ("builtinApplications", "builtin applications", runtimeBuiltinApplications statistics),
    ("constructorApplications", "constructor applications", runtimeConstructorApplications statistics),
    ("methodApplications", "method applications", runtimeMethodApplications statistics),
    ("currentContinuationDepth", "current continuation depth", runtimeCurrentContinuationDepth statistics),
    ("maximumContinuationDepth", "maximum continuation depth", runtimeMaximumContinuationDepth statistics),
    ("closuresCreated", "closures created", runtimeClosuresCreated statistics),
    ("bindingsCaptured", "bindings captured", runtimeBindingsCaptured statistics),
    ("maximumCaptureWidth", "maximum capture width", runtimeMaximumCaptureWidth statistics),
    ("listCellsConstructed", "list cells constructed", runtimeListCellsConstructed statistics),
    ("tuplesConstructed", "tuples constructed", runtimeTuplesConstructed statistics),
    ( "saturatedAdtValuesConstructed",
      "saturated ADT values constructed",
      runtimeSaturatedAdtValuesConstructed statistics
    ),
    ("patternAttempts", "pattern attempts", runtimePatternAttempts statistics),
    ("patternMatches", "pattern matches", runtimePatternMatches statistics),
    ("patternBindings", "pattern bindings", runtimePatternBindings statistics),
    ("builtinCalls", "builtin calls", runtimeBuiltinCalls statistics),
    ("hostOperations", "host operations", runtimeHostOperations statistics),
    ("deferredCacheHits", "deferred cache hits", runtimeDeferredCacheHits statistics),
    ("deferredCacheMisses", "deferred cache misses", runtimeDeferredCacheMisses statistics),
    ( "deferredCacheRecursiveEvaluations",
      "deferred cache recursive evaluations",
      runtimeDeferredCacheRecursiveEvaluations statistics
    )
  ]

terminationName :: RuntimeTermination -> Text
terminationName termination =
  case termination of
    RuntimeSucceeded -> "succeeded"
    RuntimeFailed -> "failed"
