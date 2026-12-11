{-# LANGUAGE OverloadedStrings #-}

module Jazz.Compiler.Semantics.BindingSignature.ComputationTests (computationTests) where

import Control.Monad (unless, void)
import Control.Monad.Trans.Except (runExceptT)
import Control.Monad.Trans.Reader (runReaderT)
import qualified Control.Monad.Trans.State.Strict as State
import Control.Monad.Trans.Writer.Strict (runWriterT)
import qualified Data.Sequence as Seq
import Jazz.Compiler.Diagnostics (diagnosticTypeError, mkTypeErrorDiagnostic, pointSpan)
import Jazz.Compiler.Diagnostics.Cause (TypeErrorCause (..), UnificationFailure (IncompatibleTypes))
import Jazz.Compiler.Identity (CapabilityId (..))
import Jazz.Compiler.Modules.Identity (SourceUnitOwner (StandaloneSourceUnit), standaloneModulePath)
import Jazz.Compiler.Name (NameNamespace (CapabilityNamespace), mkIdentifier, resolvedLocalName)
import Jazz.Compiler.TypeInference.Computation
  ( Check,
    Requirement (..),
    capture,
    checkRelation,
    emit,
    get,
    runCheck,
    step,
    typeError,
  )
import Jazz.Compiler.TypeInference.Evidence (EvidenceHoleId (..))
import Jazz.Compiler.TypeInference.Solver (freshTypeVar, resolveType)
import Jazz.Compiler.TypeInference.State
  ( CheckContext (..),
    CheckState (checkSolver),
    SolverState (solverNextTypeVar),
    initialCheckState,
    initialSolverState,
  )
import Jazz.Compiler.TypeRepresentation (SemanticType (SemanticBool, SemanticText, SemanticTuple))
import Jazz.TestHarness (NamedTest)

computationTests :: [NamedTest]
computationTests =
  [ ("checking exposes state and requirements only on success", checkComputationOwnership),
    ("successful relations commit without demanding diagnostic inputs", checkRelationSuccess),
    ("failed relations discard partial substitutions and preserve the precise failure", checkRelationFailure)
  ]

checkComputationOwnership :: IO ()
checkComputationOwnership = do
  let capability = CapabilityId (resolvedLocalName CapabilityNamespace (mkIdentifier "Dummy"))
      wanted = Seq.singleton (DictionaryRequirement (EvidenceHoleId 0) (pointSpan 1 1) capability SemanticBool)
      success = void (step freshTypeVar) >> emit wanted >> pure (7 :: Int)
      failure = success >> typeError (mkTypeErrorDiagnostic MissingBlockResult) :: Check Int
      demand label predicate = unless predicate (fail label)
  demand "success exposes exactly its own requirements and allocation" $
    case runCheck (error "unused checking context") initialCheckState success of
      Right (7, requirements, state) -> Seq.length requirements == 1 && solverNextTypeVar (checkSolver state) == 1
      _ -> False
  demand "rejection carries its diagnostic without a state or requirements" $
    case runCheck (error "unused checking context") initialCheckState (failure >> error "checking continued after failure") of
      Left diagnostic -> diagnosticTypeError diagnostic == Just MissingBlockResult
      _ -> False
  demand "capture owns requirements without forwarding" $
    case runCheck (error "unused checking context") initialCheckState (capture success) of
      Right ((7, owned), surrounding, _) -> Seq.length owned == 1 && Seq.null surrounding
      _ -> False

checkRelationSuccess :: IO ()
checkRelationSuccess = do
  let action = do
        variable <- step freshTypeVar
        checkRelation (error "successful relation demanded its reason") variable SemanticBool
        solver <- get
        pure (resolveType solver variable)
  case runCheck (error "successful relation demanded its owner") initialCheckState action of
    Right (SemanticBool, wanted, final)
      | Seq.null wanted && solverNextTypeVar (checkSolver final) == 1 -> pure ()
    _ -> fail "successful relation did not commit exactly its substitution"

checkRelationFailure :: IO ()
checkRelationFailure = do
  let (variable, solver) = freshTypeVar initialSolverState
      initial = initialCheckState {checkSolver = solver}
      inputs =
        CheckContext
          (StandaloneSourceUnit standaloneModulePath)
          (error "failed relation demanded name context")
          (error "failed relation demanded declaration inventory")
          (error "failed relation demanded constructor inventory")
          Nothing
      action =
        checkRelation
          (Just (ListElementTypeMismatch variable SemanticBool))
          (SemanticTuple [variable, SemanticBool])
          (SemanticTuple [SemanticText, SemanticText])
      ((result, wanted), final) =
        State.runState (runReaderT (runWriterT (runExceptT action)) inputs) initial
  unless
    ( resolveType (checkSolver final) variable == variable
        && solverNextTypeVar (checkSolver final) == solverNextTypeVar solver
        && Seq.null wanted
    )
    (fail "failed relation committed partial work")
  case result of
    Left (diagnostic, _) -> case diagnosticTypeError diagnostic of
      Just (UnificationError (Just ListElementTypeMismatch {}) (IncompatibleTypes SemanticBool SemanticText)) ->
        pure ()
      _ -> fail "failed relation lost its reason or precise leaf failure"
    Right _ -> fail "incompatible relation succeeded"
