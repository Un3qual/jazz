{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | Bind source variables, select nominal names and check type syntax once.
module Jazz.Compiler.TypeInference.TypeElaboration
  ( CheckedSignature (..),
    LinkedSignature (..),
    bindTypeVariables,
    typeBinders,
    resolveTypeName,
    elaborateType,
    knownType,
    elaborateParameterConstraint,
    elaborateSignature,
    checkSignature,
    checkTypeArgument,
    universalVariablesValid,
    signatureVariableKinds,
  )
where

import Data.Bifunctor (first)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Void (Void, absurd)
import Jazz.Compiler.AST (SourceParameterConstraint, SourceSignature, SourceType, SurfaceName)
import Jazz.Compiler.BuiltinCatalog (builtinType)
import Jazz.Compiler.Diagnostics (Diagnostic, SourceSpan, mkTypeErrorDiagnostic, setDiagnosticPrimarySpan)
import Jazz.Compiler.Diagnostics.Cause (SignaturePayloadFailure (..), SignatureTypeFailure (..), TypeErrorCause (UnboundSignatureTypeVariable))
import Jazz.Compiler.Identity (CapabilityId (..))
import Jazz.Compiler.Invariant (requireInvariant)
import Jazz.Compiler.KindInference (inferSignatureKinds)
import Jazz.Compiler.Modules.Resolver.NameScope (NameResolution (..), resolveName)
import Jazz.Compiler.Name (Identifier, NameNamespace (..), ResolvedName, identifierText, namePrefix, resolveDeclarationOwner)
import Jazz.Compiler.SemanticDeclarations
  ( ClassDefinition (..),
    DeclarationEnvironment (..),
    NominalType,
    SchemeBinder (..),
    SchemeBinderId,
    SchemeConstraint (..),
    ScopeCapabilityFacts (..),
    SemanticScheme,
    nominalKind,
    normalizeConstraints,
    quantifiedScheme,
  )
import Jazz.Compiler.TypeInference.Computation
  ( mkInvalidExplicitTypeApplicationArgumentError,
    mkInvalidSignatureTypeError,
  )
import Jazz.Compiler.TypeInference.Schemes (InstantiatedScheme (..), instantiateScheme)
import Jazz.Compiler.TypeInference.Solver (resolveType, variableIsOuter)
import Jazz.Compiler.TypeInference.State (SolverState (solverVariableKinds), checkedClass)
import Jazz.Compiler.TypeInference.Types (ExpressionType, TypeSchemeConstraint)
import Jazz.Compiler.TypeRepresentation
  ( Constraint (..),
    InferenceVariable,
    Kind (..),
    SemanticType (..),
    traverseTypeLeaves,
  )
import qualified Jazz.Compiler.TypeRepresentation as Type

-- Quantifier order is chosen once from authored occurrences, never rediscovered
-- from maps or from the later method/default checking environment.
bindTypeVariables :: [Identifier] -> Map.Map Text SchemeBinderId
bindTypeVariables names = Map.fromList (zip (nubOrd (map identifierText names)) [0 ..])

typeBinders :: Map.Map Text SchemeBinderId -> [SchemeBinderId]
typeBinders variables = take (Map.size variables) [0 ..]

resolveTypeName :: NameResolution -> NameNamespace -> SurfaceName -> Either Diagnostic ResolvedName
resolveTypeName context namespace source =
  resolveDeclarationOwner (nameResolutionSourceOwner context)
    <$> resolveName context Map.empty namespace source

sourceVariable :: NameResolution -> Map.Map Text variable -> Identifier -> Either Diagnostic variable
sourceVariable context variables source =
  maybe
    ( Left
        ( setDiagnosticPrimarySpan
            (nameResolutionSpan context)
            (mkTypeErrorDiagnostic (UnboundSignatureTypeVariable source))
        )
    )
    Right
    (Map.lookup (identifierText source) variables)

elaborateType ::
  NameResolution ->
  Map.Map Text variable ->
  (ResolvedName -> Either Diagnostic nominal) ->
  SourceType ->
  Either Diagnostic (SemanticType nominal variable)
elaborateType context variables nominal = traverseTypeLeaves named variable
  where
    named source
      | null (namePrefix source), Just builtin <- builtinType (identifierText source) = pure builtin
      | otherwise = SemanticNamedConstructor <$> (resolveTypeName context TypeNamespace source >>= nominal)
    variable = fmap SemanticVariable . sourceVariable context variables

knownType ::
  (SignatureTypeFailure -> Diagnostic) ->
  Map.Map ResolvedName nominal ->
  ResolvedName ->
  Either Diagnostic nominal
knownType report types name = maybe (Left (report (UnknownNamedType name))) Right (Map.lookup name types)

elaborateParameterConstraint ::
  NameResolution ->
  Map.Map Text SchemeBinderId ->
  SourceParameterConstraint ->
  Either Diagnostic (Constraint ResolvedName SchemeBinderId)
elaborateParameterConstraint context variables (Constraint name parameter) =
  Constraint <$> resolveTypeName context CapabilityNamespace name <*> sourceVariable context variables parameter

-- Private class/signature workspace; binder order precedes the group kind solve.
data LinkedSignature = LinkedSignature
  { templateBinders :: [SchemeBinderId],
    templateConstraints :: [SchemeConstraint (SemanticType NominalType SchemeBinderId)],
    templateResult :: SemanticType NominalType SchemeBinderId
  }

elaborateSignature ::
  NameResolution ->
  Text ->
  (CapabilityId -> Bool) ->
  Map.Map ResolvedName NominalType ->
  [Identifier] ->
  SourceSignature ->
  Either Diagnostic (Map.Map Text SchemeBinderId, LinkedSignature)
elaborateSignature context label knownClass types enclosing payload = do
  let (constraints, signature) = case payload of
        Type.SignatureType result -> ([], result)
        Type.ConstrainedSignature promises result -> (promises, result)
      variables =
        bindTypeVariables
          (toList signature <> enclosing <> concat [toList target | Constraint _ target <- constraints])
      report = mkInvalidSignatureTypeError (nameResolutionSourceOwner context) label (nameResolutionSpan context)
      elaborate = elaborateType context variables (knownType (report . InvalidSignatureType) types)
      promise (Constraint source target) = do
        name <- resolveTypeName context CapabilityNamespace source
        normalized <- elaborate target
        if knownClass (CapabilityId name)
          then pure (TypeSchemeConstraint (CapabilityId name) normalized)
          else Left (report (MissingSignatureClass name))
  result <- elaborate signature
  promises <- traverse promise constraints
  pure (variables, LinkedSignature (typeBinders variables) promises result)

data CheckedSignature = CheckedSignature
  { signatureDeclaration :: SemanticScheme Void,
    signatureSpan :: SourceSpan,
    signatureType :: ExpressionType,
    signatureConstraints :: [TypeSchemeConstraint],
    signatureVariableOrder :: [InferenceVariable]
  }

-- Reject all source/kind failures before allocating body-checking variables.
checkSignature ::
  NameResolution ->
  DeclarationEnvironment free ->
  Text ->
  SourceSignature ->
  SolverState ->
  (Either Diagnostic CheckedSignature, SolverState)
checkSignature context facts label payload state = case checked of
  Left failure -> (Left failure, state)
  Right scheme ->
    let (instanceType, allocated) = instantiateScheme absurd IntMap.empty scheme state
     in ( Right
            ( CheckedSignature
                scheme
                at
                (instantiatedType instanceType)
                (instantiatedConstraints instanceType)
                (instantiatedVariables instanceType)
            ),
          allocated
        )
  where
    at = nameResolutionSpan context
    capabilities = declarationCapabilities facts
    report = mkInvalidSignatureTypeError (nameResolutionSourceOwner context) label at . InvalidSignatureType
    checked = do
      (_, shape) <-
        elaborateSignature
          context
          label
          (`Map.member` scopeClassFacts capabilities)
          (declarationDataTypes facts)
          []
          payload
      kinds <-
        first report $
          signatureVariableKinds
            ( (templateResult shape, TypeKind)
                : [ (target, fmap absurd (classParameterKind (checkedClass capabilities capability)))
                  | TypeSchemeConstraint capability target <- templateConstraints shape
                  ]
            )
      pure
        ( quantifiedScheme
            [ SchemeBinder
                variable
                (requireInvariant ("missing signature variable kind " <> show variable) (Map.lookup variable kinds))
                (Just at)
            | variable <- templateBinders shape
            ]
            (normalizeConstraints (scopeSuperclassRoutes capabilities) (templateConstraints shape))
            (templateResult shape)
        )

checkTypeArgument ::
  NameResolution ->
  Map.Map ResolvedName NominalType ->
  Kind Void ->
  SourceType ->
  Either Diagnostic (SemanticType NominalType Void)
checkTypeArgument context types expected source = do
  let report =
        mkInvalidExplicitTypeApplicationArgumentError
          (nameResolutionSourceOwner context)
          (nameResolutionSpan context)
  normalized <- elaborateType context Map.empty (knownType report types) source
  _ <- first report (signatureVariableKinds [(normalized, fmap absurd expected)])
  pure normalized

-- Flexible checking may link quantifiers to other local variables, but cannot
-- specialize, identify or export them through an enclosing monotype.
universalVariablesValid :: IntSet.IntSet -> Int -> SolverState -> Bool
universalVariablesValid variables outside state =
  case traverse representative (IntSet.toList variables) of
    Nothing -> False
    Just targets -> IntSet.size variables == IntSet.size (IntSet.fromList targets)
  where
    representative original = case resolveType state (SemanticVariable (toEnum original)) of
      SemanticVariable target
        | not (variableIsOuter outside state target),
          IntMap.lookup original (solverVariableKinds state)
            == IntMap.lookup (fromEnum target) (solverVariableKinds state) ->
            Just (fromEnum target)
      _ -> Nothing

signatureVariableKinds ::
  (Ord variable) =>
  [(SemanticType NominalType variable, Kind variable)] ->
  Either SignatureTypeFailure (Map.Map variable (Kind Void))
signatureVariableKinds =
  first (SignatureKindMismatch . snd) . inferSignatureKinds (Right . nominalKind) . map ((),)
