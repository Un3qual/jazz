{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Inference error causes independent of solver state and source-name ownership.
-- Type names are projected to their diagnostic spelling at the reporting boundary;
-- variable identities survive until all types in one cause are rendered together.
module Jazz.Compiler.Diagnostics.Cause
  ( DiagnosticType,
    SignatureTypeFailure (..),
    SignaturePayloadFailure (..),
    renderSignatureTypeFailure,
    TypeErrorCause (..),
    DeclarationErrorCause (..),
    DeclarationRole (..),
    DuplicateKind (..),
    declarationErrorCode,
    renderDeclarationErrorCause,
    UnificationFailure (..),
    renderTypeErrorCause,
    typeErrorCode,
    typeErrorHelp,
    typeErrorSubject,
    renderSemanticTypeUsing,
  )
where

import Control.DeepSeq (NFData)
import qualified Data.IntMap.Strict as IntMap
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Jazz.Compiler.BuiltinCatalog (numericTypeIntegerBounds, renderNumericTypeName)
import Jazz.Compiler.Diagnostics.Catalog (ErrorCode (..))
import Jazz.Compiler.Diagnostics.TypeRendering (renderDiagnosticType, renderSemanticTypeUsing)
import Jazz.Compiler.Invariant (requireInvariant)
import Jazz.Compiler.KindInference (KindFailure (..))
import Jazz.Compiler.Modules.Identity (SourceUnitOwner)
import Jazz.Compiler.Name (Identifier, ResolvedName, identifierText, renderName, renderResolvedNameIn)
import Jazz.Compiler.TypeRepresentation
  ( InferenceVariable,
    NumericType,
    SemanticType (..),
    sharedTypeNode,
  )
import Jazz.Compiler.Validation.PatternCoverage.Pattern (PatternCoverageFailure (..), hiddenCoverageConstructors, renderCoveragePattern)

type DiagnosticType = SemanticType Text InferenceVariable

-- Failed attempts retain only immutable types, never solver snapshots.
data UnificationFailure typeValue
  = IncompatibleTypes typeValue typeValue
  | IncompatibleTypeKinds typeValue typeValue
  | InfiniteType typeValue typeValue
  | UniversalTypeSpecialization typeValue typeValue
  | LiteralTypeViolation Integer Integer typeValue
  deriving stock (Eq, Ord, Show, Generic, Functor, Foldable)
  deriving anyclass (NFData)

data TypeErrorCause typeValue
  = UnificationError (Maybe (TypeErrorCause typeValue)) (UnificationFailure typeValue)
  | SignatureTypeMismatch Text typeValue typeValue
  | RecursiveBindingTypeMismatch Text typeValue typeValue
  | MethodTypeMismatch Text typeValue typeValue
  | ProjectedTypeMismatch (TypeErrorCause typeValue)
  | ApplicationTypeMismatch typeValue typeValue
  | ApplicationArgumentComponentMismatch typeValue typeValue
  | ListElementTypeMismatch typeValue typeValue
  | IfBranchTypeMismatch typeValue typeValue
  | UndeclaredSignatureConstraint Text Text typeValue
  | AmbiguousClassConstraint Text typeValue
  | OverlappingConstraintImplementations Text typeValue
  | PatternTypeMismatch typeValue typeValue
  | ListPatternTypeMismatch typeValue
  | TuplePatternTypeMismatch typeValue
  | PatternBranchTypeMismatch typeValue typeValue
  | IfConditionTypeMismatch typeValue
  | CaseGuardTypeMismatch typeValue
  | OrPatternBinderTypeMismatch Text typeValue typeValue
  | MissingBlockResult
  | InvalidExplicitTypeApplicationTarget
  | FractionalLiteralOverflow NumericType Double
  | MissingClassMethod Text
  | MissingImplMethodBody Text
  | UnknownConstructorPayloadType Text
  | InvalidConstructorPayloadType SourceUnitOwner SignatureTypeFailure
  | MissingExplicitConstraintImpl Text typeValue
  | TuplePatternArityMismatch Int Int
  | ConstructorPatternArityMismatch Text Int Int
  | EmptyOrPattern
  | PatternCoverageError PatternCoverageFailure
  | InvalidSignature Text SourceUnitOwner SignaturePayloadFailure
  | UnboundSignatureTypeVariable Identifier
  | InvalidUniversalSignature Text
  | InvalidExplicitTypeArgument SourceUnitOwner SignatureTypeFailure
  | InvalidImplTarget SourceUnitOwner SignatureTypeFailure
  | UnknownSuperclass Text
  | ExpectedClassDeclaration
  | CyclicSuperclassDeclarations
  | InvalidClassSignature SourceUnitOwner SignatureTypeFailure
  | MissingClassDeclaration Text
  | UnsupportedImplHead
  | UnknownImplementationMethod Text
  | OverlappingImplementations Text
  deriving stock (Eq, Ord, Show, Generic, Functor, Foldable)
  deriving anyclass (NFData)

renderTypeErrorCause :: TypeErrorCause DiagnosticType -> Text
renderTypeErrorCause cause = names `seq` renderTypeErrorCauseUsing render cause
  where
    names = typeErrorVariableNames cause
    render = renderDiagnosticType $ \variable ->
      let index = requireInvariant "unnamed diagnostic type variable" (IntMap.lookup (fromEnum variable) names)
       in "t" <> Text.pack (show index)

-- Hidden details and masked targets still determine naming order and demand.
typeErrorVariableNames :: TypeErrorCause DiagnosticType -> IntMap.IntMap Int
typeErrorVariableNames cause = snd (foldl' recordType (0, IntMap.empty) cause)
  where
    -- Repeating a field cannot introduce any new variable names.
    recordType acc (SemanticTuple [a, b]) | sharedTypeNode a b = recordType acc a
    recordType acc (SemanticTuple fields) = foldl' recordType acc fields
    recordType acc (SemanticFunction a b) = recordType (recordType acc a) b
    recordType acc (SemanticApplication a b) = recordType (recordType acc a) b
    recordType acc leaf = foldl' recordVariable acc leaf

    recordVariable :: (Int, IntMap.IntMap Int) -> InferenceVariable -> (Int, IntMap.IntMap Int)
    recordVariable (nextName, seen) variable
      | IntMap.member (fromEnum variable) seen = (nextName, seen)
      | otherwise = (nextName + 1, IntMap.insert (fromEnum variable) nextName seen)

renderTypeErrorCauseUsing ::
  (DiagnosticType -> Text) -> TypeErrorCause DiagnosticType -> Text
renderTypeErrorCauseUsing render original = case original of
  UnificationError context failure ->
    let operation = maybe "" (renderTypeErrorCauseUsing render) context
        detail = case failure of
          IncompatibleTypes left right
            | Just _ <- context -> ""
            | otherwise -> "cannot unify " <> render left <> " with " <> render right
          IncompatibleTypeKinds left right ->
            "kind mismatch between " <> render left <> " and " <> render right
          InfiniteType variable replacement ->
            "would require infinite type " <> render variable <> " = " <> render replacement
          UniversalTypeSpecialization variable replacement ->
            "cannot specialize universally quantified " <> render variable <> " to " <> render replacement
          LiteralTypeViolation lower upper target -> case target of
            SemanticNumeric numeric
              | Just _ <- numericTypeIntegerBounds numeric ->
                  "integer literal " <> range lower upper <> " is outside " <> render target <> " range"
            _ -> "integer literals cannot have type " <> render target
     in if Text.null operation
          then detail
          else if Text.null detail then operation else operation <> "; " <> detail
  SignatureTypeMismatch binding expected actual -> declared "binding" binding expected actual
  RecursiveBindingTypeMismatch binding expected actual ->
    "binding '"
      <> binding
      <> "' is used recursively as type "
      <> render expected
      <> " but its definition inferred "
      <> render actual
  MethodTypeMismatch method expected actual -> declared "method" method expected actual
  ProjectedTypeMismatch cause -> case cause of
    SignatureTypeMismatch binding expected actual -> projected "binding" binding expected actual
    RecursiveBindingTypeMismatch binding expected actual -> projected "binding" binding expected actual
    MethodTypeMismatch method expected actual -> projected "method" method expected actual
    _ -> renderTypeErrorCauseUsing render cause
  ApplicationTypeMismatch function argument ->
    "cannot apply function of type "
      <> render function
      <> " to argument of type "
      <> render argument
  ApplicationArgumentComponentMismatch expected actual ->
    "within the function argument, expected " <> render expected <> " but found " <> render actual
  ListElementTypeMismatch expected actual -> matching "list literal elements" expected actual
  IfBranchTypeMismatch expected actual -> matching "if branches" expected actual
  UndeclaredSignatureConstraint binding name argument ->
    "signature for '" <> binding <> "' does not declare required constraint " <> constraint name argument
  AmbiguousClassConstraint name argument ->
    "ambiguous constraint " <> constraint name argument <> ": add a type annotation to resolve its target"
  OverlappingConstraintImplementations name argument ->
    "overlapping impl declarations match constraint " <> constraint name argument
  PatternTypeMismatch patternType scrutinee ->
    "case pattern of type "
      <> render patternType
      <> " does not match scrutinee type "
      <> render scrutinee
  ListPatternTypeMismatch scrutinee ->
    "case pattern of list type does not match scrutinee type " <> render scrutinee
  TuplePatternTypeMismatch scrutinee ->
    "tuple case pattern does not match scrutinee type " <> render scrutinee
  PatternBranchTypeMismatch left right -> matching "case arms" left right
  IfConditionTypeMismatch found ->
    "if condition must have type Bool, found " <> render found
  CaseGuardTypeMismatch found ->
    "case guard must have type Bool, found " <> render found
  OrPatternBinderTypeMismatch name left right ->
    "or-pattern binder '"
      <> name
      <> "' has incompatible types "
      <> render left
      <> " and "
      <> render right
  MissingBlockResult -> "block expression requires a terminal expression"
  InvalidExplicitTypeApplicationTarget -> "explicit type application target must be a generalized binding"
  FractionalLiteralOverflow target maximumMagnitude ->
    "fractional literal is outside the finite "
      <> renderNumericTypeName target
      <> " range (maximum magnitude "
      <> tshow maximumMagnitude
      <> ")"
  MissingClassMethod key -> "missing class method '" <> key <> "'"
  MissingImplMethodBody key -> "missing impl method body '" <> key <> "'"
  UnknownConstructorPayloadType name ->
    "unknown constructor payload type '"
      <> name
      <> "' in generic data declaration"
  InvalidConstructorPayloadType owner failure ->
    "invalid constructor payload type: "
      <> renderSignatureTypeFailure owner failure
  MissingExplicitConstraintImpl name target ->
    "missing impl fact '" <> name <> "(" <> renderSemanticTypeUsing id (const "_") target <> ")'"
  TuplePatternArityMismatch expected actual ->
    "tuple case pattern expects "
      <> tshow expected
      <> " element(s), found "
      <> tshow actual
  ConstructorPatternArityMismatch name expected actual ->
    "constructor case pattern '"
      <> name
      <> "' expects "
      <> tshow expected
      <> " argument(s), found "
      <> tshow actual
  EmptyOrPattern -> "or-pattern must contain at least one alternative"
  PatternCoverageError (NonExhaustivePattern missing) ->
    "non-exhaustive pattern match; missing pattern: "
      <> renderCoveragePattern missing
  PatternCoverageError (UnreachablePatternArm index) ->
    "pattern arm "
      <> tshow index
      <> " is unreachable because earlier unguarded arms cover it"
  InvalidSignature name owner failure ->
    "invalid or unsupported signature for '" <> name <> "': " <> case failure of
      InvalidSignatureType reason -> renderSignatureTypeFailure owner reason
      MissingSignatureClass capability ->
        "missing class declaration '"
          <> renderResolvedNameIn owner capability
          <> "'"
  UnboundSignatureTypeVariable name -> "unbound type variable '" <> identifierText name <> "'"
  InvalidUniversalSignature name ->
    "universal signature for '"
      <> name
      <> "' does not preserve independent, unrestricted type variables in its scope"
  InvalidExplicitTypeArgument owner failure -> renderSignatureTypeFailure owner failure
  InvalidImplTarget owner failure -> "invalid impl target: " <> renderSignatureTypeFailure owner failure
  UnknownSuperclass name -> "unknown superclass '" <> name <> "'"
  ExpectedClassDeclaration -> "expected a class declaration"
  CyclicSuperclassDeclarations -> "cyclic superclass declarations"
  InvalidClassSignature owner failure -> renderSignatureTypeFailure owner failure
  MissingClassDeclaration name -> "missing class declaration '" <> name <> "'"
  UnsupportedImplHead -> "impl declarations require a constructor-headed target with distinct variables"
  UnknownImplementationMethod name -> "unknown implementation method '" <> name <> "'"
  OverlappingImplementations name -> "overlapping impl declarations for '" <> name <> "'"
  where
    declared role name expected actual =
      role <> " '" <> name <> "' declared as " <> render expected <> " but inferred as " <> render actual
    matching subject left right =
      subject <> " must have matching types, found " <> render left <> " and " <> render right
    constraint name argument = "'" <> name <> "(" <> render argument <> ")'"
    projected role name expected actual =
      role <> " '" <> name <> "': expected " <> render expected <> " but inferred " <> render actual
    range lower upper
      | lower == upper = Text.pack (show lower)
      | otherwise = Text.pack (show lower) <> ".." <> Text.pack (show upper)

data DeclarationRole = BindingRole | MethodRole
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- Declaration and binding facts are retained before presentation. Locations
-- remain on the diagnostic, independent of this family's formatting policy.
data DeclarationErrorCause
  = UnboundName Text
  | InitializationCycle Text
  | UnusedDeclaration Text
  | OuterScopeShadowing Text
  | MarkedCallableReference DeclarationRole Text Text
  | DuplicateDeclaration DuplicateKind Text
  | SignatureWithoutBinding Text
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

renderDeclarationErrorCause :: DeclarationErrorCause -> Text
renderDeclarationErrorCause cause = case cause of
  UnboundName name -> "unbound variable '" <> name <> "'"
  InitializationCycle name -> "initialization cycle involving '" <> name <> "'"
  UnusedDeclaration name ->
    "unused binding: '" <> name <> "' is not reachable from a use in this lexical block"
  OuterScopeShadowing name ->
    "outer-scope shadowing: '" <> name <> "' shadows a visible binding from an outer scope"
  MarkedCallableReference role declaration callee ->
    ( case role of
        BindingRole -> "binding"
        MethodRole -> "method"
    )
      <> " '"
      <> declaration
      <> "' cannot reference marked callable '"
      <> callee
      <> "'"
  DuplicateDeclaration description name -> "duplicate " <> duplicateLabel description <> " '" <> name <> "'"
  SignatureWithoutBinding name -> "signature for '" <> name <> "' has no binding in this scope"

data SignatureTypeFailure
  = UnknownNamedType ResolvedName
  | SignatureKindMismatch KindFailure
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

data SignaturePayloadFailure
  = InvalidSignatureType SignatureTypeFailure
  | MissingSignatureClass ResolvedName
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

renderSignatureTypeFailure :: SourceUnitOwner -> SignatureTypeFailure -> Text
renderSignatureTypeFailure owner failure =
  case failure of
    UnknownNamedType name ->
      "unknown named type '" <> renderResolvedNameIn owner name <> "'"
    SignatureKindMismatch reason -> "kind mismatch: " <> renderKindFailure owner reason

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

typeErrorCode :: TypeErrorCause a -> ErrorCode
typeErrorCode cause = case cause of
  UnificationError context _ -> maybe E2006 typeErrorCode context
  ProjectedTypeMismatch context -> typeErrorCode context
  SignatureTypeMismatch {} -> E2005
  InvalidUniversalSignature {} -> E2005
  RecursiveBindingTypeMismatch {} -> E2006
  MethodTypeMismatch {} -> E2016
  ApplicationTypeMismatch {} -> E2006
  ApplicationArgumentComponentMismatch {} -> E2006
  FractionalLiteralOverflow {} -> E2006
  ListElementTypeMismatch {} -> E2007
  IfBranchTypeMismatch {} -> E2002
  IfConditionTypeMismatch {} -> E2001
  CaseGuardTypeMismatch {} -> E2001
  PatternTypeMismatch {} -> E2011
  ListPatternTypeMismatch {} -> E2011
  TuplePatternTypeMismatch {} -> E2011
  OrPatternBinderTypeMismatch {} -> E2011
  TuplePatternArityMismatch {} -> E2011
  ConstructorPatternArityMismatch {} -> E2011
  EmptyOrPattern -> E2011
  PatternBranchTypeMismatch {} -> E2012
  PatternCoverageError NonExhaustivePattern {} -> E2018
  PatternCoverageError UnreachablePatternArm {} -> E2019
  MissingBlockResult -> E2020
  InvalidExplicitTypeApplicationTarget -> E2017
  MissingClassMethod {} -> E2015
  MissingImplMethodBody {} -> E2015
  UnknownConstructorPayloadType {} -> E2013
  InvalidConstructorPayloadType {} -> E2013
  _ -> E2009

typeErrorHelp :: TypeErrorCause a -> Maybe Text
typeErrorHelp (UnificationError reason _) = reason >>= typeErrorHelp
typeErrorHelp (PatternCoverageError (NonExhaustivePattern missing)) =
  Just
    ( "add an unguarded arm that covers the missing pattern" <> case hiddenCoverageConstructors missing of
        [] -> ""
        names -> "; missing constructors: " <> Text.intercalate ", " (map renderName names)
    )
typeErrorHelp _ = Nothing

typeErrorSubject :: TypeErrorCause a -> Maybe Text
typeErrorSubject cause = case cause of
  UnificationError reason _ -> reason >>= typeErrorSubject
  ProjectedTypeMismatch context -> typeErrorSubject context
  SignatureTypeMismatch name _ _ -> Just name
  RecursiveBindingTypeMismatch name _ _ -> Just name
  MethodTypeMismatch name _ _ -> Just name
  UndeclaredSignatureConstraint name _ _ -> Just name
  MissingClassMethod name -> Just name
  MissingImplMethodBody name -> Just name
  InvalidSignature name _ _ -> Just name
  InvalidUniversalSignature name -> Just name
  _ -> Nothing

data DuplicateKind
  = DuplicateSignature
  | DuplicateDataParameter
  | DuplicateModuleExport
  | DuplicateImportSymbol
  | DuplicateConstructorExport
  | DuplicateClass
  | DuplicateDataType
  | DuplicateValue
  | DuplicateImplementationMethod
  | DuplicateClassDefault
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

duplicateLabel :: DuplicateKind -> Text
duplicateLabel kind = case kind of
  DuplicateSignature -> "signature"
  DuplicateDataParameter -> "data type parameter"
  DuplicateModuleExport -> "module export"
  DuplicateImportSymbol -> "import symbol"
  DuplicateConstructorExport -> "constructor export"
  DuplicateClass -> "class declaration"
  DuplicateDataType -> "data type declaration"
  DuplicateValue -> "value declaration"
  DuplicateImplementationMethod -> "implementation method"
  DuplicateClassDefault -> "class default"

declarationErrorCode :: DeclarationErrorCause -> ErrorCode
declarationErrorCode cause = case cause of
  UnboundName {} -> E1001
  SignatureWithoutBinding {} -> E1002
  InitializationCycle {} -> E2021
  MarkedCallableReference {} -> E1010
  DuplicateDeclaration kind _ -> case kind of
    DuplicateModuleExport -> E4015
    DuplicateConstructorExport -> E4015
    DuplicateClass -> E1004
    DuplicateDataType -> E2014
    DuplicateValue -> E1007
    _ -> E1011
  _ -> E1001

renderKindFailure :: SourceUnitOwner -> KindFailure -> Text
renderKindFailure owner failure = case failure of
  IncompatibleKinds {} -> "a complete type and a type constructor are not interchangeable"
  InfiniteKind {} -> "infinite constructor kind"
  UnknownKindConstructor name -> "unknown type constructor '" <> renderResolvedNameIn owner name <> "'"
  UnboundKindVariable -> "unbound kind variable"
