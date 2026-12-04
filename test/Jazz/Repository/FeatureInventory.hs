{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}

module Jazz.Repository.FeatureInventory
  ( SurfaceFeature (..),
    inventorySurface,
    requiredAuthoredFeatures,
  )
where

import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (isJust)
import Data.Set (Set)
import qualified Data.Set as Set
import Jazz.Compiler.AST
import Jazz.Compiler.BuiltinCatalog (numericTypeFromName)
import Jazz.Compiler.EffectMarker (EffectMarker (..))
import Jazz.Compiler.Modules.Exports
  ( ModuleExportSelector (..),
    ModuleTypeConstructorSelector (..),
  )
import Jazz.Compiler.Name
  ( Identifier,
    IdentifierLike (identifierEffectMarker),
    NameNamespace (..),
    identifierText,
    isOperatorIdentifier,
  )
import Jazz.Compiler.TypeRepresentation
  ( pattern Constraint,
    pattern SemanticApplication,
    pattern SemanticFunction,
    pattern SemanticList,
    pattern SemanticNamedConstructor,
    pattern SemanticNumeric,
    pattern SemanticTuple,
  )
import qualified Jazz.Compiler.TypeRepresentation as Type

data SurfaceFeature
  = LiteralFeature
  | NumericWidthFeature
  | OrdinaryBindingFeature
  | CompactLambdaFeature
  | PatternLambdaFeature
  | PatternLambdaClausesFeature
  | MultiParameterLambdaFeature
  | LambdaOrPatternFeature
  | MultiArmCaseFeature
  | ListFeature
  | TupleFeature
  | UnitFeature
  | GenericAdtFeature
  | StructuredConstructorFieldFeature
  | WildcardPatternFeature
  | VariablePatternFeature
  | LiteralPatternFeature
  | ConstructorPatternFeature
  | ListPatternFeature
  | ConsPatternFeature
  | TuplePatternFeature
  | AsPatternFeature
  | OrPatternFeature
  | GuardedCaseFeature
  | ConditionalFeature
  | ApplicationFeature
  | OperatorValueFeature
  | LeftSectionFeature
  | RightSectionFeature
  | OperatorBindingFeature
  | SignatureFeature
  | ConstrainedSignatureFeature
  | ExplicitTypeApplicationFeature
  | ModuleFeature
  | AliasFeature
  | ImportFeature
  | ExplicitImportFeature
  | ValueExportFeature
  | TypeExportFeature
  | ConstructorExportFeature
  | ClassExportFeature
  | ClassFeature
  | ImplFeature
  | QualifiedMethodFeature
  | PureFunctionFeature
  | EffectfulFunctionFeature
  deriving (Bounded, Enum, Eq, Ord, Show)

requiredAuthoredFeatures :: Set SurfaceFeature
requiredAuthoredFeatures = Set.fromList [minBound .. maxBound]

inventorySurface :: ParsedSource -> Set SurfaceFeature
inventorySurface source =
  foldMap header (parsedSourceHeader source)
    <> foldMap imported (parsedSourceImports source)
    <> foldMap inventoryStatement (parsedSourceBody source)
  where
    header value = Set.insert ModuleFeature (foldMap (foldMap inventoryExport) (sourceHeaderExports value))
    imported value =
      Set.fromList $
        ImportFeature : case importExposure value of
          DeclaredImportAll Nothing -> []
          DeclaredImportAll (Just _) -> [AliasFeature]
          DeclaredImportOnly _ -> [ExplicitImportFeature]

inventoryExpression :: Expr 'Parsed -> Set SurfaceFeature
inventoryExpression expression =
  case expression of
    ELit _ literal -> Set.singleton LiteralFeature <> inventoryLiteral literal
    EVar _ name
      | length (namePrefix name) == 2 -> Set.singleton QualifiedMethodFeature
      | otherwise -> Set.empty
    EFunction _ _ _ rows ->
      let parameters = foldMap (NonEmpty.toList . rowPatterns) rows
       in Set.fromList
            ( [CompactLambdaFeature]
                <> [PatternLambdaFeature | any lambdaParameterIsPattern parameters]
                <> [PatternLambdaClausesFeature | NonEmpty.length rows > 1]
                <> [MultiParameterLambdaFeature | any ((> 1) . NonEmpty.length . rowPatterns) rows]
                <> [LambdaOrPatternFeature | any lambdaParameterIsOrPattern parameters]
            )
            <> foldMap inventoryCaseArm rows
    EOperatorValue _ _ -> Set.singleton OperatorValueFeature
    EList _ items ->
      Set.insert ListFeature (Set.unions (map inventoryExpression items))
    ETuple _ items ->
      Set.fromList
        ([TupleFeature] <> [UnitFeature | null items])
        <> Set.unions (map inventoryExpression items)
    EApply _ function argument ->
      Set.singleton ApplicationFeature
        <> inventoryExpression function
        <> inventoryExpression argument
    ETypeApplication _ function _ signatureType ->
      Set.insert
        ExplicitTypeApplicationFeature
        (inventoryExpression function <> inventorySignatureType signatureType)
    EIf _ condition thenBranch elseBranch ->
      Set.insert
        ConditionalFeature
        (Set.unions (map inventoryExpression [condition, thenBranch, elseBranch]))
    ECase _ _ scrutinee arms ->
      Set.fromList
        ( [MultiArmCaseFeature | length arms > 1]
            <> [GuardedCaseFeature | any armHasGuard arms]
        )
        <> inventoryExpression scrutinee
        <> Set.unions (map inventoryCaseArm (NonEmpty.toList arms))
    EChain _ first rest -> inventoryExpression first <> foldMap (inventoryExpression . snd) rest
    EGrouped _ inner -> inventoryExpression inner
    ESectionLeft _ left _ ->
      Set.insert LeftSectionFeature (inventoryExpression left)
    ESectionRight _ _ right ->
      Set.insert RightSectionFeature (inventoryExpression right)
    EBlock _ (ParsedBlock statements) ->
      Set.unions (map inventoryStatement statements)
  where
    armHasGuard = isJust . rowGuard
    lambdaParameterIsPattern PVariable {} = False
    lambdaParameterIsPattern _ = True
    lambdaParameterIsOrPattern POr {} = True
    lambdaParameterIsOrPattern _ = False

inventoryStatement :: Statement -> Set SurfaceFeature
inventoryStatement statement =
  case statement of
    SOperator {} -> Set.empty
    SLet _ name _ expression ->
      Set.insert
        OrdinaryBindingFeature
        (inventoryIdentifier name <> inventoryExpression expression <> operatorBindingFeature name)
    SSignature _ name payload ->
      Set.insert
        SignatureFeature
        (inventoryIdentifier name <> inventorySignaturePayload payload)
    (SNominal _ (NominalData _ typeParameters constructors)) ->
      Set.fromList
        ( [GenericAdtFeature | not (null typeParameters)]
            <> [ StructuredConstructorFieldFeature
               | any constructorHasFields constructors
               ]
        )
        <> Set.unions (map inventoryDataConstructor constructors)
    (SNominal _ (NominalClass _ _ methods _ defaults)) ->
      Set.insert
        ClassFeature
        (Set.unions (map inventoryClassMethod methods <> map inventoryImplMethod defaults))
    (SNominal _ (NominalImplementation _ (target, _) methods)) ->
      Set.insert
        ImplFeature
        ( Set.unions
            ( [inventorySignatureType target]
                <> map inventoryImplMethod methods
            )
        )
    SExpr _ expression -> inventoryExpression expression
  where
    constructorHasFields (DataConstructor _ (_, fields)) = not (null fields)

inventoryCaseArm :: MatchRow 'Parsed -> Set SurfaceFeature
inventoryCaseArm (MatchRow _ patterns guard body) =
  foldMap inventoryPattern patterns <> foldMap inventoryExpression guard <> inventoryExpression body

inventoryPattern :: Pattern 'Parsed -> Set SurfaceFeature
inventoryPattern patternValue =
  case patternValue of
    PWildcard _ -> Set.singleton WildcardPatternFeature
    PVariable _ _ -> Set.singleton VariablePatternFeature
    PLiteral _ _ -> Set.fromList [LiteralFeature, LiteralPatternFeature]
    PConstructor _ _ arguments ->
      Set.insert
        ConstructorPatternFeature
        (Set.unions (map inventoryPattern arguments))
    PList _ items ->
      Set.insert
        ListPatternFeature
        (Set.unions (map inventoryPattern items))
    PConsList _ headPattern tailPattern ->
      Set.insert
        ConsPatternFeature
        (inventoryPattern headPattern <> inventoryPattern tailPattern)
    PTuple _ items ->
      Set.fromList
        ([TuplePatternFeature] <> [UnitFeature | null items])
        <> Set.unions (map inventoryPattern items)
    PAs _ _ nested ->
      Set.insert AsPatternFeature (inventoryPattern nested)
    POr _ alternatives ->
      Set.insert
        OrPatternFeature
        (Set.unions (map inventoryPattern alternatives))

inventoryDataConstructor :: DataConstructor 'Parsed -> Set SurfaceFeature
inventoryDataConstructor (DataConstructor _ (_, fields)) =
  Set.unions (map inventorySignatureType fields)

inventoryClassMethod :: ClassMethodSignature 'Parsed -> Set SurfaceFeature
inventoryClassMethod (ClassMethodSignature _ name payload) =
  inventoryIdentifier name <> inventorySignaturePayload payload

inventoryImplMethod :: Method 'Parsed -> Set SurfaceFeature
inventoryImplMethod (Method _ name body) =
  inventoryIdentifier name <> inventoryExpression body

inventoryIdentifier :: Identifier -> Set SurfaceFeature
inventoryIdentifier name =
  Set.singleton
    ( case identifierEffectMarker name of
        Unmarked -> PureFunctionFeature
        Marked -> EffectfulFunctionFeature
    )

operatorBindingFeature :: Identifier -> Set SurfaceFeature
operatorBindingFeature name
  | isOperatorIdentifier name =
      Set.singleton OperatorBindingFeature
  | otherwise = Set.empty

inventoryLiteral :: Literal -> Set SurfaceFeature
inventoryLiteral literal =
  case literal of
    LFloat {} -> Set.singleton NumericWidthFeature
    _ -> Set.empty

inventorySignaturePayload :: SourceSignature -> Set SurfaceFeature
inventorySignaturePayload payload =
  case payload of
    Type.SignatureType signatureType ->
      inventorySignatureType signatureType
    Type.ConstrainedSignature constraints signatureType ->
      Set.insert
        ConstrainedSignatureFeature
        ( Set.unions
            ( inventorySignatureType signatureType
                : map inventorySignatureConstraint constraints
            )
        )

inventorySignatureConstraint :: Type.Constraint SurfaceName SourceType -> Set SurfaceFeature
inventorySignatureConstraint (Constraint _ target) = inventorySignatureType target

inventorySignatureType :: SourceType -> Set SurfaceFeature
inventorySignatureType signatureType =
  case signatureType of
    SemanticNumeric _ -> Set.singleton NumericWidthFeature
    SemanticNamedConstructor name
      | isJust (numericTypeFromName (identifierText name)) ->
          Set.singleton NumericWidthFeature
    SemanticList itemType ->
      Set.insert ListFeature (inventorySignatureType itemType)
    SemanticApplication constructor argument ->
      inventorySignatureType constructor <> inventorySignatureType argument
    SemanticTuple itemTypes ->
      Set.fromList ([TupleFeature] <> [UnitFeature | null itemTypes])
        <> Set.unions (map inventorySignatureType itemTypes)
    SemanticFunction argument result ->
      inventorySignatureType argument <> inventorySignatureType result
    _ -> Set.empty

inventoryExport :: ModuleExportSelector -> Set SurfaceFeature
inventoryExport selector =
  case selector of
    ModuleExportSelector namespace _ ->
      case namespace of
        Just ValueNamespace -> Set.singleton ValueExportFeature
        Just ConstructorNamespace -> Set.singleton ConstructorExportFeature
        Just TypeNamespace -> Set.singleton TypeExportFeature
        Just CapabilityNamespace -> Set.singleton ClassExportFeature
        Nothing -> Set.singleton ValueExportFeature
    ModuleTypeExportSelector _ constructorSelector ->
      Set.insert
        TypeExportFeature
        ( case constructorSelector of
            AbstractType -> Set.empty
            AllTypeConstructors _ -> Set.singleton ConstructorExportFeature
            SelectedTypeConstructors _ -> Set.singleton ConstructorExportFeature
        )
