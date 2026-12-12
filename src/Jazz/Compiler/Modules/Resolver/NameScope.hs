{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Visible-name lookup, lexical declaration preparation, and resolved identities.
module Jazz.Compiler.Modules.Resolver.NameScope
  ( BoundNames,
    NameResolution (..),
    Resolution,
    ResolutionContext (..),
    ValueDeclaration (..),
    valueName,
    valueNamespace,
    valueReference,
    newValueDeclaration,
    patternConstructors,
    PreparedDeclarations (..),
    prepareDeclarations,
    withLocalDeclarations,
    prepareNameResolution,
    referenceBinderSet,
    SelectedOccurrence (..),
    resolveConstructorPattern,
    resolveOccurrence,
    resolveName,
    freshWorkSite,
    freshIdentity,
    checkResolution,
    ScopeEntry (..),
  )
where

import Control.Applicative ((<|>))
import Control.Monad (foldM, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, state)
import Control.Monad.Trans.Writer.Strict (WriterT)
import Data.Either (lefts)
import Data.Foldable (asum)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Lazy as LazyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Jazz.Compiler.AST
import Jazz.Compiler.BuiltinCatalog (lookupKernelBuiltinSymbol)
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    DiagnosticLabelRole (PreviousDeclaration, PreviousSignature),
    SourceSpan,
    appendDiagnosticSecondaryLabel,
    diagnosticHelp,
    mkDeclarationDiagnostic,
    mkModuleError,
    mkSyntaxError,
    mkTypeErrorDiagnostic,
    setDiagnosticPrimarySpan,
    setDiagnosticSubject,
  )
import Jazz.Compiler.Diagnostics.Cause
  ( DeclarationErrorCause (DuplicateDeclaration, UnboundName),
    DuplicateKind (..),
    TypeErrorCause (MissingClassMethod),
  )
import Jazz.Compiler.Diagnostics.Declarations
  ( mkMissingBindingForSignatureError,
  )
import Jazz.Compiler.Diagnostics.Modules (ModuleErrorCause (..))
import Jazz.Compiler.Diagnostics.Syntax (SyntaxErrorCause (OperatorBindingBeforeDeclaration))
import Jazz.Compiler.Identity
  ( BinderId (..),
    CapabilityId (CapabilityId),
    CapabilityMethodKey,
    Declaration (..),
    DeclarationKind
      ( ClassMethodDeclaration,
        ConstructorDeclaration,
        ValueDeclaration
      ),
    DeclarationSite
      ( DeclarationSite,
        declarationKind,
        declarationScope,
        declarationSpan
      ),
    ResolvedBinder (..),
    ResolvedReference (BuiltinReference, CapabilityMethodReference, LexicalReference),
    SelectedOccurrence (..),
    selectedName,
  )
import Jazz.Compiler.LexicalScope (ReferenceSummary)
import Jazz.Compiler.Modules.Exports
  ( ExportTable,
    ModuleExport (..),
    exportInventoryEntries,
    exportNamesInNamespace,
    exportTargets,
    insertExportTarget,
    inventoryHasExport,
    withClassMethods,
    withTypeConstructors,
  )
import Jazz.Compiler.Modules.Identity
  ( SourceUnitOwner (..),
    renderModulePath,
    sourceUnitOwnerPath,
  )
import Jazz.Compiler.Modules.ImportScope
  ( BindingOrigin (..),
    ImportedBinding (..),
    ImportedModule (..),
    ValidatedImportScope,
    bindingMethods,
    importScopeAliases,
    importScopeHiddenNames,
    importedNames,
    unqualifiedImportViews,
  )
import Jazz.Compiler.Modules.Interface (ModuleEntry (..), moduleEntryName, moduleEntryReference)
import Jazz.Compiler.Name
  ( Identifier,
    IdentifierLike (identifierEffectMarker, identifierText),
    Name (..),
    NameNamespace
      ( CapabilityNamespace,
        ConstructorNamespace,
        TypeNamespace,
        ValueNamespace
      ),
    ResolvedName,
    ResolvedUserName (ResolvedUserName),
    isOperatorIdentifier,
    mkIdentifier,
    resolveDeclarationOwner,
    resolvedLocalName,
    sourceUnitOwnerOrigin,
  )
import Jazz.Compiler.SourceSpan (pointSpan)

data ResolutionContext = ResolutionContext
  { resolutionSourceOwner :: SourceUnitOwner,
    resolutionAmbientEntries :: ExportTable ModuleEntry,
    resolutionImportScope :: ValidatedImportScope
  }

freshIdentity :: NamePreparation NodeId
freshIdentity = state $ \(NodeId next) -> (NodeId next, NodeId (next + 1))

freshWorkSite :: SourceSpan -> NamePreparation WorkSite
freshWorkSite at = (`WorkSite` at) <$> freshIdentity

checkResolution :: Either Diagnostic value -> Resolution value
checkResolution = lift . lift

-- Reserved declaration sites share the parsed body rather than copying it.
data ScopeEntry = ScopeEntry WorkSite Statement [ValueDeclaration]

-- Each visible value has one chosen namespace, identity and declaration site.
-- The same entry supplies occurrence lookup and shadowing provenance.
type BoundNames = Map (Either Text CapabilityMethodKey) ValueDeclaration

data ValueDeclaration = ValueDeclarationEntry
  { valueBinder :: ResolvedBinder,
    valueSite :: DeclarationSite,
    valuePrevious :: Maybe DeclarationSite
  }

valueName :: ValueDeclaration -> ResolvedName
valueName = declarationName . binderDeclaration . valueBinder

valueReference :: ValueDeclaration -> ResolvedReference
valueReference = declarationReference . binderDeclaration . valueBinder

valueNamespace :: ValueDeclaration -> NameNamespace
valueNamespace entry = case declarationKind (valueSite entry) of
  ConstructorDeclaration -> ConstructorNamespace
  _ -> ValueNamespace

type NamePreparation = StateT NodeId (Either Diagnostic)

type Resolution = WriterT ReferenceSummary NamePreparation

data NameResolution = NameResolution
  { nameResolutionSpan :: SourceSpan,
    nameResolutionImportScope :: ValidatedImportScope,
    nameResolutionSourceOwner :: SourceUnitOwner,
    ambientEntries :: ExportTable ModuleEntry,
    localNames :: !(Set.Set ModuleExport),
    visibleMethods :: Map CapabilityMethodKey Declaration,
    visiblePatternConstructors :: Map Text ModuleEntry
  }

prepareNameResolution :: ResolutionContext -> NameResolution
prepareNameResolution inputs = context
  where
    context =
      NameResolution
        { nameResolutionSpan = pointSpan 1 1,
          nameResolutionImportScope = resolutionImportScope inputs,
          nameResolutionSourceOwner = resolutionSourceOwner inputs,
          ambientEntries = resolutionAmbientEntries inputs,
          localNames = Set.empty,
          visibleMethods =
            bindingMethods (ambientEntries context)
              <> foldMap bindingMethods (unqualifiedImportViews (resolutionImportScope inputs)),
          visiblePatternConstructors =
            fmap importedBindingEntry (visibleBindings ConstructorNamespace context)
              <> constructorTargets (ambientEntries context)
        }

visibleBindings :: NameNamespace -> NameResolution -> Map Text ImportedBinding
visibleBindings namespace = importedNames namespace . nameResolutionImportScope

visibleAliases :: NameResolution -> Map Text ImportedModule
visibleAliases = importScopeAliases . nameResolutionImportScope

-- A selected occurrence carries only its identity and diagnostic provenance.
localOccurrence :: ValueDeclaration -> SelectedOccurrence
localOccurrence entry =
  SelectedOccurrence (binderDeclaration (valueBinder entry)) (Just (valueSite entry)) Nothing

data NameSelection = TermSelection SelectedOccurrence | NominalSelection ResolvedName

entrySelection :: ModuleEntry -> NameSelection
entrySelection (ModuleTerm declaration _) = TermSelection (SelectedOccurrence declaration Nothing Nothing)
entrySelection entry = NominalSelection (moduleEntryName entry)

selectionName :: NameSelection -> ResolvedName
selectionName (TermSelection occurrence) = selectedName occurrence
selectionName (NominalSelection name) = name

resolveName :: NameResolution -> BoundNames -> NameNamespace -> SurfaceName -> Either Diagnostic ResolvedName
resolveName context bound namespace source = do
  selected <- selectName context bound (namespace :| []) source
  pure $ maybe (resolvedLocalName namespace (nameMember source)) selectionName selected

resolveOccurrence ::
  NameResolution -> BoundNames -> NonEmpty NameNamespace -> SurfaceName -> Either Diagnostic SelectedOccurrence
resolveOccurrence context bound namespaces source = do
  selected <- selectName context bound namespaces source
  case selected of
    Just (TermSelection occurrence) -> pure occurrence
    _ -> Left (unboundOccurrence context bound namespaces source)

-- Only inspect the visible scope after lookup failed. Recheck the spelling
-- with normal lookup so a hidden import or shadowed method cannot leak out.
unboundOccurrence :: NameResolution -> BoundNames -> NonEmpty NameNamespace -> SurfaceName -> Diagnostic
unboundOccurrence context bound namespaces source
  | null (namePrefix source),
    not (isOperatorIdentifier (nameMember source)),
    Text.compareLength name 4 /= LT,
    [candidate] <- Set.toList matches =
      diagnostic {diagnosticHelp = Just ("did you mean '" <> candidate <> "'?")}
  | otherwise = diagnostic
  where
    name = identifierText source
    diagnostic = setDiagnosticPrimarySpan (nameLocation source) (mkDeclarationDiagnostic (UnboundName name))
    spellings =
      lefts (Map.keys bound)
        <> concatMap (\space -> Map.keys (visibleBindings space context)) namespaces
        <> [ member
           | ModuleExport space member <- Map.keys (exportTargets (ambientEntries context)),
             space `elem` namespaces
           ]
    matches =
      Set.fromList
        [ candidate
        | candidate <- spellings,
          oneEditApart name candidate,
          let spelling = mkIdentifier candidate,
          identifierEffectMarker source == identifierEffectMarker spelling,
          Right (Just (TermSelection _)) <- [selectName context bound namespaces (source {nameMember = spelling})]
        ]

oneEditApart :: Text -> Text -> Bool
oneEditApart a b =
  case (Text.uncons left, Text.uncons right) of
    (Just (x, xs), Just (y, ys)) ->
      xs == right || left == ys || xs == ys || swapped x xs y ys
    (Nothing, Just (_, ys)) -> Text.null ys
    (Just (_, xs), Nothing) -> Text.null xs
    _ -> False
  where
    (left, right) = case Text.commonPrefixes a b of
      Just (_, xs, ys) -> (xs, ys)
      Nothing -> (a, b)
    swapped x xs y ys = case (Text.uncons xs, Text.uncons ys) of
      (Just (x', rest), Just (y', rest')) -> x == y' && y == x' && rest == rest'
      _ -> False

resolveConstructorPattern :: NameResolution -> SurfaceName -> Either Diagnostic Declaration
resolveConstructorPattern context source
  | null (namePrefix source),
    Just (ModuleTerm declaration _) <-
      Map.lookup (identifierText (nameMember source)) (visiblePatternConstructors context) =
      pure declaration
  | otherwise =
      selectedDeclaration <$> resolveOccurrence context Map.empty (ConstructorNamespace :| []) source

selectName ::
  NameResolution -> BoundNames -> NonEmpty NameNamespace -> SurfaceName -> Either Diagnostic (Maybe NameSelection)
selectName context bound namespaces source = case namePrefix source of
  [] -> resolveUnqualified (context {nameResolutionSpan = memberAt}) bound namespaces member
  (qualifier, qualifierAt) : rest ->
    let qualifierText = identifierText qualifier
     in case Map.lookup qualifierText (visibleAliases context) of
          Just dependency -> fromModule dependency qualifierText rest
          Nothing
            | null rest,
              namespace == ValueNamespace,
              visibleClass context qualifierText -> do
                capability <-
                  resolveName
                    context
                    Map.empty
                    CapabilityNamespace
                    (QualifiedName qualifier qualifierAt [])
                requiredMethod Nothing (resolveDeclarationOwner owner capability)
            | otherwise -> unknownAlias context qualifierAt qualifierText (identifierText member)
  where
    member = nameMember source
    memberAt = nameLocation source
    owner = nameResolutionSourceOwner context
    namespace = NonEmpty.head namespaces
    fromModule dependency alias [] =
      Just <$> qualifiedBinding context dependency alias memberAt namespace member
    fromModule dependency alias [(className, classAt)] | namespace == ValueNamespace = do
      capability <-
        selectionName
          <$> qualifiedBinding context dependency alias classAt CapabilityNamespace className
      requiredMethod (Just dependency) capability
    fromModule _ alias _ = unknownAlias context memberAt alias (identifierText member)
    requiredMethod dependency capability =
      case selectMethod context bound dependency capability member of
        Just selection -> pure (Just selection)
        Nothing -> Left $ setDiagnosticPrimarySpan memberAt $ mkTypeErrorDiagnostic (MissingClassMethod (identifierText source))

selectMethod ::
  NameResolution -> BoundNames -> Maybe ImportedModule -> ResolvedName -> Identifier -> Maybe NameSelection
selectMethod context bound imported capability member =
  case imported of
    Just dependency -> case Map.lookup
      (ModuleExport ValueNamespace (identifierText member))
      (exportTargets (importedModuleEntries dependency)) of
      Just binding
        | moduleEntryReference binding == Just expected ->
            Just (entrySelection binding)
      _ -> Nothing
    Nothing -> case Map.lookup (Right key) bound of
      Just entry -> Just (TermSelection (localOccurrence entry))
      Nothing
        | Just declaration <- Map.lookup key (visibleMethods context) ->
            Just (TermSelection (SelectedOccurrence declaration Nothing Nothing))
      _ -> Nothing
  where
    key = (CapabilityId capability, member)
    expected = CapabilityMethodReference (CapabilityId capability) member

visibleClass :: NameResolution -> Text -> Bool
visibleClass context name =
  localName context CapabilityNamespace name
    || Map.member name (visibleBindings CapabilityNamespace context)
    || ambientName context CapabilityNamespace name

qualifiedBinding ::
  NameResolution ->
  ImportedModule ->
  Text ->
  SourceSpan ->
  NameNamespace ->
  Identifier ->
  Either Diagnostic NameSelection
qualifiedBinding context dependency alias at namespace member =
  case lookupEntry namespace <|> constructorFallback of
    Just binding -> pure (entrySelection binding)
    Nothing ->
      referenceError at name $
        MissingQualifiedImportSymbol
          name
          (renderModulePath (bindingOriginModulePath (importedModuleOrigin dependency)))
          alias
          (sourceUnitText context)
          available
  where
    inventory = importedModuleEntries dependency
    name = identifierText member
    available =
      exportNamesInNamespace namespace inventory
        <> if namespace == ValueNamespace then exportNamesInNamespace ConstructorNamespace inventory else Set.empty
    lookupEntry space = Map.lookup (ModuleExport space name) (exportTargets inventory)
    constructorFallback
      | namespace == ValueNamespace = lookupEntry ConstructorNamespace
      | otherwise = Nothing

unknownAlias :: NameResolution -> SourceSpan -> Text -> Text -> Either Diagnostic a
unknownAlias context at alias member =
  referenceError at alias (UnknownImportAlias alias (sourceUnitText context) member)

sourceUnitText :: NameResolution -> Text
sourceUnitText = renderModulePath . sourceUnitOwnerPath . nameResolutionSourceOwner

referenceError :: SourceSpan -> Text -> ModuleErrorCause -> Either Diagnostic a
referenceError at subject = Left . setDiagnosticPrimarySpan at . setDiagnosticSubject subject . mkModuleError

resolveUnqualified ::
  NameResolution -> BoundNames -> NonEmpty NameNamespace -> Identifier -> Either Diagnostic (Maybe NameSelection)
resolveUnqualified context bound choices identifier
  | Just entry <- Map.lookup (Left nameText) bound,
    valueNamespace entry `elem` namespaces =
      pure (Just (TermSelection (localOccurrence entry)))
  | Just namespace <- find (\space -> localName context space nameText) namespaces =
      pure $
        if namespace `elem` [ValueNamespace, ConstructorNamespace]
          then Nothing
          else Just (NominalSelection (resolvedLocalName namespace identifier))
  | Just binding <- asum [Map.lookup nameText (visibleBindings space context) | space <- namespaces] =
      pure (Just (entrySelection (importedBindingEntry binding)))
  | Just entry <- asum [Map.lookup (ModuleExport space nameText) ambient | space <- namespaces] =
      pure (Just (entrySelection entry))
  | ValueNamespace `elem` namespaces,
    Just symbol <- lookupKernelBuiltinSymbol nameText =
      pure $
        Just $
          TermSelection $
            SelectedOccurrence (Declaration (BuiltinReference symbol) (BuiltinName identifier)) Nothing Nothing
  | otherwise = case hidden of
      Just (origin, alias) ->
        referenceError at nameText $
          HiddenImportSymbol
            nameText
            alias
            (renderModulePath (bindingOriginModulePath origin))
            (sourceUnitText context)
      Nothing -> pure Nothing
  where
    namespaces = NonEmpty.toList choices
    ambient = exportTargets (ambientEntries context)
    nameText = identifierText identifier
    at = nameResolutionSpan context
    hidden =
      asum
        [ Map.lookup (space, nameText) (importScopeHiddenNames (nameResolutionImportScope context))
        | space <- if ValueNamespace `elem` namespaces then [ValueNamespace, ConstructorNamespace] else namespaces
        ]

localName :: NameResolution -> NameNamespace -> Text -> Bool
localName context namespace nameText =
  Set.member (ModuleExport namespace nameText) (localNames context)

ambientName :: NameResolution -> NameNamespace -> Text -> Bool
ambientName context namespace nameText =
  inventoryHasExport (ModuleExport namespace nameText) (ambientEntries context)

-- Coverage sees the same constructors as unqualified patterns.
patternConstructors :: NameResolution -> Set.Set ResolvedReference
patternConstructors context =
  Set.fromList
    [ reference
    | entry <- Map.elems (visiblePatternConstructors context),
      Just reference <- [moduleEntryReference entry]
    ]

referenceBinderSet :: ResolvedReference -> Set.Set BinderId
referenceBinderSet (LexicalReference binder) = Set.singleton binder
referenceBinderSet _ = Set.empty

-- A declaration needs its actual predecessor, not the enclosing environment.
newValueDeclaration ::
  NameResolution ->
  Maybe ValueDeclaration ->
  NodeId ->
  DeclarationKind ->
  NameNamespace ->
  WorkSite ->
  Identifier ->
  ValueDeclaration
newValueDeclaration context prior scope kind namespace node source =
  ValueDeclarationEntry
    (ResolvedBinder (Declaration reference name) shadowed)
    (DeclarationSite scope kind (workLocation node))
    previous
  where
    name = resolveDeclarationOwner owner (UserName (ResolvedUserName (sourceUnitOwnerOrigin owner) namespace source))
    owner = nameResolutionSourceOwner context
    reference = LexicalReference (BinderId (nameResolutionSourceOwner context, workIdentity node))
    previous = valueSite <$> prior
    shadowed = valueReference <$> prior

data PreparedDeclarations = PreparedDeclarations
  { preparedEntries :: [ScopeEntry],
    preparedBindings :: BoundNames,
    preparedSignatures :: Map Identifier (SourceSpan, SourceSignature),
    preparedNames :: ExportTable ModuleEntry,
    preparedEndsInExpression :: !Bool
  }

-- Reserve all names and validate signatures before resolving any body.
prepareDeclarations ::
  Bool -> NameResolution -> BoundNames -> NodeId -> [Statement] -> NamePreparation PreparedDeclarations
prepareDeclarations topLevel context outer scope statements = do
  (prepared, _) <- foldM collect (PreparedDeclarations [] outer Map.empty mempty False, Set.empty) statements
  lift $ mapM_ (requireBinding (preparedBindings prepared)) (Map.toList (preparedSignatures prepared))
  pure prepared {preparedEntries = reverse (preparedEntries prepared)}
  where
    collect (prepared, operators) statement = case statement of
      SSignature at name payload -> do
        let signatures = preparedSignatures prepared
        lift $ do
          when (isOperatorIdentifier name && Set.notMember name operators) $
            Left (setDiagnosticPrimarySpan at (mkSyntaxError (OperatorBindingBeforeDeclaration (identifierText name))))
          case Map.lookup name signatures of
            Just (earlier, _) ->
              Left $
                appendDiagnosticSecondaryLabel earlier PreviousSignature $
                  setDiagnosticPrimarySpan at $
                    mkDeclarationDiagnostic (DuplicateDeclaration DuplicateSignature (identifierText name))
            Nothing -> pure ()
        let signed = Map.insert name (at, payload) signatures
        pure (prepared {preparedEndsInExpression = False, preparedSignatures = signed}, operators)
      _ -> do
        node <- freshWorkSite (statementNode statement)
        (next, members) <- case statement of
          SLet _ name _ -> do
            (inserted, entry) <- register ValueDeclaration Nothing node name prepared
            pure (inserted, [entry])
          SNominal _ (NominalData name _ constructors) -> do
            declared <- nominal TypeNamespace DuplicateDataType name node prepared
            let members = [(at, nameMember source) | DataConstructor at (source, _) <- constructors]
                grouped = groupMembers withTypeConstructors name members declared
            reserveMembers ConstructorDeclaration Nothing members grouped
          SNominal _ (NominalClass name _ methods _ _) -> do
            declared <- nominal CapabilityNamespace DuplicateClass name node prepared
            let capability = resolveDeclarationOwner owner (resolvedLocalName CapabilityNamespace name)
                members = [(at, member) | ClassMethodSignature at member _ <- methods]
                grouped = groupMembers withClassMethods name members declared
            reserveMembers ClassMethodDeclaration (Just (CapabilityId capability)) members grouped
          _ -> pure (prepared, [])
        let entry = ScopeEntry node statement members
            declaredOperators = case statement of
              SOperator _ name _ -> Set.insert (nameMember name) operators
              _ -> operators
            terminal = case statement of
              SExpr {} -> True
              _ -> False
        pure
          ( next {preparedEntries = entry : preparedEntries next, preparedEndsInExpression = terminal},
            declaredOperators
          )

    requireBinding bindings (name, (at, _)) = case Map.lookup (Left (identifierText name)) bindings of
      Just entry
        | declarationScope (valueSite entry) == scope,
          declarationKind (valueSite entry) == ValueDeclaration ->
            Right ()
      _ -> Left (mkMissingBindingForSignatureError (identifierText name) at)

    groupMembers withMembers name members prepared =
      prepared
        { preparedNames =
            preparedNames prepared
              <> withMembers
                (Map.singleton (identifierText name) (Set.fromList (map (identifierText . snd) members)))
                mempty
        }

    reserveMembers kind capability members prepared = do
      (next, reversed) <- foldM reserve (prepared, []) members
      pure (next, reverse reversed)
      where
        reserve (current, entries) (at, name) = do
          node <- freshWorkSite at
          (next, entry) <- register kind capability node name current
          pure (next, entry : entries)

    nominal namespace duplicate name node prepared = do
      let key = ModuleExport namespace (identifierText name)
          present = inventoryHasExport key (preparedNames prepared)
          inherited = namespace == CapabilityNamespace && visibleClass context (identifierText name)
      lift $
        when (present || inherited) $
          Left $
            setDiagnosticSubject (identifierText name) $
              setDiagnosticPrimarySpan (workLocation node) $
                mkDeclarationDiagnostic (DuplicateDeclaration duplicate (identifierText name))
      let selected = resolveDeclarationOwner owner (resolvedLocalName namespace name)
      pure prepared {preparedNames = insertExportTarget key (ModuleNominal selected) (preparedNames prepared)}

    register kind capability node name prepared = do
      let prior = Map.lookup (Left (identifierText name)) (preparedBindings prepared)
      lift $ case valueSite <$> prior of
        Just previous
          | declarationScope previous == scope ->
              Left $
                appendDiagnosticSecondaryLabel (declarationSpan previous) PreviousDeclaration $
                  setDiagnosticPrimarySpan (workLocation node) $
                    mkDeclarationDiagnostic (DuplicateDeclaration DuplicateValue (identifierText name))
        _ -> pure ()
      let namespace = if kind == ConstructorDeclaration then ConstructorNamespace else ValueNamespace
          base = newValueDeclaration context prior scope kind namespace node name
          entry = case capability of
            Nothing -> base
            Just key ->
              base
                { valueBinder =
                    (valueBinder base)
                      { binderDeclaration = Declaration (CapabilityMethodReference key name) (valueName base)
                      }
                }
          -- Rejected scopes need names; successful bodies demand the shared payloads.
          ordinary = LazyMap.insert (Left (identifierText name)) entry (preparedBindings prepared)
          visible = case capability of
            Nothing -> ordinary
            Just key -> LazyMap.insert (Right (key, name)) entry ordinary
          declaration = binderDeclaration (valueBinder entry)
          public = ModuleExport namespace (identifierText name)
          names
            | topLevel = insertExportTarget public (ModuleTerm declaration Nothing) (preparedNames prepared)
            | otherwise = preparedNames prepared
      pure (prepared {preparedBindings = visible, preparedNames = names}, entry)

    owner = nameResolutionSourceOwner context

-- Reserve local constructor spellings once, before any body or pattern lookup.
withLocalDeclarations :: ExportTable ModuleEntry -> NameResolution -> NameResolution
withLocalDeclarations names context =
  -- Detach the constructor slice before storing it in the lazy lookup context.
  constructors `seq`
    context
      { localNames = exportInventoryEntries names,
        visiblePatternConstructors = constructors <> visiblePatternConstructors context
      }
  where
    constructors = constructorTargets names

-- ModuleExport orders by namespace first, so the constructor targets form one
-- contiguous range. The slice never traverses ordinary value declarations.
constructorTargets :: ExportTable ModuleEntry -> Map Text ModuleEntry
constructorTargets =
  Map.mapKeysMonotonic moduleExportName
    . Map.takeWhileAntitone ((<= ConstructorNamespace) . moduleExportNamespace)
    . Map.dropWhileAntitone ((< ConstructorNamespace) . moduleExportNamespace)
    . exportTargets
