-- | Source-unit metadata prepared once before dependency loading or elaboration.
module Jazz.Compiler.SourceUnit
  ( SourceUnit (..),
    SourceInput (..),
    prepareSource,
    SourceHeader (..),
    prepareStandaloneUnit,
    rejectSourceImports,
  )
where

import Control.Monad (unless, when)
import Data.Bifunctor (first)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (isJust)
import Data.Text (Text)
import Jazz.Compiler.AST
import Jazz.Compiler.Diagnostics
  ( Diagnostic,
    SourceSpan,
    contextualizeParseError,
    mkModuleError,
    qualifyDiagnosticSpans,
    setDiagnosticPrimarySpan,
  )
import Jazz.Compiler.Diagnostics.Cause (DuplicateKind (..))
import Jazz.Compiler.Diagnostics.Declarations (checkDuplicateKeys)
import Jazz.Compiler.Diagnostics.Modules (ModuleErrorCause (..), ParseContext (..), SelectionContext (..))
import Jazz.Compiler.Modules.Exports
  ( LocatedModuleExportName (..),
    ModuleExportSelector (..),
    ModuleTypeConstructorSelector (..),
    moduleExportSelectorIdentifier,
    moduleExportSelectorKey,
    moduleExportSelectorNamespace,
    moduleExportSelectorSpan,
  )
import Jazz.Compiler.Modules.Identity
  ( ModuleIdentity (..),
    SourceFile,
    mkSourceFile,
    moduleIdentity,
    modulePathTextSegments,
    renderModulePath,
    sourceFilePath,
    standaloneModulePath,
    standaloneSourceFile,
  )
import Jazz.Compiler.Name
  ( NameNamespace (..),
    QualifiedIdentifier,
    identifierText,
    isOperatorIdentifier,
  )
import Jazz.Compiler.Operator (isValidUserOperatorSymbol)
import Jazz.Compiler.Parser (parseSourceUnit)
import Jazz.Compiler.SourceSpan (mkSourcePath, sourcePathFilePath, spanSourcePath)

data SourceInput
  = StandaloneInput SourceFile
  | ModuleInput ModuleIdentity
  | PreludeInput ModuleIdentity

-- Identify every source before parsing. Classification applies only to parse
-- errors; declaration and import diagnostics retain their own codes.
prepareSource :: SourceInput -> Text -> Either Diagnostic SourceUnit
prepareSource input source = do
  surface <- first adapt (parseSourceUnit (Just path) source)
  case input of
    ModuleInput identity -> do
      unit <- prepareSourceUnit identity surface
      unless (isJust (sourceUnitHeader unit)) $
        Left $
          setDiagnosticPrimarySpan (sourceUnitSpan unit) $
            mkModuleError (MissingModuleHeader (renderModulePath (moduleIdentityPath identity)))
      pure unit
    StandaloneInput _ -> prepareStandaloneUnit surface >>= withoutImports
    PreludeInput identity -> prepareSourceUnit identity surface >>= withoutImports
  where
    withoutImports unit = rejectSourceImports unit >> pure unit
    (file, context) = case input of
      StandaloneInput sourceFile -> (sourceFile, StandaloneParse)
      PreludeInput identity -> (moduleIdentitySource identity, PreludeParse)
      ModuleInput identity ->
        let sourceFile = moduleIdentitySource identity
         in (sourceFile, ModuleParse (sourceFilePath sourceFile))
    path = mkSourcePath (sourceFilePath file)
    adapt = qualifyDiagnosticSpans path . contextualizeParseError context

-- Source identity and validated selections accompany the parsed file body.
data SourceUnit = SourceUnit
  { sourceUnitIdentity :: ModuleIdentity,
    sourceUnitHeader :: Maybe SourceHeader,
    sourceUnitSpan :: SourceSpan,
    sourceUnitImports :: [ModuleImport],
    sourceUnitBody :: [Statement]
  }

prepareSourceUnit :: ModuleIdentity -> ParsedSource -> Either Diagnostic SourceUnit
prepareSourceUnit identity parsed = do
  validateModuleSelectors parsed
  case parsedSourceHeader parsed of
    Just header ->
      unless (sourceHeaderPath header == moduleIdentityPath identity) $
        Left $
          setDiagnosticPrimarySpan (sourceHeaderSpan header) $
            mkModuleError $
              ModuleHeaderMismatch
                (sourceFilePath (moduleIdentitySource identity))
                (textSegments (moduleIdentityPath identity))
                (textSegments (sourceHeaderPath header))
    Nothing -> pure ()
  pure $
    SourceUnit
      identity
      (parsedSourceHeader parsed)
      (parsedSourceSpan parsed)
      (parsedSourceImports parsed)
      (parsedSourceBody parsed)
  where
    textSegments = NonEmpty.toList . modulePathTextSegments

validateModuleSelectors :: ParsedSource -> Either Diagnostic ()
validateModuleSelectors parsed = do
  case parsedSourceHeader parsed >>= sourceHeaderExports of
    Just exports -> do
      checkDuplicateKeys
        DuplicateModuleExport
        (\(_, name, _) -> identifierText name)
        [(moduleExportSelectorKey selector, moduleExportSelectorSpan selector) | selector <- exports]
      mapM_ validateExport exports
    Nothing -> pure ()
  mapM_ validateImport (parsedSourceImports parsed)
  where
    validateImport declaration = case importExposure declaration of
      DeclaredImportOnly names -> do
        checkDuplicateKeys DuplicateImportSymbol identifierText (map exportLocation (NonEmpty.toList names))
        mapM_
          ( \name ->
              validateOperator ImportSelection (locatedModuleExportSpan name) (locatedModuleExportIdentifier name)
          )
          names
      _ -> pure ()
    validateExport selector = do
      let name = moduleExportSelectorIdentifier selector
          at = moduleExportSelectorSpan selector
      validateOperator ExportSelection at name
      let operatorNamespace = moduleExportSelectorNamespace selector `elem` [Nothing, Just ValueNamespace]
      when (isOperatorIdentifier (nameMember name) && not operatorNamespace) $
        reject at InvalidOperatorExportNamespace
      case selector of
        ModuleTypeExportSelector _ (SelectedTypeConstructors constructors) ->
          checkDuplicateKeys
            DuplicateConstructorExport
            identifierText
            (map exportLocation (NonEmpty.toList constructors))
        _ -> pure ()
    exportLocation name = (locatedModuleExportIdentifier name, locatedModuleExportSpan name)

validateOperator :: SelectionContext -> SourceSpan -> QualifiedIdentifier -> Either Diagnostic ()
validateOperator context at name =
  when (isOperatorIdentifier member && not (isValidUserOperatorSymbol (identifierText member))) $
    Left (setDiagnosticPrimarySpan at (mkModuleError (InvalidOperatorSelection context)))
  where
    member = nameMember name

reject :: SourceSpan -> ModuleErrorCause -> Either Diagnostic ()
reject at = Left . setDiagnosticPrimarySpan at . mkModuleError

-- Parsed inputs already own their file path. Raw parser fixtures have no file.
prepareStandaloneUnit :: ParsedSource -> Either Diagnostic SourceUnit
prepareStandaloneUnit surface = prepareSourceUnit (moduleIdentity path file) surface
  where
    path = maybe standaloneModulePath sourceHeaderPath (parsedSourceHeader surface)
    file = maybe standaloneSourceFile (mkSourceFile . sourcePathFilePath) (spanSourcePath (parsedSourceSpan surface))

rejectSourceImports :: SourceUnit -> Either Diagnostic ()
rejectSourceImports unit = case sourceUnitImports unit of
  declaration : _ ->
    Left
      ( setDiagnosticPrimarySpan
          (moduleImportSpan declaration)
          (mkModuleError ImportsWithoutLoader)
      )
  [] -> pure ()
