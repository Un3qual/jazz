-- | Located declaration checks shared by surface and module validation.
module Jazz.Compiler.Diagnostics.Declarations
  ( mkMissingBindingForSignatureError,
    checkDuplicateNames,
    checkDuplicateKeys,
    declarationIndex,
  )
where

import Control.Monad (foldM, void)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Jazz.Compiler.Diagnostics
import Jazz.Compiler.Diagnostics.Cause (DuplicateKind)

checkDuplicateNames :: DuplicateKind -> [(Text, SourceSpan)] -> Either Diagnostic ()
checkDuplicateNames kind = checkDuplicateKeys kind id

checkDuplicateKeys :: (Ord key) => DuplicateKind -> (key -> Text) -> [(key, SourceSpan)] -> Either Diagnostic ()
checkDuplicateKeys kind render = void . declarationIndex kind render

declarationIndex ::
  (Ord key) =>
  DuplicateKind -> (key -> Text) -> [(key, SourceSpan)] -> Either Diagnostic (Map.Map key SourceSpan)
declarationIndex kind render = foldM step Map.empty
  where
    step seen (name, at) = case Map.lookup name seen of
      Just earlier ->
        Left $
          appendDiagnosticSecondaryLabel earlier PreviousDeclaration $
            setDiagnosticPrimarySpan at $
              mkDeclarationDiagnostic (DuplicateDeclaration kind (render name))
      Nothing -> pure (Map.insert name at seen)

mkMissingBindingForSignatureError :: Text -> SourceSpan -> Diagnostic
mkMissingBindingForSignatureError name spanValue =
  setDiagnosticSubject name $
    setDiagnosticPrimarySpan spanValue $
      mkDeclarationDiagnostic (SignatureWithoutBinding name)
