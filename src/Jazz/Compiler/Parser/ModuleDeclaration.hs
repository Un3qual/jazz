{-# LANGUAGE DataKinds #-}

-- | Module wrappers, export selectors, and import declarations.
module Jazz.Compiler.Parser.ModuleDeclaration
  ( parseModule,
    parseImport,
  )
where

import Control.Applicative (optional, (<|>))
import qualified Control.Monad.Combinators.NonEmpty as NE
import Data.Maybe (fromMaybe)
import Jazz.Compiler.AST
import Jazz.Compiler.Keywords (Keyword (..))
import Jazz.Compiler.Modules.Exports
import Jazz.Compiler.Modules.Identity (ModulePath, mkModulePath, mkModuleQualifier)
import Jazz.Compiler.Name (NameNamespace (..))
import Jazz.Compiler.Parser.Lexer (Token (..), TokenKind (..))
import Jazz.Compiler.Parser.Syntax
import Jazz.Compiler.Parser.TokenParser (Parser, parseToken, withConsumedSpan)
import Jazz.Compiler.SourceSpan (spanThrough)
import qualified Text.Megaparsec as MP

parseModule :: Parser body -> Parser (SourceHeader, body)
parseModule body = do
  Token _ _ keywordSpan <- parseToken (TKeyword KeywordModule)
  path <- modulePath
  exports <- optional (parens (exportSelector `MP.sepBy` comma))
  statements <- braces body
  pure (SourceHeader keywordSpan path exports, statements)

parseImport :: Parser ModuleImport
parseImport = do
  Token _ _ keywordSpan <- parseToken (TKeyword KeywordImport)
  path <- modulePath
  exposure <-
    ( DeclaredImportAll . Just . mkModuleQualifier . nameMember
        <$> (parseToken (TKeyword KeywordAs) *> identifier)
    )
      <|> (DeclaredImportOnly <$> parens (importSymbol `NE.sepBy1` comma))
      <|> pure (DeclaredImportAll Nothing)
  ModuleImport path keywordSpan exposure <$ dot
  where
    importSymbol = located <$> identifier <|> operatorName operatorSymbol

modulePath :: Parser ModulePath
modulePath = mkModulePath . fmap nameMember <$> (identifier `NE.sepBy1` parseToken TColonColon)

exportSelector :: Parser ModuleExportSelector
exportSelector = do
  namespace <-
    optional $
      (ValueNamespace <$ parseToken (TKeyword KeywordValue))
        <|> (TypeNamespace <$ parseToken (TKeyword KeywordType))
        <|> (CapabilityNamespace <$ parseToken (TKeyword KeywordClass))
        <|> (ConstructorNamespace <$ parseToken (TKeyword KeywordConstructor))
  selected <- located <$> name <|> operatorName operator
  case namespace of
    Just TypeNamespace -> do
      constructors <- optional (parens constructorSelector)
      pure
        ( ModuleTypeExportSelector
            selected
            (fromMaybe AbstractType constructors)
        )
    _ -> pure (ModuleExportSelector namespace selected)
  where
    constructorSelector =
      (AllTypeConstructors . tokenSpan <$> dot <* dot)
        <|> (SelectedTypeConstructors <$> (located <$> identifier) `NE.sepBy1` comma)

operatorName :: Parser SurfaceName -> Parser LocatedModuleExportName
operatorName parser = withConsumedSpan (\spanValue item -> item {locatedModuleExportSpan = spanValue}) $ do
  selected <- parens parser
  pure (located selected)

located :: SurfaceName -> LocatedModuleExportName
located selected =
  LocatedModuleExportName
    (nameKey selected)
    (foldr (spanThrough . snd) (nameLocation selected) (namePrefix selected))
