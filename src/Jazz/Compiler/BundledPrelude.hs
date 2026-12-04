{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The checked-in Jazz prelude, embedded so execution does not need a source tree.
module Jazz.Compiler.BundledPrelude
  ( Implementation (..),
    LibraryImplementations (..),
    defaultLibraryImplementations,
    implementationName,
    parseImplementation,
    bundledPreludeIdentity,
    bundledPreludeSource,
    bundledPreludeSourceFor,
    selectBundledLibrarySource,
  )
where

import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import Jazz.Compiler.Modules.Identity
  ( ModuleIdentity,
    mkSourceFile,
    moduleIdentity,
    preludeModulePath,
  )
import Jazz.Compiler.SourceRead (SourceRead (..))
import Language.Haskell.TH.Syntax (Loc (loc_filename), addDependentFile, lift, location, runIO)
import System.FilePath (takeDirectory, (</>))

data Implementation = HaskellImplementation | JazzImplementation
  deriving (Eq, Show)

data LibraryImplementations = LibraryImplementations
  { listImplementation :: Implementation,
    stdlibImplementation :: Implementation
  }
  deriving (Eq, Show)

defaultLibraryImplementations :: LibraryImplementations
defaultLibraryImplementations = LibraryImplementations HaskellImplementation HaskellImplementation

implementationName :: Implementation -> Text
implementationName HaskellImplementation = "haskell"
implementationName JazzImplementation = "jazz"

parseImplementation :: Text -> Text -> Either Text Implementation
parseImplementation group value
  | value == implementationName HaskellImplementation = Right HaskellImplementation
  | value == implementationName JazzImplementation = Right JazzImplementation
  | otherwise = Left ("unknown " <> group <> " implementation '" <> value <> "' (expected haskell or jazz)")

-- Select bindings before checking; execution has no backend branch.
bundledPreludeSourceFor :: LibraryImplementations -> Text
bundledPreludeSourceFor implementations = selectBindings implementations bundledPreludeSource

-- Match an entire owned library source before changing its bindings. Custom
-- modules, literals, comments and read failures pass through unchanged.
selectBundledLibrarySource :: LibraryImplementations -> SourceRead -> SourceRead
selectBundledLibrarySource implementations (SourceLoaded source)
  | implementations /= defaultLibraryImplementations,
    normalized `elem` bundledLibrarySources =
      SourceLoaded (selectBindings implementations normalized)
  where
    normalized = Text.replace "\r\n" "\n" source
selectBundledLibrarySource _ result = result

selectBindings :: LibraryImplementations -> Text -> Text
selectBindings implementations =
  select (stdlibImplementation implementations) selectJazzStdlibBindings
    . select (listImplementation implementations) selectJazzListBindings
  where
    select HaskellImplementation _ = id
    select JazzImplementation replace = replace

selectJazzListBindings :: Text -> Text
selectJazzListBindings =
  Text.replace "filter = __kernel_filter." "filter = __prelude_listFilterJazz."
    . Text.replace "map = __kernel_map." "map = __prelude_listMapJazz."

selectJazzStdlibBindings :: Text -> Text
selectJazzStdlibBindings source = foldr (uncurry Text.replace) source replacements
  where
    replacements =
      [ ("__kernel_listReverseRaw", "__prelude_listReverseJazz"),
        ("hd = __kernel_hd.", "hd = __prelude_hdJazz."),
        ("tl = __kernel_tl.", "tl = __prelude_tlJazz."),
        ("equals = __kernel_equalsBool.", "equals = __prelude_equalsBoolJazz."),
        ("equals = __kernel_equalsText.", "equals = __prelude_equalsTextJazz."),
        ( "impl Showable(Bool) {\nshow = __kernel_renderValue.\n}.",
          "impl Showable(Bool) {\nshow = __prelude_showBoolJazz.\n}."
        ),
        ("length = __kernel_textLength.", "length = textLengthJazz."),
        ("concat = __kernel_textConcat.", "concat = textConcatJazz."),
        ("fromChars = __kernel_textFromChars.", "fromChars = textFromCharsJazz."),
        ("isHexDigit = __kernel_charIsHexDigit.", "isHexDigit = isHexDigitJazz.")
      ]

bundledPreludeIdentity :: ModuleIdentity
bundledPreludeIdentity =
  moduleIdentity
    preludeModulePath
    (mkSourceFile "jazz/stdlib/Prelude.jz")

bundledPreludeSource :: Text
bundledPreludeSource = Text.pack (fst bundledSources)

bundledLibrarySources :: [Text]
bundledLibrarySources = map Text.pack (snd bundledSources)

bundledSources :: (String, [String])
bundledSources =
  $( do
       origin <- location
       let root = takeDirectory (loc_filename origin) </> "../../../jazz/stdlib"
           readSource file = do
             let path = root </> file
             addDependentFile path
             source <- runIO (TextIO.readFile path)
             pure (Text.unpack (Text.replace "\r\n" "\n" source))
       prelude <- readSource "Prelude.jz"
       libraries <- traverse readSource ["List.jz", "Text.jz", "Char.jz"]
       lift (prelude, libraries)
   )
