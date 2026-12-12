{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (unless)
import Data.Bifunctor (bimap)
import Data.Bitraversable (bitraverse)
import Data.Functor.Compose (Compose (..))
import Data.Functor.Identity (Identity (..))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (elemIndex, nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Jazz.Compiler.Checking (checkResolvedModule, checkedModuleInterface)
import Jazz.Compiler.Checking.Result (CheckResult (..))
import Jazz.Compiler.Diagnostics (diagnosticCode)
import Jazz.Compiler.Diagnostics.Catalog (diagnosticCodeText)
import Jazz.Compiler.Diagnostics.Warnings (defaultWarningSettings)
import Jazz.Compiler.Driver (buildModuleProgram, runDiagnostics, runOutput, runSource)
import Jazz.Compiler.Identity (Declaration (..))
import Jazz.Compiler.Modules.Compiler (BuildResult (..))
import Jazz.Compiler.Modules.Exports (exportTargets)
import Jazz.Compiler.Modules.Identity (standaloneSourceFile)
import Jazz.Compiler.Modules.Interface (ModuleEntry (..), emptyCompileInputs, interfaceEnvironment, interfaceNames)
import Jazz.Compiler.Modules.Resolver (ModuleResolutionConfig (..), resolveStandaloneModule)
import Jazz.Compiler.Modules.Runtime (interpretCompiledProgram)
import Jazz.Compiler.Name (resolvedNameMemberText)
import Jazz.Compiler.Prelude (PreludeSource (PreludeAbsent))
import Jazz.Compiler.Runtime (renderRuntimeValue)
import Jazz.Compiler.Runtime.Host (RuntimeHost (runtimeHostWriteStdout), disabledRuntimeHost)
import Jazz.Compiler.Runtime.Observation (RuntimeObservationRequest (RuntimeObservationDisabled), runtimeObservationOutcome)
import Jazz.Compiler.Runtime.Outcome (RuntimeOutcome (..))
import Jazz.Compiler.SemanticDeclarations
  ( DeclarationEnvironment (declarationValues),
    SchemeBinder (..),
    SemanticBinding (..),
    quantifiedScheme,
  )
import Jazz.Compiler.SourceRead (SourceRead (..))
import Jazz.Compiler.SourceUnit (SourceInput (StandaloneInput), prepareSource)
import Jazz.Compiler.TypeRepresentation
import Jazz.TestHarness (failTest, noPreludeOptions, runTestSuite, testModulePath)
import System.Environment (lookupEnv)
import Test.QuickCheck
import Text.Read (readMaybe)

-- Bounded recursive generation covers every constructor. Shrinking can remove
-- a layer, remove tuple fields, or shrink a nested name/variable.
newtype GeneratedType = GeneratedType (SemanticType Int Int)
  deriving (Show)

instance Arbitrary GeneratedType where
  arbitrary = GeneratedType <$> sized generateType
  shrink (GeneratedType value) = map GeneratedType (shrinkType value)

generateType :: Int -> Gen (SemanticType Int Int)
generateType size
  | size <= 0 = leaf
  | otherwise = frequency [(3, leaf), (7, nested)]
  where
    leaf =
      oneof
        [ elements [SemanticBool, SemanticChar, SemanticText, SemanticListConstructor],
          SemanticNumeric <$> elements [minBound .. maxBound],
          SemanticNamedConstructor <$> chooseInt (-4, 4),
          SemanticVariable <$> chooseInt (-4, 4)
        ]
    child = generateType (size `div` 3)
    children = chooseInt (0, 3) >>= (`vectorOf` child)
    nested =
      oneof
        [ SemanticApplication <$> child <*> child,
          SemanticTuple <$> children,
          SemanticFunction <$> child <*> child
        ]

shrinkType :: SemanticType Int Int -> [SemanticType Int Int]
shrinkType value = case value of
  SemanticVariable variable -> SemanticVariable <$> shrink variable
  SemanticNamedConstructor name -> SemanticNamedConstructor <$> shrink name
  SemanticApplication constructor argument ->
    [constructor, argument]
      <> [SemanticApplication smaller argument | smaller <- shrinkType constructor]
      <> map (SemanticApplication constructor) (shrinkType argument)
  SemanticTuple fields -> fields <> map SemanticTuple (shrinkList shrinkType fields)
  SemanticFunction argument result ->
    [argument, result]
      <> [SemanticFunction smaller result | smaller <- shrinkType argument]
      <> map (SemanticFunction argument) (shrinkType result)
  _ -> []

traversalIdentity :: GeneratedType -> Property
traversalIdentity (GeneratedType value) =
  conjoin
    [ runIdentity (traverse Identity value) === value,
      runIdentity (bitraverse Identity Identity value) === value,
      bimap id id value === value
    ]

traversalComposition :: GeneratedType -> Fun Int (Maybe Int) -> Fun Int (Either Bool Int) -> Property
traversalComposition (GeneratedType value) (Fun _ first) (Fun _ second) =
  conjoin
    [ getCompose (traverse (Compose . fmap second . first) value)
        === fmap (traverse second) (traverse first value),
      getCompose (bitraverse (Compose . fmap second . first) (Compose . fmap second . first) value)
        === fmap (bitraverse second second) (bitraverse first first value)
    ]

-- The writer records both name and variable visits; this catches skipped or
-- reordered children even when an identity/composition law alone would not.
traversalOrder :: GeneratedType -> Property
traversalOrder (GeneratedType value) =
  fst (bitraverse (\name -> ([Left name], name)) (\variable -> ([Right variable], variable)) value)
    === visits value
  where
    visits semanticType = case semanticType of
      SemanticVariable variable -> [Right variable]
      SemanticNamedConstructor name -> [Left name]
      SemanticApplication constructor argument -> visits constructor <> visits argument
      SemanticTuple fields -> concatMap visits fields
      SemanticFunction argument result -> visits argument <> visits result
      _ -> []

substitutionIdentity :: GeneratedType -> Property
substitutionIdentity (GeneratedType value) =
  substituteSemanticVariables SemanticVariable value === value

-- Identity/composition alone would also admit an implementation that ignores
-- substitutions. Renaming agrees with the independently derived Functor walk.
substitutionRenaming :: GeneratedType -> Fun Int Int -> Property
substitutionRenaming (GeneratedType value) (Fun _ rename) =
  substituteSemanticVariables (SemanticVariable . rename) value === fmap rename value

substitutionComposition :: GeneratedType -> Fun Int GeneratedType -> Fun Int GeneratedType -> Property
substitutionComposition (GeneratedType value) (Fun _ first) (Fun _ second) =
  substituteSemanticVariables replaceSecond (substituteSemanticVariables replaceFirst value)
    === substituteSemanticVariables (substituteSemanticVariables replaceSecond . replaceFirst) value
  where
    replaceFirst variable = let GeneratedType replacement = first variable in replacement
    replaceSecond variable = let GeneratedType replacement = second variable in replacement

-- The first parameter's inferred function type determines quantifier order,
-- independently of parameter allocation order. Repeated uses share a binder.
schemeVariableOrder :: Property
schemeVariableOrder = forAll (listOf (chooseInt (0, 4))) $ \arguments ->
  let parameter index = "x" <> Text.pack (show index)
      source =
        "project = \\(f, x0, x1, x2, x3, x4) -> f "
          <> Text.unwords (map parameter arguments)
          <> "."
      ordered = nub (arguments <> [5] <> [0 .. 4])
      binders = Map.fromList (zip ordered [0 ..])
      variable index = SemanticVariable (binders Map.! index)
      result = variable 5
      functionType = foldr (SemanticFunction . variable) result arguments
      expected =
        quantifiedScheme
          [SchemeBinder binder TypeKind Nothing | binder <- [0 .. 5]]
          []
          (foldr SemanticFunction result (functionType : map variable [0 .. 4]))
      resolve = do
        unit <- prepareSource (StandaloneInput standaloneSourceFile) source
        resolveStandaloneModule mempty unit
   in case resolve of
        Left diagnostic -> counterexample (show diagnostic) False
        Right resolved ->
          let checked = checkResolvedModule (emptyCompileInputs defaultWarningSettings) False mempty resolved
              schemes =
                [ scheme
                | CheckComplete _ completed <- [checked],
                  ModuleTerm declaration _ <-
                    Map.elems (exportTargets (interfaceNames (checkedModuleInterface completed))),
                  resolvedNameMemberText (declarationName declaration) == "project",
                  Just (SchemeTypeBinding scheme) <- [Map.lookup (declarationReference declaration) (declarationValues (interfaceEnvironment (checkedModuleInterface completed)))]
                ]
           in counterexample (Text.unpack source) $
                schemes === [expected]

checkProperty :: (Testable property) => Args -> property -> IO ()
checkProperty args propertyToCheck = do
  result <- quickCheckWithResult args propertyToCheck
  unless (isSuccess result) $
    failTest (Text.pack (output result <> replayMessage result))
  where
    replayMessage Failure {usedSeed = seed, usedSize = size} =
      "\nReplay with JAZZ_QUICKCHECK_REPLAY='" <> show (seed, size) <> "'"
    replayMessage _ = ""

-- The first matching row number is an independent oracle for both the
-- coverage shortcut and the interpreter, even when declaration order differs.
enumerationCoverage :: Property
enumerationCoverage = forAllShrink permutations shrinkRows $ \order ->
  forAll arbitrary $ \literals -> ioProperty $ do
    let tags = sort order
        decimal = Text.pack . show
        tag i = (if literals then "" else "C") <> decimal i
        declaration
          | literals = ""
          | otherwise = "data Choice = " <> Text.intercalate " | " (map tag tags) <> ". "
        source rows =
          declaration
            <> "f = \\(x) -> case x of { "
            <> Text.concat ["| " <> tag i <> " -> " <> decimal index <> ". " | (i, index) <- zip rows [0 :: Int ..]]
            <> (if literals then "| _ -> 99. " else "")
            <> "}. ["
            <> Text.intercalate ", " (map (("f " <>) . tag) tags)
            <> "]."
        run = runSource standaloneSourceFile noPreludeOptions disabledRuntimeHost . source
        codes = map (diagnosticCodeText . diagnosticCode) . runDiagnostics
        expected = Text.intercalate ", " [decimal i | t <- tags, Just i <- [elemIndex t order]]
    duplicate <- run (order <> take 1 order)
    missing <- run (drop 1 order)
    complete <- run order
    pure $
      conjoin
        [ runOutput complete === Just ("[" <> expected <> "]"),
          codes duplicate === ["E2019"],
          codes missing === ["E2018" | not literals]
        ]
  where
    permutations = chooseInt (4, 12) >>= shuffle . enumFromTo 1
    -- Delete tags from the declaration and all uses together. Four tags
    -- keep a missing-arm edit on the same three-row coverage path.
    shrinkRows = filter ((>= 4) . length) . shrinkList (const [])

-- Generated chains plus a direct import form diamonds. A second leaf may have
-- the same value, but its distinct declaration must still cause a collision.
facadeGraphIdentity :: Property
facadeGraphIdentity = forAll (chooseInt (1, 4)) $ \depth ->
  forAll arbitrary $ \reverseImports -> forAll arbitrary $ \conflict ->
    forAll (chooseInt (0, 100)) $ \value -> ioProperty $ do
      calls <- newIORef (0 :: Int)
      let host =
            disabledRuntimeHost
              { runtimeHostWriteStdout = \_ -> modifyIORef' calls (+ 1) >> pure (Right ())
              }
          name index = "F" <> Text.pack (show index)
          leaf = "answer! = { __kernel_writeStdoutRaw! \"once\". " <> Text.pack (show value) <> ". }."
          imports =
            ["import Chain::F0.", "import Chain::" <> name depth <> "."]
              <> ["import Other::Leaf." | conflict]
          entry =
            "module App::Main { "
              <> Text.unwords (if reverseImports then reverse imports else imports)
              <> " import Chain::"
              <> name depth
              <> " as Last. (answer!, Last::answer!). }"
          sources =
            Map.fromList $
              [ ("src/Chain/F0.jz", "module Chain::F0 { " <> leaf <> " }"),
                ("src/Other/Leaf.jz", "module Other::Leaf { " <> leaf <> " }"),
                ("src/App/Main.jz", entry)
              ]
                <> [ ( "src/Chain/" <> Text.unpack (name index) <> ".jz",
                       "module Chain::"
                         <> name index
                         <> " (value A::answer!) { import Chain::"
                         <> name (index - 1)
                         <> " as A. }"
                     )
                   | index <- [1 .. depth]
                   ]
          config = ModuleResolutionConfig ["src"] ".jz"
          load path = pure (maybe SourceMissing SourceLoaded $ Map.lookup path sources)
      built <-
        buildModuleProgram defaultWarningSettings PreludeAbsent config (testModulePath "App::Main") load
      if conflict
        then pure $ case built of
          BuildRejected diagnostics ->
            counterexample (show diagnostics) $
              property (any ((== "E4008") . diagnosticCodeText . diagnosticCode) diagnostics)
          BuildSucceeded _ -> counterexample "distinct original declarations coalesced" False
        else case built of
          BuildRejected diagnostics -> pure (counterexample (show diagnostics) False)
          BuildSucceeded checked -> do
            observed <- interpretCompiledProgram RuntimeObservationDisabled host checked
            effects <- readIORef calls
            pure $
              conjoin
                [ counterexample "facade recreated the initializer" (effects === 1),
                  case runtimeObservationOutcome observed of
                    RuntimeOutcomeCompleted result ->
                      (renderRuntimeValue <$> result)
                        === Just ("(" <> Text.pack (show value) <> ", " <> Text.pack (show value) <> ")")
                    other -> counterexample (showOutcome other) False
                ]
  where
    showOutcome (RuntimeOutcomeFailed diagnostic) = show diagnostic
    showOutcome (RuntimeOutcomeExited status) = "unexpected exit " <> show status
    showOutcome (RuntimeOutcomeCompleted _) = "completed"

main :: IO ()
main = do
  replaySetting <- lookupEnv "JAZZ_QUICKCHECK_REPLAY"
  replayValue <- case replaySetting of
    Nothing -> pure Nothing
    Just value -> case readMaybe value of
      Just parsed -> pure (Just parsed)
      Nothing -> failTest "JAZZ_QUICKCHECK_REPLAY must be a (QCGen, size) pair from a failure"
  let args = stdArgs {maxSuccess = 1000, maxSize = 40, chatty = False, replay = replayValue}
  runTestSuite
    "GeneratedInvariants"
    [ ("enumerated case coverage and dispatch", checkProperty (args {maxSuccess = 60}) enumerationCoverage),
      ("facade graph identity and conflicting leaves", checkProperty (args {maxSuccess = 50}) facadeGraphIdentity),
      ("nested semantic traversal identity", checkProperty args traversalIdentity),
      ("nested semantic traversal composition", checkProperty args traversalComposition),
      ("nested semantic traversal visit order", checkProperty args traversalOrder),
      ("semantic substitution identity", checkProperty args substitutionIdentity),
      ("semantic substitution composition", checkProperty args substitutionComposition),
      ("semantic substitution applies variable renaming", checkProperty args substitutionRenaming),
      ("scheme variable ordering and membership", checkProperty args schemeVariableOrder)
    ]
