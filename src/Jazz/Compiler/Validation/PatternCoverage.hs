{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Pure exhaustiveness and arm-usefulness analysis for typed Jazz patterns.
module Jazz.Compiler.Validation.PatternCoverage
  ( ConstructorInventory,
    CoveragePattern (..),
    CoverageConstructor (..),
    NominalConstructor (..),
    CoverageArm (..),
    coverageLiteral,
    coverageList,
    PatternCoverageFailure (..),
    PatternCoverageSite (..),
    analyzePatternCoverage,
    constructorInventoryFromBindings,
    withPatternConstructors,
    hiddenCoverageConstructors,
    emptyConstructorInventory,
    renderCoveragePattern,
  )
where

import Data.Foldable (asum)
import Data.List (find)
import Data.Maybe (isJust, isNothing)
import qualified Data.Set as Set
import Jazz.Compiler.Diagnostics (SourceSpan)
import Jazz.Compiler.TypeInference.Types (ExpressionType)
import Jazz.Compiler.Validation.PatternCoverage.Constructors
  ( ConstructorDomain (..),
    ConstructorInventory,
    ConstructorShape (..),
    constructorDomain,
    constructorInventoryFromBindings,
    constructorShape,
    emptyConstructorInventory,
    withPatternConstructors,
  )
import Jazz.Compiler.Validation.PatternCoverage.Pattern
  ( CoverageArm (..),
    CoverageConstructor (..),
    CoveragePattern (..),
    NominalConstructor (..),
    PatternCoverageFailure (..),
    coverageInvariant,
    coverageList,
    coverageLiteral,
    hiddenCoverageConstructors,
    renderCoveragePattern,
  )

data PatternCoverageSite = PatternCoverageSite
  { patternCoverageSiteConstructorInventory :: ConstructorInventory,
    patternCoverageSiteScrutineeType :: ExpressionType,
    patternCoverageSiteSpan :: SourceSpan,
    patternCoverageSiteArms :: [CoverageArm]
  }

-- | Analyze one source-ordered match. Guarded arms are checked for usefulness
-- but never added to the rows that cover later arms.
analyzePatternCoverage ::
  ConstructorInventory ->
  ExpressionType ->
  SourceSpan ->
  [CoverageArm] ->
  [(SourceSpan, PatternCoverageFailure)]
analyzePatternCoverage inventory expressionType caseSpan arms
  | CoverageArm (CoverageConstructor _ []) _ _ : _ : _ : _ <- arms =
      flat 1 Set.empty arms
  | otherwise = analyze 1 [] arms
  where
    domain = constructorDomain inventory expressionType

    -- Fieldless constructors only overlap identical tags. Emit failures as
    -- they occur so a caller asking for the first error can stop immediately.
    flat !index seen (CoverageArm (CoverageConstructor tag []) guarded at : rest)
      | Set.member tag seen = (at, UnreachablePatternArm index) : flat (index + 1) seen rest
      | guarded = flat (index + 1) seen rest
      | otherwise = flat (index + 1) (Set.insert tag seen) rest
    flat _ _ [CoverageArm CoverageWildcard False _] | OpenDomain <- domain = []
    flat _ seen [] = case domain of
      OpenDomain -> [(caseSpan, NonExhaustivePattern CoverageWildcard)]
      FiniteDomain shapes visible ->
        case firstMissingShape seen shapes of
          Nothing -> []
          Just shape -> [(caseSpan, NonExhaustivePattern (missingWitness visible shape))]
    -- A mixed match still needs the matrix. Only distinct unguarded rows
    -- contribute to it, and their order cannot affect subsequent usefulness.
    flat index seen rest =
      analyze index [[CoverageConstructor tag []] | tag <- Set.toList seen] rest

    analyze !index previousRows (CoverageArm patternValue guarded at : rest)
      | not useful = (at, UnreachablePatternArm index) : continue previousRows
      | guarded = continue previousRows
      | otherwise = continue ([normalizedPattern] : previousRows)
      where
        normalizedPattern = simplifyCoveragePattern domain patternValue
        useful = isJust (usefulPatternVector [domain] previousRows [normalizedPattern])
        continue rows = analyze (index + 1) rows rest
    analyze _ coveredRowsReversed [] =
      case usefulPatternVector [domain] coveredRowsReversed [CoverageWildcard] of
        Nothing -> []
        Just [missing] -> [(caseSpan, NonExhaustivePattern missing)]
        Just _ -> coverageInvariant "exhaustiveness witness arity"

firstMissingShape :: Set.Set CoverageConstructor -> [ConstructorShape] -> Maybe ConstructorShape
firstMissingShape seen = find ((`Set.notMember` seen) . shapeConstructor)

-- Keep visibility lazy until a diagnostic actually needs the witness.
missingWitness :: Bool -> ConstructorShape -> CoveragePattern
missingWitness visible shape
  | visible = CoverageConstructor (shapeConstructor shape) (wildcardFields shape)
  | otherwise = CoverageWildcard

type PatternMatrix = [[CoveragePattern]]

-- Total patterns normalize to wildcard; parents inspect only the shared child roots.
simplifyCoveragePattern ::
  ConstructorDomain ->
  CoveragePattern ->
  CoveragePattern
simplifyCoveragePattern domain patternValue = case patternValue of
  CoverageWildcard -> CoverageWildcard
  CoverageOr [] -> coverageInvariant "empty or-pattern"
  CoverageOr alternatives ->
    let children = map (simplifyCoveragePattern domain) alternatives
        patterns = Set.toAscList (Set.fromList children)
        total =
          any isCoverageWildcard children
            || isNothing
              (usefulPatternVector [domain] (map (: []) patterns) [CoverageWildcard])
     in result (CoverageOr patterns) total
  CoverageConstructor constructor fields ->
    let shape = constructorShape domain constructor
        children
          | length fields == length (shapeFieldDomains shape) =
              zipWith simplifyCoveragePattern (shapeFieldDomains shape) fields
          | otherwise = coverageInvariant "constructor pattern arity"
        total = case domain of
          FiniteDomain [onlyShape] available
            | available ->
                constructor == shapeConstructor onlyShape && all isCoverageWildcard children
          _ -> False
     in result (CoverageConstructor constructor children) total
  where
    result _ True = CoverageWildcard
    result patternResult False = patternResult

isCoverageWildcard :: CoveragePattern -> Bool
isCoverageWildcard CoverageWildcard = True
isCoverageWildcard _ = False

-- | Find a witness accepted by the query but uncovered by previous matrix
-- rows. Domains and query patterns form parallel columns; each matrix row is one
-- earlier unguarded arm. Nothing means the query adds no uncovered value.
-- Constructor queries specialize a column, alternatives try each branch, and
-- wildcards either enumerate a complete domain or use the default matrix.
usefulPatternVector ::
  [ConstructorDomain] ->
  PatternMatrix ->
  [CoveragePattern] ->
  Maybe [CoveragePattern]
usefulPatternVector _ matrix query | query `elem` matrix = Nothing
usefulPatternVector [] matrix [] =
  if null matrix then Just [] else Nothing
usefulPatternVector (domain : restDomains) matrix (query : restQuery) =
  case query of
    CoverageConstructor constructor fields ->
      let shape = constructorShape domain constructor
       in usefulSpecialization constructor shape fields
    CoverageOr [] -> coverageInvariant "empty or-pattern query"
    CoverageOr alternatives ->
      asum
        ( map
            ( \alternative ->
                usefulPatternVector
                  (domain : restDomains)
                  matrix
                  (alternative : restQuery)
            )
            alternatives
        )
    CoverageWildcard ->
      case domain of
        FiniteDomain shapes available ->
          let present = matrixConstructors matrix
           in case firstMissingShape present shapes of
                Nothing ->
                  asum
                    [ usefulSpecialization (shapeConstructor shape) shape (wildcardFields shape)
                    | shape <- shapes
                    ]
                Just missingShape -> do
                  restWitness <- usefulPatternVector restDomains (defaultMatrix matrix) restQuery
                  pure (missingWitness available missingShape : restWitness)
        OpenDomain -> do
          restWitness <- usefulPatternVector restDomains (defaultMatrix matrix) restQuery
          pure (CoverageWildcard : restWitness)
  where
    -- Concrete queries retain their own diagnostic spelling; wildcard queries
    -- use the visible constructor's witness name from the inventory.
    usefulSpecialization constructor shape fields = do
      witness <-
        usefulPatternVector
          (shapeFieldDomains shape <> restDomains)
          (specializeMatrix shape matrix)
          (fields <> restQuery)
      let (fieldWitnesses, restWitnesses) = splitAt (length (shapeFieldDomains shape)) witness
      pure (CoverageConstructor constructor fieldWitnesses : restWitnesses)
usefulPatternVector _ _ _ = coverageInvariant "matrix and query shape"

wildcardFields :: ConstructorShape -> [CoveragePattern]
wildcardFields shape = replicate (length (shapeFieldDomains shape)) CoverageWildcard

specializeMatrix :: ConstructorShape -> PatternMatrix -> PatternMatrix
specializeMatrix shape = foldColumn (\rest -> [wildcards <> rest]) specialize
  where
    wildcards = wildcardFields shape
    specialize constructor fields rest
      | constructor == shapeConstructor shape = [fields <> rest]
      | otherwise = []

defaultMatrix :: PatternMatrix -> PatternMatrix
defaultMatrix = foldColumn (: []) (\_ _ _ -> [])

matrixConstructors :: PatternMatrix -> Set.Set CoverageConstructor
matrixConstructors = foldColumn (const Set.empty) (\constructor _ _ -> Set.singleton constructor)

-- Visit the leading alternatives in row order without rebuilding the rows.
foldColumn ::
  (Monoid result) =>
  ([CoveragePattern] -> result) ->
  (CoverageConstructor -> [CoveragePattern] -> [CoveragePattern] -> result) ->
  PatternMatrix ->
  result
foldColumn wildcard constructor = foldMap row
  where
    row [] = coverageInvariant "empty matrix row"
    row (firstPattern : rest) = visit rest firstPattern
    visit rest CoverageWildcard = wildcard rest
    visit rest (CoverageConstructor tag fields) = constructor tag fields rest
    visit rest (CoverageOr alternatives) = foldMap (visit rest) alternatives
{-# INLINE foldColumn #-}
