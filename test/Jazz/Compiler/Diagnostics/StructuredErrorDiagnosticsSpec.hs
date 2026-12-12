{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Jazz.Compiler.Diagnostics
  ( DeclarationErrorCause (..),
    DeclarationRole (..),
    Diagnostic,
    DiagnosticContext (..),
    DiagnosticLabelRole (CustomLabel, DeclaredSignature),
    DiagnosticOrigin (..),
    appendDiagnosticContexts,
    appendDiagnosticNote,
    appendDiagnosticSecondaryLabel,
    contextualizeParseError,
    diagnosticCode,
    diagnosticContexts,
    diagnosticDeclarationError,
    diagnosticHelp,
    diagnosticNotes,
    diagnosticOrigin,
    diagnosticPrimaryLabel,
    diagnosticPrimarySpan,
    diagnosticSecondaryLabels,
    diagnosticSeverity,
    diagnosticSubject,
    diagnosticSummary,
    diagnosticTypeError,
    diagnosticWarningCategory,
    labelMessage,
    labelSpan,
    mkDeclarationDiagnostic,
    mkErrorDiagnostic,
    mkTypeErrorDiagnostic,
    promoteDiagnostic,
    qualifyDiagnosticSpans,
    setDiagnosticPrimaryLabel,
    setDiagnosticPrimarySpan,
    setDiagnosticSubject,
  )
import Jazz.Compiler.Diagnostics.Catalog
  ( DiagnosticSeverity (..),
    ErrorCode (..),
    diagnosticCodeText,
  )
import Jazz.Compiler.Diagnostics.Cause (TypeErrorCause (..), UnificationFailure (..))
import Jazz.Compiler.Diagnostics.Modules (ParseContext (StandaloneParse))
import Jazz.Compiler.Diagnostics.Render
  ( renderDiagnostic,
  )
import Jazz.Compiler.Driver (compileErrors, compileSource)
import Jazz.Compiler.Identity (CapabilityId (..))
import Jazz.Compiler.Modules.Identity (SourceUnitOwner (..), mkModulePath, standaloneModulePath, standaloneSourceFile)
import Jazz.Compiler.Name (NameNamespace (CapabilityNamespace, TypeNamespace, ValueNamespace), mkIdentifier, renderName, resolvedImportedName, resolvedLocalName)
import Jazz.Compiler.SemanticDeclarations (linkNominalGroup)
import Jazz.Compiler.SourceSpan (SourceSpan, pointSpan, qualifySourceSpan, rangeSpan)
import Jazz.Compiler.TypeInference.Computation (typeError, withDiagnosticContext)
import qualified Jazz.Compiler.TypeInference.Computation as Check
import Jazz.Compiler.TypeInference.State (initialCheckState)
import Jazz.Compiler.TypeInference.Types (ExpressionType)
import Jazz.Compiler.TypeRepresentation (NumericType (..), SemanticType (..))
import Jazz.Compiler.Validation.PatternCoverage (CoveragePattern (CoverageWildcard), PatternCoverageFailure (NonExhaustivePattern))
import Jazz.TestHarness
  ( NamedTest,
    assertEqual,
    noPreludeOptions,
    runTestSuite,
  )

main :: IO ()
main = runTestSuite "StructuredErrorDiagnostics" tests

tests :: [NamedTest]
tests =
  [ ("unbound names suggest only one visible spelling with the same effect marker", testSpelling),
    ("all semantic error reports retain causes and normalize allocation offsets", testSemanticErrorReports),
    ("type errors name variables independently of allocation offsets", testStableTypeVariableNames),
    ("large repeated pairs preserve variable identity in summaries", testRepeatedPairs),
    ("hidden type-error details participate in variable naming order", testHiddenTypeVariableNames),
    ("nominal type diagnostics render in the current source context", testNominalTypeDiagnosticContext),
    ("qualified type errors preserve exact primary and secondary ranges", testDiagnosticRanges),
    ("typed errors retain their cause when prefixed", testTypedErrorCause),
    ("checking context belongs only to newly emitted errors", testCheckingContext),
    ("context renders once from inner to outer", testContextRendering),
    ("native errors carry typed code, origin, severity, and labeled detail", testStructuredNativeError),
    ("warning promotion preserves warning identity and detail", testWarningPromotionPreservesDiagnostic),
    ("renderer owns native error severity, labels, notes, and help", testRenderNativeError),
    ("renderer preserves warning identity through promotion", testRenderWarningAndPromotion),
    ("rendered diagnostics include source-qualified spans", testRenderDiagnosticWithSourceQualifiedSpans)
  ]

testSpelling :: IO ()
testSpelling = do
  let suggestion = Just "did you mean 'total'?"
  check "total = 42. totla." suggestion
  check "f = \\(total) -> totl." suggestion
  check "total = 42. totalx." suggestion
  check "total = 42. tozal." suggestion
  check "total = 42. tonal = 43. tozal." Nothing
  check "total = 42. total!." Nothing
  check "f = \\(total) -> total. totla." Nothing
  where
    check source expected = do
      result <- compileSource standaloneSourceFile noPreludeOptions source
      assertEqual
        source
        [("E1001", expected)]
        [(diagnosticCodeText (diagnosticCode d), diagnosticHelp d) | d <- compileErrors result]

testStructuredNativeError :: IO ()
testStructuredNativeError = do
  let diagnostic =
        appendDiagnosticNote "same-scope rebinding is rejected" $
          appendDiagnosticSecondaryLabel (pointSpan 1 1) (CustomLabel "previous binding") $
            setDiagnosticPrimaryLabel (pointSpan 2 1) (CustomLabel "rebound here") $
              setDiagnosticSubject "x" $
                mkDeclarationDiagnostic (MarkedCallableReference BindingRole "x" "emit!")
  assertEqual
    "native declaration reason survives formatting"
    (Just (MarkedCallableReference BindingRole "x" "emit!"))
    (diagnosticDeclarationError diagnostic)
  assertEqual "native error severity" SeverityError (diagnosticSeverity diagnostic)
  assertEqual "native error code" "E1010" (diagnosticCodeText (diagnosticCode diagnostic))
  assertEqual "native error origin" CompilationOrigin (diagnosticOrigin diagnostic)
  assertEqual "native error warning category" Nothing (diagnosticWarningCategory diagnostic)
  assertEqual "native error primary label" (Just (pointSpan 2 1, "rebound here")) (labelPair <$> diagnosticPrimaryLabel diagnostic)
  assertEqual "native error secondary labels" [(pointSpan 1 1, "previous binding")] (map labelPair (diagnosticSecondaryLabels diagnostic))
  assertEqual "native purity diagnostic has no coverage help" Nothing (diagnosticHelp diagnostic)
  let coverage = mkTypeErrorDiagnostic (PatternCoverageError (NonExhaustivePattern CoverageWildcard))
  assertEqual "coverage family owns help" (Just "add an unguarded arm that covers the missing pattern") (diagnosticHelp coverage)
  assertEqual "coverage help is rendered" "error: E2018: non-exhaustive pattern match; missing pattern: _ (help: add an unguarded arm that covers the missing pattern)" (renderDiagnostic coverage)
  where
    labelPair label = (labelSpan label, labelMessage label)

testWarningPromotionPreservesDiagnostic :: IO ()
testWarningPromotionPreservesDiagnostic = do
  let warning =
        appendDiagnosticNote "same-scope rebinding is rejected" $
          appendDiagnosticSecondaryLabel (pointSpan 1 1) (CustomLabel "previous binding") $
            setDiagnosticPrimaryLabel (pointSpan 2 1) (CustomLabel "rebound here") $
              setDiagnosticSubject "x" $
                mkDeclarationDiagnostic (OuterScopeShadowing "x")
      promoted = promoteDiagnostic warning
  assertEqual "promoted severity" SeverityError (diagnosticSeverity promoted)
  assertEqual "promoted code" (diagnosticCode warning) (diagnosticCode promoted)
  assertEqual "promoted category" (diagnosticWarningCategory warning) (diagnosticWarningCategory promoted)
  assertEqual "promoted primary label" (diagnosticPrimaryLabel warning) (diagnosticPrimaryLabel promoted)
  assertEqual "promoted secondary labels" (diagnosticSecondaryLabels warning) (diagnosticSecondaryLabels promoted)
  assertEqual "promoted subject" (diagnosticSubject warning) (diagnosticSubject promoted)
  assertEqual "promoted summary" (diagnosticSummary warning) (diagnosticSummary promoted)
  assertEqual "promoted notes" (diagnosticNotes warning) (diagnosticNotes promoted)

testRenderNativeError :: IO ()
testRenderNativeError =
  assertEqual
    "native error line"
    "error: E1010 2:1: binding 'x' cannot reference marked callable 'emit!' (rebound here; previous binding 1:1; note: same-scope rebinding is rejected)"
    (renderDiagnostic detailedNativeError)

testRenderWarningAndPromotion :: IO ()
testRenderWarningAndPromotion = do
  let warning =
        appendDiagnosticNote "same-scope rebinding is rejected" $
          appendDiagnosticSecondaryLabel (pointSpan 1 1) (CustomLabel "previous binding") $
            setDiagnosticPrimaryLabel (pointSpan 2 1) (CustomLabel "rebound here") $
              mkDeclarationDiagnostic (OuterScopeShadowing "x")
  assertEqual
    "warning line"
    "warning: W0002 [shadowing-outer-scope] 2:1: outer-scope shadowing: 'x' shadows a visible binding from an outer scope (rebound here; previous binding 1:1; note: same-scope rebinding is rejected)"
    (renderDiagnostic warning)
  assertEqual
    "promoted warning line"
    "error: W0002 [shadowing-outer-scope] 2:1: outer-scope shadowing: 'x' shadows a visible binding from an outer scope (rebound here; previous binding 1:1; note: same-scope rebinding is rejected)"
    (renderDiagnostic (promoteDiagnostic warning))

testRenderDiagnosticWithSourceQualifiedSpans :: IO ()
testRenderDiagnosticWithSourceQualifiedSpans = do
  let rendered =
        renderDiagnostic $
          appendDiagnosticSecondaryLabel
            ((qualifySourceSpan "src/Lib/Bad.jz" (pointSpan 2 1)))
            (CustomLabel "related")
            ( setDiagnosticPrimaryLabel
                ((qualifySourceSpan "src/Lib/Bad.jz" (pointSpan 1 1)))
                (CustomLabel "primary")
                (mkErrorDiagnostic E2005 CompilationOrigin "binding 'x' declared as Int but inferred as Bool")
            )
  assertEqual
    "source-qualified line"
    "error: E2005 src/Lib/Bad.jz:1:1: binding 'x' declared as Int but inferred as Bool (primary; related src/Lib/Bad.jz:2:1)"
    rendered

detailedNativeError :: Diagnostic
detailedNativeError =
  appendDiagnosticNote "same-scope rebinding is rejected" $
    appendDiagnosticSecondaryLabel (pointSpan 1 1) (CustomLabel "previous binding") $
      setDiagnosticPrimaryLabel (pointSpan 2 1) (CustomLabel "rebound here") $
        setDiagnosticSubject "x" $
          mkDeclarationDiagnostic (MarkedCallableReference BindingRole "x" "emit!")

standaloneOwner :: SourceUnitOwner
standaloneOwner = StandaloneSourceUnit standaloneModulePath

testNominalTypeDiagnosticContext :: IO ()
testNominalTypeDiagnosticContext = do
  let owner = NamedSourceUnit (mkModulePath ("Lib" :| ["Types"]))
      typeName = resolvedImportedName (mkModulePath ("Lib" :| ["Types"])) TypeNamespace "Box"
      nominalType = case linkNominalGroup Map.empty [(typeName, [], [])] of
        [nominal] -> SemanticNamedConstructor nominal
        _ -> error "expected one nominal diagnostic fixture"
      report state = diagnosticSummary (Check.mkInferenceTypeError state (PatternTypeMismatch nominalType SemanticBool))
  assertEqual
    "defining source uses the local type spelling"
    "case pattern of type Box does not match scrutinee type Bool"
    (report owner)
  assertEqual
    "another source uses the canonical module spelling"
    "case pattern of type Lib::Types::Box does not match scrutinee type Bool"
    (report standaloneOwner)

-- Allocating unrelated variables before this binding must not change its error.
testStableTypeVariableNames :: IO ()
testStableTypeVariableNames = do
  let report offset =
        signatureReport
          standaloneOwner
          "f"
          (pointSpan 1 1)
          (SemanticFunction (SemanticVariable offset) (SemanticVariable offset))
          (pointSpan 2 1)
          (SemanticFunction (SemanticVariable (offset + 1)) SemanticBool)
  assertEqual "allocation-independent report" (diagnosticSummary (report 7)) (diagnosticSummary (report 107))
  assertEqual
    "shared names distinguish repeated and distinct variables"
    "binding 'f' declared as t0 -> t0 but inferred as t1 -> Bool"
    (diagnosticSummary (report 7))

testRepeatedPairs :: IO ()
testRepeatedPairs = do
  let pair t = SemanticTuple [t, t]
      repeated v = iterate pair (SemanticVariable v) !! 12
      report =
        Check.mkInferenceTypeError standaloneOwner $
          IfBranchTypeMismatch (repeated 7) (SemanticTuple [repeated 7, repeated 8])
  assertEqual
    "only equal fields collapse, even inside a larger type"
    "if branches must have matching types, found <12 nested pairs of t0> and (<12 nested pairs of t0>, <12 nested pairs of t1>)"
    (diagnosticSummary report)
  let separate = SemanticTuple [repeated 7, iterate pair (SemanticVariable 7) !! 12]
      mixed = SemanticTuple [repeated 7, pair (repeated 7)]
  assertEqual
    "separately built equal fields collapse, but unequal depths stay distinct"
    "if branches must have matching types, found <13 nested pairs of t0> and (<12 nested pairs of t0>, <13 nested pairs of t0>)"
    (diagnosticSummary (Check.mkInferenceTypeError standaloneOwner (IfBranchTypeMismatch separate mixed)))

testHiddenTypeVariableNames :: IO ()
testHiddenTypeVariableNames = mapM_ check [7, 1000000007]
  where
    check offset = do
      let variable n = SemanticVariable (offset + n)
          report = diagnosticSummary . mkTypeErrorDiagnostic
      assertEqual
        "suppressed mismatches reserve names before later visible details"
        "if condition must have type Bool, found t0; would require infinite type t2 = t3 -> t0"
        ( report $
            UnificationError
              ( Just $
                  UnificationError
                    (Just (IfConditionTypeMismatch (variable 0)))
                    (IncompatibleTypes (variable 1) (variable 2))
              )
              (InfiniteType (variable 2) (SemanticFunction (variable 3) (variable 0)))
        )
      assertEqual
        "masked targets reserve shared names for later visible details"
        "missing impl fact 'Equatable((_, _))'; would require infinite type t1 = t2 -> t0"
        ( report $
            UnificationError
              (Just (MissingExplicitConstraintImpl "Equatable" (SemanticTuple [variable 0, variable 1])))
              (InfiniteType (variable 1) (SemanticFunction (variable 2) (variable 0)))
        )

testTypedErrorCause :: IO ()
testTypedErrorCause = do
  let cause = SignatureTypeMismatch "f" (SemanticVariable 7) SemanticBool
      report =
        contextualizeParseError StandaloneParse $
          signatureReport
            standaloneOwner
            "f"
            (pointSpan 1 1)
            (SemanticVariable 7)
            (pointSpan 2 1)
            SemanticBool
  assertEqual "typed cause survives a reporting wrapper" (Just cause) (diagnosticTypeError report)
  assertEqual "prefix preserves stable rendering" "parse error: binding 'f' declared as t0 but inferred as Bool" (diagnosticSummary report)

testCheckingContext :: IO ()
testCheckingContext = do
  let specific = setDiagnosticPrimaryLabel (pointSpan 4 9) (CustomLabel "argument") $ mkErrorDiagnostic E2006 CompilationOrigin "wrong argument"
      unlocated = mkErrorDiagnostic E2005 CompilationOrigin "mismatch"
      report diagnostic = case Check.runCheck (error "unused diagnostic context") initialCheckState $
        withDiagnosticContext (CheckingBinding "f") (pointSpan 3 1) (typeError diagnostic) of
        Left failure -> pure failure
        Right _ -> fail "expected failure"
  located <- report specific
  enclosing <- report unlocated
  assertEqual
    "the failure receives the binding context"
    [[CheckingBinding "f"], [CheckingBinding "f"]]
    (map diagnosticContexts [located, enclosing])
  assertEqual
    "specific locations survive and unlocated errors receive the enclosing span"
    [Just (pointSpan 4 9), Just (pointSpan 3 1)]
    (map diagnosticPrimarySpan [located, enclosing])

testContextRendering :: IO ()
testContextRendering = do
  let report =
        appendDiagnosticContexts [CheckingBinding "f"] $
          appendDiagnosticContexts [CheckingMethod "Equatable::equals"] $
            appendDiagnosticContexts [CheckingMethod "Equatable::equals"] $
              appendDiagnosticContexts [SatisfyingConstraint "Equatable"] $
                mkErrorDiagnostic E2005 CompilationOrigin "mismatch"
  assertEqual
    "inner context precedes its owner without duplicate hints"
    "error: E2005: mismatch (while satisfying constraint 'Equatable'; while checking method 'Equatable::equals'; while checking binding 'f')"
    (renderDiagnostic report)

-- Exercise report constructors, so adding normalization to a renderer without
-- retaining the semantic cause cannot satisfy this contract.
testSemanticErrorReports :: IO ()
testSemanticErrorReports = do
  mapM_ check cases
  assertEqual
    "pattern and scrutinee share report names in presentation order"
    "case pattern of type (t0, t1, t0) does not match scrutinee type t1"
    (diagnosticSummary (Check.mkInferenceTypeError standaloneOwner (PatternTypeMismatch (pair 7) (variable 8))))
  assertEqual
    "constraint report preserves code, source, and class wording"
    "error: E2009 src/Lib/Check.jz:3:4: signature for 'f' does not declare required constraint 'Equatable((t0, t1, t0))'"
    ( renderDiagnostic
        (Check.mkUndeclaredSignatureConstraintError standaloneOwner "f" "Equatable" (pair 7) spanValue)
    )
  where
    check (label, report) = do
      let earlier = report 7
          later = report 107
      assertEqual (label <> " retains semantic cause") True (isJust (diagnosticTypeError earlier))
      assertEqual (label <> " ignores allocation offsets") (renderDiagnostic earlier) (renderDiagnostic later)
    variable = SemanticVariable
    equalityCapability = CapabilityId (resolvedLocalName CapabilityNamespace (mkIdentifier "Equatable"))
    pair offset = SemanticTuple [variable offset, variable (offset + 1), variable offset]
    name = resolvedLocalName ValueNamespace (mkIdentifier "item")
    spanValue = (qualifySourceSpan "src/Lib/Check.jz" (rangeSpan 3 4 3 12))
    cases =
      [ ( "undeclared class constraint",
          \n ->
            Check.mkUndeclaredSignatureConstraintError
              standaloneOwner
              "f"
              "Equatable"
              (pair n)
              spanValue
        ),
        ( "ambiguous explicit constraint",
          \n ->
            Check.mkAmbiguousConstraintError
              standaloneOwner
              equalityCapability
              (pair n)
        ),
        ("pattern mismatch", \n -> Check.mkInferenceTypeError standaloneOwner (PatternTypeMismatch (pair n) (variable (n + 1)))),
        ("list pattern mismatch", \n -> Check.mkInferenceTypeError standaloneOwner (ListPatternTypeMismatch (pair n))),
        ("tuple pattern mismatch", \n -> Check.mkInferenceTypeError standaloneOwner (TuplePatternTypeMismatch (pair n))),
        ("case arms", \n -> Check.mkInferenceTypeError standaloneOwner (PatternBranchTypeMismatch (pair n) (variable (n + 1)))),
        ("if condition", \n -> Check.mkInferenceTypeError standaloneOwner (IfConditionTypeMismatch (pair n))),
        ("case guard", \n -> Check.mkInferenceTypeError standaloneOwner (CaseGuardTypeMismatch (pair n))),
        ( "or-pattern binder",
          \n ->
            Check.mkInferenceTypeError
              standaloneOwner
              (OrPatternBinderTypeMismatch (renderName name) (pair n) (variable (n + 1)))
        )
      ]

testDiagnosticRanges :: IO ()
testDiagnosticRanges = do
  let report =
        qualifyDiagnosticSpans "Main.jz" $
          appendDiagnosticContexts [CheckingBinding "f"] $
            signatureReport
              standaloneOwner
              "f"
              (rangeSpan 1 1 1 8)
              (SemanticNumeric NumericInt64)
              (rangeSpan 2 1 3 6)
              SemanticBool
  assertEqual
    "primary range survives qualification and context"
    (Just ((qualifySourceSpan "Main.jz" (rangeSpan 2 1 3 6))))
    (diagnosticPrimarySpan report)
  assertEqual
    "related range survives qualification and context"
    [(qualifySourceSpan "Main.jz" (rangeSpan 1 1 1 8))]
    (map labelSpan (diagnosticSecondaryLabels report))
  assertEqual
    "type payload survives qualification"
    (Just (SignatureTypeMismatch "f" (SemanticNumeric NumericInt64) SemanticBool))
    (diagnosticTypeError report)

signatureReport ::
  SourceUnitOwner -> Text -> SourceSpan -> ExpressionType -> SourceSpan -> ExpressionType -> Diagnostic
signatureReport owner name declaration expected binding actual =
  appendDiagnosticSecondaryLabel declaration DeclaredSignature $
    setDiagnosticPrimarySpan binding $
      Check.mkInferenceTypeError owner (SignatureTypeMismatch name expected actual)
