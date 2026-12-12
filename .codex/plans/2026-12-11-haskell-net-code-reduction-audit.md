# Jazz Haskell simplification audit

11 December 2026 · Reviewed `0c93ed2d960b2a1c63249824f14b29d4a42d4a5a` · Audit only

This report describes the compiler at the reviewed commit. Source links point to that
revision. Later commits on this branch address findings below.

**The best first cut is 631 lines.** Four suite-local test builders remove 568 lines from
three suites. Replacing one-use diagnostic functions with existing typed causes removes
another 63 lines and lets four modules drop a dependency on the inference effect stack.
These changes can land independently.

I tried the replacements in a separate copy of the checkout. The combined prototype
changes 30 existing Haskell files, adds 2,244 lines and removes 3,505. All estimates
below are net of definitions, exports, imports, affected callers, test adaptations and
formatting. No added packages, generated code, copied fixtures, build changes or
suppressed warnings are needed. This document is separate from the code totals.

| Haskell in scope                            |     Before |  Prototype | Lines saved | Bytes saved |
| ------------------------------------------- | ---------: | ---------: | ----------: | ----------: |
| Compiler, runtime and CLI                   |     19,057 |     18,808 |         249 |       7,861 |
| Compiler and CLI tests, shared test support |     32,849 |     31,837 |       1,012 |      63,525 |
| **Total**                                   | **51,906** | **50,645** |   **1,261** |  **71,386** |

The reductions are 2.43% by physical lines and 3.34% by bytes. Excluding blank lines and
lines beginning with `--` after indentation, the net reduction is 1,122 lines. That last
measure still includes pragmas, imports and embedded Jazz programs. The figures describe one possible
implementation. Use the savings to prioritize review.

## Ranked changes

| Order | Scope                                                                                                            | Net lines saved | Recommendation                    |
| ----: | ---------------------------------------------------------------------------------------------------------------- | --------------: | --------------------------------- |
|     1 | [Pattern and lambda tests](#1-put-each-simple-test-name-beside-its-source-and-expectation)                       |             568 | Start here                        |
|     2 | [Located type diagnostics](#2-put-location-handling-in-diagnostics-and-cause-selection-at-the-failing-operation) |              63 | First production change           |
|     3 | [Module resolution fixtures](#3-reuse-the-resolution-suites-own-fixture-helpers)                                 |             116 | Reuse existing loaders            |
|     4 | [Module execution fixtures](#4-share-only-the-successful-no-prelude-module-run)                                  |             236 | Group by subject, limit churn     |
|     5 | [CLI test inputs](#5-fix-the-empty-environment-in-one-cli-fixture)                                               |              63 | Keep read-order probes explicit   |
|     6 | [Single-diagnostic assertions](#6-assert-exactly-one-diagnostic-once)                                            |              29 | One cardinality check             |
|     7 | [CLI execution mode](#7-consume-the-validated-cli-mode-directly)                                                 |              35 | Match the validated mode          |
|     8 | [Type error rendering](#8-let-identical-type-error-phrases-have-one-spelling)                                    |              26 | Reuse identical wording           |
|     9 | [Runtime observation](#9-keep-observation-updates-with-the-operation-that-owns-them)                             |              24 | Keep the guards and event order   |
|    10 | [Phase types and block instances](#10-share-one-phase-switch-and-derive-block-equality-and-display)              |              16 | Narrow change only                |
|    11 | [Warning codes and directives](#11-encode-warning-constants-directly-and-reuse-the-reset-value)                  |              10 | Local cleanup                     |
|    12 | [Lowering and linking](#12-give-lowering-sole-ownership-of-which-work-is-emitted)                                |              34 | Separate change with graph checks |
|    13 | [Name reservation and lookup](#13-use-existing-traversal-combinators-for-ordered-lookup-and-reservation)         |              11 | Small allocation tradeoff         |
|    14 | [Dictionary application](#14-preserve-nonempty-dictionary-arguments-through-method-dispatch)                     |              10 | Optional, higher review cost      |
|    15 | [Module diagnostic rendering](#15-skip-the-module-message-rewrite-on-its-own)                                    |              20 | Skip as a standalone change       |

Ranking weighs clarity, size, change surface and semantics. The first eleven save
**1,186 lines**, including **174 in production**. The last four are options to evaluate
separately. None of these is a demonstrated language bug.

## Removing repeated test machinery

### 1. Put each simple test name beside its source and expectation

[AdtPatternTypeSpec.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/test/Jazz/Compiler/Semantics/AdtPatternTypeSpec.hs#L35)
registers a long function name, repeats it in a signature and definition, then calls
the same compiler and assertion pair. The fixture at [line 225](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/test/Jazz/Compiler/Semantics/AdtPatternTypeSpec.hs#L225)
is typical. The same structure occurs in [AdtPatternRuntimeSpec.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/test/Jazz/Compiler/Semantics/AdtPatternRuntimeSpec.hs#L64)
and [LambdaSemanticsSpec.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/test/Jazz/Compiler/Semantics/LambdaSemanticsSpec.hs#L294).

| Suite                 |            Cases converted | Before → after | Savings |
| --------------------- | -------------------------: | -------------: | ------: |
| ADT pattern typing    | 16 successful, 34 rejected |      903 → 502 |     401 |
| ADT pattern execution |              27 successful |      267 → 220 |      47 |
| Lambda execution      |              23 successful |      650 → 530 |     120 |

Make a suite-local function return the existing `NamedTest` pair. For example, the
typing suite can put this entry directly in its list.

```haskell
rejects
  "source pipeline rejects over-applied nullary constructors"
  "data Maybe = Nothing. x = Nothing 1."
  "E2006" "cannot apply function of type Maybe"
```

`rejects label source code fragment` compiles once with the existing default options,
then uses both `assertSingleDiagnosticCode` and `assertSingleDiagnosticContains`.
Use the case name in failures instead of maintaining a third description. The two
execution suites have different checks. Keep the lambda suite's empty-warning
assertion. Keep custom Prelude settings, multiple runs, structure and source-location
assertions in their existing functions. No shared expectation language is needed.

### 3. Reuse the resolution suite's own fixture helpers

[ModuleResolutionSpec.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/test/Jazz/Compiler/Modules/ModuleResolutionSpec.hs#L106)
already has `buildTestModules`, and [testResolverConfig](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/test/Jazz/Compiler/Modules/ModuleResolutionSpec.hs#L2041)
sets the same root and extension as 36 local records. Sixteen copies of the map-backed
source lookup have the same missing-file behavior. Replace them with calls to the existing
functions. Two small specializations pin the common `["App", "Main"]` entry for ordinary
builds and load assertions. The suite goes from 2,343 to 2,227 lines.

Keep custom roots, injected failures and recorded source reads. In particular,
[assertLoadedModules](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/test/Jazz/Compiler/Modules/ModuleResolutionSpec.hs#L133)
independently checks expected paths and exactly-once reads. Retain the expected
module set supplied by each case. Deriving it from the input map would hide missing
dependencies.

### 4. Share only the successful no-Prelude module run

See [VisibilityTests.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/test/Jazz/Compiler/Modules/Loader/VisibilityTests.hs#L115),
[CapabilitiesTests.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/test/Jazz/Compiler/Modules/Loader/CapabilitiesTests.hs#L326)
and [Shared.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/test/Jazz/Compiler/Modules/Loader/Shared.hs#L65). The same five
operations surround 54 literal file sets. A six-line addition to the already shared
loader test module takes care of them.

```haskell
runsWithoutPrelude :: Text -> Text -> [(FilePath, Text)] -> NamedTest
runsWithoutPrelude label expected files = (label, check)
  where
    check = runModuleSources noPreludeOptions (Map.fromList files) >>= assertModuleOutput (Just expected)
```

This retains the real driver, expected output, error checks, explicit filenames and
literal modules. A flat conversion saved 318 lines but placed hundreds of lines of
source in single registrations. The measured version spends 82 lines on named groups
for class exports, inferred constraints, aliases and other distinct subjects. Net
savings are 126 in capabilities, 86 in visibility, 24 in basics and 6 in operators,
less 6 in shared support. Keep custom Prelude, warning, rejection and observation
cases separate. Review by suite because moving literals creates a large diff.

### 5. Fix the empty environment in one CLI fixture

[CLISpec.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/test/Jazz/CLI/CLISpec.hs#L980) repeats two local lookups returning
`Nothing` and `SourceMissing`. Partially apply `runCliWith` to those effects in
`runWithStdin args`, leaving the stdin action injectable. Three [invalid-input cases](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/test/Jazz/CLI/CLISpec.hs#L1680)
can also share an assertion for exit 2, the expected diagnostic fragment, empty stdout
and no stdin read. Keep a fresh read sentinel per invocation. Preserve real config,
file, host and environment lookups wherever a case varies them. 2,018 → 1,955 lines.

### 6. Assert exactly one diagnostic once

[TestHarness.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/test/Jazz/TestHarness.hs#L137) copies the same list match,
count and failure rendering across five assertions. A private
`withSingleDiagnostic label diagnostics check` can run the supplied assertion in
the singleton case. Keep the existing functions at call sites. Only the payload
checks differ, including the intentional start-only comparison for old range
fixtures. 220 → 191 lines, with no change to public test helper names.

## Compiler changes

### 2. Put location handling in Diagnostics and cause selection at the failing operation

[Computation.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/TypeInference/Computation.hs#L249) exposes
functions for individual header, signature, method and constraint failures. Four
consumers import this checking module only for those functions. The checker already
has typed causes and a constructor that fills in the subject, code and help.

```haskell
typeErrorAt :: SourceSpan -> TypeErrorCause DiagnosticType -> Diagnostic
typeErrorAt at = setDiagnosticPrimarySpan at . mkTypeErrorDiagnostic
```

Put this function beside [mkTypeErrorDiagnostic](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Diagnostics.hs#L239).
Use it in [class headers](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/TypeInference/ClassDeclarations.hs#L94),
[implementation headers](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/TypeInference/DeclarationHeaders.hs#L133),
[declaration coherence](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/TypeInference/Capabilities/Declarations.hs#L127)
and [type elaboration](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/TypeInference/TypeElaboration.hs#L144).
In the last module, a private `signatureError context label` extracts the same owner and
span for both signature failures. [Missing explicit evidence](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/TypeInference/Capabilities.hs#L265)
can use the capability name already computed in that function.

The footprint is 67 lines removed across six inference files, 4 added to Diagnostics.
Leave the solver-aware `diagnosticType state target` projection at the failing lookup.
Preserve owner qualification, the special wording for unknown constructor payloads,
the selected primary span, and the higher-level handling of unification context.
Keep the more substantial builders exercised by [structured diagnostics](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/test/Jazz/Compiler/Diagnostics/StructuredErrorDiagnosticsSpec.hs#L307).
This reduces the number of places to touch when adding a diagnostic.

### 7. Consume the validated CLI mode directly

[Main.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/CLI/Main.hs#L420) describes the same four remaining arguments
and result for four injected CLI runners. A private `CliRunner` alias can name that
shared tail while leaving the host and profile writer explicit. At [dispatch](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/CLI/Main.hs#L492),
match `CliCompile` or `CliRun format path` and pass the latter two values through to
rendering. [Three projections](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/CLI/Main.hs#L736) disappear. The runtime
request can match the validated options directly. Keep parsing and validation separate.

Two adjacent cleanups contribute to the same 35 lines. Use `first cliArgumentDiagnostic`
on implementation selection. For positional arguments, reject unknown dash-prefixed
flags when the argument differs from `"-"`, then share the multiple-source check and
assignment with ordinary paths. Keep help priority, duplicate stdin rejection, lazy
source loading, profile write errors and host stderr handling in the CLI suite.

### 8. Let identical type-error phrases have one spelling

[Diagnostics/Cause.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Diagnostics/Cause.hs#L127) repeats the
declared-versus-inferred template for methods and bindings, the matching-types template
for lists, branches and arms, and the quoted formatted constraint in three places.
Three local functions over the existing `render` callback save 26 lines. Keep the
recursive-use and projected-mismatch messages distinct. Pass the existing renderer to
every type position so variable names are still allocated across the whole cause.
Do not change the cause constructors or turn the expected strings in tests into
calls to the new formatters.

### 9. Keep observation updates with the operation that owns them

[Machine.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Runtime/Engine/Machine.hs#L714) has one caller of
both host-operation helpers. Place the statistics increment and profile open immediately
before the existing `liftIO`, and the close immediately after. That removes 14 lines
and makes the order apparent. An exception still leaves cleanup to the enclosing
machine. No change to masking, checkpoints or the host itself is required.

In [Observation.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Runtime/Observation.hs#L213) use the existing
`updateRuntimeStatistics` inside the enabled transition branch and place the single-use
construction and deferred-cache case splits inside their respective updates. That
removes another 10 lines. Keep transition counting in profile-only mode and the separate
guard for statistics. Do not replace strict counters with a map or inspect values
for disabled observations.

### 10. Share one phase switch and derive Block equality and display

[AST.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/AST.hs#L109) defines seven closed families with
the same two equations. Keep the domain names and select each pair with a private
family using extensions already enabled in this module.

```haskell
type family At (phase :: FrontendPhase) parsed resolved where
  At 'Parsed parsed resolved = parsed
  At 'Resolved parsed resolved = resolved

type ConstructorAt phase = At phase SurfaceName Declaration
type BinderAt phase = At phase Identifier ResolvedBinder
```

Replace the handwritten [Block instances](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/AST.hs#L286)
for `Eq` and `Show` with standalone stock deriving. Keep the manual deep evaluation,
roles and concrete phase distinctions. The combined saving is 16 lines. There is
a tradeoff in type errors, where GHC may print the expanded family.

**Rejected larger version.** I also tried deriving `Eq`, `Show` and `NFData` directly
on the seven syntax declarations. GHC 9.14.1 reported GHC-39999 on the unresolved
phase-family constraints, including a separate attempt on `MatchRow`. Keep the
[explicit instance contexts](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/AST.hs#L358). Generating them
with Template Haskell would add another source of complexity.

### 11. Encode warning constants directly and reuse the reset value

[Catalog.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Diagnostics/Catalog.hs#L119) converts two fixed
codes to numbers, pads them and adds their only prefix. Map the two constructors
directly to `"W0002"` and `"W0003"`. Keep the mapping exhaustive and independent of
constructor order. In [Warnings.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Diagnostics/Warnings.hs#L151),
reuse `defaultWarningSettings` for `DisableAllCategories` and use `Text.stripPrefix`
where the parser currently checks a prefix then drops its length. Keep the different
CLI, environment and file grammars and the order of precedence. Each file saves five lines.

## Changes to evaluate separately

### 12. Give lowering sole ownership of which work is emitted

The most useful architectural opportunity spans [Modules/Compiler.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Modules/Compiler.hs#L143)
and [Lowering.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Lowering.hs#L102). The current paths have
four different combinations.

| Input            | Prelude                     | Dependencies           | Entry                  |
| ---------------- | --------------------------- | ---------------------- | ---------------------- |
| Standalone run   | Full scope if present       | None                   | Full scope             |
| Module graph run | Definitions only if present | Definitions only       | Full scope             |
| Standalone check | Checked interface only      | None                   | Checked interface only |
| Graph check      | Checked interface only      | Checked interface only | Checked interface only |

For example, consider a custom Prelude ending in an action, a library module with
a terminal expression and a main module calling an exported function. In graph mode
[prepareScope](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Lowering.hs#L322) already emits empty actions,
no result and an empty work-reference set for the two non-entry units. The linker
[selects the active Prelude again](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Modules/Compiler.hs#L375)
and reconstructs the same reference choice. In standalone mode it must execute
the Prelude's terminal as an action before entry actions.

The prototype makes three coordinated changes.

1. Cache only `Maybe ModuleInterface` per module path so a failed dependency still
   blocks its importers. Append each successful emission, including a Prelude,
   to the existing reverse order list. Drop the separate `ModuleArtifact` and
   `builtPrelude` fields. An empty emitted list at successful execution is an
   invariant violation.
2. Combine the two required-reference sets where the lowered scope is built.
   Both [nested blocks](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Lowering.hs#L204) and final linking
   consume their union. Keep bound references separate for subtraction.
3. Take the last emitted scope as the entry. Run the earlier scopes' emitted work in
   forward order, converting earlier terminals to actions. Only the entry's terminal
   becomes the result. Leave coherence and diagnostics on the original owner.

This removes 29 lines in the driver and 5 in lowering. The cost is a stronger
dependency on postorder emission. The existing code states entry identity explicitly.
Keep the empty-list guard, dependency deduplication, original declaration order and
early failure. Force the emitted code and links within the compilation stage, without
forcing borrowed interfaces. Check standalone Prelude effects, graph suppression of
dependency work, shared diamonds and missing-link failures. Inspect the profiling
marker boundary before adopting this change. No graph traversal or inference pass
can be deleted on this evidence.

### 13. Use existing traversal combinators for ordered lookup and reservation

[NameScope.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Modules/Resolver/NameScope.hs#L375) constructs
lists of successful lookups only to take the first. `asum` over the ordered
`Maybe` lookups expresses the existing left bias. Keep separate local, import,
ambient, builtin and hidden-name branches. A single search over namespace and origin
could give an ambient value priority over an imported constructor.

The [member reservation loop](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Modules/Resolver/NameScope.hs#L549)
also duplicates the order-preserving operation of `mapAccumM`. Its step can allocate
the node and return `register`'s pair of updated declarations and member directly.
This keeps left-to-right identifiers and first-error selection. The combined saving
is 11 lines. The large-constructor probe is a reason to benchmark the reservation
change separately if this path matters.

### 14. Preserve nonempty dictionary arguments through method dispatch

[applyDictionaryArguments](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Runtime/Dictionaries.hs#L75)
and [applyDictionaries](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Runtime/Dictionaries.hs#L91) both
handle values, deferred cells and annotated entries. The outer path receives
nonempty references, converts to a list and later needs an [empty receiver failure](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Runtime/Dictionaries.hs#L155).
The inner path is also used when invoking a selected method.

One alternative passes an `ExceptT Diagnostic IO (NonEmpty RuntimeDictionary)`
action into one dispatcher. Return values and cells immediately, recurse through
annotations and execute that action once on the remaining branch. For a selected
method, use its head as the receiver, append prerequisites after local requirements
and recurse with `pure` of the ready arguments. A small private lookup helper handles
absent parameters, superclass slots and method slots with the same diagnostic.

This saves 10 lines and rules out an empty method receiver. It also makes demand
less obvious in the type of a hot helper. Eager traversal would break [the missing-evidence controls](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/test/Jazz/Compiler/Semantics/Runtime/CapabilitiesTests.hs#L254).
Keep slot order, memo ownership, cross-allocator rejection and shared cells intact.
I would only take this alongside work on dictionary application.

### 15. Skip the module-message rewrite on its own

[Diagnostics/Modules.hs](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Diagnostics/Modules.hs#L81)
has repeated quoted names, missing-export wording and collision messages. Extracting
four local formatting helpers removes 20 lines after Ormolu but **adds 53 bytes**
and spreads each message across multiple fragments. The repeated wording is easier
to verify in place. I included this experiment in the measured prototype for an
honest total and would leave it out of an implementation.

## Boundaries worth retaining

- The [lowered scope projections](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Lowering.hs#L50) and
  [diagnostic projections](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/Diagnostics.hs#L204) protect
  private construction. Replacing them with exported record field selectors can
  reopen record updates. Reducing the number of facts is safer.
- Keep separate [solver substitution](https://github.com/Un3qual/jazz/blob/0c93ed2d960b2a1c63249824f14b29d4a42d4a5a/src/Jazz/Compiler/TypeInference/TypeOps.hs#L21)
  and head-only substitution. They differ in how much of the type tree they demand.
  Keep constructor-specific instantiation for pattern fields. Rebuilding a function
  type just to split it again moves work into both callers.
- Keep repeated source literals visible in module fixtures where exact spelling matters.
  Import order, whitespace, locations and the difference between an explicit and a
  bundled Prelude can all be under test. Leave those inputs readable at the use site.
- No savings are attributed to moving extensions into Cabal defaults, dropping
  explicit public exports, compressing layout, generating code or removing test cases.

## Verification and limits

I inventoried the 108 modules under `src/`, the one file under `app/`, and the
Haskell test tree. The test denominator includes `test/Jazz/Compiler/`,
`test/Jazz/CLI/` and the shared `test/Jazz/*.hs` files. I scanned repeated exact
and structurally similar blocks, traced their callers, and tried replacements in
a temporary source copy. Inspection depth varied by module. The website,
Jazz-authored standard library, repository tooling, benchmark code and corpus
support are outside the code review and savings counts. Some ran as compiler clients.

- The final combined copy built the CLI and benchmark with GHC 9.14.1, Cabal,
  development warnings as errors and `-O1`. All 45 selected suites passed. I
  excluded `repository-audit-spec`. The first scratch run omitted two profiling
  preset files. Restoring the originals fixed the fixture failure.
- I ran the six reorganized suites separately on the original and prototype.
  All **503** named passes matched in order. Counts were 64 for pattern typing,
  31 for pattern execution, 49 for lambdas, 193 for loading, 81 for resolution
  and 85 for the CLI. The 319 triple-quoted literals in edited tests matched
  as multisets per file after indentation normalization. I also compared loader
  path strings and simple source literals in the three semantic suites.
  These checks complement review of the assertions. Names alone cannot prove
  test equivalence.
- Ormolu checked all 30 candidate files. HLint reported no hints on production
  with both rule files or on the changed tests with the general rules.
  Production-only and combined Weeder runs passed without allowlist changes.
  The scratch diff passed `git apply --check` against the reviewed revision.
- I did not run release, distribution or instrumented eventlog workflows.
  All figures refer to the combined prototype. I have not benchmarked every
  candidate independently or run the recommended subset as a separate build.

### Performance check

I linked the same small driver to the baseline and prototype libraries. For each
case I alternated the order across eight pairs of fresh processes with `+RTS -T`.
The harness forced the source before timing, performed a GC, called `runSource`
or `runModuleGraph`, then forced the rendered output, diagnostics and any
observation report. CPU is process time for that operation. Allocation comes from
RTS counters around the operation and peak RSS covers the process. Each number is a
change in medians, relative to the baseline. Every paired output matched exactly.

| Input                                             |      Allocated |    CPU |      Peak RSS |
| ------------------------------------------------- | -------------: | -----: | ------------: |
| Bundled Prelude, identity applied to 1            |        +0.003% | +2.19% |        +0.15% |
| Main importing 256 small libraries                |         −0.15% | −3.36% |        −5.11% |
| One type with 2,048 nullary constructors          |         +0.29% | +2.63% |        +0.28% |
| 30,000 recursive calls using a constrained helper | <0.001% change | −2.15% | <0.01% change |
| Same recursion with runtime statistics            | <0.001% change | −2.73% | <0.01% change |
| Type error inside 1,024 nested bindings           |         +0.03% | −3.64% | <0.01% change |

The constructor case allocated 114,496 more bytes. The graph case allocated
74,112 fewer. These changes concern the whole stack of edits. The short CPU
samples and page-level memory changes are insufficient for a speed or memory
claim. Judge these changes on maintenance value and remeasure the relevant
workload when splitting them up.
