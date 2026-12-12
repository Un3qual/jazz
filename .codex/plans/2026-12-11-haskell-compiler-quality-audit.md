# Jazz Haskell compiler quality audit

11 December 2026 · Whole-tree review of `40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1`

This report describes the compiler at the reviewed commit. Source links point to that
revision. Later commits on this branch address findings below.

**With `-Werror=unused-binding`, the module loader can reject a program that
calls a custom Prelude function it classifies as unused.** Narrow floating-point
conversions can also land one representable value away from direct rounding.
Review these two behaviors first. The largest measured simplifications concern
superclass paths and diagnostic contexts. Both can use data structures the
compiler already has.

| Rank | Finding                                                                                                                   | Evidence                               | Recommended scope                             |
| ---- | ------------------------------------------------------------------------------------------------------------------------- | -------------------------------------- | --------------------------------------------- |
| 1    | [Custom Prelude uses arrive too late](#1-a-used-custom-prelude-binding-fails-the-graph-build-under-werror)                | Reproduced via CLI and driver          | Warning policy across modules                 |
| 2    | [An intermediate Double changes narrow results](#2-two-stage-rounding-loses-source-information)                           | Three reproducible numeric differences | Decide rounding rule for two conversion paths |
| 3    | [Superclass paths copy their tails](#3-superclass-route-lists-duplicate-every-local-suffix)                               | Cubic list storage on a chain          | Reuse checked parent routes                   |
| 4    | [Type errors rebuild context prefixes](#4-every-enclosing-type-error-deduplicates-the-entire-context-again)               | Optimized allocation probe             | Batch labels at the check boundary            |
| 5    | [Signature checking publishes unreferenced proofs](#5-closed-signature-checks-store-proofs-that-lowering-never-reads)     | Checked output inspected               | Separate validation from evidence publication |
| 6    | [Disabled warnings still consume their inputs](#6-opt-in-warnings-still-force-a-graph-and-a-list-when-switched-off)       | Demand probes                          | Skip unused work at two consumers             |
| 7    | [Record updates bypass private construction](#7-exported-record-fields-defeat-two-stated-construction-guarantees)         | Compiling counterexample               | Tighten two internal APIs                     |
| 8    | [Coverage consumes arms past the first failure](#8-pattern-coverage-scans-past-a-known-first-failure)                     | Demand probe and diagnostic controls   | Stream failures in arm order                  |
| 9    | [Build mode duplicates the checking contract](#9-the-module-driver-passes-a-checking-callback-where-only-lowering-varies) | Caller trace                           | Vary only lowering                            |
| 10   | [Binding recipes admit impossible modes](#10-one-binding-mode-can-replace-two-identical-records-and-an-optional-list)     | Producer and consumer trace            | Express the three cases directly              |
| 11   | [Pattern resolution loses non-emptiness](#11-keep-row-patterns-nonempty-through-resolution)                               | Two call sites                         | Traverse the original shape                   |
| 12   | [Primary expressions receive a placeholder span](#12-apply-the-expression-builder-to-its-final-span-once)                 | Existing parser counterpart            | Use the measured span directly                |
| 13   | [The machine loop immediately unwraps its transformers](#13-make-the-runtime-loops-actual-io-contract-explicit)           | Single caller                          | Pass observation state explicitly             |
| 14   | [Two partial lookups bypass compiler invariants](#14-two-partial-intmap-lookups-bypass-the-standard-failure-path)         | Index provenance checked               | Use the existing invariant helper             |

Ranks reflect expected impact and confidence. Findings 1–2 involve observable behavior.
Findings 3–8 have direct measurements or isolated probes. Findings 9–14 are maintenance
opportunities. [Purity diagnostic priority](#a-diagnostic-policy-to-settle-separately) is a separate policy question.
[Scope and checks](#scope-and-verification) include limitations on the measurements.

## Where each decision belongs

Paths in this report start at `src/Jazz/Compiler/` unless they name another root.
Source links refer to the reviewed checkout. The examples are inputs to the Haskell compiler.

| Stage       | Producer and result                                                                                                                                                                                                                                                                                                                                                                                                                                         | What the next consumer needs                                                                                                     |
| ----------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | -------------------------------------------------------------------------------------------------------------------------------- |
| Invocation  | [`app/Main.hs:6`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/app/Main.hs#L6) → [`src/Jazz/CLI/Main.hs:488-516`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/CLI/Main.hs#L488) → [`Driver.hs:156-214`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Driver.hs#L156)                                                         | File or graph, check or run, warnings, Prelude and host. A failed build cannot enter the interpreter.                            |
| Front end   | [`SourceUnit.hs:68-100`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/SourceUnit.hs#L68) and [`Parser/Expression.hs:26-99`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Parser/Expression.hs#L26)                                                                                                                                                    | A parsed unit with exact ranges, selectors and rows. Operator association still needs the visible fixities.                      |
| Resolution  | [`Modules/Resolver/Names.hs:70-110`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Modules/Resolver/Names.hs#L70) and [`LexicalScope.hs:90-128`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/LexicalScope.hs#L90)                                                                                                                                     | Stable names, lexical dependencies, source actions, late use facts and potential initialization cycles.                          |
| Checking    | [`Checking.hs:108-145`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Checking.hs#L108) and [`TypeInference/Computation.hs:103-135`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/Computation.hs#L103)                                                                                                                                   | Solver and evidence state are local. Checked expressions identify evidence by hole. Late validation uses the final substitution. |
| Publication | [`Modules/Interface.hs:72-108`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Modules/Interface.hs#L72) and [`Modules/Compiler.hs:274-329`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Modules/Compiler.hs#L274)                                                                                                                                     | Importers receive names and closed declarations. Only a successful unit can supply an interface.                                 |
| Execution   | [`Lowering.hs:126-194`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Lowering.hs#L126) → [`Runtime/ScopeCells.hs:30-82`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Runtime/ScopeCells.hs#L30) → [`Runtime/Engine.hs:27-77`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Runtime/Engine.hs#L27) | Addresses, captured cells, ordered code and dictionary recipes. The loop owns observation, failure and pending cell cleanup.     |

For `module Main { identity 1. }` with a custom Prelude, resolution selects the Prelude
binder, the application contributes a reachable use, inference instantiates its scheme,
and lowering can link the reference by identity. The interpreter returns `1`. The first
finding occurs because one driver makes the warning decision before the use can reach it.

## Observable behavior

### 1. A used custom Prelude binding fails the graph build under Werror

**High priority.** Put `identity = \(x) -> x.` in `custom.jz` and
`module Main { identity 1. }` in `Main.jz` in the same directory.

```sh
jazz --prelude custom.jz -Werror=unused-binding Main.jz
jazz --prelude custom.jz -Werror=unused-binding --entry-module Main
jazz --prelude custom.jz -Wunused-binding --entry-module Main --run
```

The first command exits 0. The second exits 1 with **W0003** on `custom.jz:1:1`.
The third reports the same warning and prints `1`. I reproduced the difference through
`compileSource` and `compileModuleGraph` as well. With only `1.` in the module, both
drivers reject the genuinely unused definition. With `Main` importing `Lib` and only
`Lib` using `identity` in its exported `answer`, the graph run still warns and prints `1`.

**Cause.** [`Modules/Compiler.hs:164-176`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Modules/Compiler.hs#L164) checks the Prelude with empty external uses
before visiting any module. [`Modules/Compiler.hs:186-198`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Modules/Compiler.hs#L186) resolves a standalone unit
first and supplies its reachable IDs. [`Modules/Resolved/Internal.hs:61-74`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Modules/Resolved/Internal.hs#L61) supplies
export roots for named modules only. The Prelude cannot infer downstream use from
its own exports. [`Checking.hs:121-128`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Checking.hs#L121) applies promotion and [`Modules/Compiler.hs:225-235`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Modules/Compiler.hs#L225)
can abort immediately. The actual eligibility rule in [`Validation/BindingWarnings.hs:27-45`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Validation/BindingWarnings.hs#L27)
already knows how to use late roots.

**Smaller contract.** Let the driver complete just the explicit Prelude's root-level
unused warnings once it has the downstream roots. Check the Prelude and publish its
interface on time. Keep only pending candidates and the pruned binding-use information
needed for their closure. As each resolved unit becomes available, collect reachable
Prelude-owned binder IDs using the same base and export policy as the file path.
Use the existing closure and warning policy once, before admitting execution. Avoid
retaining every resolved module or resolving the graph twice. A blanket exemption for
all custom Prelude bindings loses the control case above.

**Compatibility.** Reserve the Prelude's position in the ordered diagnostic stream.
Preserve hard Prelude errors, local unused warnings, shadowing and bundled hiding.
Define what happens on incomplete graphs before changing error precedence. An
unresolved dependency cannot prove a Prelude binding is unused. Extend
[`test/Jazz/Compiler/Semantics/BindingWarningsSpec.hs:187-209`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/test/Jazz/Compiler/Semantics/BindingWarningsSpec.hs#L187) with the paired driver
case, a dependency-only use and the dead control. Include a Prelude helper used
transitively by `identity` to catch a shallow set-membership fix.

### 2. Two-stage rounding loses source information

**High priority if target widths require direct nearest rounding.** Feed this to
`jazz --no-prelude --run -`.

```text
(1.0000000596046447753906251f32, 1.00048828125000001f16,
 __kernel_convertFloat32ToInt64 (__kernel_convertInt64ToFloat32 9007199791611905)).
```

| Input             |  Observed result | Nearest representable target, shown widened or as an integer |
| ----------------- | ---------------: | -----------------------------------------------------------: |
| First decimal     |              1.0 |                                           1.0000001192092896 |
| Second decimal    |              1.0 |                                                 1.0009765625 |
| Int64 via Float32 | 9007199254740992 |                                             9007200328482816 |

The decimals are `1 + 2^-24 + 10^-25` and `1 + 2^-11 + 10^-17`. Both are just above
a midpoint. Binary64 erases the positive remainder and ties-to-even selects the lower
neighbor. The integer is `2^53 + 2^29 + 1` where adjacent Float32 values are `2^30`
apart. GHC's direct `fromInteger n :: Float` gives the upper value. The intermediate
`Double` gives the lower one. Decreasing the input by one gives the exact tie and
increasing it by one restores the upper result in Jazz. The integer round trip rules
out a decimal rendering artifact.

**Cause.** [`Parser/Literal.hs:19-21`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Parser/Literal.hs#L19) supplies both a `Double` and a `Rational` to
[`Literal.hs:63-100`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Literal.hs#L63). The exact number protects range checking, while
[`Lowering.hs:297-300`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Lowering.hs#L297) rounds the approximation again. [`Runtime/Numeric.hs:94-106`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Runtime/Numeric.hs#L94)
takes a similar route from `Integer`. This demonstrates a numerical difference.
Whether it violates the intended conversion contract needs a language decision.

**Smaller contract.** For direct rounding, have literal construction derive the
range fact and target value from one exact input. Round to the target once, then
widen for storage. Use direct `fromRational` or `fromInteger` at Float32 and exact
significand rounding for Float16, including subnormals. Lowering can consume the
prepared value. Keep already-binary arithmetic and explicit Float64-to-narrow
conversions separate. Preserve lazy syntax, prompt release of exact provenance,
exact overflow, signed zero and existing diagnostics. Measure literal-heavy inputs
before adopting a more expensive common conversion.

**Checks.** Update the direct constructor fixtures in
[`test/Jazz/Compiler/Semantics/PrimitiveSemantics/NumericConversions.hs:680-724`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/test/Jazz/Compiler/Semantics/PrimitiveSemantics/NumericConversions.hs#L680) and
[`test/Jazz/Compiler/Semantics/Runtime/RenderingTests.hs:182-188`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/test/Jazz/Compiler/Semantics/Runtime/RenderingTests.hs#L182). A small midpoint
table spanning both sides and the tie would catch both paths. Keep the existing
E2006 and E3024 overflows, including a value that rounds down to the largest finite
target while its exact source exceeds the limit.

## Measured complexity

### 3. Superclass route lists duplicate every local suffix

**High impact on deep hierarchies.** [`TypeInference/ClassDeclarations.hs:122-142`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/ClassDeclarations.hs#L122)
starts a fresh depth-first traversal per local class. Extending `path <> [slot]`
copies the prefix. The old prefix is itself a stored result. Imported classes
already supply routes, but two local children do not reuse a parent's paths.

For a chain of `n` classes, including self entries, there are `n(n+1)/2` pairs.
The sum of path lengths is `n(n²−1)/6`. A path of length `k` shares no list tail
with the equivalent parent path in the current local traversal. The distinction
matters because [`Modules/Interface.hs:95-104`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Modules/Interface.hs#L95) deeply forces the owned routes.

| Local classes |  Pairs | Logical slots | Existing live bytes | Shared live bytes |
| ------------: | -----: | ------------: | ------------------: | ----------------: |
|            32 |    528 |         5,456 |             210,400 |            87,264 |
|            64 |  2,080 |        43,680 |           1,238,064 |           229,680 |
|           128 |  8,256 |       349,504 |           8,894,768 |           684,592 |
|           256 | 32,896 |     2,796,160 |          68,829,016 |         2,469,904 |

**Experiment.** An optimized Haskell probe checked `class C0(a) {}.` followed by
`class @{C0(a)}: C1(a) {}.` and so on, without a Prelude. It rebuilt routes
independently from the checked classes in parent-first order. A child can point
at a complete parent list by adding just one slot. In pseudocode using the
existing strict maps, the per-class operation is

```haskell
routesFor self parents =
  Map.insert self [] $
    Map.unions
      [ Map.map (slot :) (routesOf parent)
      | (slot, parent) <- zip [0 ..] parents
      ]
```

Here `routesOf` looks up an already completed parent. Left-biased union respects
authored order, including a longer route through an earlier parent. The rebuilt
maps were structurally equal to the originals at all four sizes. A forward-declared
diamond also matched in both parent orders, with the common ancestor reached by
`[0,0]`. The table measures the whole process's live Haskell heap after GC with
the result rooted. Peak compiler memory and build speed remain unmeasured.

**Change.** Reuse the parent-only order already computed when rejecting cycles
at [`TypeInference/ClassDeclarations.hs:152-174`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/ClassDeclarations.hs#L152). Seed the fold with imported
routes. Keep the separate method-dependency grouping, since mutual references
between method signatures are legal. Preserve the current cycle location and
avoid repeatedly unioning immutable imported tables. Keep the same path type for
[`TypeInference/Capabilities.hs:200-211`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/Capabilities.hs#L200) and [`Runtime/Dictionaries.hs:40-55`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Runtime/Dictionaries.hs#L40).

**Risk and checks.** A deep traversal can still visit every logical slot even
with shared tails. A wide fan-in graph can also create many discarded maps on
overlapping routes. Check CPU, allocation and peak memory for a wide diamond and
a shallow real module graph before adopting this. Exercise borrowed parents,
first-route selection and the forward and cyclic cases in
[`test/Jazz/Compiler/Semantics/BindingSignature/ConstraintsTests.hs:505-549`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/test/Jazz/Compiler/Semantics/BindingSignature/ConstraintsTests.hs#L505).
The existing class maps are sufficient for sharing.

### 4. Every enclosing type error deduplicates the entire context again

**High impact on nested failures.** [`TypeInference/Terms.hs:400-406`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/Terms.hs#L400),
[`TypeInference/Terms.hs:500-501`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/Terms.hs#L500), [`TypeInference/BindingGroups.hs:285-289`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/BindingGroups.hs#L285) and
[`TypeInference/Capabilities.hs:162-164`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/Capabilities.hs#L162) supply context as errors unwind.
[`TypeInference/Computation.hs:206-209`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/Computation.hs#L206) adds one label at a time.
[`Diagnostics.hs:264-266`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Diagnostics.hs#L264) runs `nubOrd (old <> contexts)` at every step.
Distinct labels force repeated work on prefixes of length 1 through `d`, including
fresh ordered sets. [`TypeInference/Computation.hs:130-135`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/Computation.hs#L130) forces the returned
error, so laziness does not save those traversals.

| Depth | Repeated singletons, bytes allocated | One batch, bytes allocated | Existing compiler on nested input, bytes allocated |
| ----: | -----------------------------------: | -------------------------: | -------------------------------------------------: |
|    64 |                              781,344 |                     48,496 |                                          6,182,136 |
|   128 |                            3,476,056 |                    103,024 |                                         14,521,752 |
|   256 |                           15,627,888 |                    225,984 |                                         39,035,320 |
|   512 |                           70,328,320 |                    486,280 |                                        122,196,680 |
| 1,024 |                          317,713,944 |                  1,030,784 |                                        443,728,696 |

**Experiment.** The first two columns use the same helper and ordered distinct
`CheckingBinding` labels. The last column compiles failing nested Jazz blocks and
forces all compile errors. It includes parsing, resolution, checking and `d+1`
contexts. It is an independent baseline. The batch column measures the primitive
operation only. Subtracting those columns would overstate what we know about
end-to-end savings.

**Change.** Keep the normal `Diagnostic` API and its existing deduplication rule.
Inside `Check` accumulate pending labels by cons as a failure propagates. Reverse
once and append the whole batch when exposing the failure at `runCheck`. Keep
`ensurePrimarySpan` and related labels at the existing unwind points. A private
error payload would require adapting the two diagnostic modifiers in
[`TypeInference/Terms.hs:409-424`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/Terms.hs#L409) and [`TypeInference/Terms.hs:500-501`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/Terms.hs#L500). Compare
that small cost against a reader stack on every successful check. Avoid paying
for a per-frame set on the success path.

**Checks.** Preserve inner-first order, first occurrence of duplicates, specific
spans, related signature locations and the normalized list exposed by
`diagnosticContexts`. Moving cleanup into the renderer alone would change
structural comparisons. Start with
[`test/Jazz/Compiler/Diagnostics/StructuredErrorDiagnosticsSpec.hs:262-296`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/test/Jazz/Compiler/Diagnostics/StructuredErrorDiagnosticsSpec.hs#L262).
Re-run the nested failing input and compare successful deep inputs too.

## Unnecessary work and weak invariants

### 5. Closed signature checks store proofs that lowering never reads

[`TypeInference/BindingGroups.hs:213-232`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/BindingGroups.hs#L213) allocates holes for closed constraints,
discards their IDs and solves the captured requests. [`TypeInference/Capabilities.hs:117-135`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/Capabilities.hs#L117)
allocates them and [`TypeInference/Capabilities.hs:146-198`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/Capabilities.hs#L146) forces and inserts
the proofs. [`Checking.hs:143-145`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Checking.hs#L143) forces the completed table. Lowering looks
up the holes **on checked references** at [`Lowering.hs:150-155`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Lowering.hs#L150) and
[`Lowering.hs:191-194`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Lowering.hs#L191). Those IDs come from [`TypeInference/Instantiation.hs:113-119`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/Instantiation.hs#L113).

```text
class Num(a) {}.
impl Num(Int) {}.
addSelf1 : @{Num(Int)}: Int -> Int.
addSelf1 = \(x) -> __kernel_addInt64 x x.
```

I inspected the checked table, incoming evidence and reference IDs for the fixtures.

| Input without Prelude                          | Table keys | Keys referenced by checked expressions |
| ---------------------------------------------- | ---------- | -------------------------------------- |
| As above                                       | `[0]`      | `[]`                                   |
| Add `addSelf1 3.`                              | `[0,1]`    | `[1]`                                  |
| Eight distinct copies of the binding, no calls | `[0..7]`   | `[]`                                   |

Incoming parameter lists were empty. Removing the implementation still produces
E2009 for `Num(Int64)` with an unused binding. **The validation is necessary.**
The discarded IDs demonstrate unnecessary publication through the checked
module's lifetime. There is no evidence of a leak into the final executable.

**Change.** Extract the operation that selects a proof, commits successful
solver state and reports failure in the existing constraint context. Traverse
the closed signature constraints with it directly. Only occurrence and recursive
requests should allocate and fill holes. Preserve order, failed-candidate
isolation, source location and missing or ambiguous implementation diagnostics.
Do not add a sweep of the checked tree to clean up unused proofs. Do not infer
from this probe that it is safe to erase dictionary arguments at call sites.

**Checks.** Reuse `binding-signature-coherence-spec` and `runtime-semantics-spec`.
Inspect a generic binding with a real dictionary parameter, a recursive call and
the missing-implementation control. Compare evidence cardinality and allocation
on repeated signatures. Internal hole numbers may change.

### 6. Opt-in warnings still force a graph and a list when switched off

[`Diagnostics/Warnings.hs:57-72`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Diagnostics/Warnings.hs#L57) defaults to no enabled categories.
[`LexicalScope.hs:108-127`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/LexicalScope.hs#L108) deliberately leaves part of the unused binding graph
lazy. [`Modules/Resolver/Names.hs:77-78`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Modules/Resolver/Names.hs#L77) installs a delayed warning list.
[`Checking.hs:156-165`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Checking.hs#L156) unconditionally forces both reachability views and walks
the list. [`Validation/BindingWarnings.hs:19-45`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Validation/BindingWarnings.hs#L19) walks it for filtering, checking
settings inside each arm.

**Probe.** Resolve `dormant = \(x) -> x.` and replace either `scopeBindingUses`
or `scopeWarnings` in the resolved root with a distinct failing thunk. Demanding
the check result to its outer constructor under `defaultWarningSettings` forces
each sentinel independently. Calling `bindingWarnings` directly with disabled
warnings also demands the list. This establishes demand. It gives no estimate
of how much of a normal input's data was already needed.

**Change.** Return an empty report list before walking candidates when neither
category is active. Split warning-specific forcing from semantic scope forcing
at the checker. Only require the late-use map for consumers that need unused
reachability. Keep SCCs, initialization candidates and free-reference propagation
intact. Leave resolution independent of CLI settings. Preserve the profiling-only
resolution force in [`Profiling.hs:110-122`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Profiling.hs#L110) when comparing normal builds.

**Checks.** Test off, shadowing only, unused only and promoted warnings. Include
exports and the explicit Prelude in finding 1. Keep the late-root properties in
[`test/Jazz/Compiler/Semantics/RecursiveBindingsSpec.hs:67-120`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/test/Jazz/Compiler/Semantics/RecursiveBindingsSpec.hs#L67). Measure rejected
modules and peak residency as well as allocation. A delayed closure retaining the
source or the lexical environment would undermine this change.

### 7. Exported record fields defeat two stated construction guarantees

[`Diagnostics.hs:6-15`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Diagnostics.hs#L6) and [`Driver.hs:99-109`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Driver.hs#L99) describe private construction.
The exported record labels permit updates even with the constructors hidden.
The following separate module compiled with GHC 9.14.1, `-Wall -Werror -fno-code`
against `jazz-internal`.

```haskell
module Update where

import Jazz.Compiler.Diagnostics
import Jazz.Compiler.Diagnostics.Catalog
import Jazz.Compiler.Driver

bad :: Diagnostic -> Diagnostic
bad d = d { diagnosticSeverity = SeverityWarning }

bad2 :: RunResult -> RunResult
bad2 r = r { runExecution = RunCompleted Nothing }
```

The first can turn a native error into a warning with an error code. The second
can mark a rejected build as completed while preserving the compile errors.
The derived output projections still agree with `runExecution` itself. The
inconsistency is between execution and the rest of the result. This is a
maintenance risk inside a private Cabal library. I found no such misuse in
production callers.

**Change.** Hide invariant-bearing field labels and export ordinary functions
with the existing accessor names. The small positional representations in
[`Checking.hs:92-105`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Checking.hs#L92) and [`Lowering.hs:53-70`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Lowering.hs#L53) already follow that pattern.
For the larger diagnostic record use distinct internal field names. Check
derived `Show` output before renaming them. Keep promotion and classification
centralized in [`Diagnostics.hs:223-241`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Diagnostics.hs#L223) and [`Diagnostics.hs:268-281`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Diagnostics.hs#L268).
Recompile the example to verify both updates are rejected and run the diagnostic
and CLI tests. A new compile-failure test harness would be disproportionate.

### 8. Pattern coverage scans past a known first failure

[`Validation.hs:36-54`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Validation.hs#L36) requests the first failure after ordering match sites.
[`Validation/PatternCoverage.hs:61-90`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Validation/PatternCoverage.hs#L61) folds over the arms to collect reversed
failures, then folds over those failures again to restore order.

**Probe.** With three unguarded Boolean arms `[False, False, True]`,
`listToMaybe` of the analysis reports `UnreachablePatternArm 2`. Replacing
the third arm or just its pattern with a failing thunk forces that thunk before
returning the first answer. The full list is a useful API, including in
[`test/Jazz/Compiler/Semantics/PatternCoverageSpec.hs:224-268`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/test/Jazz/Compiler/Semantics/PatternCoverageSpec.hs#L224), which checks
1,024 duplicate arms followed by the missing witness in one case.

**Change.** Use a source-ordered recursive worker carrying the arm index and
the prior rows. On a redundant arm, cons the failure immediately and put the
remaining traversal in its tail. Only a useful unguarded arm extends the
matrix. At the end compute the missing witness. This serves both consumers and
removes the reversed failure accumulator. Check strictness of the index and
memory on long, successful matches.

**Boundary.** In `case True of { | False -> 1. | False -> 2. | True -> 3. }.`
the compiler reports E2019 on arm 2. Changing the final body to `"bad"` yields
E2012 first. Keep inference of every arm ahead of coverage, the existing order
of sites, guarded behavior and lazy constructor disclosure. Only the late
analysis can short-circuit.

## Local simplifications

### 9. The module driver passes a checking callback where only lowering varies

[`Modules/Compiler.hs:69-98`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Modules/Compiler.hs#L69) defines `ModulePreparation` over the full checking
contract. [`Modules/Compiler.hs:239-272`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Modules/Compiler.hs#L239) calls `checkResolvedModule` directly
when checking alone. With emission enabled, the callback does the same check
and wraps its result in `CompiledModule`, which is immediately converted into
a `ModuleArtifact` with a present scope. These branches are mutually exclusive.
There is one check per attempt. The cost is maintaining two routes for inputs,
rejection, publication and future diagnostic changes.

**Change.** Make `compileModule` own the check and report collection once.
After success, optionally run a lowering function on the `CheckedModule` with
the current lowering state. The varying operation at
[`Modules/Compiler.hs:171-175`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Modules/Compiler.hs#L171) and [`Modules/Compiler.hs:323-327`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Modules/Compiler.hs#L323) is full
versus definitions-only lowering. Construct one artifact at this boundary.
Keep `compileResolvedModule` as a thin direct entry for existing users such as
[`test/Jazz/Compiler/Modules/ModulePipelineContractSpec.hs:1252`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/test/Jazz/Compiler/Modules/ModulePipelineContractSpec.hs#L1252). If extracting
helpers in [`Checking.hs:121-145`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Checking.hs#L121), separate admission of warnings from publication
and retain the force points around both.

**Checks.** Check-only must never lower. A rejected module must leave address
state alone. Preserve dependency diagnostics, the independent execution order,
standalone Prelude actions, definition-only graph dependencies, and the link
and container forcing at [`Modules/Compiler.hs:378-419`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Modules/Compiler.hs#L378). Compare check and run
diagnostics under both source modes. Keep this cleanup separate from finding 1.

### 10. One binding mode can replace two identical records and an optional list

[`Runtime/Executable.hs:74-90`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Runtime/Executable.hs#L74) repeats all fields for `BindingCode` and
`SelectionCode`. Both permit `Just []` and a selection with parameters.
[`Lowering.hs:177-180`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Lowering.hs#L177) creates only parameterless selections.
[`Lowering.hs:372-393`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Lowering.hs#L372) converts empty ordinary parameters to `Nothing`.
[`Runtime/ScopeCells.hs:42-82`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Runtime/ScopeCells.hs#L42) immediately converts the constructor into a
Boolean, then independently branches on the optional list. For a selection
with parameters, the dictionary branch would discard its special recursion
behavior.

**Change.** A single binding record can retain the common body and captures
and use one mode field, for example

```haskell
data BindingMode
  = Ordinary
  | Selection
  | WithDictionaries (NonEmpty (RuntimeAddress, Int))
```

Form the mode at the two producers. Pattern match once when allocating the
entry. Preserve the constant and kernel fast paths, the receiver-specific
recursion diagnostic and the capture projection that avoids retaining the
scope. Keep supplied dictionary arguments distinct from formal parameters.
The `bindingDictionaries` read at
[`test/Jazz/Compiler/Modules/ModulePipelineContractSpec.hs:806`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/test/Jazz/Compiler/Modules/ModulePipelineContractSpec.hs#L806) can remain a
projection or test the mode directly. Update constructor fixtures, run runtime
dictionary and interruption cases, and check allocation before keeping a new
tag representation. A simpler type does not guarantee a smaller heap object.

### 11. Keep row patterns nonempty through resolution

[`AST.hs:186-194`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/AST.hs#L186) guarantees a nonempty row. [`Modules/Resolver/Names.hs:192-216`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Modules/Resolver/Names.hs#L192)
converts it to a list, folds with a reversed accumulator, reverses the result
and calls partial `NonEmpty.fromList`. Nested children at
[`Modules/Resolver/Names.hs:229-232`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Modules/Resolver/Names.hs#L229) legitimately use lists. Both need the
same left-to-right pass with accumulated names.

**Change.** Generalize just `resolvePatterns` over `Traversable t` and use
`Data.Traversable.mapAccumM`, available in the pinned base. Return the names
first and adapt both callers. The step can be as small as

```haskell
step seen patternValue =
  swap <$> resolvePattern context bound scope reserved seen patternValue
```

This preserves `NonEmpty` for rows and lists for ordinary children. For multiple
rows at [`Modules/Resolver/Names.hs:97-110`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Modules/Resolver/Names.hs#L97), traverse the first row's patterns
with `const privateSlot` after the existing arity check. This eliminates the
second `replicate` to `NonEmpty.fromList` round trip. Preserve fresh identity
order, the first duplicate's location, guard scope and or-pattern binder
agreement. Reuse the pattern typing, lambda and name suites.

### 12. Apply the expression builder to its final span once

[`Parser/Expression.hs:66-99`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Parser/Expression.hs#L66) already parses a `SourceSpan -> Expr 'Parsed`.
[`Parser/Expression.hs:164-165`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Parser/Expression.hs#L164) applies the builder to `pointSpan 1 1` and then
overwrites that field through `set exprNodeL`. The parser already supplies a
range and the same fallback via [`Parser/TokenParser.hs:62-83`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Parser/TokenParser.hs#L62). Follow the
existing pattern at [`Parser/Pattern.hs:65-73`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Parser/Pattern.hs#L65).

```haskell
ranged parser = do
  (at, build) <- withParsedSpan (pointSpan 1 1) parser
  pure (build at)
```

This removes the setter import here and leaves the general AST accessor alone.
Review `EGrouped` and sections for outer delimiter spans and inner locations.
Use `source-ranges-spec`, `token-parser-spec` and `core-normalization-spec`.
This is a source simplification. GHC may eliminate intermediate work already.

### 13. Make the runtime loop's actual IO contract explicit

The only caller at [`Runtime/Engine.hs:27-38`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Runtime/Engine.hs#L27) uses `runStateT (runExceptT …)`.
[`Runtime/Engine.hs:45-77`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Runtime/Engine.hs#L45) immediately builds `ExceptT $ StateT $ \state -> …`
and threads state explicitly through the masked IO loop. No caller composes
this wrapped computation.

**Change.** Give the private loop an explicit initial `RuntimeObservationState`
and the existing `IO (Either RuntimeControl (Maybe RuntimeValue), RuntimeObservationState)`
result of `evaluateScope`. Keep the transformers inside actual transitions at
[`Runtime/Engine/Machine.hs:92`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Runtime/Engine/Machine.hs#L92) and [`Runtime/Engine/Machine.hs:204-214`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Runtime/Engine/Machine.hs#L204). Preserve
the exact mask, restore, checkpoint, Boolean forcing, abandonment and failure
cleanup boundaries. Retain observations on failure. Re-run runtime observation,
host exit and interruption tests. Expect a readability benefit only.

### 14. Two partial IntMap lookups bypass the standard failure path

[`Diagnostics/Cause.hs:109-120`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Diagnostics/Cause.hs#L109) indexes the variable names assigned by a fold
over the same cause. [`TypeInference/BindingGroups.hs:449-468`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/BindingGroups.hs#L449) indexes the
authored constraints by IDs propagated through eligible components. Both use
`IntMap.!`. The domains agree in the reviewed code. I found no input triggering
a missing key. Future changes to either traversal could cause a generic
container exception instead of a contextual compiler invariant violation.

**Change.** Use `IntMap.lookup` with `requireInvariant` from [`Invariant.hs:13-23`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Invariant.hs#L13)
and a precise local message. Never skip a missing constraint or invent a
fallback type name. The compiler HLint rules cover strict and lazy `Map.!` but
omit `IntMap.!`, which explains the clean lint result. Check existing variable
numbering and recursive constraint tests. No new impossible-input fixture is
needed.

## A diagnostic policy to settle separately

**Which marked use should be blamed first?** In the no-Prelude input below,
E1010 names `b!` at column 44. Swapping the two tuple elements selects `a!`
at column 44.

```text
a! = \(x) -> x. b! = \(x) -> x. x = (a! 1, b! 2).
```

[`TypeInference/Computation.hs:319-336`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/Computation.hs#L319) prepends marked uses.
[`Validation.hs:36-54`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Validation.hs#L36) passes that order to [`Validation/Purity.hs:79-93`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/Validation/Purity.hs#L79),
which selects the first applicable violation after substitution. Coverage
explicitly orders sites by source position. Purity currently inherits reverse
inference order. A change to inference traversal can therefore move a diagnostic.

For compatibility, name the reversed order in the field and explain the priority.
If source order is intended, select the earliest **applicable** use by span after
substitution. Reversing the list alone would still give dependency order across
bindings. Preserve purity's precedence over coverage. There is no basis in this
code-only review to declare either selection rule a language requirement.

## Complexity worth keeping

- **Parser phases and typed syntax.** The separate lexer and token parser preserve
  range ownership. Phase-indexed forms distinguish unresolved chains from
  resolved references. Fix the local round trips in findings 11–12 without
  flattening syntax stages or replacing every generic accessor.
- **The separate dependency relations.** Lexical grouping, eager initialization,
  use reachability and source execution have different roots and edges.
  [`LexicalScope.hs:90-128`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/LexicalScope.hs#L90) makes that distinction concrete. Combining their
  traversals indiscriminately risks changing recursive programs and warnings.
- **Inference and capability selection.** Keep the full unifier, unsigned recursive
  inference, late purity and coverage checks, and the isolate-then-commit behavior
  at [`TypeInference/Capabilities.hs:218-267`](https://github.com/Un3qual/jazz/blob/40b0b11bfa9e9ac062c9e4e862df26a92ba0e2d1/src/Jazz/Compiler/TypeInference/Capabilities.hs#L218). Finding 5 removes a discarded
  publication, leaving the proof search intact.
- **Checked modules, closed interfaces and executable code.** These products
  have distinct lifetimes. An importer needs closed facts. A local lowering pass
  needs checked bodies and proofs. The interpreter needs compact addresses and
  captures. Collapsing them risks retaining whole source modules.
- **The explicit evaluation machine.** Pending cells, interruption handling,
  dictionary memoization and observations are real effects. The local wrapper
  in finding 13 can go without changing the machine or its recursion behavior.
- **Deliberate forcing.** Retain boundaries that release a solver, source,
  borrowed environment or module. A shorter lazy expression can hold more live
  memory. Verify each strictness change in isolation.

## Suggested order of work

1. Pin the paired warning behavior and settle the numeric rounding contract.
   Treat each as an independent behavior change and check the applicable public
   contract before implementation.
2. Prototype route sharing and batched error contexts separately in the actual
   compiler. Compare identical outputs, allocation, CPU and peak residency on
   deep and ordinary inputs. Verify failed programs as carefully as successes.
3. Remove unused evidence publication and measure warning demand. Keep the
   check-only, graph and execution cases paired during review.
4. Take the local simplifications as their respective modules change. The parser
   and row traversal are the smallest independent edits. Avoid a broad pass over
   the entire codebase just to impose a uniform style.

## Scope and verification

The review started from a clean checkout of the revision above. I inventoried
108 Haskell files in `src/` and one in `app/`, totaling 19,025 lines, and mapped
96 Haskell files in `test/`. I traced selected paths in each phase and inspected
relevant tests. Coverage varied by module and test. I excluded the website,
Jazz library implementation, editor, benchmark harness and repository tooling.
The standard-library suite still exercised the compiler as a client.
Existing plans and previous reviews supplied no findings. This report is the
only repository change.

| Check                                                                                       | Outcome                                                    |
| ------------------------------------------------------------------------------------------- | ---------------------------------------------------------- |
| GHC 9.14.1, Cabal 3.16.1.0, offline, one job, `-O0`, project development warnings as errors | 42 of 42 selected suites passed                            |
| HLint 3.10 with `.hlint.yaml` and `.hlint-compiler.yaml` over `src` and `app`               | No hints                                                   |
| Ormolu 0.8.0.2 check on tracked production Haskell files                                    | Passed                                                     |
| CLI, driver, checked evidence, record update and demand probes                              | Results above, run outside the source tree                 |
| Optimized allocation and post-GC probes                                                     | GHC 9.14.1, `-O2 -rtsopts -isrc`, `+RTS -T`, Apple silicon |

Selected all Cabal test suites except `program-corpus-spec`, `benchmark-metadata-spec`,
`benchmark-stage-spec` and `repository-audit-spec`. The optimized probes were
standalone GHC builds. The driver, numeric, proof and demand probes also reproduced
at `-O2`. I did not run a full optimized suite, Weeder, distribution
checks or the release workflow. No proposed compiler patch was applied or benchmarked
end to end. The numerical comparison uses exact arithmetic and the local GHC
conversion as a reference, without assuming a published rounding rule.

### Measurement details for replay

- **Routes.** For each size, use `prepareSource` with `StandaloneInput`,
  `resolveStandaloneModule mempty` and `checkResolvedModule` with default
  warnings, `False` and an empty imported environment. Extract
  `interfaceCapabilities . checkedModuleInterface`. Compare the original
  `scopeSuperclassRoutes` to the fold shown in finding 3 using `stronglyConnComp`
  over `classSuperclasses`. In separate processes for each strategy, fully
  evaluate the chosen map and keep it with `newStablePtr`. Return from a
  non-inlined measurement helper, call `performGC` and read
  `gcdetails_live_bytes . gc` from `getRTSStats` before inspecting the map or
  releasing the stable pointer. The original compiler also ran to obtain facts
  for the prototype. Consequently, the numbers isolate retained results and
  cannot compare construction costs.
- **Contexts.** Start with `mkErrorDiagnostic E5001 ToolingOrigin "test"`.
  Generate `CheckingBinding` labels `f1` through `fd`. Compare a strict left
  fold appending singletons with one call to `appendDiagnosticContexts` on the
  same ordered list. For the source probe, fold right over the same names with
  `bad = if 0 then 1 else 2.` as the innermost source. Each enclosing layer
  has the shape `fi = { <inner> fi. }.`. Append a space after each fragment. Fully evaluate the input before the
  sample. Use `compileSource` with `PreludeAbsent` and force all `compileErrors`.
  Read the difference in `allocated_bytes` across each operation, with GC before
  each reading. These individual samples measure allocation only. The
  singletons and batch columns came from the same optimized probe executable.
