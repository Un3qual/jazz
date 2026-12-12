# Simplifying the Jazz compiler across phase boundaries

11 December 2026 · Reviewed `f583ba57b11a2137bbcc1dd1b03edc18ddaafa88` · Design review

**Evaluate recursive binding groups and constructor visibility independently.**
One checker operation can own a whole binding group from reservation through
publication. The resolver can decide once per module which constructor names
a diagnostic may print. Both changes remove
ways for two representations of the same fact to disagree. Moving source paths into
lexing removes the most lines, with a wider migration across parser callers.

I tried six changes in a temporary copy of the Haskell checkout. The combined result
removes **150 production lines** from 18,832 in `src/` and `app/`. Including the caller,
test and package changes, the net saving is **146 lines and 5,874 bytes** across 43
files. The report is excluded from the totals. The working compiler is unchanged.
The website and Jazz standard library implementation are outside this review.

| Priority | Change                                         | Production lines saved | Net lines saved | Main tradeoff                                         |
| -------: | ---------------------------------------------- | ---------------------: | --------------: | ----------------------------------------------------- |
|        1 | Give binding groups one checking operation     |                     16 |              16 | One callback across the expression recursion boundary |
|        2 | Keep witness visibility at module scope        |                     18 |              15 | Constructor lookup lifetime and AST caller changes    |
|        3 | Locate tokens at their source                  |                     60 |              62 | Raw and file-aware parsing need a clear boundary      |
|        4 | Describe each builtin once                     |                     35 |              35 | Runtime allocation depends on specialization          |
|        5 | Build dependency graphs on binder identities   |                     18 |              18 | Key comparison cost and diagnostic order              |
|        6 | Share checked and executable pattern structure |                      3 |               0 | A shared module and coupled constructor vocabulary    |

Line counts are physical lines after formatting. For overlapping edits I counted the
source-path change before visibility, then the binding-group change. The last measured proposal
pays for itself only in maintenance. The larger designs below have no claimed savings.

## Where information changes hands

Paths below are relative to `src/Jazz/Compiler/` unless rooted at another source directory.

| Boundary           | Owner and consumer                                                                                 | What must survive                                                                                         |
| ------------------ | -------------------------------------------------------------------------------------------------- | --------------------------------------------------------------------------------------------------------- |
| Invocation         | `app/Main.hs` → `src/Jazz/CLI/Main.hs:483` → `Driver.hs:161–204`                                   | Diagnostics-only builds and runnable builds share the frontend. Only runnable builds need lowered scopes. |
| Source and imports | `Modules/Compiler.hs:140–189,260–307` → `SourceUnit.hs:66` and `Modules/Resolver.hs:163`           | Source identity, dependency order, validated imports and original declaration identities on re-export     |
| Name resolution    | `Modules/Resolver/NameScope.hs:458` → `Modules/Resolver/Names.hs:294` → `LexicalScope.hs:90`       | Forward references, sequential fixities, dependency groups, source execution order and use facts          |
| Checking           | `Checking.hs:108,172` → `TypeInference/DeclarationHeaders.hs:237` and `TypeInference/Terms.hs:326` | Closed public schemes, checked code, validation facts and evidence for selected occurrences               |
| Publication        | `Modules/Interface.hs:86` → `Modules/ImportScope.hs:107`                                           | Importers receive selected values and types plus the implementation support needed for coherence          |
| Execution          | `Lowering.hs:104,182` → `Modules/Runtime.hs:30` → `Runtime/Engine/Machine.hs:203`                  | Addresses, closure captures, dictionary recipes, source locations and execution order                     |

For example, one measured input declares `Same(a)`, implements it for `Int`, gives
`test` the signature `@{Same(a)}: a -> Bool`, then calls `test n` from a recursive
loop. Resolution selects the method and binds the recursive name. Inference uses
the signed promise while checking bodies and solves evidence for the call at
`Int`. Lowering turns the selected references into addresses and supplies dictionaries.
The machine calls the method and the loop's kernel operations. A spelling-table
change affected allocations here because runtime saturation reads the builtin
signature too. That is why a catalog refactor needs a runtime check.

## Six measured changes

### 1. Make checking a binding group one operation

`TypeInference/BindingGroups.hs:119–210,239–259` and `TypeInference/Terms.hs:385–425`

Today one traversal builds a nonempty list of plans. Another module zips it with
the original bindings to recover their expressions. Completion accepts the original
component and a separate list of checked members, each of which already has its plan.
Universal checks read one list while solving and publication read the other.

Move orchestration to `BindingGroups.checkComponent`. Pass in `checkBindingValue`
from `Terms` to break the import cycle. Pair each plan with its expression when
preparing the group, reserve every signed promise and recursive seed, then check the
pairs. Hand completion only the solver boundary, environment and nonempty checked
members. Read promises from those members and drop `ComponentPlan`. The temporary
pairs disappear after checking. The prototype also publishes the declared scheme
directly and asks for only the first undeclared constraint error at lines 349–384.

Preserve source order, the pre-reservation variable level, defaulting before universal
validation, residual requirement order and unsigned recursion. A first-error consumer
was already lazy. Removing its deduplication expresses intent, with little work saved.

### 2. Give the module one constructor visibility policy

`AST.hs:123,203–213,347`, `Modules/Resolver/Names.hs:39,67–78,194–204,294–300`,
`Checking.hs:188–196`, `TypeInference/Terms.hs:250–291`

Nested scopes can shadow ordinary names. They cannot declare data types
(`Modules/Resolver/Syntax.hs:187`). The same unqualified constructor view is threaded
through lexical environments, stored on every resolved lambda and case and installed
again at each coverage site. Each site stores a pointer to a shared set.

The prototype keeps the module's constructor slice from `withLocalDeclarations`
through the start of inference, builds the witness inventory there and removes
`PatternConstructorsAt` and the extra row argument. Use the local view before export
filtering, since private constructors may be valid inside their defining module.
Keep available constructors separate from printable names. A hidden constructor
can make a match incomplete while the diagnostic must show `_`.

Before landing, verify that the shared inventory releases lookup maps once projected.
Generated section lambdas have a single irrefutable row and skip coverage. Revisit
that assumption if sections acquire refutable patterns. The adapted
`test/Jazz/Compiler/Semantics/NameSemanticsSpec.hs:278` checks the module's visible set
and actual constructor selections under shadowing in lambdas, blocks, guards, arms and final
expressions for all three source owner kinds. Keep the hidden-import diagnostic in `PatternCoverageSpec.hs:818`.

### 3. Give a token its file path when the lexer creates its span

`Parser/Lexer.hs:122–143,188`, `Parser/TokenParser.hs:72`, `SourceUnit.hs:66–136`,
`Modules/Exports.hs`, `Modules/Resolver/{NameScope,Names,Syntax}.hs`

A parsed token already has its range. Later code walks headers, selectors, imports
and individual name and expression sites to add the path. Accept an optional source
path at tokenization. File entry points supply it once. Raw parser fixtures retain
pathless spans. `SourceSpan.spanThrough` preserves the start's path, so most successful
paths no longer need repair. Keep the adapter for lexical and parse failures, EOF,
synthetic locations and empty files.

**Landing condition.** Today `prepareSourceUnit identity parsed` accepts raw syntax and
adds paths. The prototype assumes its argument was parsed with the correct identity.
Make that assumption private to the file-aware entry point or encode it at the parsed
input boundary. Avoid accepting a raw tree under a different identity. The measured
version updates the stage benchmark and parses the same range fixture in both modes.
Recheck exact paths on primary and secondary labels, operator groups, imports,
Prelude files and retained literals. The final API choice can change the count.

### 4. Keep each builtin spelling beside its primitive signature

`BuiltinCatalog.hs:82–205,275–278`, `TypeInference/Schemes.hs:113`,
`Runtime/Engine/Machine.hs:654`

Use one exhaustive function returning a pair of spelling and signature for each of
39 cases. Keep the two existing projections. Continue deriving arity from primitive
arguments and enumerating the supported numeric combinations explicitly.

The first version allocated **339,133,112 bytes** on the recursive call workload.
Restoring only the old catalog brought that to **336,235,216**. Adding
`{-# INLINE builtinContract #-}` to the shared definition in the final six-change
prototype yielded **336,233,344**. This is a build-sensitive result. Recheck partial
application, saturation and repeated arithmetic in the intended release build. If
allocation grows there, keep the separate definitions.

### 5. Use resolved binders as the keys of the scope graphs

`LexicalScope.hs:90–149,203–216`, `Modules/Resolver/NameScope.hs:446–495`

The resolver already has each binding and the binder identities it references.
Feed `stronglyConnComp` triples of binding, binder ID and referenced IDs. References
outside the vertex set produce no local edge. This removes the integer index,
reverse lookup, adjacency conversion and two paths for missing internal keys.

Retain **two graphs**. The lexical graph determines which bodies infer together.
The strict graph finds possible eager initialization cycles. A dictionary parameter
can defer evaluation, so recheck the candidates after inference. Preserve source
sorting within cycles and select the earliest error by work-site ID. Use nonempty
cycle members to avoid nested partial list matches in the prototype. Check imported
references with identical local ordinals, deep groups and dense scopes. Full binder
comparisons carry owner information, so graph shape can affect the tradeoff.

### 6. Share the nine pattern constructors across lowering

`CheckedSyntax.hs:41`, `Runtime/Executable.hs:106`, `Lowering.hs:300`,
`Runtime/Semantics.hs`

Both trees describe the same structure. A shared `MatchPattern binder` specialized
to `BinderId` and `RuntimeAddress` lets a derived `Traversable` replace a handwritten
recursive walk. The traversal must allocate an as-pattern binder before its nested
pattern and visit alternatives in source order. Runtime matching and coverage keep
their own algorithms. The new module, imports and Cabal entry absorb the line
savings. Adopt this when changing pattern forms or if a single definition is worth
the shared dependency. It is the lowest priority for a code reduction pass.

## Larger designs worth trying next

These are source-based proposals. I have not measured their final size or performance.

### A. Make reservation produce the precise input that name resolution needs

**Best larger experiment.** `Parser/Declaration.hs:48–49` always constructs `SLet`
with `Nothing`. Signatures are separate statements. Only
`Modules/Resolver/NameScope.hs:468–521` rebuilds parsed lets with the collected
signature. `Modules/Resolver/Names.hs:345–371` then matches a statement paired
with a list of reserved members. A let requires exactly one member. Data and
class cases zip the members back onto constructors or methods. Mismatched lengths
would truncate silently. I found no production input causing a mismatch.

1. Remove the unused signature slot from parsed `SLet` in `AST.hs:248`. Keep
   signature validation and its ordering at scope preparation. Supply the selected
   signature directly to `ResolvedBinding` when resolving a let.
2. Try a private sum of reserved statements. A let contains one declaration and its
   body. Data and class entries pair each reserved member with its original payload.
   Expressions, operators and implementations have no parallel member list.
   This can remove the generic fallback for impossible statement/member pairs.
3. Judge the entire change including placement checks, grouping of public members
   and the extra constructors. Keep just step 1 if the sum mainly reimplements
   `Statement`. Avoid retaining the entire signature map behind every lazy binding.

Keep forward references, sequential operator publication and duplicate-error
precedence. An expression followed by a signature or operator is not a terminal
expression. Preserve that fact even though those statements disappear from execution.

### B. Separate declaration facts from the changing value environment

`SemanticDeclarations.hs:75–91`, `Checking.hs:172–197`,
`TypeInference/{State.hs:54,DeclarationHeaders.hs:237,Instantiation.hs:76–108}`

Only `declarationValues` mentions the free-variable parameter of
`DeclarationEnvironment free`. After header preparation the checker immediately
separates that map and passes a copy with an empty value field as its declaration
context. Try returning the initial value environment and a closed record of data
types and capability facts. Let elaboration, class checking and the reader context
accept only the latter. Keep the published interface closed and the evolving value environment
local to checking. Count any new wrapping, merging and projection code
at import and publication boundaries.

A second experiment could narrow lexical lookup keys. Builtins and methods bypass
the map in `lookupValueBinding`. Dictionary references arise during solving and
lowering. First trace the public method entries that `Checking.hs:214` publishes
and `Modules/ImportScope.hs:107` selects. Preserve method inspection, original
identities through re-export and support for hidden implementations. Abandon this
part if it requires rebuilding a second map on every import. Keep both the
implementation-ID and head indexes, which answer different queries.

### C. Give applications one place to decide when to check their arguments

`TypeInference/Terms.hs:106–108,153–167,199–219`

Both synthesis and checking infer the callee, inspect its head and construct an
application. One local operation taking an optional expected result could own this
decision and return the type and checked tree. In the known-function branch,
constrain an expected result **before** checking the argument. For an unknown
callee, synthesize the argument first, constrain the callable, then check the
resolved result. Preserve the application span, component mismatch labels and
fresh-variable order. Avoid forcing a result type the checking caller discards.

Separately, `checkFunction` and `checkCase` at lines 250–267 destructure expressions
their callers already matched and have impossible fallback errors. Pass the needed
fields where that shortens the code. Keep separate checking and synthesis for
lists, tuples and lambdas where the expected type changes inference.

### D. Share late reachability only when two clients need it

`Modules/Compiler.hs:146–166,297–306`, `Checking.hs:154`,
`Validation/BindingWarnings.hs:25–50`, `LexicalScope.hs:217–234`

The base reachability set is already closed and the use graph is pruned. With an
explicit Prelude, pending unused warnings and a named module with exports, both
Prelude accounting and local warnings can close the graph again from the exported
binders. Try sharing that result within one module visit. Keep raw external roots
distinct from a closed set. Preserve the meaning of `Nothing` for deferred Prelude
warnings, the hidden bundled Prelude, disabled warnings and the order on failed
builds. Drop the idea if passing the result around retains a resolved module or
makes common builds do extra work. The overlap is narrow.

### E. Try a smaller implementation of the checker effects

`TypeInference/Computation.hs:108–178,262`

The checker currently layers exceptions over a writer, reader and strict state.
Try the existing `transformers` package's strict `RWS` under the same outer
`ExceptT`. Keep the named solver, evidence and validation operations. This
removes repeated lifting through three layers. The critical operation is
`capture`, which returns a member's requirements and suppresses them in the
outer writer. Plain `listen` would emit them twice. Verify diagnostic context
unwinding, failed alternatives, long requirement chains and peak heap use.
This is lower priority because a change in evaluation order can outweigh a
small reduction in plumbing.

## Complexity to keep

- Keep the parser and resolver separate. Operator fixities depend on imports and
  statement order. `Modules/Resolver/Syntax.hs:107–145` even uses a temporary
  grouped operand to preserve the range including parentheses before unwrapping it.
- Keep checked and executable expressions distinct. `Lowering.hs:209–291`
  matches a single unguarded row as arguments arrive. Guarded and multi-row
  functions defer selection until all arguments arrive. Collapsing the two paths
  can change observable failures under partial application.
- Keep the explicit runtime machine. Its continuations, pending cells and failure
  cleanup in `Runtime/Engine/Machine.hs:93–175,203–270` have different jobs.
  Recursive host evaluation would need to recover bounded stack behavior,
  interruption safety, profiling and shared forcing.
- Keep recursive constraint propagation by eligible binders. Signed uses emit
  their own requests. Treating every edge alike would change inferred constraints
  (`TypeInference/BindingGroups.hs:405–483`).

## Verification and limits

The six-change experiment built with GHC 9.14.1 and Cabal at `-O1`. All 45 selected
Cabal suites passed, including CLI, corpus, module contracts, runtime and benchmark
stage tests. The repository-wide `repository-audit-spec` was excluded. The CLI and
benchmark built. Ormolu checked the changed Haskell sources. HLint reported no hints
for `src` and `app`.

Weeder identified two consequences. The first-error change leaves the
`Ord (SchemeConstraint a)` instance unused. Constructing spans directly leaves
`rangeSpan` test-only. A follow-up scratch variant removed that derivation and used
`(rangeSpan ...) {spanSourcePath = path}` in the lexer. It passed production
`-Wall -Werror -fno-code` and production Weeder without exceptions. It still saves
146 lines across 44 files, with 377 insertions and 523 deletions. The full suite and measurements below describe the
original six-change build, before those two cleanups.

### Performance checks

Each input ran in 16 pairs of fresh processes alternating order against the reviewed
commit. I repeated four workloads of interest with 48 new pairs
each, shown with an asterisk. Numbers below compare medians from the indicated run.
The harness forced the input before timing and forced the output, rendered diagnostics
and optional runtime statistics before stopping. Those transcripts matched byte for
byte in every pair. Allocations are RTS bytes, CPU is process time and peak RSS is
whole-process resident memory. Inputs used no Prelude except the ordinary case.

| Input                                             |    Allocated |    CPU |   Peak RSS |
| ------------------------------------------------- | -----------: | -----: | ---------: |
| Identity application with bundled Prelude         |       +0.10% | −1.98% |     +0.30% |
| 2,048 constructor alternatives                    |       +0.29% | −0.62% |     −4.68% |
| 2,048 independent identities\*                    |       −1.38% | −0.75% |     −0.36% |
| 1,024 functions matching a two-constructor type\* |       −0.24% | −1.81% |     −2.55% |
| 512 mutually recursive bindings\*                 |       −0.91% | −0.71% | **+3.84%** |
| 256 imported modules\*                            |       −0.67% | −0.81% | **+5.22%** |
| Type error under 1,024 nested bindings            |       −0.48% | −2.04% |     −0.22% |
| 30,000 calls through a constrained function       | <0.01% lower | −0.67% |     +0.08% |
| Same calls with runtime statistics                | <0.01% lower | −0.09% |      0.00% |

**The memory increases repeated.** The module graph used about 0.97 MiB more peak
RSS and the recursive case about 0.91 MiB more. The first run's CPU increases
of 4.95% and 8.72% respectively disappeared on repeat. These are short synthetic
runs. They establish neither a general speedup nor a memory leak.

- Removing just the binding-group change from the combined experiment returned
  graph RSS to its previous level. RTS maximum sampled residency was 138,888 bytes
  in all three builds. Total RTS memory changed from 6 to 7 MiB with the change.
- Recursive peak RSS stayed higher without the binding-group change. Restoring
  the integer dependency graph as well did not remove the increase. With a 4 MiB
  nursery, maximum sampled residency rose from 2.41 to 2.94 million bytes in
  the combined build. At 1 MiB it was slightly lower and at 8 MiB it fell from
  3.73 to 2.06 million bytes. Collection timing affects these observations.
  I could not attribute this peak to a single design.

**Recommended sequence.** Evaluate the group and visibility changes separately
with the large recursive and import cases. Try the parsed-let change next. Give
source locations their own migration and compare raw/file-aware diagnostics.
Keep catalog and graph edits independent so their performance can be judged in
isolation. Leave shared patterns for the next pattern feature. Re-run the full
repository checks and optimized measurements before adopting any batch.
