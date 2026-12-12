# Jazz performance and profiling

Jazz has three complementary measurement layers. Use the layer that answers
the question instead of treating all of them as interchangeable:

| Layer          | Measures                                              | Stability                                      | Primary artifact                                |
| -------------- | ----------------------------------------------------- | ---------------------------------------------- | ----------------------------------------------- |
| Corpus budgets | Semantic Jazz work performed by the runtime           | Deterministic for a fixed program and compiler | Correctness-test result                         |
| `tasty-bench`  | Physical time for compiler and interpreter boundaries | Machine and environment dependent              | `results.csv` plus `environment.json`           |
| GHC profiling  | Physical behavior of the Haskell implementation       | Build, machine, RTS, and sampling dependent    | `.prof`, `.eventlog`, `.hp`, and RTS statistics |

A semantic construction count is not a byte-allocation count. GHC allocation
is cumulative allocation by the current Haskell compiler/interpreter, while a
heap profile shows live residency over time. A future native Jazz runtime will
need allocator-owned physical statistics of its own.

The commands below assume the repository root and its Nix development shell:

```bash
nix --extra-experimental-features 'nix-command flakes' develop
```

## Cache the development toolchain

Nix already reuses dependencies in `/nix/store`, downloading substitutes from
`https://cache.nixos.org` when available. Keep a development profile in this
checkout to protect its toolchain from garbage collection:

```bash
mkdir -p .nix-develop
nix --extra-experimental-features 'nix-command flakes' develop \
  --profile .nix-develop/default
```

For subsequent shells or commands, reuse that profile. `--inputs-from .` also
keeps Nix's shell lookup on this repository's pinned inputs:

```bash
nix --extra-experimental-features 'nix-command flakes' develop \
  --inputs-from . ./.nix-develop/default
```

Recreate the profile with the first command after changing `flake.lock`,
`flake.nix`, or Cabal dependencies. Source-only edits need no refresh. The
ignored `.nix-develop/` directory contains local profile links, not another
copy of the store. Removing it releases these roots for the next garbage
collection. Reusing one open development shell also avoids repeated Nix setup.

GitHub Actions uses SHA-pinned
[`cache-nix-action`](https://github.com/nix-community/cache-nix-action) to restore
the Nix store and its database. Compiler jobs save the prepared toolchain before
running tests, so later test failures do not discard dependency builds. Keys
separate operating systems, architectures, documentation tools, and compiler
inputs; unchanged toolchains reuse one snapshot. These caches accelerate setup
but do not skip verification or cache source-dependent `nix flake check` results.

Cabal caches separately retain `~/.cabal/store` and `dist-newstyle`. Their keys
include the commit, and their restore prefix matches the platform and dependency
inputs, so successful runs can save updated incremental build output. Profiling
build directories remain separate. Cache misses and eviction simply rebuild;
no external cache account, signing key, or additional write permission is needed.

## Bounded local verification

Run only one Cabal, Jazz, profiling, or Nix command at a time. The verification
scripts default Cabal jobs, Nix build jobs, and Nix cores to `1`; override the
defaults only when the machine has measured capacity. All three Cabal project
files enable the built-in semaphore, so GHC can share the selected `--jobs`
budget across modules and components:

```bash
JAZZ_CABAL_JOBS=4 bash scripts/ci/main-functional.sh
```

Test executables accept RTS options for measurement, for example
`cabal test stdlib-spec --test-options="+RTS -s"`. Choose test concurrency from
measured peak memory as well as CPU count. The queue workload's former
quadratic allocation is addressed below; its isolated live heap is much smaller
than cumulative allocation. CI retains one test worker so larger suites do not
compete for memory.

With no phase selection, `main-functional.sh` remains the authoritative main
gate: repository preflight, the ordinary Cabal build and complete test suite,
repository checks, and `nix flake check`. During a focused batch, select the
narrowest completed phase instead of restarting the whole gate after every
edit:

```bash
JAZZ_MAIN_PHASE=compiler bash scripts/ci/main-functional.sh
JAZZ_MAIN_PHASE=repository bash scripts/ci/main-functional.sh
JAZZ_MAIN_PHASE=nix bash scripts/ci/main-functional.sh
```

On a memory-constrained development machine, the low-memory phase runs the
compiler and repository phases serially and deliberately omits Nix:

```bash
JAZZ_MAIN_PHASE=low-memory bash scripts/ci/main-functional.sh
```

The script prints that omission so its receipt cannot be mistaken for complete
main or release evidence. Before publication, run exactly one fresh full
closeout after the final source change. Release candidates still require the
complete main, extended/profile, Nix build, packaging, website, determinism,
and artifact-validation gates through `scripts/ci/release-candidate.sh`.

If a long command goes quiet, inspect and keep waiting for that process. Do not
start a duplicate Cabal, Jazz, profiling, or Nix invocation merely because a
terminal session stopped displaying output.

## Correctness and semantic budgets

The corpus suite is the deterministic performance gate. It runs all `fast` and
`full` cases, verifies behavior, and enforces semantic upper bounds:

```bash
cabal test program-corpus-spec --test-show-details=failures
```

There is intentionally no wall-clock CI gate. The `fast` classification selects
cases eligible for benchmark smoke coverage; it does not weaken correctness
coverage. See [`programs/README.md`](programs/README.md) for the manifest and
budget authoring contract.

The full corpus includes six algorithmic profile anchors with deliberately
different runtime shapes:

- `n-queens` is branch- and pattern-heavy backtracking;
- `merge-sort` emphasizes recursive split/merge traversal and list allocation;
- `prime-sieve` is a long numeric/filtering workload;
- `fannkuch` emphasizes permutation allocation and prefix-reversal stacks;
- `tak` isolates recursive application and continuation depth; and
- `symbolic-differentiation` exercises recursive ADT construction,
  transformation, simplification, and evaluation.

All six participate in every corpus-backed benchmark boundary. Their manifest
ceilings come from deterministic runtime observations with bounded headroom;
they are full workloads and therefore do not lengthen the default fast smoke
selection.

## Benchmarks

The corpus benchmark groups have these boundaries. `source-preparation` replaces
the historical `parse-lower` ID and stops before normalizing resolution:

| Group                | Timed work                                                             |
| -------------------- | ---------------------------------------------------------------------- |
| `source-preparation` | Tokenize, parse shared source syntax and validate source-unit metadata |
| `compilation`        | Discover, resolve and check modules, then emit executable code        |
| `runtime`            | Allocate a fresh graph, execute prepared code and render its result    |
| `whole-program`      | Load the entry program through final runtime result                    |

Signature attachment and declaration identity preparation belong to name resolution.
Use `compilation` or `whole-program` to compare work across this boundary.

The former whole-program `analysis` group depended on a retained resolved graph.
It is retired; its workloads run under `compilation`. Historical `analysis` results
retain their original meaning and are not directly comparable to compilation.
Focused checking investigations use the existing per-module kernels and profiling
cost centres, without a second whole-program compiler coordinator.

Setup required by a narrower group is performed before its timed action, and
the result is forced before the sample ends. Runtime output is rendered once
for verification. The `runtime` group prepares executable code before timing;
`compilation` includes direct executable emission. There is no separate
checked-tree preparation pass. The former `module-preparation` name described
complete compilation and has been removed; old measurements retain their original labels.

For runtime changes, obtain the executable with `compiledExecutable` before
timing `interpretExecutableProgram`. Compilation prepares addresses, captures,
and evidence. Every interpreter call initializes a fresh invocation. Render an
already computed value separately. Force execution results without rendering or
traversing captured environments. Keep the composite measurement for comparison,
and use RTS allocation, GC and retained-heap measurements alongside timings.
Keep the relevant escaped values alive across a full GC when investigating
lifetime leaks.

Smoke mode executes one fast case
for every group once without collecting meaningful timing:

```bash
cabal bench jazz-bench --benchmark-options='--jazz-smoke'
```

### Haskell and Jazz list traversal

Both the CLI and benchmark runner accept `--list-implementation=haskell|jazz`.
The default uses the current Haskell map/filter kernels. The Jazz alternative
uses ordinary functions and list pattern matching for traversal, calling the
existing prepend/reverse primitives for construction (the reverse choice follows
`--stdlib-implementation` when that switch is provided). Prelude's list `map` and
`filter` and qualified `List::map`/`List::filter` all follow the choice. Other
collections' implementations are unchanged. CLI Jazz selection requires the
bundled Prelude; explicit, environment-selected and disabled Preludes are rejected.

The choice changes map/filter bindings in the owned embedded Prelude and a List
module whose entire source matches the bundled standard library, before checking.
Custom modules are unchanged. Both modes check the same Prelude traversal
definitions, and execution has no backend branch. Haskell mode retains direct
kernel bindings; unused Jazz functions remain deferred.
Benchmark `environment.json` records both implementation switches in its arguments,
including the default. Keep it the same across a comparison unless this flag is
the variable under investigation; do not rebase default corpus semantic budgets
to accommodate the intentionally more expensive Jazz traversal.

For an ordinary timing/allocation comparison, run the same case in both modes:

```bash
for implementation in haskell jazz; do
  cabal bench jazz-bench --enable-optimization=2 --jobs=1 \
    --benchmark-options="--environment-label=list-local --list-implementation=$implementation --jazz-case=text-processing --pattern=runtime --time-mode=cpu +RTS -T -RTS"
done
```

For one complete-program execution per mode and raw Speedscope-loadable `.prof`
files, use the CLI with the late-inline hotspot build. The installed benchmark
runner samples repeatedly and does not support `-n`; the CLI runs the program once:

```bash
mkdir -p profile-results/list-implementations
for implementation in haskell jazz; do
  cabal run jazz --enable-optimization=2 --jobs=1 \
    --project-file=cabal.project.profile-hotspots \
    --builddir=dist-newstyle-profile-hotspots-late-inline \
    --ghc-options=-fprof-late-inline -- \
    --run --list-implementation="$implementation" --entry-module Main \
    --module-root programs/prime-sieve --module-root jazz/stdlib \
    +RTS -pj -poprofile-results/list-implementations/prime-sieve-$implementation -RTS
done
```

This produces `prime-sieve-haskell.prof` and `prime-sieve-jazz.prof`. Prime sieve
exercises filter; use the `programs/n-queens` or `programs/fannkuch` module root
to exercise map, or `programs/text-processing` for a smoke comparison. Only programs that actually call
list map/filter are affected. Keep profiling builds separate from ordinary builds
and run modes sequentially. These GHC files show Haskell interpreter stacks and
physical samples; they do not add Jazz function names to GHC cost centres.

To see the Jazz function names directly, add `--list-implementation=jazz` to a
CLI invocation with `--runtime-profile=PATH`. Its semantic profile names the
`__prelude_listMapFrom`/`__prelude_listFilterFrom` loops and counts interpreter
work rather than physical time. Full semantic profiles retain every call event;
use the raw GHC `.prof` route above for large physical profiling runs.

### AST root access

The `root-access` benchmark group measures the root getters and updates
for 2,000 expressions, patterns and statements. Inputs are fully evaluated before
timing; update results are fully evaluated so ordinary AST output allocation is
included. Run it with the optimized compiler and allocation statistics enabled:

```bash
cabal bench jazz-bench --enable-optimization=2 --ghc-options=-rtsopts \
  --benchmark-options='--pattern=root-access --time-mode=cpu +RTS -T -RTS'
```

Read results isolate root access. Update results also include the cost of
forcing the updated tree, so check the NFData instances when allocation changes.
Measure whole-compiler performance and retained heap separately.

### Checking a match after an edit

The `match-edit` group checks complete matches with 128, 512 and 1,024
constructors alongside the same inputs with a removed, duplicated or guarded
first arm. Each sample checks one prepared source without the Prelude, verifies
the diagnostic codes and forces the rendered reports. The cases measure
independent checks, with no cache shared between edits.

```bash
cabal bench jazz-bench --benchmark-options='--pattern=match-edit --time-mode=cpu'
```

### Generated compiler scale cases

Compiler-scale cases are generated in memory and are opt-in, so the ordinary
repeated corpus tree and extended benchmark workload remain unchanged. Smoke
mode still executes one case per boundary. The retired diagnostic-chain
benchmark depended on invalid resolved trees; known term errors are now rejected
during resolution. The registered case
families isolate these growth curves:

| Scenario                          | Stable case sizes                   | Timed groups                              | Exact result or artifact            |
| --------------------------------- | ----------------------------------- | ----------------------------------------- | ----------------------------------- |
| Sequential polymorphic bindings   | 64, 128, 256, 512                   | `compilation`                             | `(42, True)`                        |
| Repeated pair types               | 10, 12, 14, 16 definitions          | `compilation`                             | `1`                                 |
| Constructor alternatives          | 128, 256, 512, 1024 arms            | `compilation`                             | `1`                                 |
| Wide module fanout, width 16      | 8, 16, 32, 64 modules               | `compilation`, `whole-program`            | `0`                                 |
| Wide module fanout, width 1       | 64, 128, 256, 512                   | `compilation`, `whole-program`            | `0`                                 |
| Shared-interface fanout, width 16 | 16, 32, 64, 128 modules             | `compilation`, `whole-program`            | `0`                                 |
| Resolver fact-rich declarations   | 16, 32, 64, 128 groups              | `compilation`                             | `Token`                             |
| Wide constructor applications     | 32, 64, 128, 256 fields             | `compilation`, `runtime`, `whole-program` | `(<function>, (0, midpoint, last))` |
| Capability candidate width        | 16, 32, 64, 128 candidates          | `compilation`, `runtime`, `whole-program` | last candidate index                |
| Host-free opaque environments     | 64, 256, 1024, 4096 bindings        | `runtime`, `whole-program`                | `1`                                 |
| Recursive components              | 16, 32, 64, 128 groups              | `compilation`                             | `(1, True)`                         |
| Forward binding chains            | 128, 256, 512, 1024                 | `compilation`                             | chain length minus one              |
| Constrained signatures            | 32, 64, 128, 256                    | `source-preparation`, `compilation`       | `(1, True)`                         |
| Deferred constraint bursts        | 128, 256, 512, 1024                 | `compilation`                             | exact result list                   |
| Deep nested lambdas               | 16, 32, 64, 128 levels              | `compilation`, `whole-program`            | `(1, depth)`                        |
| Large declared operator tables    | 16, 32, 64, 128 symbols             | `source-preparation`                      | parses and prepares source metadata |
| Nested expression blocks          | 16, 32, 64, 128 levels              | `source-preparation`                      | parses and prepares source metadata |
| Ambiguous case-arm pipe bodies    | 64, 128, 256, 512 terms             | `source-preparation`                      | one unassociated body chain         |
| Exact long token streams          | 1,024, 4,096, 16,384, 65,536 tokens | `source-preparation`                      | exact token count                   |
| Identifier token streams          | 1,024, 4,096, 16,384, 65,536 tokens | `source-preparation`                      | exact token count                   |
| Literal token streams             | 1,024, 4,096, 16,384, 65,536 tokens | `source-preparation`                      | exact token count                   |
| Nested runtime applications       | 64, 128, 256, 512 levels            | `runtime`                                 | `7`                                 |
| Runtime import width              | 64, 128, 256, 512 exports           | `runtime`, `whole-program`                | `7`                                 |

Case identifiers encode the controlling size, for example
`sequential-polymorphic-bindings-0064` and
`wide-module-fanout-0008x0016`; the final field is the interface width, so
`wide-module-fanout-0064x0001` isolates dependency lookup with minimal rebasing.
`shared-interface-fanout-0016x0016` makes every dependent module import the
same interface, isolating repeated dependency rebasing and cache reuse.

Compare `repeated-pair-types-0010` through `repeated-pair-types-0016` to
measure type expansion. Two more definitions quadruple the number of leaves
in the expanded result without executing the functions. Compare
`constructor-alternatives-0128` through `constructor-alternatives-1024`
to measure checking a complete enumeration as the number of arms doubles.
Check CPU, allocated bytes and peak RSS separately for each size. Warm
compilation runs can reuse resolution of the default bundled Prelude within
one process. Use fresh processes when measuring startup.

List one generated case with:

```bash
cabal bench jazz-bench --jobs=1 \
  --benchmark-options='--jazz-scale-case=sequential-polymorphic-bindings-0064 --list-tests'
```

The unrecorded leaves are stable, such as
`compiler-scale.compilation.sequential-polymorphic-bindings-0064`. Repeat
`--jazz-scale-case=ID` to select a comparable curve, and add an environment
label to record the ordinary `results.csv` and `environment.json` pair:

```bash
cabal bench jazz-bench --jobs=1 \
  --benchmark-options='--environment-label=compiler-scale-local --time-mode=cpu --jazz-scale-case=sequential-polymorphic-bindings-0064 --jazz-scale-case=sequential-polymorphic-bindings-0128 --jazz-scale-case=sequential-polymorphic-bindings-0256 --jazz-scale-case=sequential-polymorphic-bindings-0512 +RTS -T -RTS'
```

Generated selectors cannot be combined with `--jazz-case` or `--jazz-smoke`.
The semantic tests compile and evaluate the smallest runtime-capable case and
assert exact output. Parser-only families traverse the real lexer, parser, and
lowerer, and the smallest long-stream case asserts its exact token count.
Physical time, cumulative allocation, and maximum residency remain recorded
evidence rather than deterministic thresholds. Use
`+RTS -T -RTS` when the optimized CSV must include `Allocated`, `Copied`, and
`Peak Memory` columns; the captured environment records the `-T` configuration
so comparisons cannot silently mix it with a timing-only run.

List the registered tree or select cases and a Tasty pattern:

```bash
cabal bench jazz-bench --benchmark-options='--list-tests'
cabal bench jazz-bench \
  --benchmark-options='--jazz-case=identifier-classifier --pattern=runtime'
```

An ordinary unlabelled run is useful for exploration but does not own durable
results. To record results, provide an environment label:

```bash
cabal bench jazz-bench \
  --benchmark-options='--environment-label=m1-local --time-mode=cpu'
```

This writes an ignored directory under
`benchmark-results/<label>/<run-id>/` containing `results.csv` and
`environment.json`. `--result-root=PATH` changes the root, and repeated
`--jazz-case=ID` options restrict the recorded case set. Smoke mode cannot
write durable results.

The environment document records the Git revision and dirty state, corpus and
selected cases, tool/package versions, operating system, architecture, CPU
identity, build mode, RTS capabilities and arguments, benchmark arguments, time
mode, and timestamp. Git, Cabal, and CPU probes use explicit
available/unavailable facts, so packaged trees and minimal CI images still
produce results without inventing metadata. Before comparing CSV files, require
the metadata to agree on schema, environment label, corpus, selected cases,
tool/package versions, platform, CPU, build mode, RTS configuration, and time
mode. Compare these fields in the emitted JSON before interpreting a timing
difference; the benchmark runner does not enforce compatibility. A timestamp
or Git revision difference identifies runs but does not by itself change
measurement compatibility.

Use several samples, inspect variance, and reproduce a suspected regression on
the same quiet machine. Benchmark timing is evidence, not a deterministic test
expectation.

### Focused standard-library cases

The corpus includes five fast cases that isolate common library workloads
without reducing them to single-call microbenchmarks:

| Case                    | Intended performance shape                                                                  |
| ----------------------- | ------------------------------------------------------------------------------------------- |
| `word-frequency`        | Repeated insertion-ordered `Dictionary` lookup and update over tokenized Unicode text       |
| `sorted-index`          | AVL `Map` and `Set` construction followed by ascending traversal and boundary queries       |
| `queue-traversal`       | Persistent FIFO enqueue/dequeue during breadth-first traversal                              |
| `text-processing`       | Multiple scalar-aware text passes, including splitting, searching, replacement, and padding |
| `collection-boundaries` | Collection construction and consumption across module abstraction boundaries                |

Record the complete focused set on one machine with:

```bash
cabal bench jazz-bench \
  --benchmark-options='--environment-label=stdlib-local --time-mode=cpu --jazz-case=word-frequency --jazz-case=sorted-index --jazz-case=queue-traversal --jazz-case=text-processing --jazz-case=collection-boundaries'
```

The collection contracts predict different growth curves. `Dictionary` is an
insertion-ordered association list, so key lookup and updates are linear in the
number of distinct keys. `Map` and `Set` use balanced trees, so key operations
are logarithmic and ordered materialization is linear. `Queue` uses front and
rear lists, giving amortized constant-time enqueue/dequeue and linear
materialization. Whole-text transforms are linear in the scalar input and
output they traverse, except that repeated transformations necessarily make
repeated passes.

Use semantic statistics to explain a timing change before attributing it to
host noise. For example, more `methodApplications` in `sorted-index` can
indicate extra comparisons, while more `listCellsConstructed` in
`text-processing` can indicate an avoidable intermediate representation.
`bindingsCaptured` counts references selected by executable capture plans. Each
dictionary or factory reference counts once; it does not measure the size of its
method table or the physical heap it retains. The
case-specific ceilings in `programs/corpus.json` are deterministic regression
guards; recorded machine timings remain evidence and are not universal
pass/fail thresholds.

### Queue return-value sharing

The 50,000-element build/drain case in
`test/Jazz/Compiler/Stdlib/LinearCollectionsTests.hs` exposed repeated copying
of persistent list tails. Return-value integer defaulting walked lists even
when their concrete runtime type hints had already checked every element.
The September 22 fix reused already checked lists. The September 28 runtime
simplification subsequently removed general runtime hints and recursive
defaulting entirely; the historical measurements below describe the earlier fix.

Measurements on 2026-09-22 used the same aarch64 macOS machine, pinned GHC
9.14.1, Cabal's ordinary `-O1` build, and `+RTS -s`, with runtime observation
disabled. Baseline code was `3bc22e6d`. These are individual runs, not portable
performance thresholds. GB and MB below are decimal units.

| Queue elements | Allocated before (GB) | Allocated after (GB) |
| -------------- | --------------------- | -------------------- |
| 1,000          | 0.293                 | 0.197                |
| 4,000          | 2.196                 | 0.525                |
| 8,000          | 7.909                 | 0.962                |
| 50,000         | 285.506               | 5.553                |

For 50,000 elements, the ordinary CLI run decreased from 136.1 to 1.4 seconds
elapsed and from 15.1 to 9.7 MB maximum live residency. The pure driver used by
the tests independently decreased from 285.508 to 5.552 GB allocated and from
15.1 to 6.0 MB maximum live residency, with a fixed `-M512m` ceiling in both
runs. Both paths returned `(50000, 1250025000)`. The earlier report of tens of
gigabytes of live queue memory was not reproduced on this baseline; the
confirmed problem was quadratic cumulative allocation and GC copying.

To reproduce, copy the test's build/drain source into a temporary `Main.jz`,
rename its module to `Main`, and change only the element count between runs:

```sh
cabal build exe:jazz --jobs=1
"$(cabal list-bin exe:jazz)" --run --entry-module Main \
  --module-root /path/to/queue-probe --module-root jazz/stdlib +RTS -s -RTS
```

Compare identical source, build, and RTS settings. The standard-library suite
retains behavioral coverage for FIFO order, persistent versions, and the full
50,000-element workload; physical memory and elapsed time remain measurements.

## Jazz runtime statistics

Runtime observation JSON uses schema version 2. Operators now contribute ordinary
function and method calls; there is no separate operator-application counter.

Runtime observation is opt-in and implemented inside the Jazz evaluator. The
ordinary disabled path does not collect counters or profile events. Statistics
are printed to stderr so successful program stdout is unchanged:

```bash
cabal run jazz -- --run --runtime-stats first.jz
cabal run jazz -- --run --runtime-stats=json first.jz
```

For a corpus module graph, include both its case root and the standard-library
root:

```bash
cabal run jazz -- \
  --run \
  --entry-module Main \
  --module-root programs/identifier-classifier \
  --module-root jazz/stdlib \
  --runtime-stats=json
```

The report includes evaluator transitions; forced values; applications by
callable kind; current and maximum continuation depth; closures and captured
bindings; list, tuple, and saturated ADT construction; pattern attempts,
matches, and bindings; builtin and host calls; and deferred-cache outcomes.
These are logical operations. They do not report Haskell bytes, GC time, or
live heap.

Successful and runtime-failed evaluations produce reports; a runtime failure is
marked failed and contains work collected before failure. Compilation failure
does not start evaluation and therefore has no runtime report.

The September 28 machine rewrite made annotation unwrapping and deferred forcing
explicit controls. The integration audit recorded 3,811 force controls for
symbolic differentiation, 930,788 for Tak, and 8,172 for tree transformations.
Those results fit the earlier ceilings of 4,000, 1,030,000, and 9,000, which are
restored. These limits track interpreter work.

The earlier operator-to-function migration rebased exceeded corpus and parser work
ceilings from measured runs, with 10% headroom rounded up to two significant
digits; unchanged ceilings remain in place. Ordinary dispatch includes
dictionaries, closures, and kernel calls that the old operator path bypassed.
For example, merge-sort now
records 449,432 evaluator transitions and 60,016 applications; prime-sieve records
197,348,007 transitions and 27,082,319 applications. These counts describe the
interpreter's work, not elapsed-time ratios. Corpus outputs and the independent
list-allocation, tree-shape, and stack-safety contracts remain checked.

## Deterministic Jazz semantic flame graphs

Write a Jazz-level semantic profile with:

```bash
mkdir -p profile-results
cabal run jazz -- \
  --run \
  --runtime-profile=profile-results/jazz-program.speedscope.json \
  first.jz
```

The file follows Speedscope's evented JSON schema. Open it in Speedscope to see
Jazz callables and their deterministic nesting. Its unit is `none`, and event
positions are evaluator work units rather than time samples. Repeating the same
program produces byte-identical profile bytes. A failed runtime produces a
balanced, explicitly incomplete profile for the work completed before failure.
Calls retain their defining callable identity through aliases. Genuine tail
transfers close the caller's live frame before entering the callee; necessary
work such as binding completion remains pending. Live tail-call depth is bounded,
while the complete event history still grows with the number of calls.

`--runtime-stats` and `--runtime-profile` may be enabled together. Profile write
errors are CLI failures rather than silently discarded data.

## GHC stage and hotspot profiling

GHC profiling answers questions about the Haskell implementation, including
time, byte allocation, garbage collection, live heap, and compiler-stage
hotspots. Profiling builds use isolated build directories because their objects
are not compatible with the ordinary build.

The stage preset keeps automatic cost centres off and exposes the stable Jazz
compiler-stage annotations. Create a JSON cost-centre profile, RTS allocation
summary, and eventlog for one fast case:

```bash
mkdir -p profile-results/ghc-stages
cabal bench \
  --project-file=cabal.project.profile-stages \
  --builddir=dist-newstyle-profile-stages \
  jazz-bench \
  --benchmark-options='--jazz-smoke --jazz-case=identifier-classifier +RTS -sprofile-results/ghc-stages/identifier-classifier.stats -pj -poprofile-results/ghc-stages/identifier-classifier -l -olprofile-results/ghc-stages/identifier-classifier.eventlog -RTS'
```

The JSON `.prof` file is directly loadable by Speedscope. Unlike the Jazz
semantic profile, it describes sampled Haskell cost-centre stacks, has physical
time/allocation data, and varies between runs. The eventlog includes RTS/GC
events and paired user markers named
`jazz-stage:<stage>:begin`/`jazz-stage:<stage>:end` around forced IO phase
boundaries. Pure sub-stages retain the same stable names as manual SCC frames in
the `.prof` file; they do not manufacture eventlog intervals by changing pure
compiler APIs or evaluation order.

Eventlog intervals include the following:

| Stage                | Boundary                                                       |
| -------------------- | -------------------------------------------------------------- |
| `source-loading`     | Read one named module source candidate                         |
| `module-resolution`  | Resolve a prepared source against already-available interfaces |
| `module-compilation` | Check a resolved module and lower it for executable builds     |
| `evaluation`         | Execute one linked program and finish its runtime observations |
| `host-operation`     | Invoke a validated host effect                                 |

Lexing, parsing, and source preparation precede the module-resolution interval.
Use the stage `.prof` file for pure cost centres such as `lexing`, `parsing`,
`type-inference`, `constraint-solving`, `validation`, `core-emission`, and
`diagnostic-rendering`. Validation covers late purity, pattern coverage, and
warning completion. Inference still collects the facts those checks consume.
Nested intervals and cost centres contribute to their parents' inclusive totals.
Profiling builds additionally force selected phase results at the marker boundaries.
For discovery below those stable frames, use the late-cost-centre hotspot
preset:

```bash
mkdir -p profile-results/ghc-hotspots
cabal bench \
  --project-file=cabal.project.profile-hotspots \
  --builddir=dist-newstyle-profile-hotspots \
  jazz-bench \
  --benchmark-options='--jazz-smoke --jazz-case=identifier-classifier +RTS -pj -poprofile-results/ghc-hotspots/identifier-classifier-hotspots -RTS'
```

Internal worker names may change in this profile; use the manual stage profile
for stable comparisons and the hotspot profile to locate implementation detail.

### More detailed interpreter profiles

The interpreter has named `runtime:*` SCCs for transition execution, expression
dispatch, lexical lookup, binding forcing, callable/closure entry, continuation
resumption and construction, closure capture, environment extension, pattern
selection, dictionary resolution/application, and scope allocation. These
annotations are ignored in ordinary builds. In profiling builds they retain
meaningful operation names when optimization otherwise charges inlined work to a
broad caller or exposes generated worker names. Inclusive costs include child
operations; do not sum overlapping frames.

For a short workload, request a finer time-sampling interval by adding
`-V0.0001` to its RTS arguments (100 microseconds instead of the profiling
default of 1 millisecond). Verify the actual `tick_interval` in the JSON profile
and use a CPU-bound control to check delivered sampling: the operating system
can limit timer resolution. More samples improve statistical precision, while
annotations improve attribution. Neither reconstructs work that optimization
removed. Sampling and SCCs can add overhead or inhibit optimization, so use an
ordinary optimized build for performance comparisons. Preserve `-O2` and the
chosen late-inline flags when comparing diagnostic profile sets.

For profiles excluding benchmark orchestration, call `Driver.runModuleGraph`
from a standalone runner. Materialize manifest data and generated inputs before
`GHC.Profiling.startProfTimer`, render the final result inside the sampled call,
and validate outputs after `stopProfTimer`. Pass
`--no-automatic-time-samples -pj` and compile runner/input helpers without
automatic cost centres. Do not precompile the program in setup. Disable the
`profiling-workflow` flag for this build so profiling-only driver wrappers and
full-product forcing do not change the production path. Time sampling can be
paused; allocation accounting remains cumulative. Keep raw profiles and the
runner/build provenance together. The local
`profile-results/2026-10-09-current-compiler-only/` collection follows this route;
the previous `profile-results/2026-10-08-detailed-compiler-only/` collection is
preserved for historical comparison.

In Speedscope, use **Left Heavy** to find expensive stacks and **Sandwich** to
inspect callers and callees. Select time or allocation from the imported profile
group, and focus `compiler-and-interpreter` for the direct runner's work subtree.
GHC JSON profiles aggregate cost-centre stacks without execution chronology, so
Time Order is not an execution timeline. Allocation means bytes allocated, not
live or peak memory. The frames describe the Haskell implementation, not each
Jazz function. See the [GHC profiling guide](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/profiling.html)
and [Speedscope's Haskell importer discussion](https://github.com/jlfwong/speedscope/pull/183).

Generate a live-heap profile separately so profiling modes do not distort each
other:

```bash
cabal bench \
  --project-file=cabal.project.profile-hotspots \
  --builddir=dist-newstyle-profile-hotspots \
  jazz-bench \
  --benchmark-options='--jazz-smoke --jazz-case=identifier-classifier +RTS -hc -i0.001 -poprofile-results/ghc-hotspots/identifier-classifier-heap -RTS'
```

This produces an `.hp` file grouped by cost-centre stack. Other GHC heap
breakdowns can group by closure description, type, retainer, biography, or
module when a particular investigation needs them. Heap samples show what
remains live; they do not replace the cumulative allocation total in `-s` or
`-pj` output.

All generated benchmark and profile artifacts are ignored. Keep a useful result
with the review or external benchmark record that motivated it, not in the
source distribution.

### Haskell and Jazz standard-library operations

`--stdlib-implementation=haskell|jazz` selects the requested group independently
of the list map/filter switch. It covers List reverse (including internal Prelude
reversals), Text length/equality/concat/fromChars, Prelude hd/tl, Boolean equality
and show, and Char isHexDigit. The default retains Haskell kernels. Both switches
are consumed by every benchmark stage and recorded explicitly in environment
metadata. Either Jazz selection requires the bundled Prelude. The owned List,
Text and Char sources are matched in full before selecting bindings; edited or
custom modules pass through unchanged.

The Jazz alternatives use the same interpreter, ordinary functions and existing
storage/scalar primitives. List length/equality and Boolean not already use Jazz.
Numeric operations, character equality/ordering, text uncons/append/appendChar,
list prepend, and rendering of other scalar types remain Haskell. Nonempty hd/tl
use pattern matching; empty branches call their native error kernels to preserve
E3009/E3010 and messages. Error spans can refer to these Jazz helper bodies.
Unicode character counting and ASCII-only hexadecimal recognition are preserved.

Jazz concat and fromChars fold append/appendChar over their inputs. Packed text
append copies the growing accumulator, so these routes can do quadratic copying
instead of the native bulk traversal. They intentionally expose this cost and
ordinary interpreter work; they are experimental comparison implementations.
The added unused definitions are checked/prepared in both modes, so their shared
setup cost is not zero. Semantic profiles verify actual Jazz helper calls and
native-kernel bypass; GHC profiles still show physical Haskell interpreter stacks.

For an ordinary whole-program comparison while keeping map/filter in Haskell:

```bash
for implementation in haskell jazz; do
  cabal bench jazz-bench --enable-optimization=2 --jobs=1 \
    --benchmark-options="--environment-label=stdlib-local --stdlib-implementation=$implementation --list-implementation=haskell --jazz-case=text-processing --pattern=whole-program --time-mode=cpu +RTS -T -RTS"
done
```

Use `--list-implementation=jazz --stdlib-implementation=jazz` to select both
groups. For one execution and raw late-inline `.prof` files per mode:

```bash
mkdir -p profile-results/stdlib-implementations
for implementation in haskell jazz; do
  cabal run jazz --enable-optimization=2 --jobs=1 \
    --project-file=cabal.project.profile-hotspots \
    --builddir=dist-newstyle-profile-hotspots-late-inline \
    --ghc-options=-fprof-late-inline -- \
    --run --stdlib-implementation="$implementation" --list-implementation=haskell \
    --entry-module Main --module-root programs/text-processing --module-root jazz/stdlib \
    +RTS -pj -poprofile-results/stdlib-implementations/text-processing-$implementation -RTS
done
```

These commands produce `text-processing-haskell.prof` and
`text-processing-jazz.prof` for Speedscope. Keep builds, inputs, RTS settings and
the map/filter choice fixed; run modes sequentially. Default corpus budgets remain
unchanged and are not comparison limits for the deliberately expensive Jazz mode.

The per-module `module-compilation` profiling stage covers checking and lowering
(formerly `analysis`). `type-inference` now excludes late purity/coverage and
warning completion, attributed to `validation`; it still includes fact collection
during inference. Historical internal region totals have different boundaries.
