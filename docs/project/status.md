---
title: Project status
description: See the implemented, partial, and planned Jazz language and compiler capabilities.
sidebar_position: 1
---

Updated: 2026-10-08

Jazz is experimental and pre-1.0. This matrix separates implemented behavior
from partial areas and planned work.

| Area                                                                  | Status      | Evidence                                                              |
| --------------------------------------------------------------------- | ----------- | --------------------------------------------------------------------- |
| Source, literals, bindings, lambdas, blocks, and operators            | Implemented | [Language overview](../language/overview.md)                          |
| Direct and mutual recursion                                           | Implemented | [Bindings and functions](../language/bindings-and-functions.md)       |
| Operator functions and Boolean `not`                                  | Implemented | [Operators](../language/operators.md)                                 |
| ADTs, typed patterns, ordered cases, and guards                       | Implemented | [ADTs and patterns](../language/algebraic-data-types-and-patterns.md) |
| Static exhaustiveness and unreachable-arm analysis                    | Implemented | [Control flow](../language/control-flow.md)                           |
| Type inference, signatures, generic named types, and numeric widths   | Implemented | [Types and signatures](../language/types-and-signatures.md)           |
| Modules, qualified classes, re-exports, operator imports, and cycles  | Implemented | [Module resolution](../reference/module-resolution.md)                |
| Interpreter, stable rendering, runtime hosts, and observations        | Implemented | [Runtime values](../reference/runtime-values.md)                      |
| Bundled Prelude and explicit-import collection, text, and I/O modules | Implemented | [Standard library](../standard-library/overview.md)                   |
| Structured errors and opt-in warning policy                           | Implemented | [Diagnostics](../reference/diagnostics.md)                            |
| Generic capabilities, constructor kinds, defaults, and superclasses   | Implemented | [Capabilities](../language/capabilities.md)                           |
| Name-based effect-marker checks                                       | Partial     | [Effect markers](../language/purity.md)                               |
| Self-hosting (deferred)                                               | Planned     | [Roadmap](roadmap.md)                                                 |
| Native code generation, linking, and runtime                          | Planned     | [Roadmap](roadmap.md)                                                 |
| Stable releases, package ecosystem, and language server               | Planned     | [Roadmap](roadmap.md)                                                 |

`Partial` means that working, tested behavior has an explicit boundary.
Effect markers use the current name-based rules; full effect typing is future work. Ordinary execution uses the Haskell
compiler and prepared-code interpreter. The former Jazz-authored frontend and
its comparison harnesses have been removed; the Jazz standard library remains.
Self-hosting requires a new execution goal and design; native compilation is
also deferred.

The Haskell compiler supports alias-qualified class methods, constraints, and
impl heads.

Coherence checking reuses a certificate covering the complete implementation
environment before checking individual buckets. Combining independently
certified imports still checks newly visible pairs for overlapping implementations.

Interpreter transitions select expression locations when constructing the next
machine, avoiding a second update in the execution loop. Continuations retain
the parent location for diagnostics; interruption and observation behavior is
unchanged.

The CLI and benchmark runner offer independent Haskell/Jazz implementation
comparison switches for list map/filter and selected list, text, Boolean and
hexadecimal helpers. Haskell remains the default; see the
[CLI reference](../reference/cli.md) for scope and limits.

GHC profiling builds include named interpreter operation annotations for more
detailed time and allocation attribution. Ordinary builds ignore these
annotations; runtime behavior is unchanged. See the
[performance guide](https://github.com/Un3qual/jazz/blob/main/PERFORMANCE.md#more-detailed-interpreter-profiles).
