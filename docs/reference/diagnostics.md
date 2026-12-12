---
title: Diagnostics
description: Interpret stable Jazz error codes, warning categories, source labels, and severity behavior.
sidebar_position: 5
---

## Diagnostic model and code ranges

Jazz uses one structured diagnostic model for errors and warnings. Reports
carry effective severity, a stable code, origin, summary, source labels, notes,
and help. Warning promotion changes severity but keeps the `W####` code and
does not duplicate the report.

Type mismatch reports retain the expected and actual types until rendering.
Within these reports, unknown variables are named `t0`, `t1`, and so on in
first-occurrence order across both types. Repeated occurrences keep the same
name; unrelated inference allocations do not change the displayed names.
Names are local to each report. When a type pairs the same component with
itself for five or more levels, the summary gives the depth and component
once. For example, `<5 nested pairs of t0>` starts with `t0` and replaces the
current type `T` with `(T, T)` five times. The diagnostic retains the full type.

Syntax errors (`E0001`) preserve distinct merged expectations at the selected
failure location in stable order, together with the offending token or end of
input. The primary label covers the offending token's full source range; end of
input points after trailing whitespace and comments.

For an unbound, unqualified name (`E1001`) of at least four characters, Jazz
can suggest a single visible spelling one edit away. For example, `totla`
can suggest `total`. Suggestions preserve the trailing `!` effect marker and
never change which name the compiler resolves.

Inference errors can include enclosing operations such as “while checking
binding,” “while checking method,” and “while satisfying constraint.”
Contexts are ordered from the innermost operation outwards, with duplicate
contexts omitted. Adding context preserves a more specific primary location;
unlocated errors use the enclosing operation's location.

| Range           | Subsystem                                              |
| --------------- | ------------------------------------------------------ |
| `E0001`–`E0003` | syntax and Prelude preparation                         |
| `E1001`–`E1011` | name and semantic analysis                             |
| `E2001`–`E2021` | type inference and checking                            |
| `E3001`–`E3031` | runtime evaluation and host operations                 |
| `E4001`–`E4016` | module resolution, imports, and exports                |
| `E5001`–`E5006` | CLI, configuration, source input, profiles, and output |

Pattern coverage uses two strict type diagnostics:

| Code    | Meaning                                                                 |
| ------- | ----------------------------------------------------------------------- |
| `E2018` | a case or pattern lambda is non-exhaustive; the summary gives a witness |
| `E2019` | an entire arm is unreachable after earlier unguarded arms               |

Guarded arms never contribute to exhaustiveness or shadow later arms. A guarded
arm is still checked for reachability, so earlier unguarded arms can make it
report `E2019`. The compiler checks coverage after type inference succeeds for
the module, and reports one principal error per module. Missing witnesses are
deterministic. Excluding a redundant row can change which valid uncovered example
is reported.

An expression block without a terminal expression is rejected during checking
with `E2020`, at the block location. This includes empty blocks and blocks
whose last statement is a binding.

## Module build diagnostics

Each module is fully parsed and its source declarations prepared before its
dependencies are loaded. Dependency-ready modules are then resolved, checked and
emitted. A malformed importer is therefore rejected before its dependencies are
loaded. A rejected dependency blocks its importer's later name, export and type
checks; independent dependency branches can still be checked. An invalid ambient
Prelude stops a named-module build before its entry source is loaded.

Diagnostic ordering is not a language guarantee. A later source-loading or
frontend failure may terminate a build that has already checked earlier branches.
Public export validation follows name resolution; scope inventories are checked
before their bodies. Diagnostics retain their source locations and original
binding identities regardless of scheduling.

`E4015` covers unavailable or conflicting export selections, including re-exports.
Conflicting exports label the later selector and relate the earlier one.
Imported operator collisions use the existing import diagnostic families;
redeclaring or rebinding an imported operator is a surface validation error (`E1011`).
Diagnostics show authored operator spellings.

## Declaration validation

Competing local bindings, constructors and exposed methods are resolution errors
(`E1007`). Duplicate class and datatype names use `E1004` and `E2014`. Duplicate
signatures, parameters and method bodies are elaboration errors (`E1011`).
Elaboration also checks declaration placement, operator validity and source
order, and pattern-lambda arity. Fractional patterns are syntax errors (`E0001`).
A signature without a local binding uses `E1002`; signatures need not be adjacent
to their definitions. The old adjacency diagnostic `E1003` is retired.
Certain unconditional initialization cycles use `E2021`; demanded cycles that
are not rejected statically use runtime `E3021`.
Invalid implementation targets and overlapping heads report `E2009` after type
normalization. Overlap includes identical concrete heads and heads written using
both a numeric alias and its canonical width, such as `Int` and `Int64`.

An undetermined capability target uses the ordinary ambiguous-constraint diagnostic
(`E2009`), including qualified methods and stored method values. Qualifying a
method selects its class; a type annotation or explicit type application can
determine the target. Missing qualified class methods and missing implementation
method bodies use `E2015`.
The old analyzer codes `E1005` and `E1006` are retired and are not reassigned.
Each reference retains its occurrence range. A module stops at its first principal
error. Known unbound-name and initialization errors precede inference; headers
precede bodies, and inference checks dependencies before their users.
The first error need not have the earliest source location. Standalone entry
resolution supplies Prelude warning-use roots before Prelude checking, so a known
entry name or initialization error can precede a Prelude type error. A rejected
Prelude still prevents entry type checking and publication. Independent checked modules
continue, while a failed module, including the Prelude, blocks its consumers.
Ordinary warnings are suppressed for a failed module. Warning promotion on an
otherwise successful module retains its complete warning group.

## Warning categories and IDs

The warning catalog is:

| Code    | Token                   | Status                                                |
| ------- | ----------------------- | ----------------------------------------------------- |
| `W0002` | `shadowing-outer-scope` | emitted when enabled                                  |
| `W0003` | `unused-binding`        | emitted for unreachable lexical bindings when enabled |

`W0001` and the producerless `W0004` (`deprecated-syntax`) are retired. Their
numbers will not be reused. The retired category is not a configuration token. Competing value, constructor and exposed method declarations
in the same scope are unconditional `E1007` errors.

Unused-binding warnings follow references from scope results, public exports,
external uses, executed initializers and available method bodies. Self-reference
or mutual recursion alone does not make a function used. These warnings do not
remove code or prove that an initializer is free of effects.

Warnings are off by default. Syntax rejected by the parser is an error, not a
deprecation warning. CLI, environment, and config selection are described in
the [CLI reference](cli.md).

Shadowing checks cover ordinary bindings, lambda parameters and all pattern
binders, including as-patterns and nested patterns. An or-pattern reports once
for each logical binder. Promotion preserves its category and all labels.

## Source ranges

Source positions are one-based. Ranges have an exclusive end: `hello` at
column 1 occupies columns 1 through 5 and ends at column 6. Columns follow the lexer's display convention: wide Unicode
characters occupy two columns and other characters occupy one. Tabs advance
to the next 8-column tab stop. A multiline range records both its ending line and column.
Lexical ranges cover the original spelling, including quotes and escapes.
Expression and pattern ranges exclude trailing whitespace and comments;
list, tuple, and block nodes include their closing delimiter. Grouping
parentheses have no separate AST node, so the enclosed node retains its range.

An or-pattern root keeps the first alternative's start and extends through the
final alternative's consumed tokens. Individual alternative ranges stay intact.
A qualified constructor pattern starts at the constructor member and extends
through its arguments; the constructor name keeps its own member-token range.

Structured compiler locations preserve endpoints through lowering, module
qualification, and analysis. Synthetic locations may carry only a start position. Consumers can
use `sourceSpanEnd` to distinguish these from complete ranges. The command-line
renderer continues to print the primary start position. Missing-token errors at
end of input use the actual endpoint, including trailing whitespace and comments.
Literal-range errors use the literal location.

## Output and severity

Source spans render as `path:line:column`, using the positional path for a
standalone file and `<standalone>` for stdin. Cross-module diagnostics can
carry related locations. Compile errors suppress evaluation. Runtime errors
suppress the final rendered value. Warning-only runs still evaluate.

`E0004` and `E0005` are retired. Custom Preludes use ordinary binding and name
checking; kernel self-alias declarations have no special validation protocol.

Inactive codes `E2004`, `E2008`, `E2010`, `E3002`, `E3003`, `E3006`, `E3007`,
`E3008`, `E3016`, and `E3026` are retired and will not be reused. Malformed trusted
compiler products are compiler defects rather than source or runtime diagnostics.

Read and UTF-8 decoding failures use `E5004` for a positional source or stdin,
`E0003` for an explicitly selected Prelude, and `E4001` for a named module.
The first two produce status 2. Named module failures produce status 1.
Final CLI output failures use `E5006` and status 2. Reporting is best effort
when stderr itself cannot be written.

Callable marker diagnostics (`E1010`) use the explicit-reference rule described
in [Effect markers](../language/purity.md). A type error can stop the rest of a
module's checking, so secondary marker and coverage errors can be omitted. All
purity checks still apply to otherwise accepted programs, including unused bodies.
A marked scalar application receives `E2006` without an additional marker error.
Diagnostic contexts are attached at emission; precise primary locations take
precedence over enclosing fallback spans.
