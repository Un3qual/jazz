---
title: Module resolution
description: Reference module-to-file mapping, graph traversal, imports, exports, and module diagnostics.
sidebar_position: 3
---

`A::B` maps to `A/B.jz` below each ordered module root. Candidate paths are
lexically normalized and deduplicated while preserving root order. Zero
matches produce `E4001`; more than one distinct match produces `E4002`.
A failed read also produces `E4001`, with the path and underlying reason, even
if another root contains a readable match. Physical filesystem aliases remain
distinct candidate paths.

Resolution performs a deterministic depth-first traversal. Imports are
deduplicated and visited in ascending structural path order, independent of source
order. Path segments compare directly, so `A::B` precedes `A1`.
Completed modules are reused. A module already on the active stack produces
`E4003` with the minimal cycle, the closing import as its primary location,
and earlier cycle edges as labeled context. Source parse failures, including
multiple module wrappers in one file, use `E4004`. A missing module declaration
uses `E4005`, and a declaration/path mismatch uses `E4006`. The final graph is
dependency-first.

The loader parses each module once, including its body, then loads dependencies
from the parsed imports. Elaboration associates operator chains using
source-ordered fixities while constructing core. Body syntax errors therefore precede
dependency failures. Ordinary modules, standalone scripts and ambient Prelude
sources all resolve their body before selecting public exports; type checking
follows export selection. A facade cycle
is an ordinary module cycle.

Every imported or entry-module source must have a module declaration matching
the requested path exactly. Standalone scripts and the separately supplied
ambient Prelude may remain headerless. Identity follows that declared nominal
path; the loader does not merge physical filesystem aliases.

## Import binding

Imports form a prefix before other module statements. Their selected names and
implementations are available throughout the module body, together with local
values, constructors, types and classes. Imports cannot appear inside expression
blocks. Local operator fixities still precede their uses during elaboration.

- `import A::B.` exposes public values, constructors, type identities, and
  capabilities unqualified.
- `import A::B (x, y).` exposes every public namespace matching each selected
  name, including abstract types; `((%%), x)`
  can select a custom operator alongside ordinary names.
- `import A::B as Alias.` exposes public values, constructors, type identities,
  and classes only through `Alias::name`. A public class method is referenced
  as `Alias::Class::method`.

Aliases and symbol lists are mutually exclusive. Values and constructors share
one expression-name collision domain. Types and classes have separate namespaces.
Repeated imports of the same original declaration are compatible; distinct
declarations conflict. User-facing import collision and visibility diagnostics
use `E4007`–`E4009` and `E4011`–`E4014`. Module export-list
validation uses `E4015`; invalid entry paths and imports through loader-free
entry points use `E4016`.

Module header lists are allowlists. Typed selectors include `value name`,
`type Name`, `type Name(..)`, selected type constructors,
`constructor Name`, and `class Name`. Bare selectors select public entries of
the same spelling across namespaces. For example, importing `Token` selects both
a public type `Token` and a constructor `Token`, but does not select a differently
named constructor `MakeToken`. Selectors can choose local declarations
or visible imports; local declarations take precedence per namespace. Qualified
selectors such as `value Alias::name`, `type Alias::T(..)`, and `class Alias::C`
select that alias's public view. `(Alias::%%)` selects a custom operator value.
Export selectors cannot rename declarations. Omitted lists export owned ordinary
declarations; imports and custom operators require explicit selection. `()` exports none. Selecting `class Name` includes the class's ordinary method values;
`value method` can select one method without exposing its class name. Supporting
class and type metadata remains available to check those values and instances.
A module exporting `()` still supplies its implementations when imported.

Each module is checked against explicit dependency interfaces. During
execution, dependencies establish their exported bindings without evaluating
top-level initializers or expression statements. A demanded dependency binding
initializes once and retains its definition environment. Import aliases and
re-exports share that original cell. Only entry-module expressions produce the
program result; an empty entry has no terminal result. Ambient Prelude expressions
do not run in module mode, even when the entry is an ordinary module named
`Prelude`. Standalone execution runs ambient Prelude expressions before source
expressions, but empty source does not inherit the Prelude's terminal value.
See the [module guide](../language/modules.md) for usage.

Loading, parsing and resolution stop at the first failure. Analysis reports
independent module errors and skips their dependents without cascading diagnostics.

## Qualified classes

`Alias::Class` names an exported class in signature constraints and impl heads.
`Alias::Class::method` names one of its methods in an expression. Whitespace
around `::` is allowed, with exactly two components for a class and three for a method; the alias must
come from an explicit import. Class declarations still introduce unqualified
names owned by the declaring module.

Qualification preserves the original class identity. Two aliases for one
module, or aliased and unqualified imports together, share its implementation
evidence. Same-spelled classes from different modules remain distinct. Existing
generic-head overlap and method-ambiguity rules apply. An alias exposes neither
the class nor its methods unqualified, and a private class cannot be reached
through an alias or a same-spelled value or type. Re-exporting requires an explicit
selector and retains the original class identity. Each dependency supplies its transitive implementations independently of
name selection, including implementations of classes declared elsewhere.

Qualified methods support direct calls, stored values, partial application and
explicit type application. The [module guide](../language/modules.md) contains a
checked example combining a method call, constrained signature and impl head.
Unknown aliases use `E4013`; missing or private classes use `E4014`; missing
methods use `E2015`. Diagnostics identify the failing name component.

## Re-export visibility and identity

Values retain their original references, schemes, and runtime cells; types and
classes retain their nominal identities. Abstract type exports keep supporting
definitions and parameter kinds even when no public value mentions the type.
That metadata never makes hidden constructors or classes selectable.

Imports from multiple facades coalesce by original declaration, independently
of import order. Visible constructor subsets for one type combine in the
unqualified view. `type Alias::T(..)` uses only that alias's visible constructors.
Selecting a hidden constructor is `E4015`. Distinct original declarations under
one public expression name conflict, including a value and constructor with the
same spelling. Type and class namespaces remain distinct. Export conflicts point to the later selector and
relate the earlier selector. Exact duplicate selectors are rejected during
module declaration validation, while their individual locations are available.

Coverage diagnostics suggest an unqualified constructor only when that pattern
resolves to the intended declaration at the match site. Otherwise they suggest
`_` and identify a known missing constructor by its original identity. Import
aliases also qualify constructor patterns.
