# RFC 0027: Consistent numeric values and ambient scope

Status: Accepted
Date: 2026-09-25
Supersedes: RFC 0019 distinct Int/Int64 and Float/Float64 implementation heads and numeric-compatible dispatch preference.

## Decision

`Int` and `Float` are true aliases of `Int64` and `Float64`. Normalize them when
constructing semantic types. There is one implementation identity per numeric
width: implementations using both names of one width overlap and are rejected
with `E2009`.
Literal and binding defaulting agree on Int64. Authored signatures may retain
alias spelling; inferred types use the canonical width name.

Floating literals retain fixed widths: unsuffixed means Float64; f16/f32/f64
select a width explicitly. Validate authored literal overflow before rounding.
After rounding, a float has one represented binary value. Conversions use that
value, independent of its original decimal spelling or intervening arithmetic.
Float-to-integer conversion requires a finite, integral, in-range represented
value. Under the 2026-09-28 amendment in
[RFC 0033](0033-runtime-numeric-conversion-checks.md), built-in conversions
check their argument values at runtime, including literal arguments. An invalid
built-in conversion reports `E3024` when evaluated. Authored literal validity
remains a compile-time check. No truncating conversion is introduced. See the
[runtime values reference](../../docs/reference/runtime-values.md).

Bundled and custom Preludes are ambient imports, not the source unit's lexical
scope. Replacing an ambient name does not emit the special same-scope rebinding
warning. Same-scope warnings within each unit and use accounting across source
and custom Prelude remain. Class declarations still require exactly one type
parameter; all multi-parameter headers receive the existing arity diagnostic.

## Context

Distinct alias heads required numeric compatibility and result-hint policies.
Decimal provenance made equal floats convert differently after adding zero.
Custom Prelude warnings reconstructed a historical shared scope after modules
became separate artifacts. The maintainer approved canonical numeric identities
and represented floating values, and confirmed the Prelude's ambient scope.

## Consequences

Declaring both the alias and width heads is rejected. Declare one
implementation per width. Use an
integer literal to express an exact integer boundary: binary64 cannot represent
9223372036854775807.0 exactly, so converting that float to Int64 is rejected.
0.99999999999999999 rounds to 1.0 and converts to integer 1. These rules agree
for direct literals, bindings, function arguments and arithmetic results.

Ordinary polymorphism, nominal datatype identity, width-specific arithmetic,
explicit conversions, recursive groups, diagnostic codes and host-effect order
are unchanged. No additional type representation or runtime alias layer is added.
