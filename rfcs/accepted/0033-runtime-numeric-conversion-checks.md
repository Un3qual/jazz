# RFC 0033: Runtime numeric conversion checks

Status: Accepted
Date: 2026-09-28
Supersedes: Compile-time rejection of invalid conversion argument values in direct literal calls, supplementing the numeric value rules in [RFC 0027](0027-consistent-numeric-values-and-ambient-scope.md).

## Decision

Check numeric literals at compile time against their own established numeric
types, including integer range and floating magnitude checks. Type-check
conversions as ordinary applications with ordinary type and implementation
requirements.

Built-in conversions validate the represented argument value when evaluated.
The same checks apply to literal arguments, aliases, wrapped values, and
computed arguments. Preserve destination range, fractional and non-finite
input restrictions, and floating rounding rules. An invalid built-in
conversion reports `E3024`. Custom implementations remain ordinary checked
user code.

## Context

The separate inference check for conversion values depended on the syntax of
the argument and how the function was referenced. A conversion implementation
can exist for a pair of numeric types even when only some values of the source
type can be represented at the destination. Runtime value checks give callers
the same behavior across equivalent expressions.

This RFC records the maintainer's 2026-09-28 approval in commit
`a9d0a5ad324d676fea6584ac8e80fb5e0c9fe1c3`.

## Consequences

A literal that falls outside the range of its own type is still a compile-time
error. A well-typed conversion whose argument falls outside the destination
range fails if evaluated. This rule requires neither constant evaluation nor
a separate static conversion-value checker. See the
[runtime values reference](../../docs/reference/runtime-values.md).
