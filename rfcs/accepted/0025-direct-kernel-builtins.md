# RFC 0025: Direct kernel builtins

Status: Accepted
Date: 2026-09-24
Supersedes: The Prelude kernel self-alias protocol.

## Decision

Kernel symbols resolve directly through the compiler's builtin catalogue. The
bundled Prelude does not declare bindings such as `__kernel_add = __kernel_add.`
and preparation does not validate a special family of kernel bridge declarations.

Custom Preludes use the same binding, shadowing, and recursion rules as ordinary
source. An explicit alias such as `add = __kernel_add.` remains supported.
`E0004` and `E0005` are retired and must not be reused for other diagnostics.

## Context

All kernel symbols are already available without a Prelude. The self-aliases
added exported binding identities, a validator, and a special name-resolution
case without making additional operations available. Removing them eliminates a
second binding protocol and leaves public names owned by the standard library.

## Consequences

Direct kernel calls and ordinary Prelude aliases retain their behavior. Code
inspecting Prelude exports will no longer find synthetic kernel self-aliases.
Custom Preludes should delete those declarations; a self-reference now follows
ordinary recursion rules, including cycle errors, rather than bypassing lexical
resolution. Unknown names and invalid declarations use the usual diagnostics.

This decision does not restrict implicit self recursion or change explicit
recursive groups.
