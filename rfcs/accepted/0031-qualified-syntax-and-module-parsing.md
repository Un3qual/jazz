# RFC 0031: Qualified syntax and module parsing

Status: Accepted
Date: 2026-09-28
Supersedes: Qualification adjacency in [RFC 0017](0017-alias-qualified-classes.md) and [RFC 0021](0021-module-reexports-and-operator-transport.md), and import placement and dependency-before-body parsing in RFC 0021.

## Decision

Allow ordinary whitespace and comments around `::` in qualified names,
including module paths, class and method references, and qualified custom
operators. Each name context retains its rules for which components and
spellings are valid.

Imports form a prefix before all other module statements. The selected names
and checked implementations from that prefix are available throughout the
module body. Local values, datatypes, constructors, classes, exposed methods,
and implementations are also visible throughout the module. Lexical scopes,
namespace separation, collision checks, implementation coherence, and export
visibility still apply. Local operator fixity declarations must precede their
uses.

Parse the full module once before loading its dependencies. Surface expressions
retain operator chains, grouping, operator values, and sections. After
dependency loading, resolve operators and associate the chains using imported
fixities and source-ordered local fixities before lowering to ordinary
applications. Preserve precedence, associativity, and the spans used for
operator diagnostics. Body syntax errors take precedence over dependency
failures. Body resolution precedes export selection under
[RFC 0029](0029-compiler-complexity-behavior-clarifications.md).

## Context

Qualifiers use the same token boundaries in each name context. Parsing first
allows dependency discovery to use the module's parsed imports. It leaves
fixity association to the stage that knows the visible operators. A leading
import block and module-wide declarations give ordinary names and
implementation evidence the same availability boundary.

This RFC records the existing maintainer approvals for qualification and
deferred fixity resolution on 2026-09-26 (`7c404f18bfef8ea9ffe0c48f4d677077209f9987`
and `207bf395f2c409f37f3f840f897a72dbdb1a6ce6`), followed by the import-prefix and
module-wide visibility approval on 2026-09-28 (`f3a2236998f9060c1a91c67c9c1f5ba9b7660c98`).
The later approval replaced the source-position rules for imports and ordinary
module declarations in the earlier decision and retained source-ordered local
fixity.

## Consequences

Move imports written between body statements to the import prefix. Keep local
fixity declarations before the corresponding operator uses. Constructors and
evidence can be available before their declarations without changing execution
order or demand-driven initialization under
[RFC 0030](0030-scope-wide-bindings-and-initialization.md). The implemented order
and name rules are documented in the
[module resolution reference](../../docs/reference/module-resolution.md).
