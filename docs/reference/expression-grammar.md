---
title: Expression grammar
description: Reference implemented Jazz declarations, expressions, patterns, types, and precedence.
sidebar_position: 2
---

```text
source      := statement* | "module" module-name exports? "{" statement* "}"
statement   := signature | binding | data | class | impl
             | operator-declaration | operator-signature | operator-binding
             | import | expression "."
signature   := identifier ":" signature-type "."
binding     := identifier "=" expression "."
context     := "@{" constraint ("," constraint)* "}:"
constraint  := class-name "(" type ")"
class       := "class" context? constructor-name "(" type-variable ")" "{"
               (signature | binding)* "}" "."
impl        := "impl" context? class-name "(" type ")" "{"
               binding* "}" "."
expression  := literal | identifier | qualified-name | list | tuple | block
             | lambda | pattern-lambda | if | case | application
             | type-application | operator-value | section | infix
lambda      := "\" "(" lambda-parameters? ")" "->" expression
pattern-lambda
            := "\" "{" pattern-lambda-clause+ "}"
pattern-lambda-clause
            := "|" "(" lambda-parameters? ")" "->" expression "."
lambda-parameters
            := lambda-parameter ("," lambda-parameter)*
case        := "case" expression "of" "{" case-arm+ "}"
case-arm    := "|" case-arm-pattern ("if" expression)? "->" expression "."
case-arm-pattern
            := pattern ("|" pattern)*
lambda-parameter
            := pattern ("|" pattern)*
pattern     := literal-pattern | identifier | "_" | constructor-pattern
             | list-pattern | cons-list-pattern | tuple-pattern | as-pattern
```

Function application binds tighter than infix operators. Explicit type
application selects a type argument for a callable. Qualified lookup requires
an imported alias for `Alias::name` and `Alias::Class::method`; a visible
class also permits `Class::method`. Whitespace around `::` is allowed.
Qualified class references have two components and method references
through an alias have three; longer qualification is rejected.

Signature constraints and impl heads accept `Alias::Class`. Class declarations
still introduce an unqualified class name. See
[module resolution](module-resolution.md#qualified-classes) for visibility and
identity rules.

A named type followed by parentheses is a type application, regardless of
whitespace: `Box (Int)` and `Box(Int)` mean the same thing. Group an explicit
type argument to mark its endpoint before a parenthesized value argument:
`identity @(Int) (1)`. The parser does not reinterpret a malformed type
application as a value argument. A class parameter is exactly one bare
lowercase type variable. Every constraint and impl has exactly one parenthesized
target using the general type grammar. A tuple target needs its own parentheses,
as in `C((Int, Text))`; applied targets may contain several type arguments, as in
`C(Result(Text, Int))`. Absent, empty or multiple targets are syntax errors (`E0001`).

Parentheses around one expression group it; zero or at least two comma-separated
elements form a tuple. Every clause of an ordered pattern lambda has the same
arity. Its clauses are enclosed in braces, and every body ends in a period,
including the final body. Empty parameter parentheses denote one Unit pattern;
an empty clause list is invalid. The closing brace belongs to the pattern-lambda
expression, so a surrounding statement still requires its own period.

Conditionals always include both branches. Fractional literals are not valid
patterns.

The `pattern` production does not recursively include alternatives.
Alternatives are recognized only by the outer `case-arm-pattern` or
`lambda-parameter` production. Grouping an alternative or nesting it inside a
constructor, tuple, list, cons-list, or as-pattern is unsupported. Lambda
parameters do not accept guards. The optional `if` guard belongs only to a
complete case-arm pattern. In a guard, group a function type argument as
`@(A -> B)` so the ungrouped arrow can delimit the arm.

Function types associate to the right. Constraints apply to the complete type
that follows them. Class bodies contain method signatures and optional default
bindings. Implementation contexts apply prerequisite classes to variables bound
by the head; superclass contexts apply classes to the class parameter. Ordinary
method and value signatures may constrain compound types. See
[capabilities](../language/capabilities.md) for kind, head, and overlap rules.

Custom operator values and sections also admit `Alias::symbol`
qualification. Module export selectors admit qualified names and parenthesized
custom operators; selective imports admit parenthesized custom operators.
Both imports and local operator declarations must precede their uses. The
parser records operator chains and grouping; a later semantic pass applies
the visible fixities. Sections are recognized only inside parentheses.

Built-in precedence and custom operator declarations are documented in
[operators](../language/operators.md). Declaration scope restrictions are in
[source and blocks](../language/source-and-blocks.md).
