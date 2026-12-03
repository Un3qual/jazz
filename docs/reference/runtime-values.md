---
title: Runtime values
description: Reference Jazz value families, rendering, equality, and runtime failure behavior.
sidebar_position: 6
---

## Value families and rendering

Runtime values include numbers, booleans, characters, text, lists, tuples,
closures, operators and sections, partially applied constructors, saturated
algebraic values, and capability methods. Type annotations and explicit type
application do not change how a value renders.

Rendered values use stable Jazz-like syntax:

- booleans render as `True` or `False`;
- characters and text use escaped quoted syntax;
- lists render as `[a, b]` and tuples as `(a, b)`;
- saturated constructors render as `Name` or `Name(arguments)`; and
- callable values render as `<function>`.

## Built-in values

### `Bool`

`Bool` has exactly the values `True` and `False`.

### `Int`

`Int` is the default-width signed integer alias for `Int64`.

### `Int8`

`Int8` is a signed 8-bit integer from `-128` through `127`.

### `Int16`

`Int16` is a signed 16-bit integer from `-32,768` through `32,767`.

### `Int32`

`Int32` is a signed 32-bit integer from `-2,147,483,648` through
`2,147,483,647`.

### `Int64`

`Int64` is a signed 64-bit integer from `-9,223,372,036,854,775,808` through
`9,223,372,036,854,775,807`.

### `UInt8`

`UInt8` is an unsigned 8-bit integer from `0` through `255`.

### `UInt16`

`UInt16` is an unsigned 16-bit integer from `0` through `65,535`.

### `UInt32`

`UInt32` is an unsigned 32-bit integer from `0` through `4,294,967,295`.

### `UInt64`

`UInt64` is an unsigned 64-bit integer from `0` through
`18,446,744,073,709,551,615`.

### `Float`

`Float` is the default-width floating alias for IEEE binary64 `Float64`.
Unsuffixed fractional literals such as `1.5` always have this type. Use `1.5f16`
or `1.5f32` for narrower literals, or an explicit conversion such as
`toFloat32 1.5`. A signature cannot change the width of a floating literal,
including inside a block, collection, branch, or function body.

### `Float16`

`Float16` follows IEEE binary16 arithmetic precision with deterministic target
rounding.

### `Float32`

`Float32` follows IEEE binary32 arithmetic precision with deterministic target
rounding.

### `Float64`

`Float64` uses IEEE binary64 storage and deterministic target rounding.

### Tuples

Tuples are fixed-size ordered products written `(a, b)`; equality and rendering
proceed element by element.

### Unit

Unit is the zero-element tuple `()`. It carries no information and renders as
the same `()` spelling.

## Numeric values and conversion

Integer literals must fit their inferred integral type; unconstrained literals
default to `Int64`. Width-specific integral operations enforce their ranges. Same-width
`Float16`, `Float32`, and `Float64` arithmetic preserves that width, with
deterministic target rounding. Arithmetic overflow is checked at runtime with
`E3025`, including operations whose operands are both literals. Literal operands
outside the expected type's range are rejected during type checking.

Operators and named functions use the same argument rules. Concrete operands of
different numeric types require explicit conversion. An uncommitted integer literal can
be inferred at the required type under the ordinary integer literal rules. Infix syntax,
operator values, sections and aliases have no separate promotion exceptions.

The bundled Prelude exposes `toInt8`, `toInt16`, `toInt32`, `toInt64`,
`toUInt8`, `toUInt16`, `toUInt32`, `toUInt64`, `toFloat16`, `toFloat32`, and
`toFloat64`; `toInt` and `toFloat` alias the 64-bit targets. Each destination
has an ordinary class, such as `ToInt8(a)`, with supplied implementations for
every built-in numeric source type. Integral targets are exact and range-checked;
float-to-integer conversion additionally requires a finite integral value.
Floating targets round deterministically and diagnose overflow instead of
producing infinity. Conversion values are checked when the call executes,
including literal arguments and calls through aliases or higher-order functions.
Invalid narrowing or float-to-integer conversion fails at runtime with `E3024`.
For example, `toUInt8 256` compiles and fails when evaluated; an unexecuted
branch containing that call does not fail. Invalid source types and literals
outside their own type remain compile-time errors.

Conversions use the value after rounding to its declared floating width. The
original decimal spelling does not affect later conversions. For example,
`0.99999999999999999` is represented as `1.0` and converts to integer `1`;
`9223372036854775807.0` rounds outside Int64's range and cannot convert to Int64.
Use an integer literal when an exact integer boundary is needed. Authored
floating literals outside their own width's range still fail before rounding.

Division by integer zero or either signed floating zero is a runtime error.

## Equality

Equality notation calls `equals` or `differs` through the selected `Equatable`
implementation. The Prelude supplies primitive scalar implementations and
collection implementations using element evidence. ADTs require an explicit
implementation; callable types have no bundled equality implementation.

## Runtime failures

Pattern matching is structural and ordered. A dynamic failure that cannot be
rejected statically produces a fatal diagnostic with a stable code and the
operation's source location. Demanding a failed binding again reuses the original
failure and location without repeating its effects. Host I/O
failures are values where recovery is possible; the public contracts are in
[IO](../standard-library/io.md) and [IOError](../standard-library/io-error.md).
