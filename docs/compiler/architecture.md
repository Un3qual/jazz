---
title: Compiler architecture
description: Follow the stages that turn Jazz source into diagnostics or an evaluated value.
sidebar_position: 1
---

The Jazz toolchain is a compiler front end and interpreter. Its canonical core
is indexed by compiler phase: lowering constructs syntax, resolution attaches
stable binding identities, and analysis constructs checked trees containing the
semantic decisions used by execution.

## Source and modules

Compilation begins by selecting the user source and the bundled, explicit, or
absent Prelude. Module mode locates an entry module, follows imports, rejects
cycles, and orders dependencies before their consumers. Each source unit is
loaded once for the resolved graph.

Both standalone and module inputs become one dependency-ordered program graph.
The Prelude retains its own source identity and analyzed artifact.

## Parse

Lexing divides source into located tokens. Parsing determines their structure
without consulting semantic environments. Source-unit preparation separates
headers, imports, and declaration inventories. Elaboration then associates
operator chains and constructs canonical core directly, using one fresh identity
allocator. Structural errors retain source spans.

Canonical core removes surface-only notation while preserving the bindings,
expressions, patterns, and declarations needed by later stages. Module metadata
lives in the source-unit and module records. Signatures are attached to their
matching local bindings by name before resolution. Executable operators become ordinary function references, applications,
and capturing lambdas; their source spelling remains available for resolution.

## Resolve

Name resolution connects references to visible local, Prelude, or imported
definitions. In module mode, each module is resolved against dependency
public name inventories and its private local declarations. Explicit export lists
select the public names; analysis later supplies their checked types.

Resolution predeclares each scope once, rejects name collisions, and publishes
reference targets, dependency components, declaration provenance, and
validated import visibility. Later checks consume those identities directly. All executable operators
resolve to ordinary function identities. Primitive implementations are kernel
functions selected through ordinary library methods. Public interfaces carry the
exported names, closed schemes, and capability identities needed by consumers.

Imports precede the module body. Module values, types, classes, constructors and
implementations are available throughout that body. Local values are visible
throughout their lexical scope. Resolution derives dependency components from
selected binding identities. Inference checks unsigned recursive members against
shared monotypes, instantiates signed members from their declared schemes, and
publishes each component together. Local fixities remain declaration-before-use.

## Analyze

Semantic analysis checks scopes, binding relationships, patterns, signatures,
types, capability requirements, and the current effect-marker rules. Type inference
adds types where no signature is written and validates explicit signatures
where they are present. Each module receives its complete imported instance
environment from the program coordinator. Function schemes carry quantified types
and constraints; concrete evidence remains attached to checked expressions.

Module headers are checked once before bodies. Expression checking propagates
expected types and returns explicit success or rejection with owned requirements.
Component boundaries default integer literals, form schemes and solve evidence.
Independent components continue after errors; rejected prerequisites block their
dependent uses without fabricated types or syntax.

Finalization receives one immutable type solution and selected evidence. It
substitutes types and publishes selected dictionary slots and superclass plans.
Source-only type applications and declaration syntax expire here. Analyzed bindings retain polymorphism and dictionary arity;
complete schemes belong to inference and closed module interfaces. Only complete
trees and interfaces are published. Structured diagnostics accompany that result.

## Diagnose

Analysis retains grouped errors and warnings. The coordinator applies warning
policy and produces the final diagnostic stream in compiler phase order. Warning
configuration controls which warning categories are enabled and which are
promoted to errors. Rendering into terminal text happens only at the reporting
boundary, so diagnostic identity and ordering do not depend on presentation.

Any error-severity compile diagnostic prevents evaluation.

## Prepare execution

Successful checked programs become immutable executable code before execution.
Preparation fixes literal representations, constructor identities, capture plans,
pattern bindings, callable identities and module links. Checked evidence already fixes numeric member/superclass slots; preparation
translates it into executable dictionary construction and arguments.
Supplied and default method bodies are composed here, retaining their original
captures. Runtime objects do not retain analyzed syntax or interpret semantic types.

Every module contributes definitions to one complete numeric execution scope.
Imports and re-exports refer to the same original bindings; no module export maps
are reconstructed during execution. Compile-time interfaces enforce source
visibility. Dependency initializers remain lazy. Ordered actions preserve entry-module initialization and expression
order, including the standalone Prelude behavior.

## Interpret

One IO execution machine owns calls, scope actions, forcing and unwinding. Each
invocation allocates reachable cells with suspended, evaluating or completed
states. Values, failures and requested exits are cached in those cells; cycles
through an evaluating cell produce a diagnostic. Escaping closures retain their
actual captures. Completed local invocations are not rooted by a session-wide
result registry. Dictionary specializations share cells using actual dictionary
identities and are owned by the participating definition or invocation.

Prepared numeric operations enforce their selected widths and dynamic range
checks. Runtime numbers contain integer or floating payloads; general type hints
and recursive conversion/defaulting on return are unnecessary. Host operations
for files, streams, arguments and exit use the injected `RuntimeHost IO` boundary.

The driver owns one session per run for observations and allocation order, while
live values own cells. Completed execution returns the optional terminal value,
termination outcome and requested report. It does not publish module environments
or a resumable program session. Internal evaluation tests can retain numeric cells
and explicit sessions without a separate execution path. Moving values between
independent allocators remains outside the supported contract.

Optional statistics count machine work rather than physical time or heap usage.
Profiles attribute calls to definitions, preserve full event history and replace
live frames on genuine tail calls. Necessary work such as cell completion remains
explicit. Runtime diagnostics carry operation locations; cached failures retain
the location of their original failure.

Internal evaluation can continue statistics and profiles with an explicitly owned
session. Finalized reports are immutable snapshots: finalization closes their open frames without
closing or clearing the session's live history. Logging prepends events in
constant time; a demanded report builds a chronological list sharing the event
values. Internal callers retaining both session and report retain both list spines.
The whole-program API releases the session after finishing the requested report.
