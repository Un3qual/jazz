---
title: Compiler pipeline
description: Compare standalone and module-graph compilation through the shared compiler stages.
sidebar_position: 2
---

Jazz uses the same parsing, semantic analysis, diagnostic, and interpretation
model for standalone source and module graphs. Module compilation adds graph
discovery, dependency interfaces, and explicit runtime exports.

## Standalone source

1. **Source and modules:** select the user source and bundled, explicit, or
   absent Prelude.
2. **Parse and elaborate:** parse syntax once, validate surface declarations,
   attach signatures and associate operator chains while constructing core directly.
   Imported and Prelude fixities are available before the body; local fixities
   become visible at their declarations.
3. **Resolve:** predeclare each scope's values, check name collisions, and resolve
   each occurrence once to its local, Prelude, or imported identity. Collect
   dependencies with those references; runtime capture sets are computed during preparation.
4. **Analyze:** check module headers before bodies, infer dependency components,
   check signatures and patterns, and solve capability requirements. Successful
   analysis alone certifies a complete checked tree and interface. Resolved scope
   context and source-only type syntax expire at this boundary.
5. **Diagnose:** return the first principal error on rejection. For checked
   modules, finish binding warnings and apply warning promotion before publication.
6. **Prepare execution:** after error-free compilation, translate checked core
   into immutable executable code, checked dictionary operations and linked definitions.
   Preparation computes reusable dependency summaries with the code. Clients can
   release checked artifacts while retaining reusable executable code.
7. **Interpret:** allocate fresh cells and execute prepared actions in one machine.

## Module graphs

1. **Source and syntax:** resolve the entry path against ordered module roots and
   parse each selected module once. Its parsed imports identify dependencies.
2. **Elaborate and lower:** load dependency interfaces, validate declarations,
   associate operator chains, and construct each module directly in dependency order.
3. **Resolve:** resolve each module against its initial import section and local
   declaration table. Module names are available throughout the body. Local
   operator fixities must still precede their uses.
4. **Analyze:** apply the same semantic checks used for standalone source in
   dependency order. Checked interfaces separate selected public names from
   hidden semantic support and transitive implementations. Failed dependencies
   block their consumers.
5. **Diagnose:** retain one ordered stream across graph and compile failures.
6. **Prepare execution:** link original definition references and compose method
   bodies once; keep shared implementation support separate from ordinary exports.
7. **Interpret:** allocate the complete definition graph, leave dependency
   initializers lazy, and execute the entry module in source order.
