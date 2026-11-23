# Code maintainability

See [architecture](architecture.md) for current responsibilities and [contributing](../CONTRIBUTING.md) for build and review conventions. `MainApp.scala` composes the window and typed adapters; it should not become the default destination for additional feature logic.

## Responsibility boundaries

- Extract a cohesive responsibility, including its mutable state and lifecycle, before extending a large composition class. A change adding roughly 50 or more lines to `MainApp.scala` should first consider a focused panel, coordinator, controller, renderer, model, worker or utility; explain a justified exception.
- Preserve local domain models and existing cache/IO owners. Avoid generic application contexts, duplicate mutable state or a second cache/resolver for the same facts.
- Separate domain analysis, view construction, event handling, background execution and persistence. Keep dependencies one-way: UI may use domain/config/cache services; those services must not depend on Swing.
- Unify duplicated behavior across shortcuts, popups, drag/drop and refresh paths. A shared owner should handle the common intent rather than repairing only one entry point.
- Keep refactors focused and behavior-preserving. Add a behavioral repair when required for correctness, with explicit evidence and verification; avoid speculative abstractions.
- Remove code, tests, comments and instructions that become misleading after a change.

## Worker and persistence contracts

Capture immutable inputs on the EDT and run expensive DBPF, cache, menu and filesystem work in background owners. Adopt results only through the captured currentness/authority contract. Preserve captured busy ownership, reset ordering, cancellation and physical IO lifetime; do not substitute a global generation veto where scope-specific acceptance is required.

Physical success and current UI publication are separate facts. Retain committed output after obsolete UI adoption is rejected. Queued work can be abandoned before starting; admitted persistence retains its lease through physical exit. Do not introduce another executor, implicit cancellation policy or whole-snapshot reload during structural cleanup.

Current ownership includes foreground/background analysis, row prewarm, tree summary, browsing/row refresh, managed command/persistence and export preview/write. Use the [architecture map](architecture.md) and [managed invariants](managed-edit-export-invariants.md) before changing these boundaries.

`ParallelTasks` owns every submitted worker through physical exit, including failure and interruption. Stop, join and executor close must stay off the EDT; a timeout or detached worker is not a valid substitute for settlement. Preserve interruption and primary/suppressed failure reporting.

## Performance decision

For broad data access, startup/indexing, row/tree projections, Export/Health, managed refresh or resource IO, record:

- Expected work scale: one key, selected scope, all entries/files/resources, or managed changes.
- Execution context: EDT, background worker, startup, idle prewarm or explicit action.
- Source/cache/projection ownership and reuse; identify any new whole-snapshot pass.
- Whether a small delta can replace a full reload, tree rebuild or row rebuild.
- Affected executable contracts and benchmark, or a concrete reason benchmarking is unnecessary.

Preserve cheap cache hits and source completeness. New caches need stable identity, invalidation, corruption/recovery and obsolete-schema handling. Use [performance checks](performance.md) for scale and budgets; headless timing cannot establish native responsiveness or paint quality.

## Verification and review

Prefer executable contracts at the owning boundary. Interaction repairs should cover the user-visible sequence at the lowest stable model/controller/renderer/transfer/viewport boundary. Use controlled checkpoints and bounded waits; keep assertions on the test thread and fixture checks inside worker/EDT callbacks.

Retain supplementary composition/IO source guards where actual application wiring is not exercised by owner fixtures. Replace location-sensitive checks only when equivalent runtime coverage exists. Passing textual checks alone does not prove behavior parity.

Run focused tests first, then the [combined gate](testing.md) when the integration risk warrants it. Source construction smoke is useful for composition changes; native modal/focus/close and in-game checks remain distinct. Split risky work into smaller verified commits and record commands, outcomes and limitations.

Review corrupt input, traversal, unsafe deletion, temporary ownership and unintended external writes. Original game/Plugins/canonical data stays read-only; only explicit generated-output operations may write their validated destination.
