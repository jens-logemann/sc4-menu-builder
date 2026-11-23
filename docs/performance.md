# Performance verification

Performance is part of correctness for large Plugins collections. Check work scale, source reads, cache reuse and EDT responsiveness when changing startup/indexing, row/tree projections, Export or Health.

## Synthetic profiles

No game installation is required:

```sh
./tools/perf-check
./tools/perf-check --profile=synthetic-expanded
./tools/perf-check --profile=synthetic-expanded --clean
```

The expanded profile generates 96 building packages with 48 entries each and eight submenu buttons. Its mixed input includes overrides, disabled/corrupt packages, inherited cohorts, split resources and missing targets. `--clean` selects healthy inputs. Cold and warm runs share only their owned generated fixture/cache state.

Each invocation creates a unique child workspace and isolated runtime home. `--root=PATH` selects its parent; the parent is preserved. Use `--keep` to retain reports and generated inputs, and `--help` for supported options.

## What the gates prove

The default smoke profile exercises tree, selected-menu and preview paths. The expanded profile also exercises All Entries, draft move, restored startup and prewarm sequencing. They verify cold/warm source/cache expectations as well as time budgets:

- Warm cached targeted resources are reused without broad resource reads.
- Prewarm keeps names and icon-image hydration separate.
- Healthy restored search candidates defer broad foreground work.
- Incomplete source reads withhold caches that require full coverage.
- Tree summary and managed preview paths retain their cache and output semantics.

The expanded wall budgets are 60 seconds cold and 30 seconds warm. Scenario span limits and required/forbidden event details are enforced by [the wrapper](../tools/perf-check). Changing a budget requires evidence explaining the remaining cost; do not weaken a guard to make a refactor pass.

A local macOS sample on 2026-10-09 after the Flora missing-order correction measured mixed cold/warm at 1.377/1.179 seconds and healthy at 5.628/5.269 seconds. These single samples passed the existing gates; they do not establish a universal speed target, a speedup or statistical timing equivalence.

## Interpret results carefully

Recorded nested spans can overlap; their sum is not wall time. Compare equivalent inputs, options, cache states and runtime settings. Distinguish parsing/IO cost, cache misses and publication/rendering work before proposing a change.

The CLI profiles exercise shared algorithms. Actual worker/owner contracts separately qualify private Swing admission, stale publication, cancellation and busy ownership. Headless timing cannot establish native paint quality, keyboard/focus behavior or representative in-game results.

For optional real-input observations, use the [cold-start benchmark](../tools/cold-start-benchmark) with an explicitly configured copied profile:

```sh
SC4_MENU_BUILDER_SOURCE_HOME=/path/to/copied-app-home ./tools/cold-start-benchmark
```

This selects the source `config/settings.properties`; setting the runtime home alone does not select the source profile. Its unique retained child copies settings and preserves the source/caller files. Reports can contain local paths; keep them outside committed project files.
