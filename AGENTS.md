# SC4 Menu Builder contributor guidance

## Stack and domain

- Java 25 or newer, Scala 3.8.x, Swing/FlatLaf and sbt through `./tools/sbt`.
- Domain inputs include DBPF, exemplars/cohorts, TGI, LTEXT/PNG, Occupant Groups and Misc Catalog. Resolve cohort inheritance where possible while preserving raw properties for inspection.
- Use the retained [architecture](docs/architecture.md), [placement research](docs/sc4-menu-placement-research.md) and [export semantics](docs/sc4-export-semantics-review.md). Research uncertain native behavior; do not infer game semantics from UI appearance or synthetic tests alone.

## Changes and checkpoints

- Prefer the smallest correct change. Retire code, tests, comments and documentation made misleading by that change.
- Follow existing models/utilities; broader refactors outside the agreed scope need approval unless required for correctness.
- Preserve unrelated user changes. Stop if ownership or overlapping edits are ambiguous.
- Use LF and spaces for Scala indentation.
- Keep implementation slices independently reviewable and verified. Inspect the complete selected diff and `git diff --check` before a focused commit; use the established repository identity and explicit owned paths.
- Do not commit local settings (application settings, `.claude/settings.local.json`), logs, caches, generated build output or external game/mod data. Do not rewrite history, amend another author's commits, push or publish without explicit authority.
- Report completed work, checks, concrete limits and the next action. Maintain concise recovery notes for long work without making builds depend on private handoff files.
- Use bounded read-only reviews when useful; the integrator owns design, edits, verification and commits. Brief reviewers with the matching review lens below. Do not delegate work that blocks the next local step or allow reviewers to modify owned implementation files.

## Review lenses

Read-only; each lens adds to the boundaries in "SC4 and data safety". Reviewers prefer read-only CLI probes and existing tests/fixtures over broad speculative scans, and return files, commands and code paths inspected, findings separated from inferences, confidence, risks, open questions and recommendations for the integrator.

- **SC4 behavior** (deep tier; Claude `researcher`): read [architecture](docs/architecture.md), [placement research](docs/sc4-menu-placement-research.md), [export semantics](docs/sc4-export-semantics-review.md) and [edit workflow](docs/menu-edit-workflow.md). Focus on DBPF resources, exemplars, cohorts, TGI override chains, LTEXT, PNG/FSH icons, Occupant Groups, Exemplar Patch behavior, memo33 submenus DLL rules (building, Flora, network, Misc Catalog, implicit auto-placement), core DAT and plugin evidence, blockers, Flora click-cycles, catalog sorting and placement provenance; use published source documentation and focused synthetic tests as evidence, and name the DATs, TGIs and exemplar properties inspected. Never patch or write `SimCity 4.exe`, Plugins, core or mounted folders; report derived facts, not large proprietary dumps; state when local game evidence is still needed.
- **Performance and code hygiene** (deep tier; Claude `researcher`): read [CONTRIBUTING.md](CONTRIBUTING.md), [architecture](docs/architecture.md), [performance](docs/performance.md), [testing](docs/testing.md) and, for caches, [cache strategy](docs/plugin-indexing-cache-strategy.md). Focus on startup and selected-menu pipelines, DBPF directory/exemplar cache layout, packed shards, invalidation and self-healing, derived graph caching, parallelism and virtual threads, mounted-volume I/O, progress reporting, EDT safety, benchmark design, and redundant, duplicated or misleading code left by refactors. Separate measured evidence from hypotheses; order issues by likely impact; give concrete benchmark suggestions and low-risk refactor recommendations; no shortcuts that trade structure for small timing wins.
- **UI/UX** (standard tier; Claude `researcher` with a standard model override): read [CONTRIBUTING.md](CONTRIBUTING.md), [architecture](docs/architecture.md), [testing](docs/testing.md) and [internationalization](docs/internationalization.md). Focus on Swing/FlatLaf composition, renderers, layout, split panes, tables, trees, scroll panes, filters, busy labels and dialogs; the sc4pac-inspired quiet dark desktop style (restrained surfaces, clear search/filter affordances, responsive progress, low-noise technical details); UX and visual regressions, confusing states, feedback, text/icon alignment, keyboard/mouse interaction and accessibility. Report specific issues with their user impact. Ground recommendations in current code, prefer shared components across tree/table views, no landing-page or marketing-style UI, and name useful manual or screenshot checks.

## Local continuity and reference material

- Local working notes may exist at `docs/TASK_STATE.md`, `docs/PROJECT_STATE.md` and `docs/conversation-history.md`. These files are ignored and optional; create them when useful, read current task/project notes before resuming work, and keep findings, verification and next actions current. Builds and tests must not depend on them.
- When `vendor/LOCAL_WORKSPACE.md` exists, read it before using local vendor references or archived research. It can provide upstream DLL sources and private native-behavior evidence for read-only research; it is not a runtime dependency or an automatic source of plugins or executable code.
- Preserve local reference material during cache/build cleanup. Do not commit vendor checkouts, proprietary dumps, private notes or local configuration. Revalidate native anchors against the recorded executable version before using them.

## Code quality and performance

- Optimize for correctness, maintainability and performance. Consult [maintainability](docs/code-maintainability.md).
- `MainApp.scala` is the composition boundary. Prefer a focused panel/controller/model/worker for substantial new behavior; roughly 50 added lines there warrants extraction or an explicit justification.
- Unify behavior duplicated across shortcuts, popups, drag/drop, renderers and refresh paths.
- Domain/config/cache/indexing code must not depend on Swing. Keep DBPF/cache/menu computation off the EDT and publication/component updates on the EDT.
- Capture workspace/project/draft authority before a queue or modal dialog. Stale completion must not mutate newer UI state. Release only the captured busy/admission ownership; physically admitted saves may complete and must retain their actual outcome.
- Use typed models for TGIs, resource kinds, assignments, relationships and edit intent.
- Treat corrupt or partially readable mods as expected inputs: report diagnostics and continue where safe.
- Name expected scale when changing startup/indexing, projections, export/Health, resource IO or refresh. Avoid whole-snapshot rebuilds without justification. Use [performance verification](docs/performance.md) and [cache strategy](docs/plugin-indexing-cache-strategy.md); benchmark changed work or explain why existing evidence applies.
- User-facing strings in migrated surfaces use `I18n`/ResourceBundle. Preserve supported language keys; logs may remain English unless surfaced in the UI. See [internationalization](docs/internationalization.md).

## SC4 and data safety

- Never overwrite original plugin/core exemplars. Generated assignments use cohort-based Exemplar Patch output; existing submenu references to not-installed TGIs remain valid and are preserved/labeled.
- Track overwritten, blocked, orphaned, disabled and not-installed entries for inspection.
- Recognize `.dat.disabled`, `.SC4Lot.disabled`, `.SC4Desc.disabled` and `.SC4Model.disabled` files. Disabled-file changes remain soft until guarded file-save support exists.
- Existing button DATs can contain exemplars, LTEXT and PNG resources; preserve or intentionally regenerate required resources.
- Entry reorder writes signed SC4 Item Order values, not row ordinals. Flora placement expands its click-cycle; order patches target the visible representative only.
- Review path traversal, unsafe deletion, temporary files, corrupt DBPF handling, command execution and external writes.
- Do not modify configured Plugins, game/core/canonical source or mounted data except an explicitly requested generated-output operation.
- Resolve runtime settings/cache/logs through `AppPaths`, not cwd-dependent paths. Supplied portable launchers place runtime state beside the extracted JAR.
- Preserve component licenses/notices and source-overlay ancestry when changing dependencies; project MIT terms do not replace bundled component terms.

## Verification

- Start with affected behavioral contracts, then run the standard sequential isolated headless suite: `./tools/sbt test`.
- Add meaningful tests for established behavior and interaction sequences; use synthetic inputs rather than private game/mod fixtures. See [testing](docs/testing.md).
- Wait for the exact build/test process to exit, inspect its result and fix concrete failures. Do not rerun unchanged gates solely to increase counts.
- Source launch checks use `./start.sh`; stop the owned app before finishing. The launcher does not automatically clean build/cache/log state; use explicit guarded recovery when needed.
- Claude Code runs every sandboxed command without a prompt, including `./tools/sbt test`; the sandbox cannot write agent configuration, Git internals (hooks, config, commondir and similar) or nested repositories, build and launch inputs (root `*.sbt`, the tracked `project/` files, `project/project/` build sources, `.bsp/`, `tools/`, `start.sh`, `.github/`), `vendor/`, `config/`, the build-cache content or `docs/TASK_STATE.md`. Project settings grant no allow rules; the global Git allow rules can still approve some unsandboxed Git commands (open harness item). Worktree sessions lack the ignored local settings. `./start.sh` runs outside the sandbox after a prompt, only through the absolute-path command in the ignored `.claude/settings.local.json`, which unsets `_JAVA_OPTIONS` so the launched JVM does not use the sandbox-writable temp folder. That file also pins `JAVA_HOME` (macOS `/usr/bin/java` cannot locate a JDK in the sandbox) and points `java.io.tmpdir` at the sandbox's temp folder through `_JAVA_OPTIONS`; without it sandboxed builds fail. Approving a launch runs code the agent may have written in `src/` or `fork/`, new untracked files under `project/`, and all ignored build state (`target/`, `.build-cache/`; see `git status --ignored`).
- Separate machine contracts/source construction from exact-package physical desktop and in-game acceptance. Record unrun checks as pending.
- For release work follow [packaging](docs/packaging-plan.md), [workflow coverage](docs/release-workflow-test-coverage.md) and the [smoke checklist](docs/release-smoke-checklist.md).

## Guide map

- [CONTRIBUTING.md](CONTRIBUTING.md): build, verification and contribution workflow.
- [Architecture](docs/architecture.md): ownership, threading, persistence and runtime paths.
- [Managed state](docs/managed-project-state.md) and [edit workflow](docs/menu-edit-workflow.md): semantic intent, overlays, undo and output.
- [Resource editing](docs/resource-editing-foundation.md) and [icon composition](docs/icon-builder-plan.md): resource ownership and icon workflow.
- [Managed draft invariants](docs/managed-edit-export-invariants.md): replay and output contracts.
- [INSTALLATION.md](INSTALLATION.md) and [RELEASE_NOTES.md](RELEASE_NOTES.md): user setup and current alpha scope.
- [Source overlay](fork/scdbpf/UPSTREAM.md): pinned upstream, replacement files and update verification.
