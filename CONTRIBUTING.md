# Contributing

## Build and run

Use JDK 25 or newer with `java` and `javac` on `PATH`, Bash, `curl`, and a SHA-256 utility (`shasum` or `sha256sum`). The repository's [sbt wrapper](tools/sbt) verifies and downloads its pinned launcher; first use needs network access for build dependencies. Scala and sbt installations are not required. On Windows, use a Bash environment for source builds.

```sh
./tools/sbt test
./start.sh
```

The source overlay rebuilds scdbpf automatically from pinned upstream sources and tracked replacements. See its [update procedure](fork/scdbpf/UPSTREAM.md). Do not install a separate modified dependency JAR.

Use a copied Plugins profile for interactive development. Configure a generated-output folder and keep original game, plugin and canonical-source files read-only. For an isolated runtime home, set `SC4_MENU_BUILDER_HOME` or the JVM property `sc4.menu.builder.home`; settings, caches and logs belong to that home.

## Verification

[Testing](docs/testing.md) documents the canonical combined build/helper gate, focused commands, disposable state and platform limits. The application suite runs sequentially in a forked headless JVM; do not run concurrent test tasks against Swing's shared state. `assembly` alone skips tests.

Use [synthetic performance checks](docs/performance.md) when changing startup, indexing, broad data access, row/tree projections, Export or Health. Preserve cache/source contracts and budgets. Headless tests and synthetic benchmarks do not establish native desktop or in-game correctness; use the [release checklist](docs/release-smoke-checklist.md) for those checks.

## Design rules

- Keep domain/config/index/cache code independent of Swing. Capture immutable inputs on the EDT, perform scans, DBPF parsing and persistence in background work, then adopt current results on the EDT.
- Give mutable state and worker lifecycle one owner. Reuse existing coordinators and typed domain models; avoid callback collections or generic application contexts that obscure authority.
- Preserve captured operation, snapshot, scope and Session authority. Completion of physical persistence and permission to publish its result are separate facts.
- Generated menu assignments use cohort-based Exemplar Patch output. Never directly overwrite original plugin/core/canonical exemplars.
- Preserve missing-target references and distinguish blocked, overridden, disabled and partially readable inputs. Record useful diagnostics rather than dropping the entire scan.
- Share interaction behavior across shortcuts, popups and drag/drop. Put UI strings in ResourceBundles through `I18n`; see [internationalization](docs/internationalization.md).
- Keep files cohesive. Extract a responsibility with its state, tests and dependencies when extending a large composition class. Avoid splitting a working domain algorithm merely to meet a line count.
- Use LF line endings and spaces for Scala indentation. Remove code, tests, comments and instructions made misleading by a change.

See the [architecture map](docs/architecture.md) and [managed edit/export invariants](docs/managed-edit-export-invariants.md) before changing ownership or persistence.

## Changes and evidence

Keep changes focused and explain their behavior, verification and limitations. Add executable contracts for confirmed bugs and meaningful ownership boundaries. Prefer explicit checkpoints and bounded waits over sleeps. Keep assertions on the test thread; use fixture checks in worker/EDT callbacks so blocking waits do not contend with assertion machinery.

Retain supplementary composition/IO guards where owner fixtures cannot exercise the actual application wiring. Replace location-sensitive implementation assertions only when equivalent runtime coverage exists.

Never commit game data, extracted game artwork, settings, caches, logs, credentials or local research dumps. Preserve [project licensing](LICENSE), [asset provenance](ASSET_PROVENANCE.md) and [dependency notices](THIRD_PARTY_NOTICES.md). External changes, releases and uploads require explicit authorization.

## Diagnostic CLI inputs

`ScanCli` and `SubmenuScanCli` use saved Plugins settings unless given one quoted folder argument. `ScanCli` also accepts `--no-disabled`. `CanonicalTreeCli` uses the configured canonical source or requires an explicit folder when none is configured. `SubmenuScanCli` uses the configured optional canonical source alongside its Plugins scan.

`PatchTargetScanCli` scans configured Plugins and defaults its patch scope to the configured generated-output folder. Select another scope with `--patch-root=PATH` or one quoted positional folder. It accepts positive `--parallelism=N`, valid repeated `--target=TGI`, `--progress` and `--rebuild-cache`; invalid/unknown or ambiguous arguments fail before scanning. These tools read source data; analysis can populate local caches. Preserve extracted resources and reports outside committed files.

```sh
./tools/sbt 'runMain ch.jevans.sc4menu.ui.ScanCli --no-disabled'
./tools/sbt 'runMain ch.jevans.sc4menu.ui.PatchTargetScanCli --progress'
```
