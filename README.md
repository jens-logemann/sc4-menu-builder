# SC4 Menu Builder

SC4 Menu Builder is a non-destructive SimCity 4 menu editor for organizing building, flora, and submenu-button placement through generated Exemplar Patch DAT files.

The project is in alpha. It is useful for real plugin organization and testing, but it is still pre-release software: back up your Plugins folder, prefer a copied test profile for first experiments, and report cases where the tool and the game disagree.

## Alpha Status

- Current release version: `0.1.0-alpha.1`.
- Distribution style: portable Java ZIP, not a native installer.
- Runtime requirement: Java 25 or newer on `PATH`.
- Main safety rule: original plugin, core game, and canonical source files are read for analysis only. Generated output is written to the configured output folder.
- User setup guide: [INSTALLATION.md](INSTALLATION.md).
- Release notes, current limitations, and troubleshooting: [RELEASE_NOTES.md](RELEASE_NOTES.md).

## What It Does

- Guides first-run setup for Plugins, core game data, Locale DAT, generated-output folder, canonical tree source, and button overlay source.
- Scans DBPF packages, submenu button DATs, LTEXT resources, PNG icons, exemplar patches, vanilla catalog placement, occupant groups, and relevant cohort inheritance.
- Shows an installed menu tree and Entries table with selected-menu and All Entries browsing, search, filters, source details, override chains, blocked/overwritten/not-installed states, and Diagnostics views.
- Supports managed entry add, copy, move, remove, reorder, multi-select drag/drop, undo/redo, submenu-button creation/move, and display-resource name/icon edits.
- Restores managed changes on restart and explains pending/current/stale output through Export and Project Health.
- Writes generated cohort-based Exemplar Patch DBPF output for supported changes without modifying original files.

## A Water Tower Workflow

### Browse a submenu

Select a submenu in the tree to see its entries and their sources. Here, the SimGoober Water Towers submenu contains nine buildings, each listed with its icon and placement source.

![Entries tab showing the Water Tower menu tree and nine buildings in the SimGoober Water Towers submenu](docs/screenshots/browse-menu-entries.png)

### Edit how the submenu appears

Open **Edit Display Resources** to update the submenu button’s name, description, or icon. This example shows a staged rename of the Water Towers button.

![Edit Display Resources dialog showing the staged Water Towers rename, description, and icon controls](docs/screenshots/edit-display-resources.png)

### Build a menu button icon

Choose an image or reuse an existing icon, adjust its crop and scale, and optionally apply an overlay. The preview strip shows the four button states before you use the icon.

![Menu Button Icon Builder showing crop and scale controls, an overlay, and four icon states](docs/screenshots/build-menu-button-icon.png)

### Review changes before writing

The **Export** tab shows a pending move of the Pequot Lakes water tower and a separate display edit. Review the proposed location and output status before selecting **Write DBPF**. The tool writes a generated patch to the configured output folder.

![Export tab showing the pending Pequot Lakes water tower move, the submenu display edit, and the Write DBPF button](docs/screenshots/review-export.png)

The screenshots show artwork from a SimCity 4 installation and its mods, including SimGoober’s Water Towers. See [asset provenance](ASSET_PROVENANCE.md#documentation-screenshots).

## Safety Model

The tool is designed around generated output rather than direct patching:

- Generated menu assignments use cohort-based Exemplar Patch data.
- Managed output is written only through the configured output folder.
- Existing submenu references to not-installed targets are preserved and labeled by default.
- Disabled `.dat.disabled`, `.SC4Lot.disabled`, `.SC4Desc.disabled`, and `.SC4Model.disabled` files are represented as disabled inputs rather than silently ignored.
- Corrupt or partially readable mods are expected input; the scanner records diagnostics and continues where possible.

Core menu artwork is extracted from your configured SimCity 4 core DATs during the first scan and cached locally. Game menu images are not bundled with the application.

Application-icon origins and asset distribution boundaries are recorded in [ASSET_PROVENANCE.md](ASSET_PROVENANCE.md). Project-owned source, documentation and application artwork are licensed under [MIT](LICENSE). [THIRD_PARTY_NOTICES.md](THIRD_PARTY_NOTICES.md) records dependency terms, including our rebuilt scdbpf source component with its permissive replacement decoder.

Runtime state paths are resolved from the application base directory, not the shell's current working directory. Override the base directory with the `sc4.menu.builder.home` system property or `SC4_MENU_BUILDER_HOME` environment variable when needed.

Scanner diagnostics note: `MissingDuringScan` means the filesystem walk reported a file visit that could not be stat/read at that path. The scanner does not infer expected `.SC4Desc` files from `.SC4Model` files or assume every model has a desc.

## Build

Prerequisites: JDK 25 or newer (`java` and `javac` on `PATH`), Bash, `curl`, and either `sha256sum` or `shasum`. On Windows, use a Bash environment with these tools available. Scala and sbt do not need to be installed separately.

The tracked `tools/sbt` wrapper downloads sbt's pinned 1.12.11 launcher from Maven Central on first use and verifies its committed SHA-256 before installing it. Every subsequent invocation verifies the cached launcher too. The JAR and build caches are ignored local files, not part of the repository. First use also needs network access to resolve sbt, plugins and project dependencies.

The same build also downloads the checksum-pinned scdbpf source archive, excludes its original QFS codecs and compiles our reviewed replacement automatically. Only replacement files and checked patches are tracked. No separate fork checkout or local JAR installation is required. [Source overlay and upstream update procedure](fork/scdbpf/UPSTREAM.md).

Run the contributor test suite:

```sh
./tools/sbt test
```

Build the application JAR:

```sh
./tools/sbt assembly
```

Output: `dist/sc4-menu-builder-0.1.0-alpha.1.jar`. Tests run sequentially in a forked headless JVM with a disposable application home; see [Testing](docs/testing.md). Synthetic tests do not require an installed game; optional local-data checks report when their inputs are unavailable.

If the launcher download fails, check network access and rerun. For an offline launcher setup, copy the exact sbt 1.12.11 launcher to `tools/sbt-launch.jar`; its required SHA-256 is `b4c0c55d68f11b1510d884641cb1b1456191dac40ddc958bf86c825adc344e16`. A checksum mismatch stops execution; move that file aside before retrying. Fully offline builds additionally require all sbt/plugin/project dependencies and the pinned scdbpf source archive to be cached (see the source overlay guide). Launcher details: [sbt installation documentation](https://www.scala-sbt.org/1.x/docs/Setup.html).

After a first build, the optional wrapper regression checks can be run with Python 3.9 or newer: `python3 tools/tests/test-sbt-bootstrap.py`. They use temporary folders and mocked downloads/Java; Python is not required by the build wrapper itself.

The release ZIP is built with:

```sh
SC4_MENU_BUILDER_CREATE_ZIP=1 ./tools/build-fat-jar
```

That command runs the sequential headless test suite, builds `dist/sc4-menu-builder.jar`, writes portable launchers, copies the install guide, release notes, project MIT license and third-party notices/licenses, and creates `dist/sc4-menu-builder-<version>.zip`. The generated launchers set the packaged folder as the app home so config/cache/logs stay beside the JAR. ZIP builds also enforce the exact payload/manifest/version contract and write a SHA-256 sidecar. Release candidates are built on GitHub from a version tag; see the [release procedure](docs/packaging-plan.md#release-procedure).

For a local developer launch from source, use:

```sh
./start.sh
```

Packaged-app testing should use the generated launcher after building:

```sh
./dist/start.sh
```

If a normal `clean` gets stuck in old sbt temp files, use the guarded rebuild helper. It moves known stale sbt target temp trees into ignored `.build-cache/quarantine/` before running `clean compile`:

```sh
tools/rebuild
```

Those quarantined directories are still temporary build artifacts. They are moved instead of deleted because recursive deletion was the operation that hung on the pathological sbt temp trees. Purge them explicitly when no project sbt process is running:

```sh
tools/purge-build-quarantine
tools/purge-build-quarantine --older-than-days 7
tools/rebuild --purge-quarantine
```

Recovery refuses symlinked generated paths and failed process detection. Each new quarantine has an ownership marker; purge removes only marked immediate children matching the age filter. Unmarked legacy folders are preserved for manual inspection. A recovery lock remains held through `clean compile`; stale locks after an abrupt kill require manual inspection before removal. `--purge-quarantine` performs a separately guarded purge before rebuilding.

Stop all builds before recovery. The guard recognizes this repository's `tools/sbt` launcher; it cannot prevent a separately started build or detect every IDE/global sbt invocation. Do not change generated directory paths while recovery runs.

## Contributor guides

- [Contributing](CONTRIBUTING.md): design rules and meaningful verification.
- [Architecture](docs/architecture.md): package responsibilities, state and worker ownership.
- [Testing](docs/testing.md): synthetic/component/helper checks and platform limits.
- [Performance](docs/performance.md): reproducible profiles, source/cache contracts and budgets.
- [SC4 semantics](docs/sc4-menu-placement-research.md) and [export semantics](docs/sc4-export-semantics-review.md).
- [Editing workflow](docs/menu-edit-workflow.md) and [managed edit/export invariants](docs/managed-edit-export-invariants.md).
- [Internationalization](docs/internationalization.md).
- [Cache strategy](docs/plugin-indexing-cache-strategy.md).
- [Packaging](docs/packaging-plan.md) and [release checklist](docs/release-smoke-checklist.md).

Optional read-only review lenses for coding agents are described in the [agent guide](docs/agent-guide.md#review-lenses). They are contributor aids, not build or application dependencies.
