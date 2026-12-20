# Packaging and release verification

## Supported distribution

The implemented release is a portable ZIP containing one assembled application JAR and launchers. Users need Java 25 or newer and a writable extracted folder. Source development uses `./start.sh`; packaged testing uses the generated `dist/start.sh`. See [installation](../INSTALLATION.md) and [contributor verification](testing.md).

Native app images/installers are not implemented. Introducing them requires an explicit per-user data-home policy, target-platform builds and signing/distribution decisions. Current packaged launchers place config/cache/logs beside the JAR through `sc4.menu.builder.home`; that policy is unsuitable for an unwritable installation directory.

## Build commands

```sh
./tools/build-fat-jar
SC4_MENU_BUILDER_CREATE_ZIP=1 ./tools/build-fat-jar
```

The helper runs sequential headless tests and assembly, then stages `dist/sc4-menu-builder.jar`. Application test-home isolation is owned by the build; the helper also supplies an outer temporary home. The version comes from `src/main/resources/ch/jevans/sc4menu/app.properties`.

To select the ZIP output folder:

```sh
SC4_MENU_BUILDER_CREATE_ZIP=1 \
SC4_MENU_BUILDER_ZIP_OUTPUT_DIR="$HOME/Downloads" \
./tools/build-fat-jar
```

A packaging-only rebuild is available after separately qualifying the exact sources:

```sh
SC4_MENU_BUILDER_SKIP_TESTS=1 ./tools/build-fat-jar
```

Skipping tests is not release qualification. The helper replaces its generated release JAR/ZIP and owned license subtree; retain wanted earlier artifacts elsewhere before rebuilding. It does not package runtime settings, caches, logs or game data.

## Release procedure

`.github/workflows/release.yml` builds the release ZIP. It never publishes: a version tag produces a draft release, and the owner publishes it after testing.

1. Set the version in `app.properties`, the `AppInfo.scala` fallback, `AppInfoSuite`, `AboutDialogSuite`, `README.md` (two places) and `RELEASE_NOTES.md`. Update the release notes; they become the release text. Commit, upload `main` and wait for the Verify workflow to pass.
2. For a rehearsal, run **Actions > Release candidate > Run workflow**. It builds the ZIP, keeps it as a workflow artifact and shows the release text in the run summary. It skips only the tag check and the creation of the draft.
3. Tag the commit with `v` plus the version, for example `v0.1.0-alpha.1`, and upload only that tag. The workflow rejects a tag that does not match `app.version` or a commit that is not on `main`. It runs the source overlay check, the full tests, the ZIP build and verification, and the packaging contracts. It then attaches the ZIP and checksum to a draft release, marked as a pre-release when the version contains a hyphen.
4. Download the ZIP from the draft and complete the [release checklist](release-smoke-checklist.md) with that file.
5. Publish the draft. If the candidate fails, delete the draft, fix the problem and use a new version and tag; do not move an existing tag.

If only the draft job failed for a temporary reason, rerun that job. It refuses to run when a release or draft already exists for the version; delete an incomplete draft first. A rerun uses the workflow file from the tagged commit, so it cannot pick up a workflow fix. In that case download the run's `release-candidate` artifact and create the draft by hand from those files.

## Payload and guards

The staged payload contains:

- `sc4-menu-builder.jar` and `start.sh`, `start.command`, `start.vbs`.
- Project `LICENSE`, `INSTALLATION.md`, `RELEASE_NOTES.md`, `THIRD_PARTY_NOTICES.md`.
- `licenses/third-party/` and `icons/sc4-menu-builder-512.png`.

ZIP creation uses a unique temporary staging directory with the top-level folder `SC4 Menu Builder`. Launchers pass the extracted folder as the application home, independently of launch cwd. Windows console diagnosis can use `java -jar sc4-menu-builder.jar` from that folder.

`tools/verify-release-zip` checks archive integrity, exact payload membership, metadata version, main-class manifest, approved application/runtime class packages (including multi-release entries), launcher arguments and required notice/icon/document bytes. With `--write-checksum`, it writes a SHA-256 sidecar for the verified ZIP; the ZIP build helper supplies that flag. These checks do not establish desktop interaction or in-game output correctness; complete the [release checklist](release-smoke-checklist.md) against the exact package.

## Dependency notices

The managed resource generator checks the runtime artifact set and SHA-256 hashes against `licenses/third-party/artifacts.tsv`. Required project/component licenses and provenance are embedded under `META-INF/sc4-menu-builder/`; the portable payload carries matching external copies. `tools/verify-third-party-notices` checks byte preservation. Disposable packaging contracts run against the real assembly:

```sh
python3 tools/tests/test-third-party-packaging.py dist/sc4-menu-builder.jar
```

The [source overlay](../fork/scdbpf/UPSTREAM.md) replaces the excluded upstream codecs with the pinned adapted decoder and uncompressed output path. Project MIT licensing does not replace dependency license terms. Review changed runtime artifacts, source ancestry and notice requirements before updating pins.

## Application artwork

[Asset provenance](../ASSET_PROVENANCE.md) records the project-owned icon source. `tools/generate-app-icons` deterministically produces macOS `.icns`, Windows `.ico`, Linux PNG and bundled Swing icon sizes from `packaging/icons/source/sc4-menu-builder-source.png`. Its compilation workspace is unique and cleaned on exit; disposable wrapper checks are in `tools/tests/test-icon-generator.py`.

Small runtime/Windows sizes use a simplified road/menu glyph for legibility. Swing/Dock/taskbar icons are bundled resources; they do not guarantee a custom Explorer/Finder icon for a JAR or Windows Script Host launcher. The macOS wrappers set Dock name/icon JVM arguments. Native application bundles would require separate packaging.
