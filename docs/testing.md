# Testing and contributor verification

## Standard gate

Use Java 25 and the repository bootstrap wrapper:

```sh
./tools/sbt test
```

The build disables parallel execution within each project's tests. Application tests run in a fresh forked JVM with `java.awt.headless=true` set before AWT initializes. Each test task receives a unique temporary application home via `sc4.menu.builder.home`. `AppPaths` therefore keeps settings, logs and caches away from the repository and the user's configured runtime folders. The cleanup hook removes only that task's captured home, without following symlinks. An abruptly killed JVM/build or a failure before tests start (such as compilation) can leave a temporary home behind.

Focused commands use the same policy:

```sh
./tools/sbt 'testOnly ch.jevans.sc4menu.ui.PluginAnalysisPrewarmControllerSuite'
```

Repeated test tasks in an interactive sbt session receive separate homes. The codec subproject uses synthetic byte streams and has no application runtime paths. No installed game or private local data is required by the synthetic gate; optional corpus checks report unavailable inputs. Headless tests cannot establish desktop appearance or in-game behavior.

The forked runner needs local JVM communication through sbt's test-agent socket. Restricted execution environments may need permission for that socket. These defaults implement sbt's documented [forked test, sequential execution and no-argument cleanup settings](https://www.scala-sbt.org/1.x/docs/Testing.html).

## Build and helper gate

```sh
./tools/sbt test verifyScdbpfSources assembly
python3 tools/tests/test-sbt-bootstrap.py tools/sbt-launch.jar
python3 tools/tests/test-icon-generator.py
python3 tools/tests/test-perf-check.py
python3 tools/tests/test-cold-benchmark.py
python3 tools/tests/test-build-recovery.py
```

For the assembly's metadata version, also run:

```sh
app_version=$(sed -n 's/^app.version=//p' src/main/resources/ch/jevans/sc4menu/app.properties)
python3 tools/tests/test-third-party-packaging.py "dist/sc4-menu-builder-${app_version}.jar"
```

Assembly alone deliberately skips tests; use the combined command when qualifying a candidate. Bootstrap and contributor-wrapper checks mock command execution inside temporary fixtures; no real game data or primary build cache is modified. Packaging checks use the real assembly in disposable fixtures and exercise payload, notice, manifest and filesystem guards. Python 3.9 or newer is needed for these helper checks, not for the sbt wrapper.

The release helper also supplies a temporary home and headless environment as outer process safeguards; application test JVM isolation is owned by the build and overrides inherited application-home settings.

## Refactoring contracts

Prefer executable behavior at the owning boundary: capture intent, dispatch work off the EDT, control worker checkpoints, publish results on the EDT, and assert whether the operation proceeds or is rejected. Blocking latch waits must be evaluated outside munit assertion macros when workers can enter assertions, to avoid holding the suite monitor while waiting for the worker. Use bounded waits for completion and explicit checkpoints for ordering; fixed sleeps do not prove synchronization.

Some architecture checks still inspect source text. Keep scheduling guards until an extracted owner has equivalent executable coverage, then replace the location-specific check in the same change. Passing source checks alone is insufficient evidence that a moved worker retains behavior. Changes to writer/persistence/cache ownership require the affected executable contracts and the full suite when their integration risk warrants it.

## Continuous integration

`.github/workflows/verify.yml` starts from a fresh checkout on Ubuntu and macOS, installs Temurin 25, and runs the combined build and helper gates. It has read-only repository permission and does not publish artifacts or a release. Actions are pinned to immutable commits: [checkout v7.0.1](https://github.com/actions/checkout/releases/tag/v7.0.1) and [setup-java v6.0.1](https://github.com/actions/setup-java/releases/tag/v6.0.1).

Native Windows runner qualification is still pending: source-preparation and helper checks include symlink and Unix-shell contracts. Packaged Windows smoke, manual desktop interaction and in-game output checks remain separate release gates in the [release checklist](release-smoke-checklist.md). A locally passing clean clone validates the candidate on this machine; hosted CI results become available after an authorized GitHub upload.

`.github/workflows/release.yml` builds release candidates from version tags; see the [release procedure](packaging-plan.md#release-procedure). Only its draft job may write to the repository's releases. It additionally pins [upload-artifact v7.0.2](https://github.com/actions/upload-artifact/releases/tag/v7.0.2) and [download-artifact v8.0.2](https://github.com/actions/download-artifact/releases/tag/v8.0.2). Verify runs for branch updates and pull requests, not for tags.

## Contributor wrapper contracts

Run `python3 tools/tests/test-icon-generator.py`, `python3 tools/tests/test-perf-check.py` and `python3 tools/tests/test-cold-benchmark.py` for disposable temporary-workspace, failure and argument-boundary checks. These invoke copied wrappers and local recording command fixtures; they do not use real game/Plugins data. Real icon generation and sbt performance parsing are qualified separately with copied artwork or generated synthetic data.

Recovery contracts: `python3 tools/tests/test-build-recovery.py` exercises marked quarantine/purge, repeated unique allocations, symlink refusal, process-detection failures, inventory failure, age filtering and exclusion while a foreground build succeeds or fails. All moves/deletions use disposable copied helpers and synthetic trees; the primary build cache is untouched.

## Migration settlement failure diagnostics

The throwing-diagnostics/presenter-loss contract reports the migration result, host adoption, committed outcome and root-admission availability when its success assertion fails. It retains real filesystem IO and the original success requirement. A failure must be investigated using those observations; do not hide it behind retries, sleeps or weakened assertions. Record unexplained failures and their observations even when isolated and full rechecks pass.

## Cross-thread assertion ownership

Use `require` for fixture checks inside Swing EDT or worker callbacks; keep MUnit assertions on the test thread. A MUnit assertion awaiting a callback can hold the suite assertion monitor while the callback attempts another assertion, producing a misleading timeout. Keep waits bounded and retain worker/EDT stack clues when qualifying asynchronous ownership. Do not increase timeouts to mask that contention.

## Optional local Flora patch samples

The representative two-file Flora override probe is opt-in through `SC4_TEST_FLORA_PATCH_SAMPLES` or JVM property `sc4.test.floraPatchSamples`. Point it at a local folder containing `original.dat` and `replacement.dat`: the former assigns exemplar `0x6534284A-0xE83E0437-0x5F83000B` to parent `0x9DFA56BB`, and the latter overrides it to `0xAE352D86`. The test reads both files without modifying them; explicitly configured missing samples fail. With no sample folder it reports unavailable inputs. Do not commit copied game/mod files. Generated synthetic contracts cover ordinary source precedence independently.
