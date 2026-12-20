# Alpha release smoke checklist

Qualify the exact package before sharing it. Automated contracts, source construction, physical desktop interaction and in-game observations provide different evidence; record each result against the candidate version and source commit. See [workflow coverage](release-workflow-test-coverage.md) and [packaging](packaging-plan.md).

## 1. Source and build

- Select a clean reviewed source commit. Confirm retained source, component overlay, documentation, artwork provenance and dependency notices are current.
- Confirm the intended version in `src/main/resources/ch/jevans/sc4menu/app.properties`.
- Build the candidate from its version tag as described in the [release procedure](packaging-plan.md#release-procedure). Confirm the Verify workflow passed for the same commit and the Release candidate workflow passed, then download the ZIP and checksum from the draft release. A local ZIP build is only a rehearsal.
- Confirm the current scdbpf overlay source check and dependency hash/notice verification pass. A previously assembled JAR does not qualify later source edits.
- Confirm [installation](../INSTALLATION.md) and [release notes](../RELEASE_NOTES.md) match this payload and its limitations.

## 2. Archive verification

The expected extracted payload is:

- `sc4-menu-builder.jar`
- `start.sh`, `start.command`, `start.vbs`
- `LICENSE`, `THIRD_PARTY_NOTICES.md`, `licenses/third-party/`
- `INSTALLATION.md`, `RELEASE_NOTES.md`
- `icons/sc4-menu-builder-512.png`

The workflow runs `./tools/verify-release-zip --write-checksum`, which checks exact archive membership, version, runtime/application classes, launchers and notice/artwork bytes, then writes the `.zip.sha256` sidecar. Check the download by running `shasum -a 256 -c` on that sidecar in the folder that holds both files. Confirm no runtime config, caches, logs, private development records or external SC4 data are packaged.

Keep the verified ZIP unchanged. Extract a separate copy for launch checks; those checks create runtime state beside the JAR. Later distribution uses the qualified archive and requires the owner's publication decision.

## 3. Launch and first-run setup

Launch from the extracted package with Java 25 or newer:

- macOS/Linux: `./start.sh`; also exercise `start.command` on macOS.
- Windows: double-click `start.vbs`. For console diagnosis, run `java -jar sc4-menu-builder.jar` in that folder.

Check the title, About version and window/task icon where the platform supports it. Confirm config/cache/logs use the extracted application folder with the supplied launchers. Test a writable path containing spaces.

With empty runtime config:

- Confirm Welcome Wizard/Settings order, browse and supported auto-detection for Plugins, core game data, locale DAT, output, canonical tree and optional overlay source.
- Cancel before accepting settings and verify the documented exit/fallback behavior.
- Accept settings with a copied test profile. Confirm first-cache progress is visible and a subsequent warm launch reuses it.

A source construction smoke establishes that Main/Settings can initialize; it does not qualify these physical interactions or native modal timing.

## 4. Packaged editing journey

Use copied Plugins/game/canonical inputs. Record file hashes before and after the journey to verify those original inputs remain unchanged; keep generated output in its designated test folder.

- Select an installed building. Move/copy it, then physically drag/drop a small multi-selection.
- Reorder an entry with signed Item Order, edit its name/icon, and exercise undo/redo. Check tree/table/Export/details agreement and preserved selection/viewport.
- Create a submenu button, exercise its move/order/display operations, and remove a managed-created button using the intended contained-change disposition.
- Remove a managed change from Entries or Export and restore it with Undo when draft history is empty. Check location review behavior.
- Restart and verify managed intent and reversible overlays are restored without inventing pending changes for satisfied output.
- Exercise close or workspace turnover around a save/clear/removal and confirm stale callbacks do not overwrite the new workspace. Already admitted physical saves may finish; inspect their actual outcome.

Use the [coverage guide](release-workflow-test-coverage.md) to target physical delivery/modal gaps rather than repeating every synthetic permutation.

## 5. Write, Health and maintenance

- Write generated DBPF output, checking the intended chooser/overwrite confirmations and selected output destination.
- Confirm pending targets become current/satisfied after eligible delta refresh or fallback reload.
- Open Project Health through Maintenance and the Export state surface; inspect source conflicts read-only.
- Create a controlled missing/stale generated-output case in the test profile, rebuild managed output and confirm Health returns to current.
- Rebuild caches. Confirm edits/history remain intact, then select Refresh before Write or Health repair is available again.
- If testing output migration, use copied managed files and verify destination/settings, old-file transfers and any reported recovery artifacts. Named-set conflict repair is intentionally hidden.
- Verify original input hashes remain unchanged. Do not use original game/mod files to simulate corrupt or stale inputs.

## 6. Optional diagnostics

Check Overview counts after startup; search Patch Sources, show contents in Entries and reveal an available source folder. Inspect installed/not-installed Target References and their available navigation actions.

## 7. In-game observations

With the required Submenus DLL active and the generated test DAT enabled:

- Check a moved building in its intended submenu.
- Open a generated submenu button and check its name/icon.
- Check a representative Flora click-cycle, including placement versus representative-only order.
- If advertising aliases, check the supported alias examples and disclose remaining Flora/network limitations. Equal-order tie behavior needs representative game evidence.

Remove or disable only the generated test output afterward if it is temporary.

## 8. Candidate record and release decision

Record version, source commit, build/check commands, archive checksum, platforms and each automated/desktop/in-game outcome in maintainer release tracking. Mark unrun checks as pending; record explicit accepted alpha limitations rather than declaring all platforms clear. Hosted CI execution must be verified separately from the workflow file's presence.

Publishing the draft release and making the repository public are separate owner decisions after reviewing this evidence.
