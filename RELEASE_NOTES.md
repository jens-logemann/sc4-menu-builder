# SC4 Menu Builder 0.1.0-alpha.1 Release Notes

These notes describe the prepared alpha of SC4 Menu Builder, a non-destructive SimCity 4 menu editor that writes generated Exemplar Patch DAT output instead of modifying original plugin or game files.

## Planned distribution

- Artifact: `SC4 Menu Builder-0.1.0-alpha.1.zip`
- Install and first-run guide: [INSTALLATION.md](INSTALLATION.md)
- Publication and the download location will be announced after candidate qualification.

## Requirements

- Java 25 or newer.
- A working SimCity 4 Deluxe installation and Plugins folder.
- memo's Submenus DLL installed and active in the Plugins folder; it is required for generated custom submenus to work in-game.

## Highlights

- First-run Welcome Wizard and Settings flow for Plugins, core game data, Locale DAT, output folder, canonical tree source, and button overlay source.
- Menu tree and Entries browsing for selected menus and All Entries, with filters, search, details, tooltips, source files, override chains, blocked rows, overwritten rows, disabled files, and not-installed target references.
- Managed edit workflow for moving, copying, removing, and reordering entries; creating and moving submenu buttons; editing display names/icons; undo/redo; autosave; and restart restoration.
- Export preview and Project Health explain pending/current/stale output, generated-button work, external overrides, missing output, and repair paths.
- Generated DBPF writer emits cohort-based Exemplar Patch output for supported changes, including building submenu patches, item-order patches, grouped Flora click-cycle output, and generated display resources.
- Diagnostics views expose project overview, patch sources, and target references for inspection and troubleshooting.
- Background indexing and cached Plugins validation keep browsing responsive; guarded save/export lifecycles preserve current workspace state and committed output.

## Safety And Recovery

- Back up your Plugins folder before serious testing.
- Prefer testing with a copied or temporary Plugins profile first.
- The app reads original plugins and core game files for analysis but writes generated output only to the configured output folder.
- If generated output behaves unexpectedly in-game, remove or disable the generated DAT and report the affected menu/entry details.

## Important Editing Behavior

- **Remove** normally removes an explicit submenu assignment. It does not delete the building, plugin, or other item from SimCity 4, and an implicit game rule may still place that item in a menu.

## Current Limitations

- This release is a portable Java application, not a native installer or signed app bundle.
- Windows `start.vbs` cannot carry a custom Explorer icon; the running Swing window/taskbar icon is the supported alpha icon path.
- Non-English interface translations are generated first-pass coverage and have not received thorough human review.
- Direct multi-menu copies are not supported for Flora, network-related items, and other entries whose SC4 data can store only one submenu parent. The tool blocks unsafe output and may offer an experimental generated alias instead; Flora and network behavior requires in-game validation.
- Cache freshness normally uses file path, kind, enabled state, size, and modification time. An external rewrite that preserves all of that metadata cannot be detected automatically; use **Maintenance > Rebuild Caches**, then **Refresh**, before further writing or output repair.

## Alpha Feedback Requested

The following behavior still needs broader real-world validation:

- Report a concrete example if entries with the same sort value appear in a different order in SimCity 4 than in the tool.
- Check generated aliases in-game, especially for Flora and network items, and report any difference from the original item or expected Flora cycle.
- Report unclear, incorrect, or unnatural interface translations, including the language and the screen or dialog where the text appears.

## Not Included In This Alpha

- Named export-set management and sharing selected groups of changes.
- Automatic cleanup output for historical third-party submenu references to entries that are not installed.

## Reporting Problems

1. Disable or remove the generated SC4 Menu Builder DAT. This returns control to the original plugin and game files.
2. Open **Maintenance > Project Health** and review any reported missing, stale, or externally overridden output.
3. Use **Rebuild Managed Output** when the generated DAT no longer matches the changes shown by the tool.
4. Use **Rebuild Caches**, then **Refresh**, when plugin files were replaced externally but the displayed analysis did not change.
5. When reporting a problem, include the SC4 Menu Builder version, operating system, affected menu and entry, source mod if known, expected and actual behavior, and relevant screenshots. Logs are stored under `logs` in the application data home (the extracted folder with the supplied portable launchers). Review logs and screenshots for personal paths or other private details before posting them.
