# Resource Editing Foundation

Source contract reviewed: 2026-10-09.

This note tracks the non-destructive foundation for editing menu-related display resources: names, descriptions, and icons for entries and menu buttons.

## Goals

- Keep original Plugins/core files read-only.
- Store generated text/icon resources in SC4 Menu Builder output DATs.
- Use cohort Exemplar Patch data to point exemplars at generated resources when the original exemplar has no suitable resource key, or when runtime behavior requires explicit redirection.
- Reuse existing LTEXT/icon references when possible so simple text/icon replacement stays small and compatible.
- Keep this layer UI-neutral so entry editing, menu-button editing, and the Icon Builder can all use it.

## Resource Planning And Output

- `DbpfPackageWriter` can write one DBPF package containing:
  - cohort Exemplar Patch entries,
  - LTEXT resources,
  - raw PNG resources.
- `DbpfCohortPatchWriter` now delegates to `DbpfPackageWriter`, preserving the existing export API.
- `DisplayResourceEditPlan` builds generated resource entries from a `DisplayResourceBinding` plus edits:
  - name and description edits produce LTEXT resources,
  - icon edits produce PNG resources under the canonical lot-icon PNG group,
  - missing name/description/icon exemplar references produce one generated cohort patch that sets `User Visible Name Key`, `Item Description Key`, and/or `Item Icon`.
- Generated text resources use `GeneratedPatchIds.GeneratedResourceGroupId` (`0x53434D42`, `SCMB`).
- Generated icon resources use `TgiKey.LotIconPngGroup` because `Item Icon` stores only the icon instance ID and existing resolution expects that canonical PNG group first.
- Generated instance IDs are deterministic and collision-aware through `StableInstanceIds`.
- The managed project persists `EditDisplayResources` operations for an entry, menu button, or unknown owner.
- `ManagedDisplayResourceEdits` aggregates repeated edits to the same target and binding before writing, so the last edit for each display field wins and produces one final resource plan. Different payloads sharing one LTEXT/PNG TGI block export.
- The Export preview can show display-resource edits alongside menu assignment/order rows, including a resource-specific filter, details pane output, and resource-scoped managed-change removal.
- `ExportWriteController` and `MenuExportWriter` now write menu cohort patches and generated display resources into the same output DBPF package.
- Managed-output health now inspects generated LTEXT/PNG resources:
  - mismatched or missing generated resource content is stale output,
  - generated LTEXT/PNG entries left behind outside the current managed resource plan are stale extras,
  - later packages overriding managed LTEXT/PNG TGIs are reported as external resource overrides.
- Resource health uses the full plugin `TgiIndex`, not the menu-only TGI index, because a generated DAT can contain only LTEXT/PNG resources and no menu-definition cohorts.
- The generic display-resource editor dialog can stage and clear managed name, description, and canonical `176x44` PNG strip edits for supported owners.
- Entries and existing submenu buttons use this shared dialog; future owner types should reuse `DisplayResourceEditorSubject` rather than creating a separate resource-edit UI.
- Existing submenu button edits are non-destructive managed display-resource edits targeting the button exemplar TGI with owner kind `MenuButton`.
- The menu-button resource binding tracks the button exemplar, `User Visible Name Key`, `Item Description Key`, and `Item Icon` IID from the discovered `Misc Catalog` button.
- Menu-button resource export does not rely on overriding the original LTEXT/PNG resources. It generates SC4 Menu Builder-owned display resources and patches the button exemplar keys, because in-game testing showed duplicate button display resources in a later DAT were ignored even though the tool could read them.
- Tree labels, button details, and tree icons reflect staged managed button display-resource edits before DBPF export.
- The tree context menu exposes `Edit Menu Button...` for existing submenu buttons and scoped removal for managed display-resource edits attached to the selected button.
- `DisplayResourceEditController` owns shared save/clear worker behavior for display-resource edits so entry and button paths use the same autosave fencing, managed project session update, and UI error handling.
- The entry resource editor dialog can stage and clear managed name, description, and canonical `176x44` PNG strip edits for one installed effective entry at a time.
- Users can open the resource editor from the entry table context menu or by double-clicking an editable row.
- Entry display resolution now carries a `DisplayResourceBinding` so UI edits reuse existing `User Visible Name Key`, `Item Description Key`, and `Item Icon` references where possible.
- Staged entry display-resource edits are projected back into the Entries table without mutating the raw resolved row data: edited names/icons are used for display and search, and the Source column carries `display name`, `display description`, and/or `display icon` markers.
- The Export preview resource details list edited field values so users can inspect pending generated LTEXT/PNG content before writing.
- Export preview resource rows derive their visible state from managed-output health:
  - Matching resource keys with conflict/override evidence produce `Needs Review`; matching stale/missing evidence produces `Pending`.
  - Evaluated matching output can be `Satisfied`. Before Health evaluation, the preview uses edit/output timestamps; that provisional state is not byte verification.
- The resource editor dialog saves managed edits through a background `SwingWorker` so the Apply busy marker and progress bar can repaint while managed-project save and preview refresh work runs.
- [Icon composition](icon-builder-plan.md) uses UI-neutral image primitives and returns final PNG bytes for `DisplayResourceEdit.IconPng`.
- The entry resource editor now offers `Build Icon...`, a basic source-image-to-SC4-strip dialog that returns generated PNG bytes through the same managed icon edit path as canonical strip import.

## Important Semantics

- For entry edits, if an exemplar already has a name or description key, the planner writes the replacement LTEXT at that key and does not patch the exemplar key property.
- If an existing LTEXT key has a malformed type component, the planner writes the canonical `LTEXT` type for the same group/instance, matching the display resolver fallback.
- For entry edits, if an exemplar already has an `Item Icon`, the planner writes the replacement PNG with that same icon IID and does not patch `Item Icon`.
- If any key/icon reference is missing, the planner generates a stable resource and patches the exemplar through an Exemplar Patch cohort.
- For menu-button edits, the managed export path always uses generated resources and a button-exemplar patch for edited fields, even when existing name/description/icon references are present.
- New menu-button creation is not a cohort-only operation. `GeneratedMenuButton` composes a real non-cohort `Misc Catalog` exemplar under `0x6534284A-0x2A3858E4-<id>` plus LTEXT/PNG resources. Generated button exemplars must use a blank parent cohort (`0x00000000-0x00000000-0x00000000`), matching working submenu button DATs; using the DBPF Directory TGI as the exemplar parent produced a crash-prone malformed button. The button IID, `Item Button ID`, and icon IID intentionally match because Submenus DLL empty-submenu handling assumes IID equals Button ID. The managed project stores `CreateButton` intent, Export preview shows generated-button rows, Health checks generated button exemplar/LTEXT/PNG output, and the writer emits the real exemplar/resources with managed output.
- For generated resource IDs, health uses the same reserved-TGI semantics as the writer: TGIs from the managed output files are ignored when deciding deterministic generated IDs, while other installed resources remain reserved.
- Entry and menu-button editors support direct text fields, canonical strip import and dedicated icon builders. Generated-button creation/deletion and managed resource removal use their respective command owners.
- Dialog/action helpers own controls and busy feedback; `DisplayResourceEditController` performs shared background save/clear, and Main coordinates order/display changes. Source bindings and raw row data remain immutable. Save and clear capture project/workspace intent before dispatch and guard completion with the current host and published load; save also guards its deferred refresh. Unchanged clears perform no persistence. Already committed bytes survive obsolete presentation. This is not a guarantee of crash durability or native modal behavior.

## Limits

The shared editor also supports signed Item Order through the separate order-edit path. Generated-button display rename, order and scoped removal are implemented; removal can remove contained managed changes or retain them as orphaned entries. Broader structural button editing and selectable entry-state presets remain limited.

The project stores final PNG bytes, not editable crop/overlay recipes. Resource replacement can still be overridden by a later installed package; inspect Health after reload. Image composition and synthetic DBPF contracts do not establish every in-game rendering or modal interaction result. See [export constraints](sc4-export-semantics-review.md) and the [release checks](release-smoke-checklist.md).
