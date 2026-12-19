# Managed Edit And Export Invariants

This document is the compact review checklist for the managed edit/export pipeline. It exists because this area is easy to break when draft UI state, persistent managed intent, scanned generated DAT state, and health diagnostics drift apart.

## Sources Of Truth

- `MenuAssignmentIndex`: scanned installed state. It is read-only and reflects effective load order, including generated output DATs when present.
- `MenuEditDraft`: current in-memory edit session. It is the current draft projection and may be clean even when managed changes are tracked and satisfied by installed output.
- `ManagedMenuProject`: durable SC4 Menu Builder intent. Generated DATs are rebuildable artifacts; this file is the primary record of tool-owned changes.
- `MenuExportPlan`: pure comparison between a draft graph and a scanned base graph. It must distinguish pending DBPF writes from satisfied managed output.
- `ManagedProjectHealth`: diagnostic comparison between durable managed intent, generated output files, and the scanned installed graph.

Building submenu relationship identity ignores `Item Button Class` in both `MenuEditDraft` and `MenuExportPlan`; `Building Submenus` is keyed by target building and parent menus. Flora/network-style rows keep button class as part of identity. Managed project replay must not lose a copy-back operation when older and newer operations disagree only on the default building button class.
Generated display resources are part of managed output health too. Health must compare managed LTEXT/PNG content, detect leftover generated LTEXT/PNG resources, and report later packages that override managed resource TGIs.

## Draft Replacement Rule

A clean draft after startup or post-export reload means "there are no active unsaved edits in the Entries view." It does not mean "delete current-session managed changes."

- Preview/export/health must replay the loaded managed project when no active draft override exists.
- Active edit, undo, and redo set the draft override flag and may replace current-session managed intent.
- Removal preview/action must use the same replacement flag as export preview. Otherwise a clean reload can hide or delete satisfied same-session changes before removal is applied.
- Autosave replacement is intentionally current-session scoped; previous sessions remain durable managed intent.
- Rebuild the window's draft from the saved project only through `SavedDraftRebuild`. After a failed rebuild, no old or empty draft may stay editable, because saving it would replace saved work. The workspace is withdrawn until a reload from disk succeeds. The same applies when a full load fails before it restores the draft.

Relevant tests:

- `ManagedProjectSessionSuite.preview draft preserves satisfied current-session changes after a clean reload`
- `ManagedProjectSessionSuite.save after export can preserve current-session state when writing from a clean managed preview`
- `ManagedProjectSessionSuite.managed change removal preserves satisfied current-session siblings after a clean reload`
- `SavedDraftRebuildSuite`
- `WorkspaceSnapshotPublicationSuite`

## Output Intent Rule

Relationship/menu-placement intent and order-only intent are different output shapes.

- Relationship intent may write parent menu properties: `Building Submenus` or `Item Submenu Parent ID` plus `Item Button Class`.
- Order-only intent writes `Item Order` and must not preserve or recreate relationship cohorts unless a relationship was touched.
- Managed output scope writes all representable managed targets, including satisfied targets, so overwriting the default generated DAT does not drop older managed changes.
- Pending-diff scope is for low-level tests and research; the UI uses managed-output scope.

Relevant tests:

- `MenuExportPlanSuite.plans order-only vanilla entries without inventing submenu parents`
- `MenuExportWriterSuite.managed output scope preserves satisfied order-only intent without rewriting relationships`
- `ManagedProjectHealthSuite.reports stale generated relationships left behind by order-only managed intent`

## Generated Output Health Rule

Health checks compare what the writer would generate now against what the generated output files currently contribute.

- Missing default output is repairable when managed changes exist.
- Stale output is repairable when pending DBPF targets remain.
- Extra generated targets are repairable by rebuilding the generated output, including the empty-DAT case after all managed changes are removed.
- External overrides are not repaired automatically; they are inspected by source file. This applies to relationship patches, generated `Item Order` patches and display resources. Output-location recommendations consider all diagnosed override sources using the modeled plugin load order.
- Internal export-set conflict repair disables conflicting non-default sets only; the default managed set remains enabled. Named-set repair remains hidden from the current UI.

Relevant tests:

- `ManagedProjectHealthSuite.reports extra generated targets when some managed changes remain`
- `ManagedProjectHealthSuite.reports generated order patches that are outside the current managed output plan`
- `ManagedProjectHealthSuite.reports external override when a later patch supersedes generated item order output`
- `ManagedProjectRepairSuite.conflicting export set repair disables only enabled non-default conflict sets`

## Removal Rule

Managed removal is semantic and must update durable intent, export sets, preview data, and health expectations together.

- Scope can be one entry, selected entries, one parent or selected menu, one menu button, one display-resource target, or the whole game.
- Kinds include placement, order, created-button, display-resource, alias and orphan operations; removal can target a supported kind or all kinds.
- Removing a move/copy also removes or narrows dependent derived order support.
- Removing one entry from an explicit reorder keeps remaining changed order hints.
- Removal must not force a full plugin/index reload for a small state change.
- Capture the confirmed project, draft, replacement flag and host before a modal choice. Revalidate that authority after confirmation, around autosave drain and before persistence/adoption.
- A physically completed save may survive workspace turnover. Report it as saved even when a later step fails. Retain that outcome without publishing stale undo, refresh or warning effects into the replacement workspace. No-op removal must not create a synthetic saved load.

Relevant tests:

- `ManagedMenuProjectSuite.removes managed changes for multiple selected entries while preserving unrelated reorder hints`
- `ManagedMenuProjectSuite.removing a move also removes its dependent derived order support`
- `ManagedProjectSessionSuite.managed change removal saves the project and keeps current draft changes before filtering`

## UI Boundary Rule

Swing code should pass intent flags and callbacks into model/session services; it should not duplicate managed/export semantics.

- `EntryEditController` owns entry edit action wiring and transfer semantics.
- `ManagedProjectSession` owns current-session draft replacement and captured persistence decisions.
- `ManagedChangeRemovalController` owns confirmation, worker admission, current-result adoption and captured busy settlement for ordinary and created-button removal.
- `EntryDraftState` and `DraftChangeController` own draft history and its publication effects.
- `MainWindowRefreshController` owns staged view refresh and write-continuation ordering.
- `ManagedProjectHealth` owns health classification.
- `ManagedHealthActionController` owns guarded health actions.
- `MainApp.scala` composes these owners with live UI adapters; extract new broad behavior into a focused owner.

## Review Checklist

Before changing this area, answer these in the PR/commit notes:

- Does this path operate on active draft intent, loaded managed intent, scanned output state, or generated writer output?
- If a clean post-export draft is involved, is it preserving loaded managed intent unless the user made an active edit?
- Does the change affect relationship output, order output, or both?
- If generated output is rebuilt, are stale relationship and stale order cohorts handled consistently?
- If a managed project file is saved explicitly, has pending autosave been fenced and captured authority revalidated around drain, persistence and publication?
- Is the behavior covered by a focused model test rather than only by manual UI testing?
