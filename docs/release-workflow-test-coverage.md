# Workflow test coverage and release qualification

The sequential headless suite is the reproducible automated gate. Its current results belong to the exact tested source commit; this guide maps evidence and limitations without freezing a historical test count or granting release clearance. See [testing](testing.md), [architecture](architecture.md) and the [release checklist](release-smoke-checklist.md).

## Automated layers

| Layer | Evidence | Limit |
| --- | --- | --- |
| Installed Swing commands | `EntryEditControllerInteractionSuite` constructs JTable/JTree and fires ActionMaps, popup items, mouse listeners, clipboard export and import guards | Physical native drag/drop delivery is separate |
| Background command owners | Real SwingWorker/Session/Store contracts exercise capture, drain, rejection, publication, current completion and busy settlement | Injected scheduling/dialog seams do not qualify every native modal event sequence |
| Managed models and persistence | Semantic identities, schema migrations, raw overlays, partial removal, alias/orphan intent, undo snapshots and properties round trips | External-process mutation and crash recovery are separate limits |
| Synthetic DBPF workflows | `SyntheticManagedWorkflowMatrixSuite` creates inputs/PNGs, persists and reloads projects, writes/parses output, rescans and checks Health | Representative source/state cases, not every Cartesian combination |
| Packaging and bootstrap | Pinned/checksummed source overlay, launcher bootstrap and disposable wrapper/archive contracts | Build scripts and a workflow file do not establish hosted/platform execution |

No private Plugins or game installation is required for the synthetic suite. Optional real-data probes require explicit local input and do not replace the portable gate. Tests mirror production packages; `TestSourceLayoutSuite` guards layout.

## Workflow evidence

| Workflow | Relevant automated coverage |
| --- | --- |
| Move/copy entries | Installed cut/copy/paste commands; background membership/order preparation; captured parent/index, one-shot cut and preserved source relationships; write/rescan/Health |
| Remove entries/managed intent | Delete routing; explicit and supported implicit removal; partial semantic removal, counter-operation restoration and current worker adoption |
| Reorder | Sort dispatch, signed Item Order, display/planner defaults, replay, writer scope and partial reorder removal |
| Entry display resources | Edit/Apply/Clear listeners, LTEXT/PNG persistence and read-back, resource conflicts, captured save/clear origin and stale completion |
| Submenu buttons | Tree commands, create validation, move/order/cycle guards, generated resources, remove-versus-orphan disposition and undo |
| Aliases/conversion | Source identity/ordinal, duplicate-TGI safety, exemplar semantics, persistence/writer/Health, lazy conversion and captured continuation/dispatch settlement |
| Undo/redo | Installed table/tree actions, draft priority, short-lived managed project history and guarded project restoration |
| Write/rebuild | Actual Export/Maintenance commands, captured plans, chooser/confirmation seams, validation repair, background writer and physical/current outcome handling |
| Cache maintenance | Shared request admission, background physical completion, rebuild-preserved draft/history and Refresh-before-Write/Health |

The shared command, domain, persistence and output boundaries compose these checks. A listed workflow is not a claim that one uninterrupted native UI journey exercises every listed behavior.

## Representative source and state coverage

Synthetic workflows cover Occupant Group implicit relationships, direct Submenus DLL parents and existing explicit patches; copy/source removal/reorder; managed current/stale/rebuilt/empty output; entry LTEXT/PNG changes; generated-button creation/move/edit/removal; and representative invalid/resource-conflict cases.

Layered contracts additionally cover disabled input, not-installed references, duplicate/overwritten TGIs, Flora cycles, restart/reload, scalar-parent blocking and generated aliases. Guarded cases retain existing output or remain non-writable. Flora placement expands the cycle; order remains scoped to the visible representative.

These layers support the intended contracts. They do not prove arbitrary combinations of mod provenance, native availability, game state and every edit sequence.

## Remaining release qualification

- The complete private top-level MainWindow is not constructed by headless tests. An isolated source launch checks construction separately; physical paint, selection, modal timing and close behavior remain desktop checks.
- Headless Swing cannot construct the private physical JTree.DropLocation. Transfer/export/import guards and the production paste callback are tested; actual delivery remains a packaged interaction check.
- Alias conversion has deep command-owner/persistence/writer coverage. A continuous packaged click-to-write journey and representative in-game alias behavior remain separate.
- Native equal-order ties and Flora/network alias behavior remain explicit alpha validation gaps. Do not infer their clearance from a green synthetic suite.
- A clean selected-source build, current assembly/archive verification and exact-package launch are required after source changes. Hosted Ubuntu/macOS CI and native Windows checks require their own recorded executions.
- Process-local ownership and physically committed outcome handling do not provide a transaction spanning another process or abrupt application exit.

Follow the exact-candidate [release checklist](release-smoke-checklist.md). Record unrun observations as pending and any accepted limits explicitly before the owner decides to share or publish.
