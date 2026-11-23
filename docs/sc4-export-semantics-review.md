# SC4 Export Semantics Review

Source contract reviewed: 2026-10-09. This review adds no new in-game validation.

This note records the current DBPF/cohort export contract and the edge cases that must stay guarded until we have stronger SC4 evidence. It complements [menu editing](menu-edit-workflow.md), [managed state](managed-project-state.md), and [placement research](sc4-menu-placement-research.md).

## Reviewed Code Paths

- `MenuEditDraft`: in-memory add, copy, move, remove/unassign, and reorder intent.
- `MenuExportPlan`: pure diff from draft/managed intent to scanned explicit submenu and `Item Order` state.
- `MenuExportWriter`: validated conversion to cohort Exemplar Patch DBPF output, generated buttons/aliases and managed LTEXT/PNG resources.
- `ManagedProjectHealth`: comparison between current writer-equivalent managed output and scanned generated DAT state.
- `EntryEditController` / `EntryTableRow` / `EntryRowRemovalSupport`: UI action boundary and removal eligibility.

## Confirmed Invariants

- Export remains non-destructive. Original Plugins, core DATs, and third-party submenu files are never modified.
- Generated output uses runtime Exemplar Patch cohorts with fixed group `0xB03697D1`; instance IDs are deterministic but avoid scanned reserved cohort TGIs.
- Resource Loading Hooks applies multiple Exemplar Patch cohorts for one target in the order produced by its native `GetAvailableResourceList`/`EnumKeys` scan. For same-property conflicts, the later-applied patch wins because each patch calls `AddProperty` on the target exemplar. Do not assume this is identical to simple folder-path order; use hook debug logging or black-box validation when generated output and the game disagree. An observed SimFox debug log confirmed generated output can be loaded and applied, then still lose to a later third-party patch for the same targets/properties. A follow-up probe showed output source location can make generated patches apply after the conflicting old patch, while changing cohort IIDs within the losing source did not.
- Building placement writes `Building Submenus` as a multi-value property. Building `Item Button Class` is normalized away for relationship identity because it is not part of `Building Submenus` semantics.
- Copying or moving a building from implicit/default placement into an explicit submenu patch must start from the whole effective implicit parent set. Once `Building Submenus` is written, it replaces the runtime implicit placement set, so export planning materializes remaining/default parents plus the new target instead of only the selected source row.
- Implicit/default building parents are normalized to the writer-supported `Building Submenus` property. Raw sources such as Occupant Groups describe how the game found the row, not which non-destructive patch property SC4 Menu Builder should write.
- If an explicit submenu relationship already exists for an entry, that explicit relationship is the base placement set; implicit/default parents must not be re-added on top of it.
- Flora and network-style placement writes scalar `Item Submenu Parent ID` plus `Item Button Class`. Known classes are building `8`, network `2`, and Flora `4`.
- Generated entry aliases are real cloned exemplars with a fresh TGI and scalar parent. They are the experimental safe-copy path for entries that cannot be represented with multiple `Item Submenu Parent ID` values.
- Flora placement expands through the active click-cycle index and patches every related target. Flora order output patches only the visible representative.
- `Item Order` export writes signed SC4 values derived by `MenuOrderPlanner`, never UI row ordinals.
- Relationship output and order output are separate cohort fragments because their target scopes can differ, especially for Flora.
- Managed output scope writes every representable managed target, including satisfied rows, so overwriting the default generated DAT preserves older managed changes.
- Managed Output Health also validates generated native entry-alias exemplars, because those exemplars can affect the game even without a cohort patch. Old extra aliases must be treated as stale generated output.
- Order-only managed intent writes only `Item Order`; it must not recreate stale parent relationship cohorts.
- Health uses writer-equivalent generated target keys, including Flora cycle expansion and order-only targets, before declaring generated output stale or external.

## Guarded Or Blocked Semantics

- Clearing the last explicit parent remains blocked. It removes a submenu assignment, but does not remove the exemplar from the game; blocker semantics need separate design and explicit UX.
- Multiple parents for `Item Submenu Parent ID` entries remain blocked. Building copies are supported through multi-value `Building Submenus`; Submenus DLL and native catalog evidence currently indicate `Item Submenu Parent ID` is scalar. The [upstream Submenus DLL source](https://github.com/memo33/submenus-dll) uses distinct reads: building membership uses array-capable `Building Submenus` helpers, while submenu-button, Flora, and network parent reads use scalar `uint32_t` values. Use generated entry aliases instead of trying to write an array parent property; staged scalar copy rows can be converted from the Export popup or directly from the DBPF warning dialog when every blocking row is safely convertible.
- Unknown item kinds and unsupported patch properties remain blocked.
- Conflicting `Item Order` values for the same exemplar remain blocked because `Item Order` is exemplar-global, not parent-local.
- Flora relationship output without a cycle index remains blocked to avoid writing a partial click-cycle patch.

## Removal Eligibility

The entry action layer enables `Remove` for rows backed by explicit submenu/draft assignments, and for the narrow occupant-group building case where another selectable menu location is known and the remaining location(s) can be materialized as `Building Submenus`. Other vanilla rows remain available for move/copy/reorder, but not for generic removal.

## Open Semantics To Revisit

- Validate generated duplicate alias behavior in game for Flora click-cycles and network-style entries. The DBPF warning dialog can now convert repairable staged scalar copies into generated aliases, but alias behavior itself remains experimental until more in-game samples are confirmed.
- Safe user-facing "remove from game" semantics, likely via blocker-style generated output rather than direct source edits.
- Network/T21 catalog patch behavior and ordering remain less proven than building and Flora.
- Health reports scanned external relationship/order/resource overrides. Output-folder repair offers the default destination only when `PluginLoadOrder` places it after every diagnosed conflict source. A guarded transition moves managed state/output and updates configuration. No repair recommendation is offered if that destination cannot resolve all diagnosed conflicts. This tool-side ordering remains an approximation of native Resource Loading Hooks application order; confirm disagreement with hook logs or in-game evidence.
- Override inspection is implemented. A unified view of generated cohort identities, property fragments and expanded target pairs remains a possible inspection improvement.
