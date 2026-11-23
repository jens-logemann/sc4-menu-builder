package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedChangeKind, ManagedChangeRemoval, ManagedChangeScope}
import ch.jevans.sc4menu.menu.{
  DraftAssignmentState,
  DraftMenuAssignment,
  MenuEntryAssignment,
  MenuEntryRef,
  PatchTargetReference,
  PatchedItemKind,
  VanillaMenuEntry,
  VanillaMenuPlacement,
  VanillaMenuPlacementSource
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.PluginFileState
import ch.jevans.sc4menu.ui.{EntryMenuLocation, EntryMenuRelationship, EntryRowRemovalSupport, EntryTableRow}
import ch.jevans.sc4menu.ui.EntryRowRemovalSupport.RemovalAction

import java.nio.file.Path

class EntryRowRemovalSupportSuite extends munit.FunSuite:
  test("copied source rows use normal remove-from-menu semantics") {
    val entry = buildingEntry()
    val row = rowFor("0xAAAA0001", entry, DraftAssignmentState.CopiedSource)

    assertEquals(EntryRowRemovalSupport.actionForRows(Vector(row), entryRef), RemovalAction.RemoveFromMenu)
  }

  test("copied target rows use managed copy-removal semantics") {
    val entry = buildingEntry()
    val row = rowFor("0xBBBB0002", entry, DraftAssignmentState.CopiedTarget)
    val action = EntryRowRemovalSupport.actionForRows(Vector(row), entryRef)

    assertEquals(
      action,
      RemovalAction.RemoveManagedDraft(
        ManagedChangeRemoval(ManagedChangeScope.Menu("0xBBBB0002", Set(entry)), Set(ManagedChangeKind.Copy))
      )
    )
  }

  test("ordinary explicit rows use normal remove-from-menu semantics") {
    val entry = buildingEntry()
    val row = rowFor("0xAAAA0001", entry, DraftAssignmentState.Existing, patchAssignment = Some(assignment("0xAAAA0001", entry)))

    assertEquals(EntryRowRemovalSupport.actionForRows(Vector(row), entryRef), RemovalAction.RemoveFromMenu)
  }

  test("implicit building rows with another known menu location use normal remove-from-menu semantics") {
    val entry = buildingEntry()
    val row =
      rowFor(
        "0x00000040",
        entry,
        DraftAssignmentState.Existing,
        draftAssignment = false,
        vanillaEntry = Some(vanillaEntry("0x00000040", entry)),
        menuRelationship = EntryMenuRelationship(
          menuPaths = Vector("Utilities > Water", "Utilities > Garbage"),
          menuLocations = Vector(
            EntryMenuLocation("0x00000039", "Utilities > Water"),
            EntryMenuLocation("0x00000040", "Utilities > Garbage")
          )
        )
      )

    assertEquals(EntryRowRemovalSupport.actionForRows(Vector(row), entryRef), RemovalAction.RemoveFromMenu)
  }

  test("implicit building rows without another known menu location remain unavailable") {
    val entry = buildingEntry()
    val row =
      rowFor(
        "0x00000040",
        entry,
        DraftAssignmentState.Existing,
        draftAssignment = false,
        vanillaEntry = Some(vanillaEntry("0x00000040", entry)),
        menuRelationship = EntryMenuRelationship(
          menuPaths = Vector("Utilities > Garbage"),
          menuLocations = Vector(EntryMenuLocation("0x00000040", "Utilities > Garbage"))
        )
      )

    assertEquals(EntryRowRemovalSupport.actionForRows(Vector(row), entryRef), RemovalAction.Unavailable)
  }

  test("mixed remove-from-menu and managed-removal rows do not collapse into one action") {
    val entry = buildingEntry()
    val source = rowFor("0xAAAA0001", entry, DraftAssignmentState.CopiedSource)
    val target = rowFor("0xBBBB0002", entry, DraftAssignmentState.CopiedTarget)

    assertEquals(EntryRowRemovalSupport.actionForRows(Vector(source, target), entryRef), RemovalAction.Unavailable)
  }

  private def entryRef(row: EntryTableRow): MenuEntryRef =
    row.draftAssignment.map(_.entry).getOrElse(
      MenuEntryRef(row.itemKind, PatchTargetReference(row.targetTgi.gid, row.targetTgi.iid))
    )

  private def rowFor(
      parentId: String,
      entry: MenuEntryRef,
      state: DraftAssignmentState,
      patchAssignment: Option[MenuEntryAssignment] = None,
      draftAssignment: Boolean = true,
      vanillaEntry: Option[VanillaMenuEntry] = None,
      menuRelationship: EntryMenuRelationship = EntryMenuRelationship()
  ): EntryTableRow =
    EntryTableRow(
      entryLabel = "Test Entry",
      description = None,
      icon = None,
      itemOrder = None,
      installed = Some(true),
      menuLabel = "Test Menu",
      parentId = parentId,
      targetTgi = entry.targetTgi,
      itemKind = entry.itemKind,
      kindLabel = "Building",
      sourceLabel = "submenu patch",
      overwritten = false,
      blocked = false,
      sourceLoadOrder = None,
      patchSourceOrder = None,
      nativeTieOrder = None,
      plopCost = None,
      worth = None,
      catalogLotSize = None,
      patchAssignment = patchAssignment,
      vanillaEntry = vanillaEntry,
      draftAssignment = Option.when(draftAssignment)(DraftMenuAssignment(parentId, entry, state, None)),
      menuRelationship = menuRelationship
    )

  private def assignment(parentId: String, entry: MenuEntryRef): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = entry.itemKind,
      buttonClass = entry.buttonClass,
      target = entry.target,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, entry.target.instanceId),
      patchFile = Path.of("source.dat"),
      sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
    )

  private def buildingEntry(): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))

  private def vanillaEntry(parentId: String, entry: MenuEntryRef): VanillaMenuEntry =
    VanillaMenuEntry(
      parentId = parentId,
      itemKind = entry.itemKind,
      placement = VanillaMenuPlacement(
        menuId = parentId,
        menuLabel = parentId,
        source = VanillaMenuPlacementSource.OccupantGroups,
        sourceValue = parentId
      ),
      targetTgi = entry.targetTgi,
      sourcePath = Path.of("plugin.dat"),
      sourceFile = Path.of("plugin.dat"),
      sourceState = PluginFileState.Enabled,
      sourcePropertyId = Sc4SubmenuProperties.OccupantGroups,
      displayProperties = Map.empty,
      entryOrdinal = 0
    )
end EntryRowRemovalSupportSuite
