package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.config.TreeFilterPreferences
import ch.jevans.sc4menu.menu.{
  FloraCycle,
  FloraCycleIndex,
  MenuEntryAssignment,
  MenuTreeEntryCounts,
  MenuTreeEntrySummary,
  MenuTreeFilter,
  PatchTargetReference,
  PatchedItemKind,
  VanillaMenuEntryIndex
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}

import java.nio.file.Path

class MenuTreeFilterSuite extends munit.FunSuite:
  test("counts total and installed patch assignments separately") {
    val installed = assignment("0xA", 0x1)
    val notInstalled = assignment("0xB", 0x2)
    val summary =
      MenuTreeEntrySummary.fromEntries(
        assignments = Vector(installed, notInstalled),
        installedPatchTargets = Set(installed.targetTgi),
        vanillaEntries = VanillaMenuEntryIndex.Empty
      )

    assertEquals(summary.countsFor("0xA").totalEntries, 1)
    assertEquals(summary.countsFor("0xA").installedEntries, 1)
    assertEquals(summary.countsFor("0xB").totalEntries, 1)
    assertEquals(summary.countsFor("0xB").installedEntries, 0)
  }

  test("keeps parents with visible descendants when empty-node filtering is enabled") {
    val summary = MenuTreeEntrySummary.Empty
    val preferences = TreeFilterPreferences(hideNodesWithoutEntries = true, hideNodesWithoutInstalledEntries = false)

    assert(MenuTreeFilter.keepParent("0xParent", hasVisibleChildren = true, preferences, Some(summary)))
    assert(!MenuTreeFilter.keepParent("0xParent", hasVisibleChildren = false, preferences, Some(summary)))
  }

  test("keeps parents provisionally while filter summary is not ready") {
    val preferences = TreeFilterPreferences(hideNodesWithoutEntries = true, hideNodesWithoutInstalledEntries = true)

    assert(MenuTreeFilter.keepParent("0xParent", hasVisibleChildren = false, preferences, None))
  }

  test("canonical tree with installed-entry menu option requires entry summary") {
    assert(!MenuTreeFilter.requiresEntrySummary(
      TreeFilterPreferences(
        hideNodesWithoutEntries = false,
        hideNodesWithoutInstalledEntries = false,
        showCanonicalOnly = true,
        showMenusWithInstalledEntries = false
      )
    ))
    assert(MenuTreeFilter.requiresEntrySummary(
      TreeFilterPreferences(
        hideNodesWithoutEntries = false,
        hideNodesWithoutInstalledEntries = false,
        showCanonicalOnly = true,
        showMenusWithInstalledEntries = true
      )
    ))
  }

  test("distinguishes no entries from no installed entries") {
    val notInstalled = assignment("0xA", 0x2)
    val summary =
      MenuTreeEntrySummary.fromEntries(
        assignments = Vector(notInstalled),
        installedPatchTargets = Set.empty,
        vanillaEntries = VanillaMenuEntryIndex.Empty
      )

    assert(MenuTreeFilter.keepParent(
      "0xA",
      hasVisibleChildren = false,
      TreeFilterPreferences(hideNodesWithoutEntries = true, hideNodesWithoutInstalledEntries = false),
      Some(summary)
    ))
    assert(!MenuTreeFilter.keepParent(
      "0xA",
      hasVisibleChildren = false,
      TreeFilterPreferences(hideNodesWithoutEntries = true, hideNodesWithoutInstalledEntries = true),
      Some(summary)
    ))
  }

  test("does not count hidden-only flora cycle assignments as visible tree entries") {
    val root = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x78da103d)
    val hidden1 = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x78de1045)
    val hidden2 = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x78da1046)
    val floraCycles = FloraCycleIndex.fromCycles(Vector(FloraCycle(root, Vector(root, hidden1, hidden2))))
    val summary =
      MenuTreeEntrySummary.fromEntries(
        assignments = Vector(floraAssignment("0xRocks", hidden1), floraAssignment("0xRocks", hidden2)),
        installedPatchTargets = Set(hidden1, hidden2),
        vanillaEntries = VanillaMenuEntryIndex.Empty,
        floraCycles = floraCycles
      )

    assertEquals(summary.countsFor("0xRocks"), MenuTreeEntryCounts.Empty)
  }

  test("counts one visible flora cycle representative when the primary assignment is present") {
    val root = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x78da103d)
    val hidden1 = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x78de1045)
    val hidden2 = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x78da1046)
    val floraCycles = FloraCycleIndex.fromCycles(Vector(FloraCycle(root, Vector(root, hidden1, hidden2))))
    val summary =
      MenuTreeEntrySummary.fromEntries(
        assignments = Vector(floraAssignment("0xRocks", hidden1), floraAssignment("0xRocks", root), floraAssignment("0xRocks", hidden2)),
        installedPatchTargets = Set(root, hidden1, hidden2),
        vanillaEntries = VanillaMenuEntryIndex.Empty,
        floraCycles = floraCycles
      )

    assertEquals(summary.countsFor("0xRocks"), MenuTreeEntryCounts(totalEntries = 1, installedEntries = 1))
  }

  test("keeps empty parents when both empty filters are disabled") {
    val preferences = TreeFilterPreferences(
      hideNodesWithoutEntries = false,
      hideNodesWithoutInstalledEntries = false
    )

    assert(MenuTreeFilter.keepParent("0xEmpty", hasVisibleChildren = false, preferences, Some(MenuTreeEntrySummary.Empty)))
  }

  test("treats no entries and no installed entries as independent filters") {
    val noInstalledOnly = TreeFilterPreferences(
      hideNodesWithoutEntries = false,
      hideNodesWithoutInstalledEntries = true
    )

    assert(MenuTreeFilter.keepParent("0xEmpty", hasVisibleChildren = false, noInstalledOnly, Some(MenuTreeEntrySummary.Empty)))
  }

  private def assignment(parentId: String, iid: Int): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = PatchedItemKind.Building,
      buttonClass = None,
      target = PatchTargetReference(0x12345678, iid),
      patchTgi = TgiKey(TgiKey.ExemplarType, 0x87654321, iid),
      patchFile = Path.of("patch.dat"),
      sourcePropertyId = 0x8A2602B9
    )

  private def floraAssignment(parentId: String, tgi: TgiKey): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = PatchedItemKind.Flora,
      buttonClass = Some(4),
      target = PatchTargetReference(tgi.gid, tgi.iid),
      patchTgi = TgiKey(TgiKey.ExemplarType, 0x87654321, tgi.iid),
      patchFile = Path.of("flora-patch.dat"),
      sourcePropertyId = Sc4SubmenuProperties.ItemSubmenuParentId
    )
end MenuTreeFilterSuite
