package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.DbpfPropertyValue
import ch.jevans.sc4menu.menu.{
  FloraCycle,
  FloraCycleIndex,
  FloraEntryGrouper,
  FloraVanillaEntryState,
  MenuEntryAssignment,
  PatchTargetReference,
  PatchedItemKind,
  VanillaMenuEntry,
  VanillaMenuPlacement,
  VanillaMenuPlacementSource
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.PluginFileState

import java.nio.file.Path

class FloraEntryGrouperSuite extends munit.FunSuite:
  test("collapses submenu patch assignments for one flora click-cycle") {
    val root = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620270)
    val member1 = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620271)
    val member2 = TgiKey(TgiKey.ExemplarType, 0x19620272, 0x19620272)
    val index = floraIndex(root, member1, member2)
    val assignments = Vector(assignment(member1), assignment(root), assignment(member2))

    val collapsed = FloraEntryGrouper.patchAssignments(assignments, index, expandRelated = false)
    val expanded = FloraEntryGrouper.patchAssignments(assignments, index, expandRelated = true)

    assertEquals(collapsed.hiddenRows, 2)
    assertEquals(collapsed.rows.map(_.assignment.targetTgi), Vector(root))
    assertEquals(collapsed.rows.head.relatedTargets, Vector(member1, member2))
    assertEquals(expanded.hiddenRows, 2)
    assertEquals(expanded.rows.map(_.assignment.targetTgi), Vector(member1, root, member2))
  }

  test("collapses flora cycle members even when their winning assignments come from different patch cohorts") {
    val root = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf448900)
    val member = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf448901)
    val index = floraIndex(root, member)
    val assignments = Vector(
      assignment(member).copy(
        patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 0x00000001),
        patchFile = Path.of("patches/generated.dat")
      ),
      assignment(root).copy(
        patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 0x00000002),
        patchFile = Path.of("patches/original.dat")
      )
    )

    val collapsed = FloraEntryGrouper.patchAssignments(assignments, index, expandRelated = false)

    assertEquals(collapsed.hiddenRows, 1)
    assertEquals(collapsed.rows.map(_.assignment.targetTgi), Vector(root))
    assertEquals(collapsed.rows.head.relatedTargets, Vector(member))
  }

  test("suppresses patch groups that contain only hidden flora cycle members") {
    val root = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x78da103d)
    val hidden1 = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x78de1045)
    val hidden2 = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x78da1046)
    val building = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val index = floraIndex(root, hidden1, hidden2)
    val assignments = Vector(
      assignment(building).copy(
        itemKind = PatchedItemKind.Building,
        buttonClass = None,
        sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
      ),
      assignment(hidden1),
      assignment(hidden2)
    )

    val collapsed = FloraEntryGrouper.patchAssignments(assignments, index, expandRelated = false)
    val expanded = FloraEntryGrouper.patchAssignments(assignments, index, expandRelated = true)

    assertEquals(collapsed.hiddenRows, 2)
    assertEquals(collapsed.rows.map(_.assignment.targetTgi), Vector(building))
    assertEquals(expanded.hiddenRows, 2)
    assertEquals(expanded.rows.map(_.assignment.targetTgi), Vector(building, hidden1, hidden2))
  }

  test("keeps non-flora patch rows in order while collapsing flora groups") {
    val root = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf448900)
    val member = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf448901)
    val building = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val index = floraIndex(root, member)
    val assignments = Vector(
      assignment(building).copy(
        itemKind = PatchedItemKind.Building,
        buttonClass = None,
        sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
      ),
      assignment(member),
      assignment(root)
    )

    val collapsed = FloraEntryGrouper.patchAssignments(assignments, index, expandRelated = false)

    assertEquals(collapsed.hiddenRows, 1)
    assertEquals(collapsed.rows.map(_.assignment.targetTgi), Vector(building, root))
    assertEquals(collapsed.rows.map(_.relatedTargets), Vector(Vector.empty, Vector(member)))
  }

  test("collapses vanilla flora entries separately from blocked and overwritten states") {
    val root = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620270)
    val member = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620271)
    val index = floraIndex(root, member)
    val activeEntries = Vector(
      FloraVanillaEntryState(vanilla(member), overwritten = false, blocked = false),
      FloraVanillaEntryState(vanilla(root), overwritten = false, blocked = false),
      FloraVanillaEntryState(vanilla(member), overwritten = true, blocked = false)
    )

    val collapsed = FloraEntryGrouper.vanillaEntries(activeEntries, index, expandRelated = false)

    assertEquals(collapsed.hiddenRows, 1)
    assertEquals(collapsed.rows.map(_.state.entry.targetTgi), Vector(root, member))
    assertEquals(collapsed.rows.map(_.state.overwritten), Vector(false, true))
  }

  private def floraIndex(primary: TgiKey, members: TgiKey*): FloraCycleIndex =
    FloraCycleIndex.fromCycles(Vector(FloraCycle(primary, primary +: members.toVector)))

  private def assignment(tgi: TgiKey): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = "0xAE352D86",
      itemKind = PatchedItemKind.Flora,
      buttonClass = Some(4),
      target = PatchTargetReference(tgi.gid, tgi.iid),
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 0x7ccdc6c5),
      patchFile = Path.of("patches/submenu-flora.dat"),
      sourcePropertyId = Sc4SubmenuProperties.ItemSubmenuParentId
    )

  private def vanilla(tgi: TgiKey): VanillaMenuEntry =
    VanillaMenuEntry(
      parentId = "0x4A22EA06",
      itemKind = PatchedItemKind.Flora,
      placement = VanillaMenuPlacement(
        menuId = "0x4A22EA06",
        menuLabel = "Flora",
        source = VanillaMenuPlacementSource.ItemSubmenu,
        sourceValue = "0x4A22EA06"
      ),
      targetTgi = tgi,
      sourcePath = Path.of("flora.dat"),
      sourceFile = Path.of("flora.dat"),
      sourceState = PluginFileState.Enabled,
      sourcePropertyId = Sc4SubmenuProperties.ItemSubmenu,
      displayProperties = Map(Sc4SubmenuProperties.ExemplarName -> DbpfPropertyValue.Single(tgi.display)),
      entryOrdinal = 0
    )
end FloraEntryGrouperSuite
