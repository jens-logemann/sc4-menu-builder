package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.managed.{
  ManagedExportSet,
  ManagedMenuChange,
  ManagedMenuOperation,
  ManagedMenuProject,
  ManagedProjectHealth,
  ManagedProjectHealthIssue,
  ManagedProjectHealthState,
  ManagedProjectRepair
}
import ch.jevans.sc4menu.menu.{MenuEntryRef, MenuExportTargetKey, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.model.Sc4SubmenuProperties

class ManagedProjectRepairSuite extends munit.FunSuite:
  test("conflicting export set repair disables only enabled non-default conflict sets") {
    val entry = menuEntry()
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(ManagedMenuChange("change", ManagedMenuOperation.AddAssignment("0xAAAA0001", entry))),
      exportSets = Vector(
        ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "default.dat", Vector("change")),
        ManagedExportSet("share-a", "Share A", "share-a.dat", Vector("change")),
        ManagedExportSet("share-b", "Share B", "share-b.dat", Vector("change")),
        ManagedExportSet("share-c", "Share C", "share-c.dat", Vector("change"), enabled = false),
        ManagedExportSet("unrelated", "Unrelated", "unrelated.dat", Vector.empty)
      )
    )
    val health = conflictHealth(
      Vector(
        project.exportSets(0),
        project.exportSets(1),
        project.exportSets(2),
        project.exportSets(3)
      )
    )

    val repair = ManagedProjectRepair.disableConflictingExportSets(project, health)

    assertEquals(repair.disabledExportSetIds, Vector("share-a", "share-b"))
    val setsById = repair.project.exportSets.map(set => set.id -> set).toMap
    assert(setsById(ManagedMenuProject.DefaultExportSetId).enabled)
    assert(!setsById("share-a").enabled)
    assert(!setsById("share-b").enabled)
    assert(!setsById("share-c").enabled)
    assert(setsById("unrelated").enabled)
    assertEquals(repair.project.changes, project.changes)
  }

  test("conflicting export set repair is idempotent") {
    val entry = menuEntry()
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(ManagedMenuChange("change", ManagedMenuOperation.AddAssignment("0xAAAA0001", entry))),
      exportSets = Vector(
        ManagedExportSet("share-a", "Share A", "share-a.dat", Vector("change"), enabled = false),
        ManagedExportSet("share-b", "Share B", "share-b.dat", Vector("change"), enabled = false)
      )
    )
    val health = conflictHealth(project.exportSets)

    val repair = ManagedProjectRepair.disableConflictingExportSets(project, health)

    assert(!repair.changed)
    assertEquals(repair.project, project)
  }

  test("conflicting export set repair is a no-op without conflict issues") {
    val project = ManagedMenuProject.empty("project")
    val health =
      ManagedProjectHealth(
        state = ManagedProjectHealthState.Current,
        issues = Vector.empty,
        expectedOutputFiles = Vector.empty,
        managedChangeCount = 0,
        pendingTargetCount = 0
      )

    val repair = ManagedProjectRepair.disableConflictingExportSets(project, health)

    assert(!repair.changed)
    assertEquals(repair.project, project)
  }

  private def conflictHealth(exportSets: Vector[ManagedExportSet]): ManagedProjectHealth =
    ManagedProjectHealth(
      state = ManagedProjectHealthState.ExportSetConflict,
      issues = Vector(ManagedProjectHealthIssue.ExportSetConflict(exportKey(), exportSets)),
      expectedOutputFiles = Vector.empty,
      managedChangeCount = 1,
      pendingTargetCount = 1
    )

  private def exportKey(): MenuExportTargetKey =
    MenuExportTargetKey.forEntry(menuEntry(), Sc4SubmenuProperties.BuildingSubmenus)

  private def menuEntry(): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
end ManagedProjectRepairSuite
