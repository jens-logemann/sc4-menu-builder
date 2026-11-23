package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.*
import java.time.Instant

class ProjectHealthIntentSuite extends munit.FunSuite:
  private def fixture(): ProjectHealthIntent =
    val input = ExportPreviewTestInputs.request(ExportPreviewRefreshScope.DeepHealth)
    val change = ManagedMenuChange("change", ManagedMenuOperation.AddAssignment("menu", ExportPreviewTestInputs.entry))
    val load = input.managedLoad.get.copy(project = input.managedLoad.get.project.copy(changes = Vector(change)))
    ProjectHealthIntent(input.value, 1L, input.previewDraft.operations, true, Some(load), input.outputFolder, input.pluginsFolder, input.generatedButtonRelativePath)

  test("same immutable context is current and equal-valued replacement snapshot is stale") {
    val intent = fixture()
    assert(intent.matches(intent))
    assert(!intent.matches(intent.copy(snapshot = intent.snapshot.copy())))
    assert(!intent.matches(intent.copy(loadGeneration = 2L)))
  }

  test("draft mutation before queued capture and session-mode change are stale") {
    val intent = fixture()
    assert(!intent.matches(intent.copy(draftOperations = Vector.empty)))
    assert(!intent.matches(intent.copy(replacesManagedSession = false)))
  }

  test("output plugins and generated-resource path changes are stale") {
    val intent = fixture()
    assert(!intent.matches(intent.copy(outputFolder = intent.outputFolder.resolve("new"))))
    assert(!intent.matches(intent.copy(pluginsFolder = intent.pluginsFolder.resolve("new"))))
    assert(!intent.matches(intent.copy(generatedButtonRelativePath = intent.generatedButtonRelativePath.resolve("new"))))
  }

  test("managed diagnostics presence project identity and source path are Health context") {
    val intent = fixture()
    val load = intent.managedLoad.get
    for updated <- Vector(
      None,
      Some(load.copy(diagnostics = Vector("failed"))),
      Some(load.copy(path = load.path.resolveSibling("other.properties"))),
      Some(load.copy(project = load.project.copy(projectId = "other"))),
      Some(load.copy(project = load.project.copy(schemaVersion = load.project.schemaVersion + 1)))
    ) do assert(!intent.matches(intent.copy(managedLoad = updated)))
  }

  test("change IDs operations enabled state ordering and session provenance affect Health") {
    val intent = fixture()
    val load = intent.managedLoad.get
    val change = load.project.changes.head
    for updated <- Vector(
      change.copy(id = "other"),
      change.copy(operation = ManagedMenuOperation.RemoveAssignment("menu", ExportPreviewTestInputs.entry)),
      change.copy(enabled = false),
      change.copy(metadata = change.metadata.copy(sessionId = "other"))
    ) do
      assert(!intent.matches(intent.copy(managedLoad = Some(load.copy(project = load.project.copy(changes = Vector(updated)))))))
    val two = load.copy(project = load.project.copy(changes = Vector(change, change.copy(id = "second"))))
    assert(!intent.copy(managedLoad = Some(two)).matches(intent.copy(managedLoad = Some(two.copy(project = two.project.copy(changes = two.project.changes.reverse))))))
  }

  test("export sets and all overlay components affect Health") {
    val intent = fixture()
    val load = intent.managedLoad.get
    val overlay = ManagedDraftOverlay(load.project.changes, load.project.exportSets, load.project.changes)
    val base = intent.copy(managedLoad = Some(load.copy(project = load.project.copy(draftOverlay = Some(overlay)))))
    for updated <- Vector(overlay.copy(baselineChanges = Vector.empty), overlay.copy(changes = Vector.empty), overlay.copy(baselineExportSets = Vector.empty)) do
      assert(!base.matches(base.copy(managedLoad = Some(load.copy(project = load.project.copy(draftOverlay = Some(updated)))))))
    assert(!base.matches(intent))
    assert(!intent.matches(intent.copy(managedLoad = Some(load.copy(project = load.project.copy(exportSets = Vector.empty))))))
  }

  test("timestamp-only metadata and location review updates retain Health intent") {
    val intent = fixture()
    val load = intent.managedLoad.get
    val changed = load.project.changes.map(change => change.copy(metadata = change.metadata.copy(updatedAt = Instant.parse("2026-10-07T00:00:00Z"))))
    val updated = load.copy(project = load.project.copy(changes = changed,
      locationReviews = Vector(ManagedEntryLocationReview("menu", ExportPreviewTestInputs.entry, Instant.EPOCH, "review"))))
    assert(intent.matches(intent.copy(managedLoad = Some(updated))))
  }
