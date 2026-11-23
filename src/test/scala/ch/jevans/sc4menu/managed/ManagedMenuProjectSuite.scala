package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.managed.{
  ManagedButtonRemovalDisposition,
  ManagedChangeMetadata,
  ManagedEntryLocationReview,
  ManagedExportSet,
  ManagedMenuChange,
  ManagedMenuOperation,
  ManagedMenuProject
}
import ch.jevans.sc4menu.managed.{ManagedChangeKind, ManagedChangeRemoval, ManagedChangeScope}
import ch.jevans.sc4menu.menu.{
  GeneratedEntryAlias,
  GeneratedEntryAliasSpec,
  MenuAssignmentIndex,
  MenuButtonRef,
  MenuEditDraft,
  MenuEntryAssignment,
  MenuEntryRef,
  MenuExportPlan,
  MenuPlacementChangeKind,
  MenuPlacementOrderTrigger,
  MenuReorderOrigin,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}

import java.nio.file.Path
import java.time.Instant

class ManagedMenuProjectSuite extends munit.FunSuite:
  test("converts draft copy intent into one managed semantic change") {
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222, Some(8))
    val base = MenuAssignmentIndex(Vector(assignment("0xAAAA0001", entry)), Vector.empty)
    val draft = ManagedMenuProject
      .empty("project")
      .toDraft(base)
      .copyPreservingSource("0xAAAA0001", "0xBBBB0002", entry)

    val project = ManagedMenuProject.fromDraft("project", draft)

    assertEquals(project.changes.map(_.operation), Vector(ManagedMenuOperation.CopyAssignment("0xAAAA0001", "0xBBBB0002", entry)))
    assertEquals(project.exportSets.head.changeIds, project.changes.map(_.id))

    val replayedPlan = MenuExportPlan.fromDraft(project.toDraft(base))
    assertEquals(replayedPlan.changedTargets.head.baseParents, Vector("0xAAAA0001"))
    assertEquals(replayedPlan.changedTargets.head.desiredParents, Vector("0xAAAA0001", "0xBBBB0002"))
  }

  test("named export set filters managed changes without changing the full project") {
    val first = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val second = menuEntry(PatchedItemKind.Network, 0x33333333, 0x44444444, Some(2))
    val addFirst = ManagedMenuChange("first", ManagedMenuOperation.AddAssignment("0xAAAA0001", first))
    val addSecond = ManagedMenuChange("second", ManagedMenuOperation.AddAssignment("0xBBBB0002", second))
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(addFirst, addSecond),
      exportSets = Vector(ManagedExportSet("share-fire", "Share Fire", "fire.dat", Vector("first")))
    )

    val fullDraft = project.toDraft(MenuAssignmentIndex.Empty)
    val filteredDraft = project.toDraft(MenuAssignmentIndex.Empty, Some("share-fire"))

    assertEquals(fullDraft.visibleAssignments.map(_.entry), Vector(first, second))
    assertEquals(filteredDraft.visibleAssignments.map(_.entry), Vector(first))
  }

  test("default export set tracks every managed change") {
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("first", ManagedMenuOperation.AddAssignment("0xAAAA0001", entry)),
        ManagedMenuChange("second", ManagedMenuOperation.AddAssignment("0xBBBB0002", entry))
      ),
      exportSets = Vector(
        ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("first"))
      )
    ).withDefaultExportSet()

    assertEquals(project.exportSets.head.changeIds, Vector("first", "second"))
  }

  test("default export set can preserve existing output file name") {
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("first", ManagedMenuOperation.AddAssignment("0xAAAA0001", entry)),
        ManagedMenuChange("second", ManagedMenuOperation.AddAssignment("0xBBBB0002", entry))
      ),
      exportSets = Vector(
        ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "custom.dat", Vector("first"))
      )
    ).withDefaultExportSet(updateOutputFileName = false)

    assertEquals(project.exportSets.head.outputFileName, "custom.dat")
    assertEquals(project.exportSets.head.changeIds, Vector("first", "second"))
  }

  test("default export set can update output file name after export") {
    val project = ManagedMenuProject.empty("project").withDefaultExportSet(outputFileName = "latest.dat")

    assertEquals(project.exportSets.head.outputFileName, "latest.dat")
  }

  test("generated entry alias replays as an assignment to the target menu") {
    val sourceEntry = menuEntry(PatchedItemKind.Flora, 0xe83e0437, 0x19620270, Some(4))
    val alias = GeneratedEntryAlias(
      TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x5a110001),
      GeneratedEntryAliasSpec(
        sourceEntry = sourceEntry,
        sourceFile = Path.of("source.dat"),
        targetParentId = 0xAE352D86,
        itemOrder = Some(-96),
        labelHint = "Alias Willow",
        seed = Some("stable-alias")
      )
    )

    val project =
      ManagedMenuProject
        .empty("project")
        .withGeneratedEntryAlias(alias, "session-test", Instant.parse("2026-06-10T12:00:00Z"))

    val draft = project.toDraft(MenuAssignmentIndex.Empty)

    assertEquals(project.changes.map(_.operation.kind), Vector(ManagedChangeKind.EntryAlias))
    assertEquals(draft.visibleAssignments.map(assignment => assignment.parentId -> assignment.entry), Vector("0xAE352D86" -> alias.entryRef))
    assertEquals(project.exportSets.head.changeIds, project.changes.map(_.id))
  }

  test("autosave does not duplicate a replayed generated alias as an ordinary add") {
    val sourceEntry = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0x19620270, Some(4))
    val unrelated = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222, Some(8))
    val alias = GeneratedEntryAlias(
      TgiKey(TgiKey.ExemplarType, 0xE83E0437, 0x5A110001),
      GeneratedEntryAliasSpec(sourceEntry, Path.of("source.dat"), 0xAE352D86, Some(-96), "Alias Willow", Some("stable-alias"))
    )
    val existing =
      ManagedMenuProject
        .empty("project")
        .withGeneratedEntryAlias(alias, "session-old", Instant.parse("2026-07-12T12:00:00Z"))
    val currentDraft = existing.toDraft(MenuAssignmentIndex.Empty).add("0xBBBB0002", unrelated)

    val replaced = ManagedMenuProject.replaceSessionDraft(
      "project",
      Some(existing),
      currentDraft,
      "session-current",
      Instant.parse("2026-07-13T12:00:00Z")
    )

    assertEquals(replaced.changes.count(_.operation.kind == ManagedChangeKind.EntryAlias), 1)
    assertEquals(
      replaced.changes.collect { case ManagedMenuChange(_, operation @ ManagedMenuOperation.AddAssignment(_, _), _, _) => operation },
      Vector(ManagedMenuOperation.AddAssignment("0xBBBB0002", unrelated))
    )
  }

  test("merge appends new draft operations without dropping existing managed changes") {
    val existingEntry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val newEntry = menuEntry(PatchedItemKind.Network, 0x33333333, 0x44444444, Some(2))
    val existing = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("existing", ManagedMenuOperation.AddAssignment("0xAAAA0001", existingEntry))
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("existing")))
    )
    val draft = ManagedMenuProject.empty("project").toDraft(MenuAssignmentIndex.Empty).add("0xBBBB0002", newEntry)

    val merged = ManagedMenuProject.mergeDraft("project", Some(existing), draft)

    assertEquals(
      merged.changes.map(_.operation),
      Vector(
        ManagedMenuOperation.AddAssignment("0xAAAA0001", existingEntry),
        ManagedMenuOperation.AddAssignment("0xBBBB0002", newEntry)
      )
    )
    assertEquals(merged.exportSets.head.changeIds, merged.changes.map(_.id))
  }

  test("merge ignores draft operations already represented by existing managed changes") {
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val existingDraft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)
    val existing = ManagedMenuProject.fromDraft("project", existingDraft)
    val replayedDraft = existing.toDraft(MenuAssignmentIndex.Empty)

    val merged = ManagedMenuProject.mergeDraft("project", Some(existing), replayedDraft)

    assertEquals(merged.changes.size, 1)
    assertEquals(merged.changes.map(_.operation), existing.changes.map(_.operation))
  }

  test("new managed changes are tagged with the supplied session metadata") {
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val timestamp = Instant.parse("2026-05-15T12:00:00Z")
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)

    val project = ManagedMenuProject.fromDraft("project", draft, sessionId = "session-current", timestamp = timestamp)

    assertEquals(project.changes.head.metadata, ManagedChangeMetadata(timestamp, timestamp, "session-current"))
    assert(project.changes.head.metadata.isFromSession("session-current"))
  }

  test("merge preserves existing metadata and tags only new changes with the current session") {
    val existingEntry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val newEntry = menuEntry(PatchedItemKind.Network, 0x33333333, 0x44444444, Some(2))
    val existingMetadata =
      ManagedChangeMetadata(Instant.parse("2026-05-14T08:00:00Z"), Instant.parse("2026-05-14T08:00:00Z"), "session-old")
    val currentTimestamp = Instant.parse("2026-05-15T12:00:00Z")
    val existing = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("existing", ManagedMenuOperation.AddAssignment("0xAAAA0001", existingEntry), metadata = existingMetadata)
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("existing")))
    )
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xBBBB0002", newEntry)

    val merged = ManagedMenuProject.mergeDraft("project", Some(existing), draft, "session-current", currentTimestamp)

    assertEquals(merged.changes.head.metadata, existingMetadata)
    assertEquals(merged.changes.last.metadata, ManagedChangeMetadata(currentTimestamp, currentTimestamp, "session-current"))
  }

  test("session draft replacement removes undone current-session changes while preserving previous sessions") {
    val previousEntry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val currentEntry = menuEntry(PatchedItemKind.Network, 0x33333333, 0x44444444, Some(2))
    val previousMetadata =
      ManagedChangeMetadata(Instant.parse("2026-05-14T08:00:00Z"), Instant.parse("2026-05-14T08:00:00Z"), "session-old")
    val currentMetadata =
      ManagedChangeMetadata(Instant.parse("2026-05-15T10:00:00Z"), Instant.parse("2026-05-15T10:00:00Z"), "session-current")
    val existing = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("previous", ManagedMenuOperation.AddAssignment("0xAAAA0001", previousEntry), metadata = previousMetadata),
        ManagedMenuChange("current", ManagedMenuOperation.AddAssignment("0xBBBB0002", currentEntry), metadata = currentMetadata)
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("previous", "current")))
    )

    val replaced = ManagedMenuProject.replaceSessionDraft(
      "project",
      Some(existing),
      MenuEditDraft(MenuAssignmentIndex.Empty),
      "session-current",
      Instant.parse("2026-05-15T12:00:00Z")
    )

    assertEquals(replaced.changes.map(_.operation), Vector(ManagedMenuOperation.AddAssignment("0xAAAA0001", previousEntry)))
    assertEquals(replaced.changes.head.metadata, previousMetadata)
    assertEquals(replaced.exportSets.head.changeIds, replaced.changes.map(_.id))
  }

  test("session draft replacement preserves current-session resource edits") {
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val currentMetadata =
      ManagedChangeMetadata(Instant.parse("2026-05-15T10:00:00Z"), Instant.parse("2026-05-15T10:00:00Z"), "session-current")
    val resourceOperation =
      ManagedMenuOperation.EditDisplayResources(
        DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target, Some("Small Fire Station")),
        DisplayResourceBinding(target),
        Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Small Fire Station Deluxe"))
      )
    val existing = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("resource", resourceOperation, metadata = currentMetadata),
        ManagedMenuChange("current-add", ManagedMenuOperation.AddAssignment("0xAAAA0001", entry), metadata = currentMetadata)
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("resource", "current-add")))
    )

    val replaced = ManagedMenuProject.replaceSessionDraft(
      "project",
      Some(existing),
      MenuEditDraft(MenuAssignmentIndex.Empty),
      "session-current",
      Instant.parse("2026-05-15T12:00:00Z")
    )

    assertEquals(replaced.changes.map(_.operation), Vector(resourceOperation))
    assertEquals(replaced.changes.head.metadata, currentMetadata)
    assertEquals(replaced.exportSets.head.changeIds, Vector("resource"))
  }

  test("session draft replacement preserves matching current metadata and tags new current changes") {
    val retainedEntry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val newEntry = menuEntry(PatchedItemKind.Network, 0x33333333, 0x44444444, Some(2))
    val retainedMetadata =
      ManagedChangeMetadata(Instant.parse("2026-05-15T10:00:00Z"), Instant.parse("2026-05-15T10:00:00Z"), "session-current")
    val timestamp = Instant.parse("2026-05-15T12:00:00Z")
    val existing = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("retained", ManagedMenuOperation.AddAssignment("0xAAAA0001", retainedEntry), metadata = retainedMetadata)
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("retained")))
    )
    val draft =
      MenuEditDraft(MenuAssignmentIndex.Empty)
        .add("0xAAAA0001", retainedEntry)
        .add("0xBBBB0002", newEntry)

    val replaced = ManagedMenuProject.replaceSessionDraft("project", Some(existing), draft, "session-current", timestamp)

    assertEquals(
      replaced.changes.map(_.operation),
      Vector(
        ManagedMenuOperation.AddAssignment("0xAAAA0001", retainedEntry),
        ManagedMenuOperation.AddAssignment("0xBBBB0002", newEntry)
      )
    )
    assertEquals(replaced.changes.head.metadata, retainedMetadata)
    assertEquals(replaced.changes.last.metadata, ManagedChangeMetadata(timestamp, timestamp, "session-current"))
  }

  test("session draft replacement compacts repeated move history to the active net intent") {
    val sourceParent = "0xCA1B1C83"
    val targetParent = "0x24C43253"
    val entry = menuEntry(PatchedItemKind.Building, 0xD3A3E650, 0xA66D2090, Some(8))
    val previousMetadata =
      ManagedChangeMetadata(Instant.parse("2026-05-23T12:00:00Z"), Instant.parse("2026-05-23T12:00:00Z"), "session-old")
    val timestamp = Instant.parse("2026-05-24T12:00:00Z")
    val existing = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("first-move", ManagedMenuOperation.MoveAssignment(sourceParent, targetParent, entry), metadata = previousMetadata),
        ManagedMenuChange("move-back", ManagedMenuOperation.MoveAssignment(targetParent, sourceParent, entry), metadata = previousMetadata)
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("first-move", "move-back")))
    )
    val base = MenuAssignmentIndex(Vector(assignment(sourceParent, entry)), Vector.empty)
    val draft = existing.toDraft(base).move(sourceParent, targetParent, entry)

    val replaced = ManagedMenuProject.replaceSessionDraft("project", Some(existing), draft, "session-current", timestamp)
    val previewPlan = MenuExportPlan.fromDraft(replaced.toDraft(base))

    assertEquals(
      replaced.changes.map(_.operation),
      Vector(ManagedMenuOperation.MoveAssignment(sourceParent, targetParent, entry))
    )
    assertEquals(replaced.changes.head.metadata, ManagedChangeMetadata(timestamp, timestamp, "session-current"))
    assertEquals(replaced.exportSets.head.changeIds, replaced.changes.map(_.id))
    assertEquals(previewPlan.changedTargets.size, 1)
    assertEquals(previewPlan.changedTargets.head.removedParents, Vector(sourceParent))
    assertEquals(previewPlan.changedTargets.head.addedParents, Vector(targetParent))
  }

  test("overlay removal restores the preceding entry reorder") {
    val parentId = "0xCA1B1C83"
    val first = menuEntry(PatchedItemKind.Building, 0xD3A3E650, 0xA66D2090, Some(8))
    val second = menuEntry(PatchedItemKind.Building, 0xD3A3E650, 0xA66D2091, Some(8))
    val previous = ManagedMenuProject.fromDraft(
      "project",
      MenuEditDraft(MenuAssignmentIndex.Empty).reorder(parentId, Vector(first, second), Set(first), Vector(-96, -95)),
      sessionId = "session-old",
      timestamp = Instant.parse("2026-07-04T13:47:47Z")
    )
    val currentDraft =
      MenuEditDraft(MenuAssignmentIndex.Empty).reorder(parentId, Vector(second, first), Set(first), Vector(-94, -93))
    val replaced = ManagedMenuProject.replaceSessionDraft(
      "project",
      Some(previous),
      currentDraft,
      "session-current",
      Instant.parse("2026-07-13T06:04:36Z")
    )

    val result = replaced.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.Entry(first), Set(ManagedChangeKind.Reorder)),
      Instant.parse("2026-07-13T06:05:00Z")
    )

    assertEquals(result.removedChanges.map(_.operation), replaced.draftOverlay.toVector.flatMap(_.changes.map(_.operation)))
    assertEquals(result.project.changes.map(_.operation), previous.changes.map(_.operation))
    assertEquals(result.project.draftOverlay, None)
  }

  test("overlay removal restores the preceding menu-button move") {
    val button = MenuButtonRef(TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x70D8423D))
    val originalParent = "0xCA1B1C83"
    val managedParent = "0x24C43253"
    val nextParent = "0x0A554AE8"
    val previous = ManagedMenuProject.fromDraft(
      "project",
      MenuEditDraft(MenuAssignmentIndex.Empty).moveButton(originalParent, managedParent, button),
      sessionId = "session-old",
      timestamp = Instant.parse("2026-07-04T13:47:47Z")
    )
    val currentDraft = MenuEditDraft(MenuAssignmentIndex.Empty).moveButton(managedParent, nextParent, button)
    val replaced = ManagedMenuProject.replaceSessionDraft(
      "project",
      Some(previous),
      currentDraft,
      "session-current",
      Instant.parse("2026-07-13T06:04:36Z")
    )

    val result = replaced.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.MenuButton(button), Set(ManagedChangeKind.ButtonMove)),
      Instant.parse("2026-07-13T06:05:00Z")
    )

    assertEquals(result.removedChanges.map(_.operation), Vector(ManagedMenuOperation.MoveButton(managedParent, nextParent, button)))
    assertEquals(result.project.changes.map(_.operation), previous.changes.map(_.operation))
    assertEquals(result.project.draftOverlay, None)
  }

  test("managed move compaction collapses chained moves without changing unrelated changes") {
    val sourceParent = "0xAAAA0001"
    val middleParent = "0xBBBB0002"
    val targetParent = "0xCCCC0003"
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222, Some(8))
    val other = menuEntry(PatchedItemKind.Building, 0x33333333, 0x44444444, Some(8))
    val timestamp = Instant.parse("2026-05-24T12:00:00Z")
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("first", ManagedMenuOperation.MoveAssignment(sourceParent, middleParent, entry), metadata = ManagedChangeMetadata.created("old", timestamp)),
        ManagedMenuChange("other", ManagedMenuOperation.AddAssignment(targetParent, other)),
        ManagedMenuChange("second", ManagedMenuOperation.MoveAssignment(middleParent, targetParent, entry), metadata = ManagedChangeMetadata.created("new", timestamp))
      ),
      exportSets = Vector(
        ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("first", "other", "second")),
        ManagedExportSet("share", "Share", "share.dat", Vector("first", "other"))
      )
    ).normalizedSemanticChanges

    assertEquals(
      project.changes.map(_.operation),
      Vector(
        ManagedMenuOperation.MoveAssignment(sourceParent, targetParent, entry),
        ManagedMenuOperation.AddAssignment(targetParent, other)
      )
    )
    assertEquals(project.changes.head.id, "second")
    assertEquals(project.exportSets.find(_.id == "share").map(_.changeIds), Some(Vector("other")))
    assertEquals(project.exportSets.find(_.id == ManagedMenuProject.DefaultExportSetId).map(_.changeIds), Some(project.changes.map(_.id)))
  }

  test("normalization removes duplicate semantic changes while preserving the first change metadata") {
    val sourceParent = "0xAAAA0001"
    val targetParent = "0xBBBB0002"
    val entry = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0xAF438740, Some(4))
    val firstMetadata =
      ManagedChangeMetadata(Instant.parse("2026-06-09T12:00:00Z"), Instant.parse("2026-06-09T12:00:00Z"), "session-old")
    val duplicateMetadata =
      ManagedChangeMetadata(Instant.parse("2026-06-10T12:00:00Z"), Instant.parse("2026-06-10T12:00:00Z"), "session-current")
    val duplicateOperation = ManagedMenuOperation.CopyAssignment(sourceParent, targetParent, entry)
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("copy-original", duplicateOperation, metadata = firstMetadata),
        ManagedMenuChange("copy-duplicate", duplicateOperation, metadata = duplicateMetadata)
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("copy-original", "copy-duplicate")))
    ).normalizedSemanticChanges

    assertEquals(project.changes.map(_.id), Vector("copy-original"))
    assertEquals(project.changes.map(_.metadata), Vector(firstMetadata))
    assertEquals(project.exportSets.head.changeIds, Vector("copy-original"))
  }

  test("normalization cancels a remove that targets an earlier managed copy placement") {
    val sourceParent = "0xAAAA0001"
    val targetParent = "0xBBBB0002"
    val entry = menuEntry(PatchedItemKind.Building, 0x07BDDF1C, 0xEEE402FF, Some(8))
    val trigger = MenuPlacementOrderTrigger(MenuPlacementChangeKind.Copy, sourceParent, targetParent, entry)
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("copy", ManagedMenuOperation.CopyAssignment(sourceParent, targetParent, entry)),
        ManagedMenuChange(
          "derived-order",
          ManagedMenuOperation.Reorder(
            targetParent,
            Vector(entry),
            Set(entry),
            Vector(-96),
            MenuReorderOrigin.DerivedFromPlacement(Vector(trigger))
          )
        ),
        ManagedMenuChange("remove", ManagedMenuOperation.RemoveAssignment(targetParent, entry))
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("copy", "derived-order", "remove")))
    ).normalizedSemanticChanges

    assertEquals(project.changes, Vector.empty)
    assertEquals(project.exportSets.head.changeIds, Vector.empty)
  }

  test("normalization keeps a source remove after a managed copy") {
    val sourceParent = "0xAAAA0001"
    val targetParent = "0xBBBB0002"
    val entry = menuEntry(PatchedItemKind.Building, 0x07BDDF1C, 0xEEE402FF, Some(8))
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("copy", ManagedMenuOperation.CopyAssignment(sourceParent, targetParent, entry)),
        ManagedMenuChange("remove-source", ManagedMenuOperation.RemoveAssignment(sourceParent, entry))
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("copy", "remove-source")))
    ).normalizedSemanticChanges

    assertEquals(
      project.changes.map(_.operation),
      Vector(
        ManagedMenuOperation.CopyAssignment(sourceParent, targetParent, entry),
        ManagedMenuOperation.RemoveAssignment(sourceParent, entry)
      )
    )
    assertEquals(project.exportSets.head.changeIds, project.changes.map(_.id))
  }

  test("normalization cancels a remove that targets an earlier managed add placement") {
    val targetParent = "0xBBBB0002"
    val entry = menuEntry(PatchedItemKind.Building, 0x07BDDF1C, 0xEEE402FF, Some(8))
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("add", ManagedMenuOperation.AddAssignment(targetParent, entry)),
        ManagedMenuChange("remove", ManagedMenuOperation.RemoveAssignment(targetParent, entry))
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("add", "remove")))
    ).normalizedSemanticChanges

    assertEquals(project.changes, Vector.empty)
    assertEquals(project.exportSets.head.changeIds, Vector.empty)
  }

  test("normalization cancels a remove that targets an earlier managed move placement") {
    val sourceParent = "0xAAAA0001"
    val targetParent = "0xBBBB0002"
    val entry = menuEntry(PatchedItemKind.Building, 0x07BDDF1C, 0xEEE402FF, Some(8))
    val shifted = menuEntry(PatchedItemKind.Building, 0x07BDDF1C, 0xEEE40300, Some(8))
    val trigger = MenuPlacementOrderTrigger(MenuPlacementChangeKind.Move, sourceParent, targetParent, entry)
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("move", ManagedMenuOperation.MoveAssignment(sourceParent, targetParent, entry)),
        ManagedMenuChange(
          "derived-order",
          ManagedMenuOperation.Reorder(
            targetParent,
            Vector(entry, shifted),
            Set(entry, shifted),
            Vector(-96, -95),
            MenuReorderOrigin.DerivedFromPlacement(Vector(trigger))
          )
        ),
        ManagedMenuChange("remove", ManagedMenuOperation.RemoveAssignment(targetParent, entry))
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("move", "derived-order", "remove")))
    ).normalizedSemanticChanges

    assertEquals(project.changes, Vector.empty)
    assertEquals(project.exportSets.head.changeIds, Vector.empty)
  }

  test("session draft replacement ignores preserved non-draft operations when matching the replayed prefix") {
    val sourceParent = "0xAAAA0001"
    val targetParent = "0xBBBB0002"
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222, Some(8))
    val target = TgiKey(TgiKey.ExemplarType, entry.target.groupId, entry.target.instanceId)
    val previousMetadata =
      ManagedChangeMetadata(Instant.parse("2026-05-23T12:00:00Z"), Instant.parse("2026-05-23T12:00:00Z"), "session-old")
    val resourceOperation =
      ManagedMenuOperation.EditDisplayResources(
        DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target, Some("Original")),
        DisplayResourceBinding(target),
        Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Managed Name"))
      )
    val existing = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("resource", resourceOperation, metadata = previousMetadata),
        ManagedMenuChange("move", ManagedMenuOperation.MoveAssignment(sourceParent, targetParent, entry), metadata = previousMetadata)
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("resource", "move")))
    )
    val base = MenuAssignmentIndex(Vector(assignment(sourceParent, entry)), Vector.empty)
    val draft = existing.toDraft(base)

    val replaced =
      ManagedMenuProject.replaceSessionDraft("project", Some(existing), draft, "session-current", Instant.parse("2026-05-24T12:00:00Z"))

    assertEquals(replaced.changes.map(_.operation), Vector(resourceOperation, ManagedMenuOperation.MoveAssignment(sourceParent, targetParent, entry)))
    assertEquals(replaced.changes.map(_.metadata), Vector(previousMetadata, previousMetadata))
  }

  test("session draft replacement does not duplicate preserved copies replayed in another order") {
    val sourceParent = "0xAAAA0001"
    val targetParent = "0xBBBB0002"
    val first = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0xAF438740, Some(4))
    val second = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0xAF448900, Some(4))
    val previousMetadata =
      ManagedChangeMetadata(Instant.parse("2026-06-09T12:00:00Z"), Instant.parse("2026-06-09T12:00:00Z"), "session-old")
    val existing = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("copy-first", ManagedMenuOperation.CopyAssignment(sourceParent, targetParent, first), metadata = previousMetadata),
        ManagedMenuChange("copy-second", ManagedMenuOperation.CopyAssignment(sourceParent, targetParent, second), metadata = previousMetadata)
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("copy-first", "copy-second")))
    )
    val base = MenuAssignmentIndex(Vector(assignment(sourceParent, first), assignment(sourceParent, second)), Vector.empty)
    val replayedInViewOrder = MenuEditDraft(base)
      .copyPreservingSource(sourceParent, targetParent, second)
      .copyPreservingSource(sourceParent, targetParent, first)

    val replaced =
      ManagedMenuProject.replaceSessionDraft("project", Some(existing), replayedInViewOrder, "session-current", Instant.parse("2026-06-10T12:00:00Z"))
    val preview = replaced.previewRemoval(
      ManagedChangeRemoval(ManagedChangeScope.Entries(Set(first, second)), Set(ManagedChangeKind.Copy))
    )

    assertEquals(
      replaced.changes.map(_.operation),
      Vector(
        ManagedMenuOperation.CopyAssignment(sourceParent, targetParent, first),
        ManagedMenuOperation.CopyAssignment(sourceParent, targetParent, second)
      )
    )
    assertEquals(replaced.changes.map(_.metadata), Vector(previousMetadata, previousMetadata))
    assertEquals(preview.matchingChanges, 2)
    assertEquals(preview.affectedChanges, 2)
  }

  test("menu-scoped entry removal only matches copies in the selected parent") {
    val sourceParent = "0x9DFA56BB"
    val firstTarget = "0xCA188B41"
    val secondTarget = "0xC3E7E858"
    val first = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0xAF438740, Some(4))
    val second = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0xAF448900, Some(4))
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("copy-first-a", ManagedMenuOperation.CopyAssignment(sourceParent, firstTarget, first)),
        ManagedMenuChange("copy-first-b", ManagedMenuOperation.CopyAssignment(sourceParent, secondTarget, first)),
        ManagedMenuChange("copy-second-a", ManagedMenuOperation.CopyAssignment(sourceParent, firstTarget, second)),
        ManagedMenuChange("copy-second-b", ManagedMenuOperation.CopyAssignment(sourceParent, secondTarget, second))
      ),
      exportSets = Vector.empty
    ).withDefaultExportSet()
    val removal = ManagedChangeRemoval(ManagedChangeScope.Menu(firstTarget, Set(first, second)), Set(ManagedChangeKind.Copy))

    val preview = project.previewRemoval(removal)
    val result = project.removeChanges(removal, Instant.parse("2026-06-10T12:00:00Z"))

    assertEquals(preview.matchingChanges, 2)
    assertEquals(preview.affectedChanges, 2)
    assertEquals(result.removedChanges.map(_.id), Vector("copy-first-a", "copy-second-a"))
    assertEquals(result.project.changes.map(_.id), Vector("copy-first-b", "copy-second-b"))
  }

  test("source-menu copy removal can fan out to multiple target assignments") {
    val sourceParent = "0x9DFA56BB"
    val firstTarget = "0xCA188B41"
    val secondTarget = "0xC3E7E858"
    val first = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0xAF438740, Some(4))
    val second = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0xAF448900, Some(4))
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("copy-first-a", ManagedMenuOperation.CopyAssignment(sourceParent, firstTarget, first)),
        ManagedMenuChange("copy-first-b", ManagedMenuOperation.CopyAssignment(sourceParent, secondTarget, first)),
        ManagedMenuChange("copy-second-a", ManagedMenuOperation.CopyAssignment(sourceParent, firstTarget, second))
      ),
      exportSets = Vector.empty
    ).withDefaultExportSet()
    val removal = ManagedChangeRemoval(ManagedChangeScope.Menu(sourceParent, Set(first, second)), Set(ManagedChangeKind.Copy))

    val preview = project.previewRemoval(removal)
    val result = project.removeChanges(removal, Instant.parse("2026-06-10T12:00:00Z"))

    assertEquals(preview.matchingChanges, 3)
    assertEquals(preview.affectedChanges, 3)
    assertEquals(result.removedChanges.map(_.id), Vector("copy-first-a", "copy-first-b", "copy-second-a"))
    assertEquals(result.project.changes, Vector.empty)
  }

  test("removes managed changes by entry and kind while updating export sets") {
    val first = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222, Some(8))
    val second = menuEntry(PatchedItemKind.Building, 0x33333333, 0x44444444, Some(8))
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("add", ManagedMenuOperation.AddAssignment("0xAAAA0001", first)),
        ManagedMenuChange("copy", ManagedMenuOperation.CopyAssignment("0xAAAA0001", "0xBBBB0002", first)),
        ManagedMenuChange("move", ManagedMenuOperation.MoveAssignment("0xAAAA0001", "0xBBBB0002", second))
      ),
      exportSets = Vector(
        ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("add", "copy", "move")),
        ManagedExportSet("share", "Share", "share.dat", Vector("copy", "move"))
      )
    )

    val result = project.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.Entry(first.copy(buttonClass = None)), Set(ManagedChangeKind.Copy)),
      Instant.parse("2026-05-18T12:00:00Z")
    )

    assertEquals(result.removedChanges.map(_.id), Vector("copy"))
    assertEquals(result.project.changes.map(_.id), Vector("add", "move"))
    assertEquals(result.project.exportSets.find(_.id == ManagedMenuProject.DefaultExportSetId).map(_.changeIds), Some(Vector("add", "move")))
    assertEquals(result.project.exportSets.find(_.id == "share").map(_.changeIds), Some(Vector("move")))
  }

  test("entry-scoped managed placement removal clears matching location reviews") {
    val first = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222, Some(8))
    val second = menuEntry(PatchedItemKind.Building, 0x33333333, 0x44444444, Some(8))
    val firstElsewhere = review("0xCCCC0003", first)
    val secondReview = review("0xBBBB0002", second)
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("copy", ManagedMenuOperation.CopyAssignment("0xAAAA0001", "0xBBBB0002", first)),
        ManagedMenuChange("move", ManagedMenuOperation.MoveAssignment("0xAAAA0001", "0xBBBB0002", second))
      ),
      exportSets = Vector.empty,
      locationReviews = Vector(review("0xBBBB0002", first), firstElsewhere, secondReview)
    ).withDefaultExportSet()

    val result = project.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.Entry(first.copy(buttonClass = None)), Set(ManagedChangeKind.Copy)),
      Instant.parse("2026-05-18T12:00:00Z")
    )

    assertEquals(result.removedChanges.map(_.id), Vector("copy"))
    assertEquals(result.project.locationReviews, Vector(secondReview))
  }

  test("whole-menu managed placement removal clears reviews in that menu only") {
    val first = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222, Some(8))
    val second = menuEntry(PatchedItemKind.Building, 0x33333333, 0x44444444, Some(8))
    val outsideReview = review("0xCCCC0003", first)
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("move", ManagedMenuOperation.MoveAssignment("0xAAAA0001", "0xBBBB0002", first)),
        ManagedMenuChange("add", ManagedMenuOperation.AddAssignment("0xBBBB0002", second))
      ),
      exportSets = Vector.empty,
      locationReviews = Vector(review("0xBBBB0002", first), review("0xBBBB0002", second), outsideReview)
    ).withDefaultExportSet()

    val result = project.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.Menu("0xBBBB0002", Set(first, second)), Set(ManagedChangeKind.Move)),
      Instant.parse("2026-05-18T12:00:00Z")
    )

    assertEquals(result.removedChanges.map(_.id), Vector("move"))
    assertEquals(result.project.locationReviews, Vector(outsideReview))
  }

  test("menu-scoped selected-entry placement removal clears only selected entry reviews") {
    val first = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222, Some(8))
    val second = menuEntry(PatchedItemKind.Building, 0x33333333, 0x44444444, Some(8))
    val secondReview = review("0xBBBB0002", second)
    val outsideReview = review("0xCCCC0003", first)
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("move", ManagedMenuOperation.MoveAssignment("0xAAAA0001", "0xBBBB0002", first)),
        ManagedMenuChange("add", ManagedMenuOperation.AddAssignment("0xBBBB0002", second))
      ),
      exportSets = Vector.empty,
      locationReviews = Vector(review("0xBBBB0002", first), secondReview, outsideReview)
    ).withDefaultExportSet()

    val result = project.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.Menu("0xBBBB0002", Set(first)), Set(ManagedChangeKind.Move)),
      Instant.parse("2026-05-18T12:00:00Z")
    )

    assertEquals(result.removedChanges.map(_.id), Vector("move"))
    assertEquals(result.project.locationReviews, Vector(secondReview, outsideReview))
  }

  test("resource edit removal keeps location reviews") {
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val target = TgiKey(TgiKey.ExemplarType, entry.target.groupId, entry.target.instanceId)
    val resourceOperation =
      ManagedMenuOperation.EditDisplayResources(
        DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target, Some("Original Name")),
        DisplayResourceBinding(target),
        Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Edited Name"))
      )
    val entryReview = review("0xBBBB0002", entry)
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(ManagedMenuChange("resource", resourceOperation)),
      exportSets = Vector.empty,
      locationReviews = Vector(entryReview)
    ).withDefaultExportSet()

    val result = project.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.Entry(entry), Set(ManagedChangeKind.ResourceEdit)),
      Instant.parse("2026-05-20T12:00:00Z")
    )

    assertEquals(result.removedChanges.map(_.id), Vector("resource"))
    assertEquals(result.project.locationReviews, Vector(entryReview))
  }

  test("removes one entry from a reorder change without dropping the remaining order hints") {
    val first = menuEntry(PatchedItemKind.Flora, 0xe83e0437, 0x00000001, Some(4))
    val second = menuEntry(PatchedItemKind.Flora, 0xe83e0437, 0x00000002, Some(4))
    val metadata = ManagedChangeMetadata(
      Instant.parse("2026-05-18T10:00:00Z"),
      Instant.parse("2026-05-18T10:00:00Z"),
      "session-old"
    )
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange(
          "reorder",
          ManagedMenuOperation.Reorder("0xAAAA0001", Vector(first, second), Set(first, second), Vector(-96, -95)),
          metadata = metadata
        )
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("reorder")))
    )
    val timestamp = Instant.parse("2026-05-18T12:00:00Z")

    val result = project.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.Entry(first), Set(ManagedChangeKind.Reorder)),
      timestamp
    )

    assertEquals(result.removedChanges, Vector.empty)
    assertEquals(result.updatedChanges.map(_.id), Vector("reorder"))
    result.project.changes.head.operation match
      case ManagedMenuOperation.Reorder(parentId, entries, changedEntries, orderValues, origin) =>
        assertEquals(parentId, "0xAAAA0001")
        assertEquals(entries, Vector(first, second))
        assertEquals(changedEntries, Set(second))
        assertEquals(orderValues, Vector(-96, -95))
        assertEquals(origin, MenuReorderOrigin.Explicit)
      case other => fail(s"Expected reorder operation, got $other")
    assertEquals(result.project.changes.head.metadata.updatedAt, timestamp)
  }

  test("removes managed changes for multiple selected entries while preserving unrelated reorder hints") {
    val first = menuEntry(PatchedItemKind.Flora, 0xe83e0437, 0x00000001, Some(4))
    val second = menuEntry(PatchedItemKind.Flora, 0xe83e0437, 0x00000002, Some(4))
    val third = menuEntry(PatchedItemKind.Flora, 0xe83e0437, 0x00000003, Some(4))
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("add-first", ManagedMenuOperation.AddAssignment("0xAAAA0001", first)),
        ManagedMenuChange("move-second", ManagedMenuOperation.MoveAssignment("0xAAAA0001", "0xBBBB0002", second)),
        ManagedMenuChange(
          "reorder",
          ManagedMenuOperation.Reorder("0xBBBB0002", Vector(first, second, third), Set(first, second, third), Vector(-96, -95, -94))
        )
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("add-first", "move-second", "reorder")))
    )

    val result = project.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.Entries(Set(first, second)), ManagedChangeKind.All),
      Instant.parse("2026-05-19T12:00:00Z")
    )

    assertEquals(result.removedChanges.map(_.id), Vector("add-first", "move-second"))
    assertEquals(result.updatedChanges.map(_.id), Vector("reorder"))
    assertEquals(result.project.exportSets.head.changeIds, Vector("reorder"))
    result.project.changes.head.operation match
      case ManagedMenuOperation.Reorder(parentId, entries, changedEntries, orderValues, origin) =>
        assertEquals(parentId, "0xBBBB0002")
        assertEquals(entries, Vector(first, second, third))
        assertEquals(changedEntries, Set(third))
        assertEquals(orderValues, Vector(-96, -95, -94))
        assertEquals(origin, MenuReorderOrigin.Explicit)
      case other => fail(s"Expected reorder operation, got $other")
  }

  test("removing a move also removes its dependent derived order support") {
    val moved = menuEntry(PatchedItemKind.Flora, 0xe83e0437, 0x00000001, Some(4))
    val shifted = menuEntry(PatchedItemKind.Flora, 0xe83e0437, 0x00000002, Some(4))
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("move", ManagedMenuOperation.MoveAssignment("0xAAAA0001", "0xBBBB0002", moved)),
        ManagedMenuChange(
          "derived-order",
          ManagedMenuOperation.Reorder(
            "0xBBBB0002",
            Vector(moved, shifted),
            Set(moved, shifted),
            Vector(-96, -95),
            MenuReorderOrigin.DerivedFromPlacement(Vector(MenuPlacementOrderTrigger(MenuPlacementChangeKind.Move, "0xAAAA0001", "0xBBBB0002", moved)))
          )
        )
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("move", "derived-order")))
    )

    val result = project.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.Parent("0xBBBB0002"), Set(ManagedChangeKind.Move)),
      Instant.parse("2026-05-19T08:00:00Z")
    )

    assertEquals(result.directMatches, 1)
    assertEquals(result.preview.dependentChanges, 1)
    assertEquals(result.removedChanges.map(_.id), Vector("move", "derived-order"))
    assertEquals(result.project.changes, Vector.empty)
    assertEquals(result.project.exportSets.head.changeIds, Vector.empty)
  }

  test("removing one moved entry keeps derived order support for remaining placement triggers") {
    val first = menuEntry(PatchedItemKind.Flora, 0xe83e0437, 0x00000001, Some(4))
    val second = menuEntry(PatchedItemKind.Flora, 0xe83e0437, 0x00000002, Some(4))
    val shifted = menuEntry(PatchedItemKind.Flora, 0xe83e0437, 0x00000003, Some(4))
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("move-first", ManagedMenuOperation.MoveAssignment("0xAAAA0001", "0xBBBB0002", first)),
        ManagedMenuChange("move-second", ManagedMenuOperation.MoveAssignment("0xAAAA0001", "0xBBBB0002", second)),
        ManagedMenuChange(
          "derived-order",
          ManagedMenuOperation.Reorder(
            "0xBBBB0002",
            Vector(first, second, shifted),
            Set(first, second, shifted),
            Vector(-96, -95, -94),
            MenuReorderOrigin.DerivedFromPlacement(Vector(
              MenuPlacementOrderTrigger(MenuPlacementChangeKind.Move, "0xAAAA0001", "0xBBBB0002", first),
              MenuPlacementOrderTrigger(MenuPlacementChangeKind.Move, "0xAAAA0001", "0xBBBB0002", second)
            ))
          )
        )
      ),
      exportSets = Vector.empty
    ).withDefaultExportSet()

    val result = project.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.Entry(first), Set(ManagedChangeKind.Move)),
      Instant.parse("2026-05-19T08:00:00Z")
    )

    assertEquals(result.removedChanges.map(_.id), Vector("move-first"))
    assertEquals(result.updatedChanges.map(_.id), Vector("derived-order"))
    result.project.changes.collectFirst { case ManagedMenuChange("derived-order", operation, _, _) => operation }.get match
      case ManagedMenuOperation.Reorder(_, entries, changedEntries, orderValues, MenuReorderOrigin.DerivedFromPlacement(triggers)) =>
        assertEquals(entries, Vector(second, shifted))
        assertEquals(changedEntries, Set(second, shifted))
        assertEquals(orderValues, Vector(-95, -94))
        assertEquals(triggers.map(_.entry), Vector(second))
      case other => fail(s"Expected derived reorder operation, got $other")
  }

  test("removing derived order support by entry updates placement triggers") {
    val first = menuEntry(PatchedItemKind.Flora, 0xe83e0437, 0x00000001, Some(4))
    val second = menuEntry(PatchedItemKind.Flora, 0xe83e0437, 0x00000002, Some(4))
    val shifted = menuEntry(PatchedItemKind.Flora, 0xe83e0437, 0x00000003, Some(4))
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange(
          "derived-order",
          ManagedMenuOperation.Reorder(
            "0xBBBB0002",
            Vector(first, second, shifted),
            Set(first, second, shifted),
            Vector(-96, -95, -94),
            MenuReorderOrigin.DerivedFromPlacement(Vector(
              MenuPlacementOrderTrigger(MenuPlacementChangeKind.Move, "0xAAAA0001", "0xBBBB0002", first),
              MenuPlacementOrderTrigger(MenuPlacementChangeKind.Move, "0xAAAA0001", "0xBBBB0002", second)
            ))
          )
        )
      ),
      exportSets = Vector.empty
    ).withDefaultExportSet()

    val result = project.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.Entry(first), Set(ManagedChangeKind.DerivedReorder)),
      Instant.parse("2026-05-19T08:00:00Z")
    )

    assertEquals(result.removedChanges, Vector.empty)
    assertEquals(result.updatedChanges.map(_.id), Vector("derived-order"))
    result.project.changes.head.operation match
      case ManagedMenuOperation.Reorder(_, entries, changedEntries, orderValues, MenuReorderOrigin.DerivedFromPlacement(triggers)) =>
        assertEquals(entries, Vector(second, shifted))
        assertEquals(changedEntries, Set(second, shifted))
        assertEquals(orderValues, Vector(-95, -94))
        assertEquals(triggers.map(_.entry), Vector(second))
      case other => fail(s"Expected derived reorder operation, got $other")
  }

  test("removes node-scoped changes that touch either source or target menu") {
    val first = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val second = menuEntry(PatchedItemKind.Network, 0x33333333, 0x44444444, Some(2))
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("move", ManagedMenuOperation.MoveAssignment("0xAAAA0001", "0xBBBB0002", first)),
        ManagedMenuChange("copy", ManagedMenuOperation.CopyAssignment("0xCCCC0003", "0xDDDD0004", second)),
        ManagedMenuChange("add", ManagedMenuOperation.AddAssignment("0xEEEE0005", first))
      ),
      exportSets = Vector.empty
    ).withDefaultExportSet()

    val result = project.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.Parent("0xBBBB0002"), Set(ManagedChangeKind.Move)),
      Instant.parse("2026-05-18T12:00:00Z")
    )

    assertEquals(result.removedChanges.map(_.id), Vector("move"))
    assertEquals(result.project.changes.map(_.id), Vector("copy", "add"))
  }

  test("removing a managed-created button also removes contained entry changes") {
    val button = menuButton(0x0A0B0C0D)
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222, Some(8))
    val generatedButton = generatedMenuButton(button.entryTgi.iid, "0xAAAA0001")
    val outsideReview = review("0xCCCC0003", entry)
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("button", ManagedMenuOperation.CreateButton(generatedButton)),
        ManagedMenuChange("move", ManagedMenuOperation.MoveAssignment("0xBBBB0002", generatedButton.buttonIdHex, entry)),
        ManagedMenuChange("unrelated", ManagedMenuOperation.AddAssignment("0xCCCC0003", entry))
      ),
      exportSets = Vector.empty,
      locationReviews = Vector(review(generatedButton.buttonIdHex, entry), outsideReview)
    ).withDefaultExportSet()

    val result = project.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.MenuButton(button), Set(ManagedChangeKind.ButtonCreate)),
      Instant.parse("2026-05-23T12:00:00Z")
    )

    assertEquals(result.directMatches, 1)
    assertEquals(result.removedChanges.map(_.id), Vector("button", "move"))
    assertEquals(result.project.changes.map(_.id), Vector("unrelated"))
    assertEquals(result.project.toDraft(MenuAssignmentIndex.Empty).visibleAssignments.map(_.parentId), Vector("0xCCCC0003"))
    assertEquals(result.project.locationReviews, Vector(outsideReview))
  }

  test("managed-created button removal can orphan contained entry intents instead of exporting them") {
    val button = menuButton(0x0A0B0C0D)
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222, Some(8))
    val generatedButton = generatedMenuButton(button.entryTgi.iid, "0xAAAA0001")
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("button", ManagedMenuOperation.CreateButton(generatedButton)),
        ManagedMenuChange("move", ManagedMenuOperation.MoveAssignment("0xBBBB0002", generatedButton.buttonIdHex, entry))
      ),
      exportSets = Vector.empty
    ).withDefaultExportSet()

    val result = project.removeCreatedButton(
      button,
      ManagedButtonRemovalDisposition.OrphanContainedEntries,
      Instant.parse("2026-05-23T12:00:00Z")
    )

    assertEquals(result.directMatches, 1)
    assertEquals(result.removedChanges.map(_.id), Vector("button", "move"))
    assertEquals(result.orphanedChanges.map(_.operation), Vector(ManagedMenuOperation.OrphanAssignment(generatedButton.buttonIdHex, entry, button)))
    assertEquals(result.project.toDraft(MenuAssignmentIndex.Empty).visibleAssignments, Vector.empty)
  }

  test("managed-created button removal preserves an unrelated reversible draft overlay") {
    val button = menuButton(0x0A0B0C0D)
    val generatedButton = generatedMenuButton(button.entryTgi.iid, "0xAAAA0001")
    val entry = menuEntry(PatchedItemKind.Building, 0xB263C71D, 0x70D8423D, Some(8))
    val originalParent = "0xCA1B1C83"
    val managedParent = "0x24C43253"
    val previous =
      ManagedMenuProject
        .fromDraft(
          "project",
          MenuEditDraft(MenuAssignmentIndex.Empty).move(originalParent, managedParent, entry),
          sessionId = "session-old",
          timestamp = Instant.parse("2026-07-04T13:47:47Z")
        )
        .withGeneratedButton(generatedButton, "session-old", Instant.parse("2026-07-04T13:47:48Z"))
    val counterMove = MenuEditDraft(MenuAssignmentIndex.Empty).move(managedParent, originalParent, entry)
    val replaced = ManagedMenuProject.replaceSessionDraft(
      "project",
      Some(previous),
      counterMove,
      "session-current",
      Instant.parse("2026-07-13T06:04:36Z")
    )

    val buttonResult = replaced.removeCreatedButton(
      button,
      ManagedButtonRemovalDisposition.RemoveContainedChanges,
      Instant.parse("2026-07-13T06:05:00Z")
    )

    assertEquals(buttonResult.directMatches, 1)
    assert(buttonResult.project.draftOverlay.nonEmpty)
    assert(!buttonResult.project.changes.exists(_.operation.kind == ManagedChangeKind.ButtonCreate))

    val moveResult = buttonResult.project.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.Entry(entry), Set(ManagedChangeKind.Move)),
      Instant.parse("2026-07-13T06:06:00Z")
    )
    assertEquals(
      moveResult.project.changes.map(_.operation),
      Vector(ManagedMenuOperation.MoveAssignment(originalParent, managedParent, entry))
    )
    assertEquals(moveResult.project.draftOverlay, None)
  }

  test("stable managed replacements remove superseded baseline intent inside a reversible overlay") {
    val entry = menuEntry(PatchedItemKind.Building, 0xB263C71D, 0x70D8423D, Some(8))
    val originalParent = "0xCA1B1C83"
    val managedParent = "0x24C43253"
    val target = TgiKey(TgiKey.ExemplarType, entry.target.groupId, entry.target.instanceId)
    val resourceTarget = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target, Some("Original"))
    val resourceBinding = DisplayResourceBinding(target)
    val button = generatedMenuButton(0x0A0B0C0D, "0xAAAA0001")
    val updatedButton = button.copy(spec = button.spec.copy(name = "Updated button"))
    val sourceEntry = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0x19620270, Some(4))
    val alias = GeneratedEntryAlias(
      TgiKey(TgiKey.ExemplarType, 0xE83E0437, 0x5A110001),
      GeneratedEntryAliasSpec(sourceEntry, Path.of("source.dat"), 0xAE352D86, Some(-96), "Old alias", Some("stable-alias"))
    )
    val updatedAlias = alias.copy(spec = alias.spec.copy(itemOrder = Some(-95), labelHint = "Updated alias"))
    val oldTime = Instant.parse("2026-07-04T13:47:47Z")
    val currentTime = Instant.parse("2026-07-13T06:04:36Z")
    val previous =
      ManagedMenuProject
        .fromDraft(
          "project",
          MenuEditDraft(MenuAssignmentIndex.Empty).move(originalParent, managedParent, entry),
          sessionId = "session-old",
          timestamp = oldTime
        )
        .withDisplayResourceEdit(
          resourceTarget,
          resourceBinding,
          Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Old name")),
          "session-old",
          oldTime
        )
        .withGeneratedButton(button, "session-old", oldTime)
        .withGeneratedEntryAlias(alias, "session-old", oldTime)
    val counterMove = MenuEditDraft(MenuAssignmentIndex.Empty).move(managedParent, originalParent, entry)
    val replaced = ManagedMenuProject.replaceSessionDraft("project", Some(previous), counterMove, "session-current", currentTime)

    val updated =
      replaced
        .withDisplayResourceEdit(
          resourceTarget,
          resourceBinding,
          Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Updated name")),
          "session-current",
          currentTime
        )
        .withGeneratedButton(updatedButton, "session-current", currentTime)
        .withGeneratedEntryAlias(updatedAlias, "session-current", currentTime)

    val overlay = updated.draftOverlay.getOrElse(fail("expected reversible placement overlay"))
    assertEquals(
      overlay.changes.map(_.operation.kind),
      Vector(ManagedChangeKind.Move, ManagedChangeKind.ResourceEdit, ManagedChangeKind.ButtonCreate, ManagedChangeKind.EntryAlias)
    )
    assertEquals(overlay.baselineChanges.count(_.operation.kind == ManagedChangeKind.ResourceEdit), 0)
    assertEquals(overlay.baselineChanges.count(_.operation.kind == ManagedChangeKind.ButtonCreate), 0)
    assertEquals(overlay.baselineChanges.count(_.operation.kind == ManagedChangeKind.EntryAlias), 0)
    assert(updated.changes.exists {
      case ManagedMenuChange(_, ManagedMenuOperation.EditDisplayResources(_, _, edits), _, _) =>
        edits.contains(DisplayResourceEdit.Text(DisplayTextField.Name, "Updated name"))
      case _ => false
    })
    assert(updated.changes.exists {
      case ManagedMenuChange(_, ManagedMenuOperation.CreateButton(candidate), _, _) => candidate.spec.name == "Updated button"
      case _ => false
    })
    assert(updated.changes.exists {
      case ManagedMenuChange(_, ManagedMenuOperation.CreateEntryAlias(candidate), _, _) => candidate.spec.labelHint == "Updated alias"
      case _ => false
    })

    val resourceRemoved = updated.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.ResourceTarget(resourceTarget), Set(ManagedChangeKind.ResourceEdit)),
      currentTime
    ).project
    assert(!resourceRemoved.changes.exists(_.operation.kind == ManagedChangeKind.ResourceEdit))
    assert(resourceRemoved.draftOverlay.nonEmpty)
  }

  test("entry-scoped removal can remove display resource edits for the same entry target") {
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val target = TgiKey(TgiKey.ExemplarType, entry.target.groupId, entry.target.instanceId)
    val resourceOperation =
      ManagedMenuOperation.EditDisplayResources(
        DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target, Some("Original Name")),
        DisplayResourceBinding(target),
        Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Edited Name"))
      )
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("resource", resourceOperation),
        ManagedMenuChange("move", ManagedMenuOperation.MoveAssignment("0xAAAA0001", "0xBBBB0002", entry))
      ),
      exportSets = Vector.empty
    ).withDefaultExportSet()

    val result = project.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.Entry(entry.copy(buttonClass = Some(8))), Set(ManagedChangeKind.ResourceEdit)),
      Instant.parse("2026-05-20T12:00:00Z")
    )

    assertEquals(result.removedChanges.map(_.id), Vector("resource"))
    assertEquals(result.project.changes.map(_.id), Vector("move"))
  }

  test("menu-scoped removal can remove display resource edits for entries visible in that menu") {
    val first = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val second = menuEntry(PatchedItemKind.Building, 0x33333333, 0x44444444)
    val firstTarget = TgiKey(TgiKey.ExemplarType, first.target.groupId, first.target.instanceId)
    val secondTarget = TgiKey(TgiKey.ExemplarType, second.target.groupId, second.target.instanceId)
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange(
          "first-resource",
          ManagedMenuOperation.EditDisplayResources(
            DisplayResourceTarget(DisplayResourceOwnerKind.Entry, firstTarget, Some("First")),
            DisplayResourceBinding(firstTarget),
            Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "First Edited"))
          )
        ),
        ManagedMenuChange(
          "second-resource",
          ManagedMenuOperation.EditDisplayResources(
            DisplayResourceTarget(DisplayResourceOwnerKind.Entry, secondTarget, Some("Second")),
            DisplayResourceBinding(secondTarget),
            Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Second Edited"))
          )
        ),
        ManagedMenuChange("move", ManagedMenuOperation.MoveAssignment("0xAAAA0001", "0xBBBB0002", first))
      ),
      exportSets = Vector.empty
    ).withDefaultExportSet()

    val result = project.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.Menu("0xBBBB0002", Set(first)), Set(ManagedChangeKind.ResourceEdit)),
      Instant.parse("2026-05-20T12:00:00Z")
    )

    assertEquals(result.removedChanges.map(_.id), Vector("first-resource"))
    assertEquals(result.project.changes.map(_.id), Vector("second-resource", "move"))
  }

  test("removes all managed changes for the whole game") {
    val first = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val second = menuEntry(PatchedItemKind.Network, 0x33333333, 0x44444444, Some(2))
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("add", ManagedMenuOperation.AddAssignment("0xAAAA0001", first)),
        ManagedMenuChange("reorder", ManagedMenuOperation.Reorder("0xBBBB0002", Vector(second), Set(second), Vector(7)))
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("add", "reorder"))),
      locationReviews = Vector(review("0xAAAA0001", first), review("0xBBBB0002", second))
    )

    val result = project.removeChanges(
      ManagedChangeRemoval(ManagedChangeScope.WholeGame, ManagedChangeKind.All),
      Instant.parse("2026-05-18T12:00:00Z")
    )

    assertEquals(result.removedChanges.map(_.id), Vector("add", "reorder"))
    assertEquals(result.project.changes, Vector.empty)
    assertEquals(result.project.exportSets.head.changeIds, Vector.empty)
    assertEquals(result.project.exportSets.head.outputFileName, "out.dat")
    assertEquals(result.project.locationReviews, Vector.empty)
  }

  private def menuEntry(
      itemKind: PatchedItemKind,
      groupId: Int,
      instanceId: Int,
      buttonClass: Option[Int] = None
  ): MenuEntryRef =
    MenuEntryRef(itemKind, PatchTargetReference(groupId, instanceId), buttonClass)

  private def assignment(parentId: String, entry: MenuEntryRef): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = entry.itemKind,
      buttonClass = entry.buttonClass,
      target = entry.target,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      patchFile = Path.of("source.dat"),
      sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
    )

  private def menuButton(iid: Int): MenuButtonRef =
    MenuButtonRef(TgiKey(TgiKey.ExemplarType, 0x2a3858e4, iid))

  private def review(parentId: String, entry: MenuEntryRef): ManagedEntryLocationReview =
    ManagedEntryLocationReview(parentId, entry, Instant.parse("2026-05-17T12:00:00Z"), "session-review")

  private def generatedMenuButton(iid: Int, parentId: String): ch.jevans.sc4menu.menu.GeneratedMenuButton =
    ch.jevans.sc4menu.menu.GeneratedMenuButton(
      iid,
      ch.jevans.sc4menu.menu.GeneratedMenuButtonSpec(
        name = "Generated",
        description = "Generated from a unit test",
        parentId = java.lang.Long.decode(parentId).toInt,
        itemOrder = -48,
        iconPng = Vector(1, 2, 3),
        seed = Some("generated")
      )
    )
end ManagedMenuProjectSuite
