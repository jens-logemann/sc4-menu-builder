package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.managed.{
  ManagedChangeKind,
  ManagedChangeMetadata,
  ManagedChangeRemoval,
  ManagedChangeScope,
  ManagedEntryLocationReview,
  ManagedExportSet,
  ManagedMenuChange,
  ManagedMenuOperation,
  ManagedMenuProject,
  ManagedProjectStore
}
import ch.jevans.sc4menu.menu.{MenuButtonRef, MenuEntryRef, MenuPlacementChangeKind, MenuPlacementOrderTrigger, MenuReorderOrigin, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.menu.{GeneratedEntryAlias, GeneratedEntryAliasSpec}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.time.Instant

class ManagedProjectStoreSuite extends munit.FunSuite:
  test("failed serialization preserves the previous managed project atomically") {
    val root = Files.createTempDirectory("sc4-menu-managed-project-atomic")
    val path = root.resolve(ManagedProjectStore.FileName)
    try
      val original = ManagedMenuProject.empty("original-project")
      val replacement = ManagedMenuProject.empty("replacement-project")
      assertEquals(ManagedProjectStore.save(original, path), Right(()))
      val originalBytes = Files.readAllBytes(path)

      val result =
        ManagedProjectStore.saveWithStore(replacement, path) { (_, output) =>
          output.write("partial replacement".getBytes(StandardCharsets.UTF_8))
          throw IOException("synthetic serialization failure")
        }

      assert(result.left.exists(_.contains("synthetic serialization failure")))
      assertEquals(Files.readAllBytes(path).toVector, originalBytes.toVector)
      assertEquals(ManagedProjectStore.load(path), Right(original))
      val children = Files.list(root)
      try
        val tempPrefix = s".${path.getFileName}."
        assert(!children.anyMatch(candidate => candidate.getFileName.toString.startsWith(tempPrefix)))
      finally children.close()
    finally
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)
  }

  test("round-trips managed project state") {
    val root = Files.createTempDirectory("sc4-menu-managed-project")
    val path = root.resolve(ManagedProjectStore.FileName)
    try
      val first = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222, Some(8))
      val second = menuEntry(PatchedItemKind.Flora, 0x33333333, 0x44444444, Some(4))
      val removedButton = MenuButtonRef(TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x0A0B0C0D))
      val metadata =
        ManagedChangeMetadata(Instant.parse("2026-05-15T12:00:00Z"), Instant.parse("2026-05-15T12:01:00Z"), "session-test")
      val project = ManagedMenuProject(
        schemaVersion = ManagedMenuProject.SchemaVersion,
        projectId = "project",
        changes = Vector(
          ManagedMenuChange("add", ManagedMenuOperation.AddAssignment("0xAAAA0001", first), metadata = metadata),
          ManagedMenuChange("copy", ManagedMenuOperation.CopyAssignment("0xAAAA0001", "0xBBBB0002", first)),
          ManagedMenuChange("move", ManagedMenuOperation.MoveAssignment("0xBBBB0002", "0xCCCC0003", first)),
          ManagedMenuChange("remove", ManagedMenuOperation.RemoveAssignment("0xCCCC0003", first), enabled = false),
          ManagedMenuChange(
            "reorder",
            ManagedMenuOperation.Reorder(
              "0xAAAA0001",
              Vector(first, second),
              Set(second),
              Vector(-96, -95),
              MenuReorderOrigin.DerivedFromPlacement(Vector(MenuPlacementOrderTrigger(MenuPlacementChangeKind.Copy, "0xAAAA0001", "0xAAAA0001", second)))
            )
          ),
          ManagedMenuChange("orphan", ManagedMenuOperation.OrphanAssignment("0x0A0B0C0D", first, removedButton))
        ),
        exportSets = Vector(
          ManagedExportSet(
            id = "default",
            label = "Managed changes",
            outputFileName = "sc4-menu-builder-patches.dat",
            changeIds = Vector("add", "copy", "move", "remove", "reorder", "orphan")
          )
        ),
        locationReviews = Vector(
          ManagedEntryLocationReview(
            parentId = "0xDDDD0004",
            entry = first,
            reviewedAt = Instant.parse("2026-06-01T07:00:00Z"),
            sessionId = "session-test"
          )
        )
      )

      assertEquals(ManagedProjectStore.defaultPath(root), path)
      assertEquals(ManagedProjectStore.save(project, path), Right(()))

      val loaded = ManagedProjectStore.load(path).fold(error => fail(error), identity)

      assertEquals(loaded, project)
    finally
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)
  }

  test("migrates schema 1 managed changes with legacy metadata") {
    val root = Files.createTempDirectory("sc4-menu-managed-project")
    val path = root.resolve(ManagedProjectStore.FileName)
    try
      Files.writeString(
        path,
        """schemaVersion=1
          |projectId=project
          |change.count=1
          |change.0.id=legacy-add
          |change.0.enabled=true
          |change.0.kind=add
          |change.0.parentId=0xAAAA0001
          |change.0.entry.itemKind=Building
          |change.0.entry.groupId=0x11111111
          |change.0.entry.instanceId=0x22222222
          |exportSet.count=1
          |exportSet.0.id=default
          |exportSet.0.label=Managed changes
          |exportSet.0.outputFileName=sc4-menu-builder-patches.dat
          |exportSet.0.enabled=true
          |exportSet.0.change.count=1
          |exportSet.0.change.0.id=legacy-add
          |""".stripMargin
      )

      val loaded = ManagedProjectStore.load(path).fold(error => fail(error), identity)

      assertEquals(loaded.schemaVersion, ManagedMenuProject.SchemaVersion)
      assertEquals(loaded.changes.head.metadata, ManagedChangeMetadata.Legacy)
    finally
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)
  }

  test("round-trips generated entry alias operations") {
    val root = Files.createTempDirectory("sc4-menu-managed-project")
    val path = root.resolve(ManagedProjectStore.FileName)
    try
      val sourceEntry = menuEntry(PatchedItemKind.Flora, 0xe83e0437, 0x19620270, Some(4))
      val alias = GeneratedEntryAlias(
        TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x5a110001),
        GeneratedEntryAliasSpec(
          sourceEntry = sourceEntry,
          sourceFile = root.resolve("source.dat"),
          targetParentId = 0xAE352D86,
          itemOrder = Some(-96),
          labelHint = "Alias Willow",
          seed = Some("stable-alias"),
          sourceEntryOrdinal = Some(7)
        )
      )
      val project =
        ManagedMenuProject
          .empty("project")
          .withGeneratedEntryAlias(alias, "session-test", Instant.parse("2026-06-10T12:00:00Z"))

      assertEquals(ManagedProjectStore.save(project, path), Right(()))

      val loaded = ManagedProjectStore.load(path).fold(error => fail(error), identity)

      assertEquals(loaded.changes.map(_.operation), Vector(ManagedMenuOperation.CreateEntryAlias(alias)))
      assertEquals(loaded.exportSets.head.changeIds, loaded.changes.map(_.id))
    finally
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)
  }

  test("loads repeated move and counter-move history as one active net move") {
    val root = Files.createTempDirectory("sc4-menu-managed-project")
    val path = root.resolve(ManagedProjectStore.FileName)
    try
      Files.writeString(
        path,
        """schemaVersion=9
          |projectId=project
          |change.count=3
          |change.0.id=move-out
          |change.0.enabled=true
          |change.0.createdAt=2026-05-23T12:00:00Z
          |change.0.updatedAt=2026-05-23T12:00:00Z
          |change.0.sessionId=session-old
          |change.0.kind=move
          |change.0.sourceParentId=0xCA1B1C83
          |change.0.targetParentId=0x24C43253
          |change.0.entry.itemKind=Building
          |change.0.entry.groupId=0xD3A3E650
          |change.0.entry.instanceId=0xA66D2090
          |change.0.entry.buttonClass=0x00000008
          |change.1.id=move-back
          |change.1.enabled=true
          |change.1.createdAt=2026-05-23T12:01:00Z
          |change.1.updatedAt=2026-05-23T12:01:00Z
          |change.1.sessionId=session-old
          |change.1.kind=move
          |change.1.sourceParentId=0x24C43253
          |change.1.targetParentId=0xCA1B1C83
          |change.1.entry.itemKind=Building
          |change.1.entry.groupId=0xD3A3E650
          |change.1.entry.instanceId=0xA66D2090
          |change.1.entry.buttonClass=0x00000008
          |change.2.id=move-again
          |change.2.enabled=true
          |change.2.createdAt=2026-05-24T12:00:00Z
          |change.2.updatedAt=2026-05-24T12:00:00Z
          |change.2.sessionId=session-current
          |change.2.kind=move
          |change.2.sourceParentId=0xCA1B1C83
          |change.2.targetParentId=0x24C43253
          |change.2.entry.itemKind=Building
          |change.2.entry.groupId=0xD3A3E650
          |change.2.entry.instanceId=0xA66D2090
          |change.2.entry.buttonClass=0x00000008
          |exportSet.count=2
          |exportSet.0.id=default
          |exportSet.0.label=Managed changes
          |exportSet.0.outputFileName=sc4-menu-builder-patches.dat
          |exportSet.0.enabled=true
          |exportSet.0.change.count=3
          |exportSet.0.change.0.id=move-out
          |exportSet.0.change.1.id=move-back
          |exportSet.0.change.2.id=move-again
          |exportSet.1.id=share
          |exportSet.1.label=Share
          |exportSet.1.outputFileName=share.dat
          |exportSet.1.enabled=true
          |exportSet.1.change.count=1
          |exportSet.1.change.0.id=move-out
          |""".stripMargin
      )

      val loaded = ManagedProjectStore.load(path).fold(error => fail(error), identity)
      val entry = menuEntry(PatchedItemKind.Building, 0xD3A3E650, 0xA66D2090, Some(8))

      assertEquals(loaded.changes.map(_.id), Vector("move-again"))
      assertEquals(
        loaded.changes.map(_.operation),
        Vector(ManagedMenuOperation.MoveAssignment("0xCA1B1C83", "0x24C43253", entry))
      )
      assertEquals(loaded.exportSets.find(_.id == ManagedMenuProject.DefaultExportSetId).map(_.changeIds), Some(Vector("move-again")))
      assertEquals(loaded.exportSets.find(_.id == "share").map(_.changeIds), Some(Vector.empty))
    finally
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)
  }

  test("migrates schema 3 reorder changed entries to the affected suffix") {
    val root = Files.createTempDirectory("sc4-menu-managed-project")
    val path = root.resolve(ManagedProjectStore.FileName)
    try
      Files.writeString(
        path,
        """schemaVersion=3
          |projectId=project
          |change.count=1
          |change.0.id=legacy-reorder
          |change.0.enabled=true
          |change.0.createdAt=2026-05-18T12:00:00Z
          |change.0.updatedAt=2026-05-18T12:01:00Z
          |change.0.sessionId=session-old
          |change.0.kind=reorder
          |change.0.parentId=0xAE352D86
          |change.0.entry.count=4
          |change.0.entry.0.itemKind=Flora
          |change.0.entry.0.groupId=0xE83E0437
          |change.0.entry.0.instanceId=0x5F83000C
          |change.0.entry.0.buttonClass=0x00000004
          |change.0.entry.1.itemKind=Flora
          |change.0.entry.1.groupId=0xE83E0437
          |change.0.entry.1.instanceId=0xAF438740
          |change.0.entry.1.buttonClass=0x00000004
          |change.0.entry.2.itemKind=Flora
          |change.0.entry.2.groupId=0xE83E0437
          |change.0.entry.2.instanceId=0xAF448900
          |change.0.entry.2.buttonClass=0x00000004
          |change.0.entry.3.itemKind=Flora
          |change.0.entry.3.groupId=0xE83E0437
          |change.0.entry.3.instanceId=0x5F83000E
          |change.0.entry.3.buttonClass=0x00000004
          |change.0.changedEntry.count=1
          |change.0.changedEntry.0.itemKind=Flora
          |change.0.changedEntry.0.groupId=0xE83E0437
          |change.0.changedEntry.0.instanceId=0xAF438740
          |change.0.changedEntry.0.buttonClass=0x00000004
          |change.0.orderValue.count=4
          |change.0.orderValue.0=-96
          |change.0.orderValue.1=-95
          |change.0.orderValue.2=-94
          |change.0.orderValue.3=-93
          |exportSet.count=1
          |exportSet.0.id=default
          |exportSet.0.label=Managed changes
          |exportSet.0.outputFileName=sc4-menu-builder-patches.dat
          |exportSet.0.enabled=true
          |exportSet.0.change.count=1
          |exportSet.0.change.0.id=legacy-reorder
          |""".stripMargin
      )

      val loaded = ManagedProjectStore.load(path).fold(error => fail(error), identity)
      val first = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0x5F83000C, Some(4))
      val second = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0xAF438740, Some(4))
      val third = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0xAF448900, Some(4))
      val fourth = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0x5F83000E, Some(4))

      assertEquals(loaded.schemaVersion, ManagedMenuProject.SchemaVersion)
      loaded.changes.head.operation match
        case ManagedMenuOperation.Reorder(parentId, entries, changedEntries, orderValues, origin) =>
          assertEquals(parentId, "0xAE352D86")
          assertEquals(entries, Vector(first, second, third, fourth))
          assertEquals(changedEntries, Set(second, third, fourth))
          assertEquals(orderValues, Vector(-96, -95, -94, -93))
          assertEquals(origin, MenuReorderOrigin.Explicit)
        case other =>
          fail(s"expected reorder operation, got $other")
    finally
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)
  }

  test("keeps schema 4 reorder changes explicit because placement provenance was not persisted") {
    val root = Files.createTempDirectory("sc4-menu-managed-project")
    val path = root.resolve(ManagedProjectStore.FileName)
    try
      Files.writeString(
        path,
        """schemaVersion=4
          |projectId=project
          |change.count=2
          |change.0.id=move
          |change.0.enabled=true
          |change.0.createdAt=2026-05-18T12:00:00Z
          |change.0.updatedAt=2026-05-18T12:01:00Z
          |change.0.sessionId=session-old
          |change.0.kind=move
          |change.0.sourceParentId=0xAAAA0001
          |change.0.targetParentId=0xBBBB0002
          |change.0.entry.itemKind=Flora
          |change.0.entry.groupId=0xE83E0437
          |change.0.entry.instanceId=0xAF438740
          |change.0.entry.buttonClass=0x00000004
          |change.1.id=reorder
          |change.1.enabled=true
          |change.1.createdAt=2026-05-18T12:00:00Z
          |change.1.updatedAt=2026-05-18T12:01:00Z
          |change.1.sessionId=session-old
          |change.1.kind=reorder
          |change.1.parentId=0xBBBB0002
          |change.1.entry.count=2
          |change.1.entry.0.itemKind=Flora
          |change.1.entry.0.groupId=0xE83E0437
          |change.1.entry.0.instanceId=0xAF438740
          |change.1.entry.0.buttonClass=0x00000004
          |change.1.entry.1.itemKind=Flora
          |change.1.entry.1.groupId=0xE83E0437
          |change.1.entry.1.instanceId=0xAF448900
          |change.1.entry.1.buttonClass=0x00000004
          |change.1.changedEntry.count=2
          |change.1.changedEntry.0.itemKind=Flora
          |change.1.changedEntry.0.groupId=0xE83E0437
          |change.1.changedEntry.0.instanceId=0xAF438740
          |change.1.changedEntry.0.buttonClass=0x00000004
          |change.1.changedEntry.1.itemKind=Flora
          |change.1.changedEntry.1.groupId=0xE83E0437
          |change.1.changedEntry.1.instanceId=0xAF448900
          |change.1.changedEntry.1.buttonClass=0x00000004
          |change.1.orderValue.count=2
          |change.1.orderValue.0=-96
          |change.1.orderValue.1=-95
          |exportSet.count=1
          |exportSet.0.id=default
          |exportSet.0.label=Managed changes
          |exportSet.0.outputFileName=sc4-menu-builder-patches.dat
          |exportSet.0.enabled=true
          |exportSet.0.change.count=2
          |exportSet.0.change.0.id=move
          |exportSet.0.change.1.id=reorder
          |""".stripMargin
      )

      val loaded = ManagedProjectStore.load(path).fold(error => fail(error), identity)

      loaded.changes.collectFirst { case ManagedMenuChange("reorder", operation, _, _) => operation }.get match
        case ManagedMenuOperation.Reorder(_, _, _, _, origin) =>
          assertEquals(origin, MenuReorderOrigin.Explicit)
        case other =>
          fail(s"expected explicit reorder operation, got $other")

      val removalPreview =
        loaded.previewRemoval(ManagedChangeRemoval(ManagedChangeScope.Parent("0xBBBB0002"), Set(ManagedChangeKind.Move)))
      assertEquals(removalPreview.matchingChanges, 1)
      assertEquals(removalPreview.dependentChanges, 0)
      assertEquals(removalPreview.affectedChanges, 1)
    finally
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)
  }

  test("round-trips managed display resource edits") {
    val root = Files.createTempDirectory("sc4-menu-managed-resource-project")
    val path = root.resolve(ManagedProjectStore.FileName)
    try
      val targetTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
      val binding = DisplayResourceBinding(
        targetTgi = targetTgi,
        nameKey = Some(TgiKey(TgiKey.LTextType, 0x33333333, 0x44444444)),
        descriptionKey = None,
        iconInstanceId = Some(0x55555555)
      )
      val operation =
        ManagedMenuOperation.EditDisplayResources(
          DisplayResourceTarget(DisplayResourceOwnerKind.Entry, targetTgi, Some("Small Fire Station")),
          binding,
          Vector(
            DisplayResourceEdit.Text(DisplayTextField.Name, "Small Fire Station Deluxe"),
            DisplayResourceEdit.IconPng(Vector[Byte](1, 2, 3, 4))
          )
        )
      val project = ManagedMenuProject(
        schemaVersion = ManagedMenuProject.SchemaVersion,
        projectId = "project",
        changes = Vector(ManagedMenuChange("resource", operation)),
        exportSets = Vector(
          ManagedExportSet(
            id = "default",
            label = "Managed changes",
            outputFileName = "sc4-menu-builder-patches.dat",
            changeIds = Vector("resource")
          )
        )
      )

      assertEquals(ManagedProjectStore.save(project, path), Right(()))

      val loaded = ManagedProjectStore.load(path).fold(error => fail(error), identity)

      assertEquals(loaded.schemaVersion, ManagedMenuProject.SchemaVersion)
      assertEquals(loaded.changes.map(_.operation), Vector(operation))
    finally
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)
  }

  test("rejects unsupported managed project schema") {
    val root = Files.createTempDirectory("sc4-menu-managed-project")
    val path = root.resolve(ManagedProjectStore.FileName)
    try
      Files.writeString(path, "schemaVersion=99\nprojectId=project\nchange.count=0\nexportSet.count=0\n")

      val error = ManagedProjectStore.load(path).swap.getOrElse(fail("expected load failure"))

      assert(error.contains("Unsupported managed project schema version 99"))
    finally
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)
  }

  test("loadOrCreate returns an empty project when no managed file exists") {
    val root = Files.createTempDirectory("sc4-menu-managed-project")
    try
      val loaded = ManagedProjectStore.loadOrCreate(root)

      assertEquals(loaded.existed, false)
      assertEquals(loaded.path, ManagedProjectStore.defaultPath(root))
      assertEquals(loaded.diagnostics, Vector.empty)
      assertEquals(loaded.project.projectId, ManagedProjectStore.projectIdFor(root))
      assertEquals(loaded.project.changes, Vector.empty)
      assertEquals(loaded.project.exportSets.head.id, ManagedMenuProject.DefaultExportSetId)
    finally
      Files.deleteIfExists(root)
  }

  test("loadOrCreate reports diagnostics for corrupt managed files") {
    val root = Files.createTempDirectory("sc4-menu-managed-project")
    val path = root.resolve(ManagedProjectStore.FileName)
    try
      Files.writeString(path, "schemaVersion=2\n")

      val loaded = ManagedProjectStore.loadOrCreate(root)

      assertEquals(loaded.existed, true)
      assert(loaded.diagnostics.exists(_.contains("Missing required property projectId")))
      assertEquals(loaded.project.changes, Vector.empty)
    finally
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)
  }

  private def menuEntry(
      itemKind: PatchedItemKind,
      groupId: Int,
      instanceId: Int,
      buttonClass: Option[Int] = None
  ): MenuEntryRef =
    MenuEntryRef(itemKind, PatchTargetReference(groupId, instanceId), buttonClass)
end ManagedProjectStoreSuite
