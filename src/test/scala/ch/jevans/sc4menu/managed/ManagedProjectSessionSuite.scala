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
  ManagedProjectLoad,
  ManagedProjectSession,
  ManagedProjectStore
}
import ch.jevans.sc4menu.menu.{
  DraftAssignmentState,
  LocatedSubmenuButton,
  GeneratedEntryAlias,
  GeneratedEntryAliasSpec,
  GeneratedMenuButton,
  GeneratedMenuButtonSpec,
  MenuAssignmentIndex,
  MenuButtonRef,
  MenuEditDraft,
  MenuEditOperation,
  MenuEntryAssignment,
  MenuEntryOrderPatch,
  MenuEntryRef,
  MenuExportBaseState,
  MenuExportGeneratedTargetKey,
  MenuExportPlan,
  MenuExportTargetKey,
  MenuReorderOrigin,
  MenuTopology,
  PatchTargetReference,
  PatchedItemKind,
  SubmenuButtonDefinition
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}

import java.nio.file.{Files, Path}
import java.time.{Clock, Instant, ZoneOffset}

class ManagedProjectSessionSuite extends munit.FunSuite:
  test("does not overwrite a managed project that loaded with diagnostics") {
    val root = Files.createTempDirectory("sc4-menu-managed-session-corrupt")
    val path = ManagedProjectStore.defaultPath(root)
    try
      val corruptBytes = "schemaVersion=5\nchange.count=1\n".getBytes(java.nio.charset.StandardCharsets.UTF_8)
      Files.write(path, corruptBytes)
      val load = ManagedProjectStore.loadOrCreate(root)
      assert(load.diagnostics.nonEmpty)
      val session = ManagedProjectSession(() => root)
      session.set(load)
      val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
      val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)

      val result = session.saveDraft(draft)

      assert(result.left.exists(_.contains("was not overwritten")))
      assertEquals(Files.readAllBytes(path).toVector, corruptBytes.toVector)
      assertEquals(session.current, Some(load))
    finally
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)
  }

  test("initial draft restores managed changes only when export work is pending") {
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val managedDraft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)
    val project = ManagedMenuProject.fromDraft("project", managedDraft)
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root)
      session.set(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))

      val pendingDraft = session.initialDraft(MenuAssignmentIndex.Empty)
      assertEquals(MenuExportPlan.fromDraft(pendingDraft).changedTargets.size, 1)
      assert(session.hasPendingDraftWork(pendingDraft, None, Vector.empty))

      val alreadyExported = MenuAssignmentIndex(Vector(assignment("0xAAAA0001", entry)), Vector.empty)
      val cleanDraft = session.initialDraft(alreadyExported)
      assertEquals(MenuExportPlan.fromDraft(cleanDraft).changedTargets, Vector.empty)
      assert(!session.hasPendingDraftWork(cleanDraft, None, Vector.empty))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("initial draft restores only unsatisfied managed placement changes") {
    val sourceParent = "0x11BF1CA9"
    val targetParent = "0xD59FB866"
    val satisfiedMoveEntry = menuEntry(PatchedItemKind.Building, 0x73156766, 0xF4C6979D, Some(8))
    val pendingEntry = menuEntry(PatchedItemKind.Building, 0x73156766, 0xE0F4A011, Some(8))
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("move-satisfied", ManagedMenuOperation.MoveAssignment(sourceParent, targetParent, satisfiedMoveEntry)),
        ManagedMenuChange("add-pending", ManagedMenuOperation.AddAssignment(targetParent, pendingEntry))
      ),
      exportSets = Vector(
        ManagedExportSet(
          ManagedMenuProject.DefaultExportSetId,
          "Managed changes",
          "out.dat",
          Vector("move-satisfied", "add-pending")
        )
      )
    )
    val base = MenuAssignmentIndex(
      assignments = Vector(assignment(targetParent, satisfiedMoveEntry)),
      invalidAssignments = Vector.empty
    )
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root)
      session.set(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))

      val draft = session.initialDraft(base)
      val plan = MenuExportPlan.fromDraft(draft)

      assertEquals(draft.operations, Vector(MenuEditOperation.Add(targetParent, pendingEntry)))
      assertEquals(plan.changedTargets.map(_.key.target.exemplarTgi), Vector(pendingEntry.targetTgi))
      assertEquals(draft.hiddenAssignmentsForScope(Some(sourceParent)), Vector.empty)
      assertEquals(draft.visibleAssignmentsForParent(targetParent).map(_.entry).toSet, Set(satisfiedMoveEntry, pendingEntry))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("initial draft drops a satisfied copy plus source removal while preserving unrelated pending work") {
    val sourceParent = "0x8AAF85B1"
    val targetParent = "0xC575A7C1"
    val entry = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0xAF438720, Some(4))
    val pendingEntry = menuEntry(PatchedItemKind.Building, 0x73156766, 0xE0F4A011, Some(8))
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("copy", ManagedMenuOperation.CopyAssignment(sourceParent, targetParent, entry)),
        ManagedMenuChange("remove-source", ManagedMenuOperation.RemoveAssignment(sourceParent, entry)),
        ManagedMenuChange("add-pending", ManagedMenuOperation.AddAssignment(targetParent, pendingEntry))
      ),
      exportSets = Vector(
        ManagedExportSet(
          ManagedMenuProject.DefaultExportSetId,
          "Managed changes",
          "out.dat",
          Vector("copy", "remove-source", "add-pending")
        )
      )
    )
    val alreadyExportedAssignment = MenuEntryAssignment(
      parentId = targetParent,
      itemKind = entry.itemKind,
      buttonClass = entry.buttonClass,
      target = entry.target,
      patchTgi = TgiKey(TgiKey.CohortType, 0xB03697D1, 0x723384BA),
      patchFile = Path.of("sc4-menu-builder-patches.dat"),
      sourcePropertyId = Sc4SubmenuProperties.ItemSubmenuParentId
    )
    val alreadyExported = MenuAssignmentIndex(
      assignments = Vector(alreadyExportedAssignment),
      invalidAssignments = Vector.empty
    )
    val generatedBase = MenuExportBaseState.fromIndex(alreadyExported)
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root)
      session.set(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))

      val draft = session.initialDraft(alreadyExported, entryBaseState = Some(generatedBase))
      val previewDraft = session.previewDraft(alreadyExported, draft)
      val previewPlan = MenuExportPlan.fromDraft(previewDraft, generatedBase)

      assertEquals(draft.operations, Vector(MenuEditOperation.Add(targetParent, pendingEntry)))
      assertEquals(draft.hiddenAssignmentsForScope(Some(sourceParent)), Vector.empty)
      assertEquals(draft.visibleAssignmentsForParent(targetParent).map(_.state), Vector(DraftAssignmentState.Existing, DraftAssignmentState.Added))
      assertEquals(previewPlan.changedTargets.map(_.key.target.exemplarTgi), Vector(pendingEntry.targetTgi))
      assert(previewPlan.satisfiedTargets.exists(_.key.target.exemplarTgi == entry.targetTgi))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("pending reorder does not restore satisfied copy plus source removal for the same entry") {
    val sourceParent = "0x8AAF85B1"
    val targetParent = "0xC575A7C1"
    val entry = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0xAF438720, Some(4))
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("copy", ManagedMenuOperation.CopyAssignment(sourceParent, targetParent, entry)),
        ManagedMenuChange("remove-source", ManagedMenuOperation.RemoveAssignment(sourceParent, entry)),
        ManagedMenuChange(
          "reorder",
          ManagedMenuOperation.Reorder(targetParent, Vector(entry), Set(entry), Vector(20), MenuReorderOrigin.Explicit)
        )
      ),
      exportSets = Vector(
        ManagedExportSet(
          ManagedMenuProject.DefaultExportSetId,
          "Managed changes",
          "out.dat",
          Vector("copy", "remove-source", "reorder")
        )
      )
    )
    val alreadyExportedAssignment = MenuEntryAssignment(
      parentId = targetParent,
      itemKind = entry.itemKind,
      buttonClass = entry.buttonClass,
      target = entry.target,
      patchTgi = TgiKey(TgiKey.CohortType, 0xB03697D1, 0x723384BA),
      patchFile = Path.of("sc4-menu-builder-patches.dat"),
      sourcePropertyId = Sc4SubmenuProperties.ItemSubmenuParentId
    )
    val alreadyExported = MenuAssignmentIndex(
      assignments = Vector(alreadyExportedAssignment),
      invalidAssignments = Vector.empty,
      orderPatches = Vector(orderPatch(entry, 10))
    )
    val generatedBase = MenuExportBaseState.fromIndex(alreadyExported)
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root)
      session.set(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))

      val draft = session.initialDraft(alreadyExported, entryBaseState = Some(generatedBase))

      assertEquals(
        draft.operations,
        Vector(MenuEditOperation.Reorder(targetParent, Vector(entry), Set(entry), Vector(20), MenuReorderOrigin.Explicit))
      )
      assertEquals(draft.hiddenAssignmentsForScope(Some(sourceParent)), Vector.empty)
      assertEquals(draft.visibleAssignmentsForParent(targetParent).map(_.state), Vector(DraftAssignmentState.Existing))
      assertEquals(MenuExportPlan.fromDraft(draft, generatedBase).changedTargets.map(_.hasOrderChange), Vector(true))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("initial draft restores implicit-source removals using export base state") {
    val water = "0x00000039"
    val garbage = "0x00000040"
    val entry = menuEntry(PatchedItemKind.Building, 0xC8DBCCBA, 0xF084B5FE)
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("remove-garbage", ManagedMenuOperation.RemoveAssignment(garbage, entry))
      ),
      exportSets = Vector(
        ManagedExportSet(
          ManagedMenuProject.DefaultExportSetId,
          "Managed changes",
          "out.dat",
          Vector("remove-garbage")
        )
      )
    )
    val implicitBase =
      MenuExportBaseState.fromIndex(
        MenuAssignmentIndex(
          assignments = Vector(assignment(water, entry), assignment(garbage, entry)),
          invalidAssignments = Vector.empty
        )
      )
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root)
      session.set(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))

      val draft = session.initialDraft(MenuAssignmentIndex.Empty, entryBaseState = Some(implicitBase))
      val plan = MenuExportPlan.fromDraft(draft, implicitBase)

      assertEquals(draft.operations, Vector(MenuEditOperation.Remove(garbage, entry)))
      assertEquals(plan.changedTargets.map(_.removedParents), Vector(Vector(garbage)))
      assert(session.hasPendingDraftWork(draft, None, Vector.empty, Some(implicitBase)))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("initial draft treats generated Building Submenus output as satisfying implicit removals") {
    val water = "0x00000039"
    val garbage = "0x00000040"
    val entry = menuEntry(PatchedItemKind.Building, 0xC8DBCCBA, 0xF084B5FE)
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("remove-garbage", ManagedMenuOperation.RemoveAssignment(garbage, entry))
      ),
      exportSets = Vector(
        ManagedExportSet(
          ManagedMenuProject.DefaultExportSetId,
          "Managed changes",
          "out.dat",
          Vector("remove-garbage")
        )
      )
    )
    val generatedOutput = MenuAssignmentIndex(
      assignments = Vector(assignment(water, entry)),
      invalidAssignments = Vector.empty
    )
    val generatedBase = MenuExportBaseState.fromIndex(generatedOutput)
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root)
      session.set(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))

      val draft = session.initialDraft(generatedOutput, entryBaseState = Some(generatedBase))

      assertEquals(draft.operations, Vector.empty)
      assert(!session.hasPendingDraftWork(draft, None, Vector.empty, Some(generatedBase)))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("preview draft keeps satisfied copy assignments as managed output intent") {
    val sourceParent = "0xBE6A211B"
    val targetParent = "0x2822E1FA"
    val entry = menuEntry(PatchedItemKind.Building, 0x163F321B, 0xB8FA2BAB, Some(8))
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("copy-satisfied", ManagedMenuOperation.CopyAssignment(sourceParent, targetParent, entry))
      ),
      exportSets = Vector(
        ManagedExportSet(
          ManagedMenuProject.DefaultExportSetId,
          "Managed changes",
          "out.dat",
          Vector("copy-satisfied")
        )
      )
    )
    val base = MenuAssignmentIndex(
      assignments = Vector(
        assignment(sourceParent, entry),
        assignment(targetParent, entry)
      ),
      invalidAssignments = Vector.empty
    )
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root)
      session.set(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))

      val initialDraft = session.initialDraft(base)
      val previewDraft = session.previewDraft(base, initialDraft, replaceCurrentSession = false)
      val plan = MenuExportPlan.fromDraft(previewDraft)
      val expectedKey =
        MenuExportGeneratedTargetKey.Relationship(
          MenuExportTargetKey.forEntry(entry.copy(buttonClass = None), Sc4SubmenuProperties.BuildingSubmenus)
        )

      assertEquals(initialDraft.operations, Vector.empty)
      assertEquals(plan.changedTargets, Vector.empty)
      assertEquals(plan.targets.map(_.relationshipTouched), Vector(true))
      assert(MenuExportGeneratedTargetKey.forManagedOutputPlan(plan, None).contains(expectedKey))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("initial draft restores pending managed button moves based on topology") {
    val sourceParent = "0x9DFA56BB"
    val targetParent = "0xCA188B41"
    val button = MenuButtonRef(TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0xAE352D86))
    val managedDraft = MenuEditDraft(MenuAssignmentIndex.Empty).moveButton(sourceParent, targetParent, button)
    val project = ManagedMenuProject.fromDraft("project", managedDraft)
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root)
      session.set(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))

      val pendingDraft = session.initialDraft(MenuAssignmentIndex.Empty, Some(menuTopology(menuButton(button, sourceParent))))
      val satisfiedDraft = session.initialDraft(MenuAssignmentIndex.Empty, Some(menuTopology(menuButton(button, targetParent))))

      assertEquals(pendingDraft.operations, managedDraft.operations)
      assert(!satisfiedDraft.isDirty)
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("initial draft preserves managed button moves when topology is unavailable") {
    val sourceParent = "0x9DFA56BB"
    val targetParent = "0xCA188B41"
    val button = MenuButtonRef(TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0xAE352D86))
    val managedDraft = MenuEditDraft(MenuAssignmentIndex.Empty).moveButton(sourceParent, targetParent, button)
    val project = ManagedMenuProject.fromDraft("project", managedDraft)
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root)
      session.set(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))

      val draft = session.initialDraft(MenuAssignmentIndex.Empty)

      assertEquals(draft.operations, managedDraft.operations)
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("initial draft restores pending generated button moves absent from scanned topology") {
    val sourceParent = "0x9DFA56BB"
    val targetParent = "0xCA188B41"
    val generated =
      GeneratedMenuButton(
        0x10000010,
        GeneratedMenuButtonSpec(
          "MattB Passenger Rail",
          "Click to open submenu.",
          java.lang.Integer.parseUnsignedInt(sourceParent.drop(2), 16),
          -61184,
          Vector.empty
        )
      )
    val button = MenuButtonRef(generated.entryTgi)
    val managedDraft = MenuEditDraft(MenuAssignmentIndex.Empty).moveButton(sourceParent, targetParent, button)
    val project =
      ManagedMenuProject
        .fromDraft("project", managedDraft)
        .withGeneratedButton(generated, "session-current", Instant.parse("2026-06-16T10:00:00Z"))
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root)
      session.set(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))

      val draft =
        session.initialDraft(
          MenuAssignmentIndex.Empty,
          Some(menuTopology(Vector.empty)),
          extraButtons = Vector(LocatedSubmenuButton(generated.definition, Path.of("zz_sc4-menu-builder/sc4-menu-builder-patches.dat")))
        )

      assertEquals(draft.operations, managedDraft.operations)
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("initial draft preserves managed button reorders when topology is unavailable") {
    val parentId = "0x9DFA56BB"
    val firstButton = MenuButtonRef(TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0xAE352D86))
    val secondButton = MenuButtonRef(TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0xCE21DBEB))
    val managedDraft =
      MenuEditDraft(MenuAssignmentIndex.Empty).reorderButtons(parentId, Vector(secondButton, firstButton), Set(firstButton), Vector(0, 1))
    val project = ManagedMenuProject.fromDraft("project", managedDraft)
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root)
      session.set(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))

      val draft = session.initialDraft(MenuAssignmentIndex.Empty)

      assertEquals(draft.operations, managedDraft.operations)
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("preview draft includes satisfied managed changes without making the edit draft dirty") {
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val managedDraft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)
    val project = ManagedMenuProject.fromDraft("project", managedDraft)
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val alreadyExported = MenuAssignmentIndex(Vector(assignment("0xAAAA0001", entry)), Vector.empty)
      val session = ManagedProjectSession(() => root)
      session.set(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))

      val editDraft = session.initialDraft(alreadyExported)
      val previewDraft = session.previewDraft(alreadyExported, editDraft)
      val previewPlan = MenuExportPlan.fromDraft(previewDraft)

      assert(!editDraft.isDirty)
      assertEquals(previewPlan.changedTargets, Vector.empty)
      assertEquals(previewPlan.satisfiedTargets.size, 1)
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("preview draft preserves satisfied current-session changes after a clean reload") {
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val timestamp = Instant.parse("2026-05-19T11:00:00Z")
    val managedDraft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)
    val project =
      ManagedMenuProject.fromDraft("project", managedDraft, sessionId = "session-current", timestamp = timestamp)
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val alreadyExported = MenuAssignmentIndex(Vector(assignment("0xAAAA0001", entry)), Vector.empty)
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      session.set(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))

      val editDraft = session.initialDraft(alreadyExported)
      val previewDraft = session.previewDraft(alreadyExported, editDraft, replaceCurrentSession = false)
      val replacementPreview = session.previewDraft(alreadyExported, editDraft, replaceCurrentSession = true)

      assert(!editDraft.isDirty)
      assertEquals(MenuExportPlan.fromDraft(previewDraft).satisfiedTargets.size, 1)
      assertEquals(MenuExportPlan.fromDraft(replacementPreview).targets, Vector.empty)
      assertEquals(session.previewChangeCount(editDraft, replaceCurrentSession = false), 1)
      assertEquals(session.previewChangeCount(editDraft, replaceCurrentSession = true), 0)
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("preview change count includes live replacement draft before autosave reload") {
    val sourceParent = "0x9DFA56BB"
    val targetParent = "0xCA188B41"
    val button = MenuButtonRef(TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0xAE352D86))
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root)
      session.set(ManagedProjectLoad(ManagedMenuProject.empty("project"), ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))
      val liveDraft = MenuEditDraft(MenuAssignmentIndex.Empty).moveButton(sourceParent, targetParent, button)

      assertEquals(session.previewChangeCount(liveDraft, replaceCurrentSession = true), 1)
      assertEquals(session.previewChangeCount(liveDraft, replaceCurrentSession = false), 1)
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("preview project exposes a first live draft before any managed file exists") {
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root, sessionId = "session-live-preview")
      val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
      val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)

      val previewProject = session.previewProject(draft, replaceCurrentSession = true)

      assertEquals(previewProject.changes.count(_.enabled), 1)
      assertEquals(session.previewChangeCount(draft, replaceCurrentSession = true), 1)
      assertEquals(MenuExportPlan.fromDraft(previewProject.toDraft(MenuAssignmentIndex.Empty)).changedTargets.size, 1)
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("preview draft treats move plus copy back as satisfied by generated multi-parent output") {
    val sourceParent = "0x11BF1CA9"
    val targetParent = "0x9007891E"
    val building = menuEntry(PatchedItemKind.Building, 0xFB90FD6C, 0x1F561248)
    val buildingWithButtonClass = building.copy(buttonClass = Some(8))
    val orderedEntries = Vector(
      menuEntry(PatchedItemKind.Building, 0x2F601CF9, 0x31D78BF7, Some(8)),
      menuEntry(PatchedItemKind.Building, 0x2F601CF9, 0x5375EEC4, Some(8)),
      menuEntry(PatchedItemKind.Building, 0xD692584C, 0x59C4BA5C, Some(8)),
      menuEntry(PatchedItemKind.Building, 0xFB90FD6C, 0x1F55DD0A),
      building,
      menuEntry(PatchedItemKind.Building, 0x7B647F18, 0x90E43813, Some(8))
    )
    val project = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("move", ManagedMenuOperation.MoveAssignment(sourceParent, targetParent, building)),
        ManagedMenuChange(
          "order",
          ManagedMenuOperation.Reorder(
            targetParent,
            orderedEntries,
            Set(building),
            Vector(1, 1, 2, 3, 4, 5),
            MenuReorderOrigin.Explicit
          )
        ),
        ManagedMenuChange("copy", ManagedMenuOperation.CopyAssignment(targetParent, sourceParent, buildingWithButtonClass))
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "out.dat", Vector("move", "order", "copy")))
    )
    val alreadyExported = MenuAssignmentIndex(
      assignments = Vector(
        assignment(targetParent, buildingWithButtonClass),
        assignment(sourceParent, buildingWithButtonClass)
      ),
      invalidAssignments = Vector.empty,
      orderPatches = Vector(orderPatch(buildingWithButtonClass, 4))
    )
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root)
      session.set(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))

      val previewPlan = MenuExportPlan.fromDraft(session.previewDraft(alreadyExported, session.initialDraft(alreadyExported)))

      assertEquals(previewPlan.changedTargets, Vector.empty)
      assertEquals(previewPlan.satisfiedTargets.size, 1)
      assertEquals(previewPlan.satisfiedTargets.head.baseParents, Vector(targetParent, sourceParent))
      assertEquals(previewPlan.satisfiedTargets.head.desiredParents, Vector(targetParent, sourceParent))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("save after export merges current draft into existing managed state") {
    val existingEntry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val newEntry = menuEntry(PatchedItemKind.Network, 0x33333333, 0x44444444, Some(2))
    val existing = ManagedMenuProject.fromDraft(
      "project",
      MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", existingEntry)
    )
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    val timestamp = Instant.parse("2026-05-15T12:00:00Z")
    try
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      session.set(ManagedProjectLoad(existing, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))

      val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xBBBB0002", newEntry)
      val saved = session.saveAfterExport(root.resolve("custom-output.dat"), draft).fold(error => fail(error), identity)

      assertEquals(saved.project.changes.size, 2)
      assert(saved.project.changes.exists(_.operation == existing.changes.head.operation))
      assertEquals(
        saved.project.changes.find(_.operation == ManagedMenuOperation.AddAssignment("0xBBBB0002", newEntry)).map(_.metadata),
        Some(ManagedChangeMetadata(timestamp, timestamp, "session-current"))
      )
      assertEquals(saved.project.exportSets.head.outputFileName, "custom-output.dat")
      assert(Files.exists(saved.path))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("save after export can preserve current-session state when writing from a clean managed preview") {
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val timestamp = Instant.parse("2026-05-19T11:00:00Z")
    val managedDraft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)
    val existing =
      ManagedMenuProject.fromDraft("project", managedDraft, sessionId = "session-current", timestamp = timestamp)
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val alreadyExported = MenuAssignmentIndex(Vector(assignment("0xAAAA0001", entry)), Vector.empty)
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      session.set(ManagedProjectLoad(existing, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))
      val cleanDraft = session.initialDraft(alreadyExported)

      val saved = session
        .saveAfterExport(root.resolve("custom-output.dat"), cleanDraft, replaceCurrentSession = false)
        .fold(error => fail(error), identity)

      assertEquals(saved.project.changes.map(_.operation), existing.changes.map(_.operation))
      assertEquals(saved.project.changes.head.metadata.sessionId, "session-current")
      assertEquals(saved.project.exportSets.head.outputFileName, "custom-output.dat")
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("autosave after a successful export preserves written current-session assignments") {
    val firstEntry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val secondEntry = menuEntry(PatchedItemKind.Building, 0x33333333, 0x44444444)
    val newEntry = menuEntry(PatchedItemKind.Building, 0x55555555, 0x66666666)
    val timestamp = Instant.parse("2026-06-14T16:07:23Z")
    val firstParent = "0xAAAA0001"
    val secondParent = "0xBBBB0002"
    val newParent = "0xCCCC0003"
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      val firstDraft =
        MenuEditDraft(MenuAssignmentIndex.Empty)
          .add(firstParent, firstEntry)
          .add(secondParent, secondEntry)

      val firstSaved = session
        .saveAfterExport(root.resolve("custom-output.dat"), firstDraft, replaceCurrentSession = true)
        .fold(error => fail(error), identity)
      val alreadyExported =
        MenuAssignmentIndex(
          Vector(
            assignment(firstParent, firstEntry),
            assignment(secondParent, secondEntry)
          ),
          Vector.empty
        )
      val cleanDraft = session.initialDraft(alreadyExported)
      val laterDraft = cleanDraft.add(newParent, newEntry)
      val laterSaved = session.saveDraft(laterDraft).fold(error => fail(error), identity)

      assertEquals(
        firstSaved.project.changes.map(_.operation),
        Vector(
          ManagedMenuOperation.AddAssignment(firstParent, firstEntry),
          ManagedMenuOperation.AddAssignment(secondParent, secondEntry)
        )
      )
      assert(!cleanDraft.isDirty)
      assertEquals(
        laterSaved.project.changes.map(_.operation),
        Vector(
          ManagedMenuOperation.AddAssignment(firstParent, firstEntry),
          ManagedMenuOperation.AddAssignment(secondParent, secondEntry),
          ManagedMenuOperation.AddAssignment(newParent, newEntry)
        )
      )
      assertEquals(laterSaved.project.changes.take(2).map(_.metadata.sessionId), Vector("session-current", "session-current"))
      assert(laterSaved.project.changes.last.metadata.sessionId != "session-current")
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("managed change removal preserves satisfied current-session siblings after a clean reload") {
    val removedEntry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val retainedEntry = menuEntry(PatchedItemKind.Building, 0x33333333, 0x44444444)
    val timestamp = Instant.parse("2026-05-19T11:30:00Z")
    val managedDraft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .add("0xAAAA0001", removedEntry)
      .add("0xBBBB0002", retainedEntry)
    val existing =
      ManagedMenuProject.fromDraft("project", managedDraft, sessionId = "session-current", timestamp = timestamp)
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val alreadyExported = MenuAssignmentIndex(
        Vector(
          assignment("0xAAAA0001", removedEntry),
          assignment("0xBBBB0002", retainedEntry)
        ),
        Vector.empty
      )
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      session.set(ManagedProjectLoad(existing, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))
      val cleanDraft = session.initialDraft(alreadyExported)
      val removal = ManagedChangeRemoval(ManagedChangeScope.Entry(removedEntry), Set(ManagedChangeKind.Add))

      val preview = session.previewRemoveChanges(removal, cleanDraft, replaceCurrentSession = false)
      val result = session.removeChanges(removal, cleanDraft, replaceCurrentSession = false).fold(error => fail(error), identity)

      assert(!cleanDraft.isDirty)
      assertEquals(preview.affectedChanges, 1)
      assertEquals(result.removedChanges.map(_.operation), Vector(ManagedMenuOperation.AddAssignment("0xAAAA0001", removedEntry)))
      assertEquals(result.project.changes.map(_.operation), Vector(ManagedMenuOperation.AddAssignment("0xBBBB0002", retainedEntry)))
      assertEquals(result.project.changes.head.metadata.sessionId, "session-current")
      assertEquals(result.previousProject.map(_.changes.map(_.operation)), Some(existing.changes.map(_.operation)))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("autosave draft replaces only current-session managed changes and preserves output file name") {
    val previousEntry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val removedCurrentEntry = menuEntry(PatchedItemKind.Network, 0x33333333, 0x44444444, Some(2))
    val newCurrentEntry = menuEntry(PatchedItemKind.Flora, 0x55555555, 0x66666666, Some(3))
    val previousMetadata =
      ManagedChangeMetadata(Instant.parse("2026-05-14T08:00:00Z"), Instant.parse("2026-05-14T08:00:00Z"), "session-old")
    val removedCurrentMetadata =
      ManagedChangeMetadata(Instant.parse("2026-05-15T10:00:00Z"), Instant.parse("2026-05-15T10:00:00Z"), "session-current")
    val timestamp = Instant.parse("2026-05-15T12:00:00Z")
    val existing = ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange(
          "previous",
          ManagedMenuOperation.AddAssignment("0xAAAA0001", previousEntry),
          metadata = previousMetadata
        ),
        ManagedMenuChange(
          "removed-current",
          ManagedMenuOperation.AddAssignment("0xBBBB0002", removedCurrentEntry),
          metadata = removedCurrentMetadata
        )
      ),
      exportSets = Vector(
        ManagedExportSet(
          ManagedMenuProject.DefaultExportSetId,
          "Managed changes",
          "custom-output.dat",
          Vector("previous", "removed-current")
        )
      )
    )
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      session.set(ManagedProjectLoad(existing, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))

      val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xCCCC0003", newCurrentEntry)
      val saved = session.saveDraft(draft).fold(error => fail(error), identity)

      assertEquals(
        saved.project.changes.map(_.operation),
        Vector(
          ManagedMenuOperation.AddAssignment("0xAAAA0001", previousEntry),
          ManagedMenuOperation.AddAssignment("0xCCCC0003", newCurrentEntry)
        )
      )
      assertEquals(saved.project.changes.head.metadata, previousMetadata)
      assertEquals(
        saved.project.changes.last.metadata,
        ManagedChangeMetadata(timestamp, timestamp, "session-current")
      )
      assertEquals(saved.project.exportSets.head.outputFileName, "custom-output.dat")
      assert(Files.exists(saved.path))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("autosave draft can mark moved target locations as reviewed") {
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val targetParent = "0xBBBB0002"
    val timestamp = Instant.parse("2026-06-01T08:00:00Z")
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add(targetParent, entry)

      val saved = session.saveDraft(draft, Vector(targetParent -> entry)).fold(error => fail(error), identity)

      assertEquals(
        saved.project.locationReviews,
        Vector(ManagedEntryLocationReview(targetParent, entry, timestamp, "session-current"))
      )
      assert(Files.exists(saved.path))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("location review saves expose previous project snapshots for undo") {
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val parent = "0xBBBB0002"
    val timestamp = Instant.parse("2026-06-01T08:15:00Z")
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))

      val saved = session.saveLocationReviewsWithHistory(Vector(parent -> entry)).fold(error => fail(error), identity)

      assertEquals(saved.previousProject.map(_.locationReviews), Some(Vector.empty))
      assertEquals(
        saved.load.project.locationReviews,
        Vector(ManagedEntryLocationReview(parent, entry, timestamp, "session-current"))
      )

      val removed = session.removeLocationReviewsWithHistory(Vector(parent -> entry)).fold(error => fail(error), identity)

      assertEquals(removed.previousProject.map(_.locationReviews), Some(saved.load.project.locationReviews))
      assertEquals(removed.load.project.locationReviews, Vector.empty)
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("location review no-op removals do not expose undo snapshots") {
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root)

      val removed = session.removeLocationReviewsWithHistory(Vector("0xBBBB0002" -> entry)).fold(error => fail(error), identity)

      assertEquals(removed.previousProject, None)
      assertEquals(removed.load.project.locationReviews, Vector.empty)
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("save after export preserves auto-reviewed target locations") {
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val targetParent = "0xBBBB0002"
    val timestamp = Instant.parse("2026-06-01T08:30:00Z")
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add(targetParent, entry)

      val saved = session
        .saveAfterExport(root.resolve("custom-output.dat"), draft, reviewedLocations = Vector(targetParent -> entry))
        .fold(error => fail(error), identity)

      assertEquals(
        saved.project.locationReviews,
        Vector(ManagedEntryLocationReview(targetParent, entry, timestamp, "session-current"))
      )
      assertEquals(saved.project.exportSets.head.outputFileName, "custom-output.dat")
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("display resource edit save preserves current draft changes") {
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val target = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222))
    val binding = DisplayResourceBinding(target.targetTgi)
    val timestamp = Instant.parse("2026-05-20T06:00:00Z")
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)

      val saved = session
        .saveDisplayResourceEdit(
          target,
          binding,
          Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Edited Name")),
          currentDraft = Some(draft),
          replaceCurrentSession = true
        )
        .fold(error => fail(error), identity)

      assertEquals(
        saved.project.changes.map(_.operation),
        Vector(
          ManagedMenuOperation.AddAssignment("0xAAAA0001", entry),
          ManagedMenuOperation.EditDisplayResources(
            target,
            binding,
            Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Edited Name"))
          )
        )
      )
      assertEquals(saved.project.changes.map(_.metadata.sessionId).distinct, Vector("session-current"))
      assert(Files.exists(saved.path))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("explicit project save updates current session and preserves project shape") {
    val entry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val session = ManagedProjectSession(() => root)
      val project = ManagedMenuProject.fromDraft(
        "project",
        MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)
      )

      val saved = session.saveProject(project).fold(error => fail(error), identity)

      assertEquals(saved.project, project)
      assertEquals(session.current.map(_.project), Some(project))
      assert(Files.exists(ManagedProjectStore.defaultPath(root)))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("managed change removal saves the project and keeps current draft changes before filtering") {
    val previousEntry = menuEntry(PatchedItemKind.Building, 0x11111111, 0x22222222)
    val currentEntry = menuEntry(PatchedItemKind.Network, 0x33333333, 0x44444444, Some(2))
    val previous = ManagedMenuProject.fromDraft(
      "project",
      MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", previousEntry),
      sessionId = "session-old",
      timestamp = Instant.parse("2026-05-14T08:00:00Z")
    )
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    val timestamp = Instant.parse("2026-05-18T12:00:00Z")
    try
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      session.set(ManagedProjectLoad(previous, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))
      val currentDraft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xBBBB0002", currentEntry)

      val result = session
        .removeChanges(
          ManagedChangeRemoval(ManagedChangeScope.Entry(previousEntry), Set(ManagedChangeKind.Add)),
          currentDraft
        )
        .fold(error => fail(error), identity)

      assertEquals(result.removedChanges.map(_.operation), previous.changes.map(_.operation))
      assertEquals(
        result.project.changes.map(_.operation),
        Vector(ManagedMenuOperation.AddAssignment("0xBBBB0002", currentEntry))
      )
      assertEquals(
        result.project.draftOverlay.map(_.changes.map(_.operation)),
        Some(Vector(ManagedMenuOperation.AddAssignment("0xBBBB0002", currentEntry)))
      )
      assertEquals(result.project.changes.head.metadata, ManagedChangeMetadata(timestamp, timestamp, "session-current"))
      assertEquals(session.current.map(_.project), Some(result.project))
      assert(Files.exists(ManagedProjectStore.defaultPath(root)))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("managed move removal clears the current draft move from the session") {
    val entry = menuEntry(PatchedItemKind.Building, 0xD3A3E650, 0xA66D2090, Some(8))
    val sourceParent = "0xCA1B1C83"
    val targetParent = "0x24C43253"
    val timestamp = Instant.parse("2026-05-25T07:30:00Z")
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val base = MenuAssignmentIndex(Vector(assignment(sourceParent, entry)), Vector.empty)
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      val stagedDraft = MenuEditDraft(base).move(sourceParent, targetParent, entry)
      assertEquals(MenuExportPlan.fromDraft(stagedDraft).changedTargets.size, 1)

      val removal = ManagedChangeRemoval(ManagedChangeScope.Entry(entry), Set(ManagedChangeKind.Move))
      val preview = session.previewRemoveChanges(removal, stagedDraft, replaceCurrentSession = true)
      val result = session.removeChanges(removal, stagedDraft, replaceCurrentSession = true).fold(error => fail(error), identity)
      val nextDraft = session.initialDraft(base)

      assertEquals(preview.matchingChanges, 1)
      assertEquals(result.removedChanges.map(_.operation), Vector(ManagedMenuOperation.MoveAssignment(sourceParent, targetParent, entry)))
      assertEquals(result.project.changes, Vector.empty)
      assertEquals(MenuExportPlan.fromDraft(nextDraft).changedTargets, Vector.empty)
      assertEquals(session.current.map(_.project.changes), Some(Vector.empty))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("managed move removal drops current staged move while preserving older managed changes") {
    val previousEntry = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0xAF438740, Some(4))
    val stagedEntry = menuEntry(PatchedItemKind.Building, 0xD3A3E650, 0xA66D2090, Some(8))
    val sourceParent = "0xCA1B1C83"
    val targetParent = "0x24C43253"
    val previous =
      ManagedMenuProject.fromDraft(
        "project",
        MenuEditDraft(MenuAssignmentIndex.Empty).move("0x9DFA56BB", "0xAE352D86", previousEntry),
        sessionId = "session-old",
        timestamp = Instant.parse("2026-05-18T12:00:00Z")
      )
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    val timestamp = Instant.parse("2026-05-25T07:30:00Z")
    try
      val base = MenuAssignmentIndex(Vector(assignment(sourceParent, stagedEntry)), Vector.empty)
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      session.set(ManagedProjectLoad(previous, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))
      val stagedDraft = MenuEditDraft(base)
        .move("0x9DFA56BB", "0xAE352D86", previousEntry)
        .move(sourceParent, targetParent, stagedEntry)

      val removal = ManagedChangeRemoval(ManagedChangeScope.Entry(stagedEntry), Set(ManagedChangeKind.Move))
      val result = session.removeChanges(removal, stagedDraft, replaceCurrentSession = true).fold(error => fail(error), identity)
      val nextDraft = session.initialDraft(base)

      assertEquals(result.removedChanges.map(_.operation), Vector(ManagedMenuOperation.MoveAssignment(sourceParent, targetParent, stagedEntry)))
      assertEquals(result.project.changes.map(_.operation), previous.changes.map(_.operation))
      assertEquals(
        result.previousProject.map(_.changes.map(_.operation)),
        Some(previous.changes.map(_.operation) :+ ManagedMenuOperation.MoveAssignment(sourceParent, targetParent, stagedEntry))
      )
      assertEquals(MenuExportPlan.fromDraft(nextDraft).changedTargets.map(_.key.target.groupId).toSet, Set(0xE83E0437))
      assert(!MenuExportPlan.fromDraft(nextDraft).changedTargets.exists(_.key.target.groupId == 0xD3A3E650))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("removing an autosaved counter-move restores the older managed move") {
    val entry = menuEntry(PatchedItemKind.Building, 0xB263C71D, 0x70D8423D, Some(8))
    val originalParent = "0xCA1B1C83"
    val managedParent = "0x24C43253"
    val previous =
      ManagedMenuProject.fromDraft(
        "project",
        MenuEditDraft(MenuAssignmentIndex(Vector(assignment(originalParent, entry)), Vector.empty))
          .move(originalParent, managedParent, entry),
        sessionId = "session-old",
        timestamp = Instant.parse("2026-07-04T13:47:47Z")
      )
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    val timestamp = Instant.parse("2026-07-13T06:04:36Z")
    try
      // The generated output already satisfies the older move, so the scanned base contains only its target.
      val satisfiedBase = MenuAssignmentIndex(Vector(assignment(managedParent, entry)), Vector.empty)
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      session.set(ManagedProjectLoad(previous, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))
      val counterMove = MenuEditDraft(satisfiedBase).move(managedParent, originalParent, entry)

      val autosaved = session.saveDraft(counterMove).fold(error => fail(error), identity)
      assertEquals(autosaved.project.changes, Vector.empty)
      assert(autosaved.project.draftOverlay.nonEmpty)

      val reloadedProject = ManagedProjectStore.load(autosaved.path).fold(error => fail(error), identity)
      assertEquals(reloadedProject, autosaved.project)
      val reloadedSession = ManagedProjectSession(() => root, sessionId = "session-after-restart", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      reloadedSession.set(ManagedProjectLoad(reloadedProject, autosaved.path, existed = true, Vector.empty))

      val removal = ManagedChangeRemoval(ManagedChangeScope.Entry(entry), Set(ManagedChangeKind.Move))
      val cleanDraftAfterRestart = MenuEditDraft(satisfiedBase)
      val reversiblePreview = reloadedSession.previewDraft(satisfiedBase, cleanDraftAfterRestart, replaceCurrentSession = false)
      val reversiblePlan = MenuExportPlan.fromDraft(reversiblePreview)
      assertEquals(reversiblePlan.changedTargets.size, 1)
      assertEquals(reversiblePlan.changedTargets.head.baseParents, Vector(managedParent))
      assertEquals(reversiblePlan.changedTargets.head.desiredParents, Vector(originalParent))
      val preview = reloadedSession.previewRemoveChanges(removal, cleanDraftAfterRestart, replaceCurrentSession = false)
      val result = reloadedSession.removeChanges(removal, cleanDraftAfterRestart, replaceCurrentSession = false).fold(error => fail(error), identity)

      assertEquals(preview.matchingChanges, 1)
      assertEquals(result.removedChanges.map(_.operation), Vector(ManagedMenuOperation.MoveAssignment(managedParent, originalParent, entry)))
      assertEquals(result.project.changes.map(_.operation), previous.changes.map(_.operation))
      assertEquals(result.project.draftOverlay, None)
      assertEquals(reloadedSession.current.map(_.project.changes.map(_.operation)), Some(previous.changes.map(_.operation)))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("removing an autosaved chained move restores the preceding managed destination") {
    val entry = menuEntry(PatchedItemKind.Building, 0xB263C71D, 0x70D8423D, Some(8))
    val originalParent = "0xCA1B1C83"
    val managedParent = "0x24C43253"
    val nextParent = "0x0A554AE8"
    val previous =
      ManagedMenuProject.fromDraft(
        "project",
        MenuEditDraft(MenuAssignmentIndex(Vector(assignment(originalParent, entry)), Vector.empty))
          .move(originalParent, managedParent, entry),
        sessionId = "session-old",
        timestamp = Instant.parse("2026-07-04T13:47:47Z")
      )
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    val timestamp = Instant.parse("2026-07-13T06:04:36Z")
    try
      val satisfiedBase = MenuAssignmentIndex(Vector(assignment(managedParent, entry)), Vector.empty)
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      session.set(ManagedProjectLoad(previous, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))
      val chainedMove = MenuEditDraft(satisfiedBase).move(managedParent, nextParent, entry)

      val autosaved = session.saveDraft(chainedMove).fold(error => fail(error), identity)
      assertEquals(
        autosaved.project.changes.map(_.operation),
        Vector(ManagedMenuOperation.MoveAssignment(originalParent, nextParent, entry))
      )
      assert(autosaved.project.draftOverlay.nonEmpty)

      val removal = ManagedChangeRemoval(ManagedChangeScope.Entry(entry), Set(ManagedChangeKind.Move))
      val result = session.removeChanges(removal, chainedMove, replaceCurrentSession = true).fold(error => fail(error), identity)

      assertEquals(result.removedChanges.map(_.operation), Vector(ManagedMenuOperation.MoveAssignment(managedParent, nextParent, entry)))
      assertEquals(result.project.changes.map(_.operation), previous.changes.map(_.operation))
      assertEquals(result.project.draftOverlay, None)
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("removing an autosaved unassignment restores older managed add copy and move intent") {
    val entry = menuEntry(PatchedItemKind.Building, 0xB263C71D, 0x70D8423D, Some(8))
    val originalParent = "0xCA1B1C83"
    val managedParent = "0x24C43253"
    val timestamp = Instant.parse("2026-07-13T06:04:36Z")
    val cases = Vector(
      "add" -> ManagedMenuProject.fromDraft(
        "project-add",
        MenuEditDraft(MenuAssignmentIndex.Empty).add(managedParent, entry),
        sessionId = "session-old",
        timestamp = Instant.parse("2026-07-04T13:47:47Z")
      ),
      "copy" -> ManagedMenuProject.fromDraft(
        "project-copy",
        MenuEditDraft(MenuAssignmentIndex(Vector(assignment(originalParent, entry)), Vector.empty))
          .copyPreservingSource(originalParent, managedParent, entry),
        sessionId = "session-old",
        timestamp = Instant.parse("2026-07-04T13:47:47Z")
      ),
      "move" -> ManagedMenuProject.fromDraft(
        "project-move",
        MenuEditDraft(MenuAssignmentIndex(Vector(assignment(originalParent, entry)), Vector.empty))
          .move(originalParent, managedParent, entry),
        sessionId = "session-old",
        timestamp = Instant.parse("2026-07-04T13:47:47Z")
      )
    )

    cases.foreach { case (label, previous) =>
      val root = Files.createTempDirectory(s"sc4-menu-managed-session-$label")
      try
        val satisfiedAssignments =
          if label == "copy" then Vector(assignment(originalParent, entry), assignment(managedParent, entry))
          else Vector(assignment(managedParent, entry))
        val satisfiedBase = MenuAssignmentIndex(satisfiedAssignments, Vector.empty)
        val session = ManagedProjectSession(() => root, sessionId = s"session-current-$label", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
        session.set(ManagedProjectLoad(previous, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))
        val unassignment = MenuEditDraft(satisfiedBase).remove(managedParent, entry)

        val autosaved = session.saveDraft(unassignment).fold(error => fail(error), identity)
        assertEquals(autosaved.project.changes, Vector.empty, clue(label))
        assert(autosaved.project.draftOverlay.nonEmpty, clue(label))

        val removal = ManagedChangeRemoval(ManagedChangeScope.Entry(entry), Set(ManagedChangeKind.Remove))
        val result = session.removeChanges(removal, unassignment, replaceCurrentSession = true).fold(error => fail(error), identity)

        assertEquals(result.removedChanges.map(_.operation), Vector(ManagedMenuOperation.RemoveAssignment(managedParent, entry)), clue(label))
        assertEquals(result.project.changes.map(_.operation), previous.changes.map(_.operation), clue(label))
        assertEquals(result.project.draftOverlay, None, clue(label))
      finally
        Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
        Files.deleteIfExists(root)
    }
  }

  test("successful export commits and clears a counter-move overlay") {
    val entry = menuEntry(PatchedItemKind.Building, 0xB263C71D, 0x70D8423D, Some(8))
    val originalParent = "0xCA1B1C83"
    val managedParent = "0x24C43253"
    val timestamp = Instant.parse("2026-07-13T06:04:36Z")
    val previous = ManagedMenuProject.fromDraft(
      "project",
      MenuEditDraft(MenuAssignmentIndex(Vector(assignment(originalParent, entry)), Vector.empty))
        .move(originalParent, managedParent, entry),
      sessionId = "session-old",
      timestamp = Instant.parse("2026-07-04T13:47:47Z")
    )
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val satisfiedBase = MenuAssignmentIndex(Vector(assignment(managedParent, entry)), Vector.empty)
      val counterMove = MenuEditDraft(satisfiedBase).move(managedParent, originalParent, entry)
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      session.set(ManagedProjectLoad(previous, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))

      val autosaved = session.saveDraft(counterMove).fold(error => fail(error), identity)
      assert(autosaved.project.draftOverlay.nonEmpty)
      val exported = session
        .saveAfterExport(root.resolve(ManagedMenuProject.DefaultOutputFileName), counterMove, replaceCurrentSession = true)
        .fold(error => fail(error), identity)

      assertEquals(exported.project.changes, Vector.empty)
      assertEquals(exported.project.draftOverlay, None)
      assertEquals(ManagedProjectStore.load(exported.path).map(_.draftOverlay), Right(None))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("managed move removal clears a restored older-session move") {
    val entry = menuEntry(PatchedItemKind.Building, 0xD3A3E650, 0xA66D2090, Some(8))
    val sourceParent = "0xCA1B1C83"
    val targetParent = "0x24C43253"
    val previous =
      ManagedMenuProject.fromDraft(
        "project",
        MenuEditDraft(MenuAssignmentIndex(Vector(assignment(sourceParent, entry)), Vector.empty))
          .move(sourceParent, targetParent, entry),
        sessionId = "session-old",
        timestamp = Instant.parse("2026-05-24T15:10:56Z")
      )
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val base = MenuAssignmentIndex(Vector(assignment(sourceParent, entry)), Vector.empty)
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(Instant.parse("2026-05-25T08:21:08Z"), ZoneOffset.UTC))
      session.set(ManagedProjectLoad(previous, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))
      val restoredDraft = session.initialDraft(base)

      assertEquals(restoredDraft.visibleAssignmentsForParent(targetParent).map(_.entry), Vector(entry))

      val removal = ManagedChangeRemoval(ManagedChangeScope.Entry(entry), Set(ManagedChangeKind.Move))
      val result = session.removeChanges(removal, restoredDraft, replaceCurrentSession = false).fold(error => fail(error), identity)
      val nextDraft = session.initialDraft(base)

      assertEquals(result.removedChanges.map(_.operation), Vector(ManagedMenuOperation.MoveAssignment(sourceParent, targetParent, entry)))
      assertEquals(result.project.changes, Vector.empty)
      assertEquals(result.previousProject.map(_.changes.map(_.operation)), Some(previous.changes.map(_.operation)))
      assertEquals(nextDraft.visibleAssignmentsForParent(sourceParent).map(_.entry), Vector(entry))
      assertEquals(nextDraft.visibleAssignmentsForParent(targetParent), Vector.empty)
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("replaces staged copy changes with generated entry aliases in one saved project") {
    val entry = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0x19620270, Some(4))
    val sourceParent = "0x9DFA56BB"
    val targetParent = "0xC3E7E858"
    val timestamp = Instant.parse("2026-06-10T12:00:00Z")
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val base = MenuAssignmentIndex(Vector(assignment(sourceParent, entry)), Vector.empty)
      val stagedDraft = MenuEditDraft(base).copyPreservingSource(sourceParent, targetParent, entry)
      val alias =
        GeneratedEntryAlias(
          TgiKey(TgiKey.ExemplarType, 0xE83E0437, 0x5A110001),
          GeneratedEntryAliasSpec(
            sourceEntry = entry,
            sourceFile = root.resolve("source.dat"),
            targetParentId = 0xC3E7E858,
            itemOrder = Some(-96),
            labelHint = "Alias Willow",
            seed = Some("alias-willow")
          )
        )
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))

      val removal = ManagedChangeRemoval(ManagedChangeScope.Entry(entry), Set(ManagedChangeKind.Copy))
      val result =
        session
          .replaceCopyChangesWithGeneratedEntryAliases(removal, Vector(alias), stagedDraft, replaceCurrentSession = true)
          .fold(error => fail(error), identity)
      val nextDraft = session.initialDraft(base)

      assertEquals(result.removedChanges.map(_.operation), Vector(ManagedMenuOperation.CopyAssignment(sourceParent, targetParent, entry)))
      assertEquals(result.project.changes.map(_.operation), Vector(ManagedMenuOperation.CreateEntryAlias(alias)))
      assertEquals(result.previousProject.map(_.changes.map(_.operation)), Some(Vector(ManagedMenuOperation.CopyAssignment(sourceParent, targetParent, entry))))
      assertEquals(nextDraft.visibleAssignmentsForParent(sourceParent).map(_.entry), Vector(entry))
      assertEquals(nextDraft.visibleAssignmentsForParent(targetParent).map(_.entry), Vector(alias.entryRef))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("alias conversion keeps one scalar copy and replaces only extra copy targets") {
    val entry = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0x19620270, Some(4))
    val sourceParent = "0x9DFA56BB"
    val firstTarget = "0xC3E7E858"
    val secondTarget = "0xCA188B41"
    val timestamp = Instant.parse("2026-06-10T12:00:00Z")
    val root = Files.createTempDirectory("sc4-menu-managed-session")
    try
      val base = MenuAssignmentIndex(Vector.empty, Vector.empty)
      val stagedDraft =
        MenuEditDraft(base)
          .copyPreservingSource(sourceParent, firstTarget, entry)
          .copyPreservingSource(sourceParent, secondTarget, entry)
      val alias =
        GeneratedEntryAlias(
          TgiKey(TgiKey.ExemplarType, 0xE83E0437, 0x5A110002),
          GeneratedEntryAliasSpec(
            sourceEntry = entry,
            sourceFile = root.resolve("source.dat"),
            targetParentId = 0xCA188B41,
            itemOrder = Some(-95),
            labelHint = "Alias Willow",
            seed = Some("alias-willow-second")
          )
        )
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))

      val result =
        session
          .replaceCopyChangesWithGeneratedEntryAliases(
            Vector(ManagedChangeRemoval(ManagedChangeScope.Menu(secondTarget, Set(entry)), Set(ManagedChangeKind.Copy))),
            Vector(alias),
            stagedDraft,
            replaceCurrentSession = true
          )
          .fold(error => fail(error), identity)
      val nextDraft = session.initialDraft(base)

      assertEquals(result.removedChanges.map(_.operation), Vector(ManagedMenuOperation.CopyAssignment(sourceParent, secondTarget, entry)))
      assertEquals(
        result.project.changes.map(_.operation),
        Vector(
          ManagedMenuOperation.CopyAssignment(sourceParent, firstTarget, entry),
          ManagedMenuOperation.CreateEntryAlias(alias)
        )
      )
      assertEquals(nextDraft.visibleAssignmentsForParent(firstTarget).map(_.entry), Vector(entry))
      assertEquals(nextDraft.visibleAssignmentsForParent(secondTarget).map(_.entry), Vector(alias.entryRef))
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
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

  private def orderPatch(entry: MenuEntryRef, order: Int): MenuEntryOrderPatch =
    MenuEntryOrderPatch(
      target = entry.target,
      order = order,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 2),
      patchFile = Path.of("source.dat")
    )

  private def menuButton(button: MenuButtonRef, parentId: String): LocatedSubmenuButton =
    LocatedSubmenuButton(
      SubmenuButtonDefinition(
        entryTgi = button.entryTgi,
        buttonId = Some("0xAE352D86"),
        parentId = Some(parentId),
        buttonClass = Some("1"),
        order = None,
        icon = None,
        nameKey = None,
        descriptionKey = None
      ),
      Path.of("buttons/button.dat")
    )

  private def menuTopology(button: LocatedSubmenuButton): MenuTopology =
    menuTopology(Vector(button))

  private def menuTopology(buttons: Vector[LocatedSubmenuButton]): MenuTopology =
    MenuTopology(
      buttons = buttons,
      childrenByParentId = buttons.flatMap(button => button.parentId.map(_ -> button)).groupBy(_._1).view.mapValues(_.map(_._2)).toMap,
      duplicateButtonIds = Map.empty,
      orphanEntries = Vector.empty,
      availableParents = Vector.empty
    )
end ManagedProjectSessionSuite
