package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedProjectHealth, ManagedProjectHealthIssue, ManagedProjectLoad, ManagedProjectSession}
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuButtonExportPlan, MenuEditDraft, MenuEntryRef, MenuExportPlan, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

import java.nio.file.Files
import java.util.logging.Logger

class ManagedHealthActionControllerSuite extends munit.FunSuite:
  for scenario <- Vector("allowed", "blocked", "changed while planning") do
    test(s"Maintenance Health rebuild guards write permission ($scenario)") {
      val outputFolder = Files.createTempDirectory("sc4-menu-builder-health-rebuild")
      val output = outputFolder.resolve("managed-output.dat")
      val managedProjects = ManagedProjectSession(() => outputFolder)
      managedProjects.set(ManagedProjectLoad(
        ManagedMenuProject.empty("health-route").withDefaultExportSet(outputFileName = output.getFileName.toString),
        outputFolder.resolve("sc4-menu-builder.project.properties"),
        existed = true,
        diagnostics = Vector.empty
      ))
      var allowWrite = scenario != "blocked"
      var captured = 0
      var dispatched = Vector.empty[ManagedOutputRebuildRequest]
      val controller = ManagedHealthActionController(
        owner = null,
        managedProjects = managedProjects,
        pluginsFolder = () => outputFolder,
        outputFolder = () => outputFolder,
        defaultOutputFolder = () => outputFolder,
        currentSnapshot = () => Some(null.asInstanceOf[MenuBuilderSnapshot]),
        currentDraft = _ => MenuEditDraft(MenuAssignmentIndex.Empty),
        currentPreviewPlan = (_, _) =>
          captured += 1
          if scenario == "changed while planning" then allowWrite = false
          MenuExportPlan(Vector.empty, Vector.empty),
        currentButtonPreviewPlan = (_, _) => MenuButtonExportPlan.Empty,
        currentResourceEdits = () => Vector.empty,
        currentGeneratedButtons = () => Vector.empty,
        currentGeneratedAliases = () => Vector.empty,
        exportWriteController = null,
        prepareSaveAfterExport = (_, _) => _ => Vector.empty,
        draftReplacesManagedSession = () => false,
        prepareProjectSave = (_, _, _) => () => false,
        refreshExportPreview = () => (),
        switchOutputFolder = _ => Right(()),
        openFileReference = _ => (),
        resolveFileTarget = _ => None,
        statusLabel = PulsingLabel("Ready"),
        logger = Logger.getLogger(getClass.getName),
        rebuildDispatcher = Some(request => dispatched :+= request),
        canWrite = () => allowWrite
      )
      val health = ManagedProjectHealth.Empty.copy(issues = Vector(ManagedProjectHealthIssue.ExtraOutputTargets(1)))
      val maintenance = MaintenanceMenuButton(MaintenanceMenuButton.Actions(
        openProjectHealth = () => (),
        rebuildManagedOutput = () => controller.rebuildOutput(health),
        rebuildCaches = () => (),
        cleanOldCaches = () => (),
        refreshIndexes = () => (),
        resetUi = () => (),
        resetTutorials = () => (),
        revealOutputFolder = () => (),
        revealLogsFolder = () => (),
        openSettings = () => (),
        showHelp = () => (),
        showAbout = () => (),
        canRebuildManagedOutput = () => true
      ))

      val popup = maintenance.buildPopup()
      val rebuildItem = (0 until popup.getComponentCount).iterator
        .map(popup.getComponent)
        .collectFirst { case item: javax.swing.JMenuItem if item.getText == "Rebuild Managed Output..." => item }
        .getOrElse(fail("Missing Maintenance rebuild item"))
      rebuildItem.doClick()

      if scenario == "allowed" then
        assertEquals(dispatched.map(_.output), Vector(output))
        assertEquals(dispatched.map(_.plan), Vector(MenuExportPlan(Vector.empty, Vector.empty)))
        assertEquals(dispatched.map(_.buttonPlan), Vector(MenuButtonExportPlan.Empty))
      else assertEquals(dispatched, Vector.empty)
      assertEquals(captured, if scenario == "blocked" then 0 else 1)
    }
  for originalMode <- Vector(true, false); originalProvenance <- Vector(true, false) do
    test(s"Health rebuild prepares immutable save intent ($originalMode, $originalProvenance)") {
      val root = Files.createTempDirectory("sc4-health-export-capture")
      val session = ManagedProjectSession(() => root)
      val path = ch.jevans.sc4menu.managed.ManagedProjectStore.defaultPath(root)
      val project = ManagedMenuProject.empty("captured-health").withDefaultExportSet(outputFileName = "out.dat")
      session.set(ManagedProjectLoad(project, path, false, Vector.empty))
      var mode = originalMode
      val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2), Some(8))
      val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)
      assert(session.saveDraft(draft).isRight)
      var provenance = originalProvenance
      var preparations = 0
      var saves = 0
      var liveDraft = draft
      var request = Option.empty[ManagedOutputRebuildRequest]
      var saved = Option.empty[(Option[MenuEditDraft], Boolean)]
      val controller = ManagedHealthActionController(
        owner = null, managedProjects = session,
        pluginsFolder = () => root, outputFolder = () => root, defaultOutputFolder = () => root,
        currentSnapshot = () => Some(null.asInstanceOf[MenuBuilderSnapshot]),
        currentDraft = _ => liveDraft,
        currentPreviewPlan = (_, _) => MenuExportPlan(Vector.empty, Vector.empty),
        currentButtonPreviewPlan = (_, _) => MenuButtonExportPlan.Empty,
        currentResourceEdits = () => Vector.empty,
        currentGeneratedButtons = () => Vector.empty,
        currentGeneratedAliases = () => Vector.empty,
        exportWriteController = null,
        prepareSaveAfterExport = (value, replace) =>
          preparations += 1
          val capturedProvenance = provenance
          writtenOutput =>
            assert(!javax.swing.SwingUtilities.isEventDispatchThread)
            saves += 1
            saved = Some(value -> replace)
            session.saveAfterExport(writtenOutput, value.get, replace, preserveDraftOverlay = capturedProvenance)
              .fold(error => fail(error), _ => Vector.empty),
        draftReplacesManagedSession = () => mode,
        prepareProjectSave = (_, _, _) => () => false, refreshExportPreview = () => (),
        switchOutputFolder = _ => Right(()), openFileReference = _ => (), resolveFileTarget = _ => None,
        statusLabel = PulsingLabel("Ready"), logger = Logger.getLogger(getClass.getName),
        rebuildDispatcher = Some(value => request = Some(value))
      )
      try
        SwingDispatch.onEdtAndWait {
          controller.rebuildOutput(ManagedProjectHealth.Empty.copy(issues = Vector(ManagedProjectHealthIssue.ExtraOutputTargets(1))))
        }
        assert(request.nonEmpty)
        assertEquals(preparations, 1)
        assertEquals(saves, 0)
        mode = !originalMode
        provenance = !originalProvenance
        liveDraft = MenuEditDraft(MenuAssignmentIndex.Empty)
        request.get.afterWrite(root.resolve("out.dat"))
        assertEquals(saved.map(_._2), Some(originalMode))
        assert(saved.get._1.exists(_ eq draft))
        assertEquals(saves, 1)
        assertEquals(session.current.get.project.draftOverlay.nonEmpty, originalProvenance)
        assert(session.current.get.project.exportSets.exists(_.outputFileName == "out.dat"))
      finally
        Files.deleteIfExists(path)
        Files.deleteIfExists(root)
    }
  for outcome <- Vector("saved", "closed success", "closed failure", "already closed") do
    test(s"Health workspace switch preserves autosave ownership and guards close ($outcome)") {
      val root = java.nio.file.Path.of("/tmp/health-switch")
      val session = ManagedProjectSession(() => root)
      var open = outcome != "already closed"
      var cancellations = 0
      var switches = 0
      val status = PulsingLabel("unchanged")
      val controller = ManagedHealthActionController(
        owner = null, managedProjects = session, pluginsFolder = () => root, outputFolder = () => root,
        defaultOutputFolder = () => root, currentSnapshot = () => None,
        currentDraft = _ => MenuEditDraft(MenuAssignmentIndex.Empty),
        currentPreviewPlan = (_, _) => MenuExportPlan(Vector.empty, Vector.empty),
        currentButtonPreviewPlan = (_, _) => MenuButtonExportPlan.Empty,
        currentResourceEdits = () => Vector.empty, currentGeneratedButtons = () => Vector.empty,
        currentGeneratedAliases = () => Vector.empty, exportWriteController = null,
        prepareSaveAfterExport = (_, _) => _ => Vector.empty, draftReplacesManagedSession = () => true,
        prepareProjectSave = (_, _, _) => () => { cancellations += 1; false }, refreshExportPreview = () => (),
        switchOutputFolder = _ =>
          switches += 1
          if outcome.startsWith("closed") then open = false
          if outcome == "closed failure" then Left("controlled failure") else Right(()),
        openFileReference = _ => (), resolveFileTarget = _ => None, statusLabel = status,
        logger = Logger.getAnonymousLogger(), isOpen = () => open)
      val recommendation = ch.jevans.sc4menu.managed.ManagedOutputFolderRepairRecommendation(
        root, root.resolve("new"), Vector.empty, Vector.empty, Vector.empty)
      SwingDispatch.onEdtAndWait(controller.applyOutputFolderSwitch(recommendation))
      assertEquals(cancellations, 0)
      assertEquals(switches, if outcome == "already closed" then 0 else 1)
      if outcome == "saved" then assert(status.getText != "unchanged")
      else assertEquals(status.getText, "unchanged")
    }
  test("Health executes the action captured before confirmation without recapturing") {
    val root = java.nio.file.Path.of("/tmp/health-captured-switch")
    val session = ManagedProjectSession(() => root)
    var generation = 1
    var captures = 0
    var observed = Vector.empty[Int]
    val controller = ManagedHealthActionController(
      owner = null, managedProjects = session, pluginsFolder = () => root, outputFolder = () => root,
      defaultOutputFolder = () => root, currentSnapshot = () => None,
      currentDraft = _ => MenuEditDraft(MenuAssignmentIndex.Empty),
      currentPreviewPlan = (_, _) => MenuExportPlan(Vector.empty, Vector.empty),
      currentButtonPreviewPlan = (_, _) => MenuButtonExportPlan.Empty,
      currentResourceEdits = () => Vector.empty, currentGeneratedButtons = () => Vector.empty,
      currentGeneratedAliases = () => Vector.empty, exportWriteController = null,
      prepareSaveAfterExport = (_, _) => _ => Vector.empty, draftReplacesManagedSession = () => false,
      prepareProjectSave = (_, _, _) => () => false, refreshExportPreview = () => (),
      switchOutputFolder = _ => fail("Must use captured action"),
      openFileReference = _ => (), resolveFileTarget = _ => None, statusLabel = PulsingLabel("ready"),
      logger = Logger.getAnonymousLogger(), captureOutputSwitch = Some(_ =>
        captures += 1
        val captured = generation
        () => { observed :+= captured; Right(()) }))
    val rec = ch.jevans.sc4menu.managed.ManagedOutputFolderRepairRecommendation(
      root, root.resolveSibling("new"), Vector.empty, Vector.empty, Vector.empty)
    SwingDispatch.onEdtAndWait {
      val action = controller.capturedOutputSwitch(rec)
      generation = 2 // Modal confirmation can pump a workspace change.
      controller.applyOutputFolderSwitch(rec, action)
    }
    assertEquals(captures, 1)
    assertEquals(observed, Vector(1))
  }
  for confirm <- Vector(true, false) do
    test(s"Health prepares the repair before confirmation and dispatches only approval ($confirm)") {
      import ch.jevans.sc4menu.managed.{ManagedExportSet, ManagedProjectStore}
      import ch.jevans.sc4menu.menu.MenuExportTargetKey
      import ch.jevans.sc4menu.model.Sc4SubmenuProperties
      val root = java.nio.file.Path.of("/tmp/sc4-health-prepared-project")
      val session = ManagedProjectSession(() => root)
      val extra = ManagedExportSet("extra", "Extra", "extra.dat", Vector.empty)
      val project = ManagedMenuProject.empty("health").copy(exportSets = Vector(extra))
      session.set(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(root), false, Vector.empty))
      val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2), Some(8))
      val health = ManagedProjectHealth.Empty.copy(issues = Vector(ManagedProjectHealthIssue.ExportSetConflict(
        MenuExportTargetKey.forEntry(entry, Sc4SubmenuProperties.BuildingSubmenus), Vector(extra))))
      var events = Vector.empty[String]
      var prepared = Option.empty[ManagedMenuProject]
      val laterFailure = IllegalStateException("refresh failed")
      var logged = Vector.empty[Throwable]
      val logger = Logger.getAnonymousLogger()
      logger.setUseParentHandlers(false)
      logger.addHandler(new java.util.logging.Handler:
        override def publish(record: java.util.logging.LogRecord): Unit = logged ++= Option(record.getThrown)
        override def flush(): Unit = ()
        override def close(): Unit = ()
      )
      val controller = ManagedHealthActionController(
        owner = null, managedProjects = session, pluginsFolder = () => root, outputFolder = () => root,
        defaultOutputFolder = () => root, currentSnapshot = () => None,
        currentDraft = _ => MenuEditDraft(MenuAssignmentIndex.Empty),
        currentPreviewPlan = (_, _) => MenuExportPlan(Vector.empty, Vector.empty),
        currentButtonPreviewPlan = (_, _) => MenuButtonExportPlan.Empty,
        currentResourceEdits = () => Vector.empty, currentGeneratedButtons = () => Vector.empty,
        currentGeneratedAliases = () => Vector.empty, exportWriteController = null,
        prepareSaveAfterExport = (_, _) => _ => Vector.empty, draftReplacesManagedSession = () => false,
        prepareProjectSave = (next, _, failed) =>
          events :+= "prepare"
          prepared = Some(next)
          () => { events :+= "dispatch"; failed(ManagedProjectRestoreFailure.AfterSave(laterFailure), () => false); true },
        refreshExportPreview = () => (), switchOutputFolder = _ => Right(()), openFileReference = _ => (),
        resolveFileTarget = _ => None, statusLabel = PulsingLabel("ready"), logger = logger)
      SwingDispatch.onEdtAndWait(controller.resolveExportSets(health, ids =>
        require(ids == Vector("extra"))
        events :+= "confirm"
        confirm))
      assertEquals(events, Vector("prepare", "confirm") ++ Option.when(confirm)("dispatch"))
      assertEquals(logged, Option.when(confirm)(laterFailure).toVector)
      assertEquals(prepared.map(_.exportSets.head.enabled), Some(false))
      assertEquals(session.current.map(_.project), Some(project))
    }
end ManagedHealthActionControllerSuite
