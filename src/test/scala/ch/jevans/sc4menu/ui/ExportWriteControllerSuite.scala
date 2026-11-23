package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{FloraCycleIndex, MenuAssignmentIndex, MenuEditDraft, MenuEntryAssignment, MenuEntryRef, MenuExportPlan, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}

import java.nio.file.Files
import java.nio.file.Path
import java.util.logging.Logger

class ExportWriteControllerSuite extends munit.FunSuite:
  for route <- Vector("normal", "managed"); phase <- (if route == "normal" then Vector("entry", "chooser", "confirmation") else Vector("entry", "confirmation")) do
    test(s"live write permission rejects dispatch after modal changes ($route/$phase)") {
      val folder = Files.createTempDirectory("sc4-live-write-permission")
      val output = Files.createTempFile(folder, "output", ".dat")
      var allowed = phase != "entry"
      var calls = 0
      var dispatched = 0
      val controller = ExportWriteController(
        owner = null, outputFolder = () => folder, captureSources = () => ExportWriteSources(Some(FloraCycleIndex.Empty), _ => Set.empty, identity), entryLabel = _.targetTgi.display,
        parentLabel = identity, onWritten = _ => (), busy = null,
        logger = Logger.getAnonymousLogger(),
        interactions = Some(ExportWriteInteractions(
          chooseOutputFile = () => { calls += 1; if phase == "chooser" then allowed = false; Some(NativeFileChooser.SaveSelection(output, false)) },
          confirmOverwrite = (_, _, _, _, _, _) => { calls += 1; allowed = false; true },
          confirmManagedOutputWrite = (_, _, _, _, _, _) => { calls += 1; allowed = false; true }
        )), writeDispatcher = Some(_ => dispatched += 1), canWrite = () => allowed
      )
      try
        val plan = MenuExportPlan(Vector.empty, Vector.empty)
        if route == "normal" then controller.write(plan) else controller.writeManagedOutput(plan, output = output)
        assertEquals(dispatched, 0)
        if phase == "entry" then assertEquals(calls, 0)
      finally
        Files.deleteIfExists(output)
        Files.deleteIfExists(folder)
    }

  for route <- Vector("normal", "managed") do
    test(s"modal request reserves both write routes ($route)") {
      val folder = Files.createTempDirectory("sc4-write-admission")
      val output = folder.resolve("output.dat")
      val plan = MenuExportPlan(Vector.empty, Vector.empty)
      var controller: ExportWriteController = null
      var modalCalls = 0
      var dispatches = 0
      def nested(): Unit =
        modalCalls += 1
        controller.write(plan)
        controller.writeManagedOutput(plan, output = output)
      controller = ExportWriteController(null, () => folder, () => ExportWriteSources(Some(FloraCycleIndex.Empty), _ => Set.empty, identity),
        _.targetTgi.display, identity, _ => (), null, Logger.getAnonymousLogger(),
        interactions = Some(ExportWriteInteractions(
          () => { nested(); Some(NativeFileChooser.SaveSelection(output, true)) },
          (_, _, _, _, _, _) => true,
          (_, _, _, _, _, _) => { nested(); true }
        )), writeDispatcher = Some(_ => dispatches += 1))
      try
        if route == "normal" then controller.write(plan) else controller.writeManagedOutput(plan, output = output)
        assertEquals(modalCalls, 1)
        assertEquals(dispatches, 1)
      finally Files.deleteIfExists(folder)
    }

  test("retirement during chooser suppresses dispatch even if write permission remains true") {
    val folder = Files.createTempDirectory("sc4-write-retire-modal")
    val output = folder.resolve("output.dat")
    var controller: ExportWriteController = null
    controller = ExportWriteController(null, () => folder, () => ExportWriteSources(None, _ => Set.empty, identity),
      _.targetTgi.display, identity, _ => (), null, Logger.getAnonymousLogger(),
      interactions = Some(ExportWriteInteractions(
        () => { controller.retire(); Some(NativeFileChooser.SaveSelection(output, true)) },
        (_, _, _, _, _, _) => fail("stale confirmation"), (_, _, _, _, _, _) => true
      )), writeDispatcher = Some(_ => fail("retired write")))
    try controller.write(MenuExportPlan(Vector.empty, Vector.empty))
    finally Files.deleteIfExists(folder)
  }

  test("retirement during validation prevents any subsequent chooser") {
    val folder = Files.createTempDirectory("sc4-write-validation-retire")
    var controller: ExportWriteController = null
    controller = ExportWriteController(null, () => folder,
      () => { controller.retire(); ExportWriteSources(None, _ => Set.empty, identity) }, _.targetTgi.display, identity, _ => (), null,
      Logger.getAnonymousLogger(), interactions = Some(ExportWriteInteractions(
        () => fail("retired chooser"), (_, _, _, _, _, _) => fail("retired confirmation"),
        (_, _, _, _, _, _) => fail("retired managed confirmation"))))
    try controller.write(MenuExportPlan(Vector.empty, Vector.empty))
    finally Files.deleteIfExists(folder)
  }

  test("write route chooses an existing managed output, confirms overwrite, and dispatches the writer request") {
    val outputFolder = Files.createTempDirectory("sc4-menu-builder-export-write")
    val output = Files.createTempFile(outputFolder, "managed", ".dat")
    var chooserCalls = 0
    var confirmations = 0
    var dispatched = Vector.empty[ExportWriteRequest]
    val interactions = ExportWriteInteractions(
      chooseOutputFile = () => {
        chooserCalls += 1
        Some(NativeFileChooser.SaveSelection(output, overwriteConfirmedByChooser = false))
      },
      confirmOverwrite = (_, _, _, _, _, _) => {
        confirmations += 1
        true
      },
      confirmManagedOutputWrite = (_, _, _, _, _, _) => fail("Managed repair confirmation is not used by Write DBPF")
    )
    val controller = ExportWriteController(
      owner = null,
      outputFolder = () => outputFolder,
      captureSources = () => ExportWriteSources(Some(FloraCycleIndex.Empty), _ => Set.empty, identity),
      entryLabel = _.targetTgi.display,
      parentLabel = identity,
      onWritten = _ => fail("The injected dispatcher does not complete a write"),
      busy = null,
      logger = Logger.getLogger(getClass.getName),
      interactions = Some(interactions),
      writeDispatcher = Some(request => dispatched :+= request)
    )

    val plan = MenuExportPlan(Vector.empty, Vector.empty)
    controller.write(plan)

    assertEquals(chooserCalls, 1)
    assertEquals(confirmations, 1)
    assertEquals(dispatched.map(_.output), Vector(output))
    assertEquals(dispatched.map(_.plan), Vector(plan))
  }

  for phase <- Vector("open", "prepare", "action") do
    test(s"validation repair respects preparation and modal retirement ($phase)") {
      val outputFolder = Files.createTempDirectory("sc4-menu-builder-export-write")
      var chooserCalls = 0
      var repairRuns = 0
      var dispatched = 0
      var controller: ExportWriteController = null
      var dialogs = 0
      val interactions = ExportWriteInteractions(
        chooseOutputFile = () => {
          chooserCalls += 1
          None
        },
        confirmOverwrite = (_, _, _, _, _, _) => true,
        confirmManagedOutputWrite = (_, _, _, _, _, _) => true,
        showValidationFailure = (_, message, _, action) => {
          dialogs += 1
          if phase == "action" then controller.retire()
          action.fold(fail(s"Expected alias repair action: $message"))(_.run())
        }
      )
      controller = ExportWriteController(
        owner = null,
        outputFolder = () => outputFolder,
        captureSources = () => ExportWriteSources(None, _ => Set.empty, identity),
        entryLabel = _.targetTgi.display,
        parentLabel = identity,
          onWritten = _ => fail("Validation must block the initial writer dispatch"),
        busy = null,
        logger = Logger.getLogger(getClass.getName),
        interactions = Some(interactions),
        writeDispatcher = Some(_ => dispatched += 1)
      )
      val flora = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0xe83e0437, 0x19620270), Some(4))
      val source = MenuEntryAssignment(
        parentId = "0xAAAA0001",
        itemKind = flora.itemKind,
        buttonClass = flora.buttonClass,
        target = flora.target,
        patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
        patchFile = Path.of("source.dat"),
        sourcePropertyId = Sc4SubmenuProperties.ItemSubmenuParentId
      )
      val plan = MenuExportPlan.fromDraft(
        MenuEditDraft(MenuAssignmentIndex(Vector(source), Vector.empty)).copyPreservingSource("0xAAAA0001", "0xBBBB0002", flora)
      )

      controller.write(
        plan,
        repairAction = _ => {
          if phase == "prepare" then controller.retire()
          Some(ExportWriteFailureAction("Create Aliases", () => repairRuns += 1))
        }
      )

      assertEquals(repairRuns, if phase == "open" then 1 else 0)
      assertEquals(dialogs, if phase == "prepare" then 0 else 1)
      assertEquals(chooserCalls, 0)
      assertEquals(dispatched, 0)
    }

  test("alias repair continuation writes the refreshed plan, not the rejected plan") {
    val rejected = MenuExportPlan(Vector.empty, Vector.empty)
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
    val refreshed = MenuExportPlan.fromDraft(MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))
    var written = Vector.empty[MenuExportPlan]

    ExportWriteFailureRepair.continueWriteAfterRefresh(refreshed, plan => written :+= plan)

    assertEquals(written, Vector(refreshed))
    assertNotEquals(written, Vector(rejected))
  }

  test("alias repair continuation retries rejected publication and uses the accepted exact plan") {
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
    val accepted = MenuExportPlan.fromDraft(MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))
    var publications = Vector(None, Some(accepted))

    val published = ExportWriteFailureRepair.requirePublishedPlan() { () =>
      val next = publications.head
      publications = publications.tail
      next
    }

    assertEquals(published, accepted)
    assertEquals(publications, Vector.empty)
  }

  test("alias repair continuation fails instead of silently stopping when publication never succeeds") {
    var attempts = 0

    val error = intercept[IllegalStateException] {
      ExportWriteFailureRepair.requirePublishedPlan(attempts = 3) { () =>
        attempts += 1
        None
      }
    }

    assertEquals(attempts, 3)
    assert(error.getMessage.contains("Could not publish the refreshed Export plan"))
  }

  test("write validation repair continues through the same controller and dispatches only the refreshed plan") {
    val outputFolder = Files.createTempDirectory("sc4-menu-builder-export-write")
    val output = outputFolder.resolve("managed.dat")
    val flora = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0xe83e0437, 0x19620270), Some(4))
    val source = MenuEntryAssignment(
      parentId = "0xAAAA0001",
      itemKind = flora.itemKind,
      buttonClass = flora.buttonClass,
      target = flora.target,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      patchFile = Path.of("source.dat"),
      sourcePropertyId = Sc4SubmenuProperties.ItemSubmenuParentId
    )
    val rejected = MenuExportPlan.fromDraft(
      MenuEditDraft(MenuAssignmentIndex(Vector(source), Vector.empty)).copyPreservingSource("0xAAAA0001", "0xBBBB0002", flora)
    )
    val refreshed = MenuExportPlan.fromDraft(MenuEditDraft(MenuAssignmentIndex.Empty).add("0xBBBB0002", flora))
    var dispatched = Vector.empty[MenuExportPlan]
    var controller: ExportWriteController = null
    val interactions = ExportWriteInteractions(
      chooseOutputFile = () => Some(NativeFileChooser.SaveSelection(output, overwriteConfirmedByChooser = false)),
      confirmOverwrite = (_, _, _, _, _, _) => true,
      confirmManagedOutputWrite = (_, _, _, _, _, _) => true,
      showValidationFailure = (_, message, _, action) => action.fold(fail(s"Expected alias repair action: $message"))(_.run())
    )
    controller = ExportWriteController(
      owner = null,
      outputFolder = () => outputFolder,
      captureSources = () => ExportWriteSources(Some(FloraCycleIndex.Empty), _ => Set.empty, identity),
      entryLabel = _.targetTgi.display,
      parentLabel = identity,
      onWritten = _ => fail("The injected dispatcher does not complete a write"),
      busy = null,
      logger = Logger.getLogger(getClass.getName),
      interactions = Some(interactions),
      writeDispatcher = Some(request => dispatched :+= request.plan)
    )

    controller.write(
      rejected,
      repairAction = _ =>
        Some(
          ExportWriteFailureAction(
            "Create Aliases",
            () => ExportWriteFailureRepair.continueWriteAfterRefresh(refreshed, controller.write(_))
          )
        )
    )

    assertEquals(dispatched, Vector(refreshed))
    assert(!dispatched.contains(rejected))
  }
end ExportWriteControllerSuite
