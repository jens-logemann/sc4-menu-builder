package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuEntryRef, MenuExportPlan, PatchTargetReference, PatchedItemKind}

import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.logging.Logger
import javax.swing.SwingUtilities

class ExportPreviewDisplayControllerSuite extends munit.FunSuite:
  test("publishes priority labels before broad export label resolution completes") {
    val first = buildingEntry(0x11111111)
    val second = buildingEntry(0x22222222)
    val plan =
      MenuExportPlan.fromDraft(
        MenuEditDraft(MenuAssignmentIndex.Empty)
          .add("0xAAAA0001", first)
          .add("0xAAAA0001", second)
      )
    val panel = ExportPreviewPanel()
    panel.setPlan(plan, _.targetTgi.display, identity)
    val partialPublished = CountDownLatch(1)
    val finalPublished = CountDownLatch(1)
    val releaseBroadResolution = CountDownLatch(1)
    val controller =
      ExportPreviewDisplayController(
        panel,
        Logger.getLogger(getClass.getName),
        resolution =>
          panel.refreshEntryLabels(entry => resolution.labelFor(entry).getOrElse(entry.targetTgi.display))
          if resolution.labelFor(first).contains("First Building") then partialPublished.countDown()
          if resolution.labelsByEntry.size == 2 then finalPublished.countDown()
      )

    try
      SwingUtilities.invokeAndWait(() =>
        controller.ensure(plan) { (_, publishPartial, _) =>
          publishPartial(ExportPreviewDisplayResolution(ExportPreviewDisplayResolution.signature(plan), Map(first -> "First Building")))
          releaseBroadResolution.await(5, TimeUnit.SECONDS)
          ExportPreviewDisplayResolution(ExportPreviewDisplayResolution.signature(plan), Map(second -> "Second Building"))
        }
      )

      assert(partialPublished.await(5, TimeUnit.SECONDS), "priority label was not published")
      SwingUtilities.invokeAndWait(() => ())
      assertEquals(panel.visibleEntryLabels, Vector("First Building", second.targetTgi.display))
      assert(controller.needsResolution(plan))

      releaseBroadResolution.countDown()
      assert(finalPublished.await(5, TimeUnit.SECONDS), "final labels were not published")
      SwingUtilities.invokeAndWait(() => ())
      assertEquals(panel.visibleEntryLabels, Vector("First Building", "Second Building"))
      assert(controller.isIdle)
      assert(!controller.needsResolution(plan))
    finally
      releaseBroadResolution.countDown()
      controller.clear()
  }

  private def buildingEntry(instanceId: Int): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, instanceId))
end ExportPreviewDisplayControllerSuite
