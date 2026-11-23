package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.MenuExportWriteResult
import ch.jevans.sc4menu.ui.{ExportWriteCompletion, ExportWriteSuccessFlow}

import java.nio.file.Paths

class ExportWriteSuccessFlowSuite extends munit.FunSuite:
  test("starts post-write refresh before showing the success dialog") {
    val events = scala.collection.mutable.ArrayBuffer.empty[String]
    val output = Paths.get("sc4-menu-builder-patches.dat")
    val completion = ExportWriteCompletion(MenuExportWriteResult(output, cohortCount = 1, targetCount = 2, assignmentCount = 3), Vector.empty)

    ExportWriteSuccessFlow.startRefreshBeforeDialog(
      completion,
      startRefresh = value => events += s"refresh:${value.result.output.getFileName}",
      showDialog = () => events += "dialog"
    )

    assertEquals(events.toVector, Vector("refresh:sc4-menu-builder-patches.dat", "dialog"))
  }

  test("still shows the success dialog when refresh startup fails") {
    val events = scala.collection.mutable.ArrayBuffer.empty[String]
    val output = Paths.get("sc4-menu-builder-patches.dat")
    val completion = ExportWriteCompletion(MenuExportWriteResult(output, cohortCount = 1, targetCount = 2, assignmentCount = 3), Vector.empty)

    ExportWriteSuccessFlow.startRefreshBeforeDialog(
      completion,
      startRefresh = _ => throw RuntimeException("refresh unavailable"),
      showDialog = () => events += "dialog",
      onRefreshStartFailed = error => events += s"failed:${error.getMessage}"
    )

    assertEquals(events.toVector, Vector("failed:refresh unavailable", "dialog"))
  }
  for throws <- Vector(false, true) do
    test(s"refresh retirement suppresses following success dialog ($throws)") {
      var current = true
      var dialogs = 0
      val completion = ExportWriteCompletion(MenuExportWriteResult(Paths.get("output.dat"), 1, 2, 3), Vector.empty)
      ExportWriteSuccessFlow.startRefreshBeforeDialog(completion,
        startRefresh = _ => { current = false; if throws then throw IllegalStateException("closed refresh") },
        showDialog = () => dialogs += 1, isCurrent = () => current)
      assertEquals(dialogs, 0)
    }

  test("already retired success flow never starts refresh or dialog") {
    val completion = ExportWriteCompletion(MenuExportWriteResult(Paths.get("output.dat"), 1, 2, 3), Vector.empty)
    ExportWriteSuccessFlow.startRefreshBeforeDialog(completion, _ => fail("stale refresh"),
      () => fail("stale dialog"), isCurrent = () => false)
  }

end ExportWriteSuccessFlowSuite
