package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedMenuProject
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuExportPlan, MenuExportWriter, MenuExportWriteOptions, MenuExportWriteScope}
import ch.jevans.sc4menu.perf.PerformanceRecorder
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot
import java.nio.file.Files
import scala.jdk.CollectionConverters.*
import PerformanceScenarioTestSnapshot.snapshot

class PerformancePostExportRefreshScenarioSuite extends munit.FunSuite:
  test("valid generated DAT records Delta once and leaves the captured snapshot unchanged") {
    withFixture { current =>
      val output = current.config.outputFolder.resolve("managed.dat")
      Files.createDirectories(output.getParent)
      MenuExportWriter.write(MenuExportPlan(Vector.empty, Vector.empty), output,
        MenuExportWriteOptions(scope = MenuExportWriteScope.ManagedOutput)).fold(
          failure => fail(failure.messages.mkString("; ")), _ => ())
      val recorder = PerformanceRecorder("refresh")
      PerformancePostExportRefreshScenario.run(current, project, recorder)
      assertEquals(recorder.report.spans.map(_.label), Vector("post export generated output refresh"))
      assertEquals(recorder.report.events.map(_.label), Vector("post export refresh result"))
      assertEquals(recorder.report.events.head.details.toMap, Map(
        "status" -> "Delta", "output" -> output.toString, "pluginFiles" -> "1", "submenuFacts" -> "0",
        "assignments" -> "0", "menuFactIncluded" -> "false", "manifestSave" -> "ok"))
      assertEquals(current.pluginsScan.files, Vector.empty)
      assertEquals(current.assignmentIndex, MenuAssignmentIndex.Empty)
    }
  }

  test("invalid existing DAT records Fallback in the original timed phase") {
    withFixture { current =>
      val output = current.config.outputFolder.resolve("managed.dat")
      Files.createDirectories(output.getParent)
      Files.write(output, Array[Byte](1))
      val recorder = PerformanceRecorder("refresh")
      PerformancePostExportRefreshScenario.run(current, project, recorder)
      assertEquals(recorder.report.spans.map(_.label), Vector("post export generated output refresh"))
      val details = recorder.report.events.head.details.toMap
      assertEquals(details.keySet, Set("status", "output", "reason"))
      assertEquals(details("status"), "Fallback")
      assertEquals(details("output"), output.toString)
      assert(details("reason").nonEmpty)
    }
  }

  test("missing single output records Skipped without refresh work") {
    withFixture { current =>
      val recorder = PerformanceRecorder("refresh")
      PerformancePostExportRefreshScenario.run(current, project, recorder)
      assertEquals(recorder.report.spans, Vector.empty)
      assertEquals(recorder.report.events.head.details.toMap, Map("status" -> "Skipped",
        "output" -> current.config.outputFolder.resolve("managed.dat").toString,
        "reason" -> "managed output file does not exist"))
    }
  }

  test("multiple outputs record count Skipped without refresh work") {
    withFixture { current =>
      val multiple = project.copy(exportSets = project.exportSets :+ project.exportSets.head.copy(id = "second", outputFileName = "second.dat", changeIds = Vector("declared-change")))
      val recorder = PerformanceRecorder("refresh")
      PerformancePostExportRefreshScenario.run(current, multiple, recorder)
      assertEquals(recorder.report.spans, Vector.empty)
      assertEquals(recorder.report.events.head.details.toMap, Map("status" -> "Skipped", "outputs" -> "2",
        "reason" -> "scenario requires exactly one managed output file"))
    }
  }

  test("zero enabled outputs record count Skipped without refresh work") {
    withFixture { current =>
      val recorder = PerformanceRecorder("refresh")
      PerformancePostExportRefreshScenario.run(current, project.copy(exportSets = Vector.empty), recorder)
      assertEquals(recorder.report.spans, Vector.empty)
      assertEquals(recorder.report.events.head.details.toMap, Map("status" -> "Skipped", "outputs" -> "0",
        "reason" -> "scenario requires exactly one managed output file"))
    }
  }

  private def project = ManagedMenuProject.empty("scenario").withDefaultExportSet(outputFileName = "managed.dat")

  private def withFixture(body: MenuBuilderSnapshot => Unit): Unit =
    val root = Files.createTempDirectory("post-export-scenario-")
    try body(snapshot(root))
    finally
      val stream = Files.walk(root)
      try stream.iterator().asScala.toVector.sortBy(_.getNameCount).reverse.foreach(Files.delete(_))
      finally stream.close()
