package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedOutputPath}
import ch.jevans.sc4menu.perf.PerformanceRecorder
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PostExportGeneratedOutputRefresh}
import java.nio.file.Files

private[ui] object PerformancePostExportRefreshScenario:
  def run(snapshot: MenuBuilderSnapshot, project: ManagedMenuProject, recorder: PerformanceRecorder): Unit =
    val outputs = ManagedOutputPath.resolveAll(project, snapshot.config.outputFolder)
    outputs match
      case Vector(output) if Files.exists(output) =>
        val result =
          recorder.time("post export generated output refresh") {
            PostExportGeneratedOutputRefresh.tryApply(snapshot, output)
          }
        result match
          case Right(refreshed) =>
            recorder.event(
              "post export refresh result",
              "status" -> "Delta",
              "output" -> output,
              "pluginFiles" -> refreshed.snapshot.pluginsScan.files.size,
              "submenuFacts" -> refreshed.snapshot.submenuFacts.size,
              "assignments" -> refreshed.snapshot.assignmentIndex.size,
              "menuFactIncluded" -> refreshed.menuFactIncluded,
              "manifestSave" -> refreshed.manifestSaveMessage.getOrElse("ok")
            )
          case Left(reason) =>
            recorder.event(
              "post export refresh result",
              "status" -> "Fallback",
              "output" -> output,
              "reason" -> reason
            )
      case Vector(output) =>
        recorder.event(
          "post export refresh result",
          "status" -> "Skipped",
          "output" -> output,
          "reason" -> "managed output file does not exist"
        )
      case _ =>
        recorder.event(
          "post export refresh result",
          "status" -> "Skipped",
          "outputs" -> outputs.size,
          "reason" -> "scenario requires exactly one managed output file"
        )
