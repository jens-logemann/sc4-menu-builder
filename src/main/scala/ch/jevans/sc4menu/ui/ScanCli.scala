package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfigStore
import ch.jevans.sc4menu.scan.{PluginFileKind, PluginScanner}

object ScanCli:
  def main(args: Array[String]): Unit =
    val root = DiagnosticScanInputs.pluginsRoot(args.toVector, AppConfigStore.load().config, Set("--no-disabled"))
    val includeDisabled = !args.contains("--no-disabled")
    val result = PluginScanner().scan(root, includeDisabled)

    println(s"Plugins folder: $root")
    println(s"Files: ${result.files.size}")
    println(s"Enabled: ${result.enabledFiles.size}")
    println(s"Disabled: ${result.disabledFiles.size}")

    PluginFileKind.values.foreach { kind =>
      val count = result.files.count(_.kind == kind)
      println(s"$kind: $count")
    }

    if result.diagnostics.nonEmpty then
      val maxDiagnostics = 20
      println(s"Diagnostics: ${result.diagnostics.size}")
      result.diagnostics.groupBy(_.code).toVector.sortBy(_._1.toString).foreach { case (code, values) =>
        println(s"- $code: ${values.size}")
      }
      result.diagnostics.take(maxDiagnostics).foreach { d =>
        println(s"- ${d.severity}/${d.code}: ${d.path.getOrElse(root)}: ${d.message}")
      }
      if result.diagnostics.size > maxDiagnostics then
        println(s"... ${result.diagnostics.size - maxDiagnostics} more diagnostics omitted")
