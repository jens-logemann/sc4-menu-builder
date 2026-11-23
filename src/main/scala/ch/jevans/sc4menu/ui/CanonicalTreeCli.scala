package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfigStore
import ch.jevans.sc4menu.menu.CanonicalTreeScanner

object CanonicalTreeCli:
  def main(args: Array[String]): Unit =
    val root = DiagnosticScanInputs.canonicalRoot(args.toVector, AppConfigStore.load().config)
    val tree = CanonicalTreeScanner().scan(root)

    println(s"Canonical tree source root: $root")
    println(s"Directories: ${tree.directoryCount}")
    println(s"Button files: ${tree.buttonCount}")
    println(s"Buttons with IDs: ${tree.buttonsWithIds.size}")
    println(s"Diagnostics: ${tree.diagnostics.size}")

    println()
    println("Top-level canonical directories:")
    tree.directories.filter(_.depth == 1).foreach { dir =>
      println(s"- ${dir.label} | ${dir.relativePath}")
    }

    println()
    println("Representative canonical buttons:")
    tree.buttons.take(25).foreach { button =>
      println(
        s"- ${button.relativePath} | id=${button.id.getOrElse("?")} " +
          s"parent=${button.parentId.getOrElse("?")}"
      )
    }
