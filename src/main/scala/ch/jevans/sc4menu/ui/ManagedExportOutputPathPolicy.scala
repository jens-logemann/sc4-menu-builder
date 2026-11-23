package ch.jevans.sc4menu.ui

import java.nio.file.Path

object ManagedExportOutputPathPolicy:
  def accepts(configuredOutputFolder: Path, output: Path): Boolean =
    val folder = configuredOutputFolder.toAbsolutePath.normalize()
    val selected = output.toAbsolutePath.normalize()
    Option(selected.getParent).contains(folder)
