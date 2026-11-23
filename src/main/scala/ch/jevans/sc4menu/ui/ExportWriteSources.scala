package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{FloraCycleIndex, GeneratedEntryAlias, MenuExportWriteOptions, MenuExportWriteScope}
import ch.jevans.sc4menu.model.TgiKey
import java.nio.file.Path

/** Request-owned references and deferred background preparation, captured before modal interaction. */
final case class ExportWriteSources(
    floraCycleIndex: Option[FloraCycleIndex],
    reservedTgis: Path => Set[TgiKey],
    resolveGeneratedAliases: Vector[GeneratedEntryAlias] => Vector[GeneratedEntryAlias]
):
  def writeOptions(output: Path): MenuExportWriteOptions =
    MenuExportWriteOptions(reservedTgis = reservedTgis(output), floraCycleIndex = floraCycleIndex,
      scope = MenuExportWriteScope.ManagedOutput)
