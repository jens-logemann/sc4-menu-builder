package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.scan.PluginScanResult

import java.nio.file.Path

final case class PluginFileAvailability(private val availableRelativePaths: Option[Set[String]]):
  def isKnownMissing(path: Path): Boolean =
    availableRelativePaths.exists(paths => !paths.contains(SourcePathGrouping.normalized(path)))

  def applyToRow(row: EntryTableRow): EntryTableRow =
    val missingTargetSource = row.exemplarSourcePath.exists(isKnownMissing)
    val missingPlacementSource =
      row.patchAssignment.flatMap(MenuEntryUiKeys.realPatchFile).exists(isKnownMissing) ||
        row.vanillaEntry.map(_.sourceFile).exists(isKnownMissing)
    if missingTargetSource || missingPlacementSource then row.copy(installed = Some(false))
    else row

object PluginFileAvailability:
  val Empty: PluginFileAvailability = PluginFileAvailability(None)

  def fromScan(scan: PluginScanResult): PluginFileAvailability =
    PluginFileAvailability(Some(scan.files.iterator.map(file => SourcePathGrouping.normalized(file.relativePath)).toSet))
