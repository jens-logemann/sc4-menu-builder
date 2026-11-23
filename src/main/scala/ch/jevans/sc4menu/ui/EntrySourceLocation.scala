package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.scan.PluginFile
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

import java.nio.file.Path

final case class EntrySourceLocation(displayPath: Path, absolutePath: Option[Path]):
  def displayDirectory: Option[Path] =
    Option(displayPath.getParent)

  def absoluteDirectory: Option[Path] =
    absolutePath.flatMap(path => Option(path.getParent))

  def detailLines: Vector[String] =
    Vector(I18n.text("details.fact.sourceFile", displayPath.toString))

object EntrySourceLocation:
  def fromRow(row: EntryTableRow, snapshot: MenuBuilderSnapshot): Option[EntrySourceLocation] =
    row.exemplarSourcePath.map(path => fromPath(path, files(snapshot)))

  def fromPath(path: Path, snapshot: MenuBuilderSnapshot): EntrySourceLocation =
    fromPath(path, files(snapshot))

  def fromPath(path: Path, files: Vector[PluginFile]): EntrySourceLocation =
    val normalized = path.normalize()
    EntrySourceLocation(
      displayPath = normalized,
      absolutePath =
        if normalized.isAbsolute then Some(normalized)
        else files.find(file => file.relativePath.normalize() == normalized).map(_.path.normalize())
    )

  private def files(snapshot: MenuBuilderSnapshot): Vector[PluginFile] =
    snapshot.pluginsScan.files ++ snapshot.coreGameScan.files ++ snapshot.localeScan.files
end EntrySourceLocation
