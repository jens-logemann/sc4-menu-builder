package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.DbpfPackageIndexer
import ch.jevans.sc4menu.scan.{DiagnosticSeverity, PluginFileKind, PluginScanner, ScanDiagnostic}

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.Using

final case class CanonicalTreeDirectory(relativePath: Path, rawName: String, label: String, depth: Int)

final case class CanonicalTreeButton(
    relativePath: Path,
    directory: Path,
    definition: Option[SubmenuButtonDefinition]
):
  def id: Option[String] = definition.flatMap(_.buttonId)
  def parentId: Option[String] = definition.flatMap(_.parentId)

final case class CanonicalTree(
    root: Path,
    directories: Vector[CanonicalTreeDirectory],
    buttons: Vector[CanonicalTreeButton],
    diagnostics: Vector[ScanDiagnostic]
):
  def directoryCount: Int = directories.size
  def buttonCount: Int = buttons.size
  def buttonsWithIds: Vector[CanonicalTreeButton] = buttons.filter(_.id.nonEmpty)
  def knownButtonIds: Set[String] = buttonsWithIds.flatMap(_.id).toSet
  def parentRefs: Vector[MenuParentRef] =
    buttonsWithIds.map { button =>
      MenuParentRef(
        id = button.id.get,
        label = CanonicalTreeScanner.labelFromButtonPath(button.relativePath),
        source = MenuParentSource.CanonicalSource,
        relativePath = Some(button.relativePath)
      )
    }

final class CanonicalTreeScanner:
  def scan(root: Path): CanonicalTree =
    if !Files.exists(root) then
      CanonicalTree(
        root,
        Vector.empty,
        Vector.empty,
        Vector(ScanDiagnostic(Some(root), DiagnosticSeverity.Warning, "Canonical tree source root does not exist"))
      )
    else
      val fileScan = PluginScanner().scan(root, includeDisabled = false)
      val indexScan = DbpfPackageIndexer().index(fileScan.files.filter(_.kind == PluginFileKind.Dat), includeDisabled = false)
      val factsByPath =
        indexScan.packages
          .map(SubmenuPackageDiscovery.discover)
          .map(fact => fact.packageIndex.file.path -> fact)
          .toMap

      val directories =
        Using.resource(Files.walk(root)) { stream =>
          stream.iterator().asScala.toVector
            .filter(Files.isDirectory(_))
            .filter(_ != root)
            .filter(path => path.getFileName.toString.endsWith("_SbMn"))
            .map { path =>
              val relative = root.relativize(path)
              CanonicalTreeDirectory(
                relativePath = relative,
                rawName = path.getFileName.toString,
                label = CanonicalTreeScanner.labelFromDirectory(path.getFileName.toString),
                depth = relative.getNameCount
              )
            }
            .sortBy(_.relativePath.toString.toLowerCase(java.util.Locale.ROOT))
        }

      val buttons =
        fileScan.files
          .filter(_.kind == PluginFileKind.Dat)
          .filter(_.path.getFileName.toString.toLowerCase(java.util.Locale.ROOT).startsWith("submenu-"))
          .map { file =>
            val fact = factsByPath.get(file.path)
            CanonicalTreeButton(
              relativePath = file.relativePath,
              directory = Option(file.relativePath.getParent).getOrElse(Path.of("")),
              definition = fact.flatMap(_.submenuButtons.headOption)
            )
          }
          .sortBy(_.relativePath.toString.toLowerCase(java.util.Locale.ROOT))

      CanonicalTree(
        root = root,
        directories = directories,
        buttons = buttons,
        diagnostics = fileScan.diagnostics ++ indexScan.diagnostics ++ factsByPath.values.toVector.flatMap(_.diagnostics)
      )

object CanonicalTreeScanner:
  def labelFromButtonPath(relativePath: Path): String =
    relativePath.getFileName.toString
      .stripSuffix(".dat")
      .stripPrefix("submenu-")
      .replace('-', ' ')
      .replace('&', ' ')
      .trim

  def labelFromDirectory(rawName: String): String =
    rawName
      .stripSuffix("_SbMn")
      .replace('_', ' ')
      .replace('-', ' ')
      .trim
