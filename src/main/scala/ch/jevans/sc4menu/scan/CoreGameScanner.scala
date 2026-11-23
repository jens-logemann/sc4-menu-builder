package ch.jevans.sc4menu.scan

import java.nio.file.{Files, Path}
import scala.util.control.NonFatal

final class CoreGameScanner:
  def scan(gameDataFolder: Option[Path]): PluginScanResult =
    gameDataFolder match
      case None =>
        PluginScanResult(Vector.empty, Vector.empty)
      case Some(root) if !Files.exists(root) =>
        PluginScanResult(
          Vector.empty,
          Vector(ScanDiagnostic(Some(root), DiagnosticSeverity.Warning, "Core game data folder does not exist"))
        )
      case Some(root) if !Files.isDirectory(root) =>
        PluginScanResult(
          Vector.empty,
          Vector(ScanDiagnostic(Some(root), DiagnosticSeverity.Warning, "Core game data path is not a directory"))
        )
      case Some(root) =>
        val files = Vector.newBuilder[PluginFile]
        val diagnostics = Vector.newBuilder[ScanDiagnostic]

        CoreGameScanner.CoreDatNames.foreach { name =>
          val path = root.resolve(name)
          try
            if Files.exists(path) && Files.isRegularFile(path) then
              val attrs = Files.readAttributes(path, classOf[java.nio.file.attribute.BasicFileAttributes])
              files += PluginFile(
                path = path,
                relativePath = root.relativize(path),
                kind = PluginFileKind.Dat,
                state = PluginFileState.Enabled,
                sizeBytes = attrs.size(),
                modifiedMillis = attrs.lastModifiedTime().toMillis
              )
            else
              diagnostics += ScanDiagnostic(
                Some(path),
                DiagnosticSeverity.Warning,
                s"Expected core game DAT is missing: $name"
              )
          catch
            case NonFatal(error) =>
              diagnostics += ScanDiagnostic(
                Some(path),
                DiagnosticSeverity.Warning,
                Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName)
              )
        }

        PluginScanResult(files.result(), diagnostics.result())

  def scanLocale(localeDatFile: Option[Path]): PluginScanResult =
    localeDatFile match
      case None =>
        PluginScanResult(Vector.empty, Vector.empty)
      case Some(path) if !Files.exists(path) =>
        PluginScanResult(
          Vector.empty,
          Vector(ScanDiagnostic(Some(path), DiagnosticSeverity.Warning, "Locale DAT file does not exist"))
        )
      case Some(path) if !Files.isRegularFile(path) =>
        PluginScanResult(
          Vector.empty,
          Vector(ScanDiagnostic(Some(path), DiagnosticSeverity.Warning, "Locale DAT path is not a file"))
        )
      case Some(path) =>
        try
          val attrs = Files.readAttributes(path, classOf[java.nio.file.attribute.BasicFileAttributes])
          val relativePath = Option(path.getParent).map(_.relativize(path)).getOrElse(path.getFileName)
          PluginScanResult(
            Vector(
              PluginFile(
                path = path,
                relativePath = relativePath,
                kind = PluginFileKind.Dat,
                state = PluginFileState.Enabled,
                sizeBytes = attrs.size(),
                modifiedMillis = attrs.lastModifiedTime().toMillis
              )
            ),
            Vector.empty
          )
        catch
          case NonFatal(error) =>
            PluginScanResult(
              Vector.empty,
              Vector(
                ScanDiagnostic(
                  Some(path),
                  DiagnosticSeverity.Warning,
                  Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName)
                )
              )
            )

object CoreGameScanner:
  val CoreDatNames: Vector[String] =
    (1 to 5).map(index => s"SimCity_$index.dat").toVector
