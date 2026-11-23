package ch.jevans.sc4menu.scan

import java.nio.file.attribute.BasicFileAttributes
import java.nio.charset.StandardCharsets
import java.nio.file.{FileVisitResult, Files, NoSuchFileException, Path, SimpleFileVisitor}
import java.util.concurrent.CancellationException
import scala.util.control.NonFatal

final case class ScanDiagnostic(
    path: Option[Path],
    severity: DiagnosticSeverity,
    message: String,
    code: DiagnosticCode = DiagnosticCode.General
)

enum DiagnosticSeverity:
  case Info
  case Warning
  case Error

enum DiagnosticCode:
  case General
  case FileVisitFailed
  case MissingDuringScan
  case DbpfReadFailed
  case DbpfDecodeFailed

enum PluginScanSource:
  case FileSystem
  case CachedManifest

final case class PluginScanResult(
    files: Vector[PluginFile],
    diagnostics: Vector[ScanDiagnostic],
    source: PluginScanSource = PluginScanSource.FileSystem,
    directories: Vector[PluginDirectoryMetadata] = Vector.empty
):
  def enabledFiles: Vector[PluginFile] = files.filter(_.isEnabled)
  def disabledFiles: Vector[PluginFile] = files.filterNot(_.isEnabled)

final class PluginScanner:
  def scan(
      root: Path,
      includeDisabled: Boolean,
      progress: String => Unit = _ => (),
      cancelIfRequested: () => Unit = () => ()
  ): PluginScanResult =
    cancelIfRequested()
    if !Files.exists(root) then
      PluginScanResult(
        Vector.empty,
        Vector(ScanDiagnostic(Some(root), DiagnosticSeverity.Error, "Plugins folder does not exist"))
      )
    else if !Files.isDirectory(root) then
      PluginScanResult(
        Vector.empty,
        Vector(ScanDiagnostic(Some(root), DiagnosticSeverity.Error, "Plugins path is not a directory"))
      )
    else
      try
        val files = Vector.newBuilder[PluginFile]
        val diagnostics = Vector.newBuilder[ScanDiagnostic]
        val directories = Vector.newBuilder[PluginDirectoryMetadata]
        val scanProgress = PluginScanProgress(progress)
        scanProgress.report(force = true)

        Files.walkFileTree(
          root,
          new SimpleFileVisitor[Path]:
            override def preVisitDirectory(path: Path, attrs: BasicFileAttributes): FileVisitResult =
              cancelIfRequested()
              try
                directories += PluginDirectoryMetadata(
                  path = path.toAbsolutePath.normalize(),
                  relativePath = root.relativize(path),
                  modifiedMillis = attrs.lastModifiedTime().toMillis
                )
              catch
                case NonFatal(error) =>
                  diagnostics += ScanDiagnostic(Some(path), DiagnosticSeverity.Warning, error.getMessage)
              FileVisitResult.CONTINUE

            override def visitFile(path: Path, attrs: BasicFileAttributes): FileVisitResult =
              cancelIfRequested()
              try
                if attrs.isRegularFile then
                  scanProgress.visitedOne()
                  toPluginFile(root, path, attrs, includeDisabled) match
                    case Some(file) =>
                      files += file
                      scanProgress.matchedOne()
                    case None =>
                      scanProgress.report()
              catch
                case NonFatal(error) =>
                  diagnostics += ScanDiagnostic(Some(path), DiagnosticSeverity.Warning, error.getMessage)
              FileVisitResult.CONTINUE

            override def visitFileFailed(path: Path, error: java.io.IOException): FileVisitResult =
              diagnostics += ScanDiagnostic(
                Some(path),
                DiagnosticSeverity.Warning,
                s"${diagnosticMessage(error)} (pathBytes=${pathBytes(path)})",
                fileVisitCode(error)
              )
              FileVisitResult.CONTINUE
        )

        scanProgress.report(force = true)
        PluginScanResult(
          PluginLoadOrder.sortByPath(files.result())(_.relativePath),
          diagnostics.result(),
          directories = PluginLoadOrder.sortByPath(directories.result())(_.relativePath)
        )
      catch
        case error: CancellationException =>
          throw error
        case NonFatal(error) =>
          PluginScanResult(
            Vector.empty,
            Vector(ScanDiagnostic(Some(root), DiagnosticSeverity.Error, diagnosticMessage(error)))
          )

  private def toPluginFile(
      root: Path,
      path: Path,
      attrs: BasicFileAttributes,
      includeDisabled: Boolean
  ): Option[PluginFile] =
    PluginFile.classify(path).flatMap { case (kind, state) =>
      if state == PluginFileState.Disabled && !includeDisabled then None
      else
        Some(
          PluginFile(
            path = path,
            relativePath = root.relativize(path),
            kind = kind,
            state = state,
            sizeBytes = attrs.size(),
            modifiedMillis = attrs.lastModifiedTime().toMillis
          )
        )
    }

  private def diagnosticMessage(error: Throwable): String =
    Option(error.getMessage) match
      case Some(message) if message.nonEmpty => s"${error.getClass.getSimpleName}: $message"
      case _                                 => error.getClass.getSimpleName

  private def fileVisitCode(error: Throwable): DiagnosticCode =
    error match
      case _: NoSuchFileException => DiagnosticCode.MissingDuringScan
      case _                      => DiagnosticCode.FileVisitFailed

  private def pathBytes(path: Path): Int =
    path.toString.getBytes(StandardCharsets.UTF_8).length

private final class PluginScanProgress(progress: String => Unit):
  private var visited = 0
  private var matched = 0
  private var lastReportedVisited = -1
  private var lastReportedMatched = -1

  def visitedOne(): Unit =
    visited += 1

  def matchedOne(): Unit =
    matched += 1
    report()

  def report(force: Boolean = false): Unit =
    if force || visited - lastReportedVisited >= 500 || matched - lastReportedMatched >= 100 then
      lastReportedVisited = visited
      lastReportedMatched = matched
      progress(s"Scanning Plugins folder: $visited files visited, $matched plugin files found")
