package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import java.awt.Desktop
import java.nio.file.{Files, Path}
import scala.util.control.NonFatal

object SystemFileManager:
  def openContainingFolder(file: Path): Either[String, Unit] =
    val folder = containingFolder(file)
    if folder.isEmpty then Left(I18n.text("systemFileManager.error.noContainingFolder", file.toString))
    else if !Files.exists(folder.get) then Left(I18n.text("systemFileManager.error.folderMissing", folder.get.toString))
    else if !Desktop.isDesktopSupported then Left(I18n.text("systemFileManager.error.desktopUnavailable"))
    else
      val desktop = Desktop.getDesktop
      if !desktop.isSupported(Desktop.Action.OPEN) then Left(I18n.text("systemFileManager.error.openUnsupported"))
      else
        try
          desktop.open(folder.get.toFile)
          Right(())
        catch
          case NonFatal(error) =>
            Left(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))

  private def containingFolder(path: Path): Option[Path] =
    if Files.isDirectory(path) then Some(path)
    else Option(path.getParent)
end SystemFileManager
