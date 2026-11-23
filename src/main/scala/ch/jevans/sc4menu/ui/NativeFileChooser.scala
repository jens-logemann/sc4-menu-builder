package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import java.awt.{Dialog, FileDialog, Frame, GraphicsEnvironment, Window}
import java.io.{File, FilenameFilter}
import java.nio.file.{Files, InvalidPathException, Path}
import java.util.Locale
import javax.swing.JFileChooser
import javax.swing.filechooser.FileNameExtensionFilter
import scala.util.control.NonFatal

object NativeFileChooser:
  final case class FileType(description: String, extensions: Vector[String]):
    val normalizedExtensions: Vector[String] =
      extensions.map(_.stripPrefix(".").toLowerCase(Locale.ROOT)).filter(_.nonEmpty).distinct

    def accepts(fileName: String): Boolean =
      val lower = fileName.toLowerCase(Locale.ROOT)
      normalizedExtensions.exists(extension => lower.endsWith(s".$extension"))

  final case class SaveSelection(path: Path, overwriteConfirmedByChooser: Boolean):
    def requiresToolOverwriteConfirmation: Boolean =
      Files.exists(path) && !overwriteConfirmedByChooser

  def PngImages: FileType = FileType(I18n.text("nativeFileChooser.fileType.pngImages"), Vector("png"))
  def ImageFiles: FileType = FileType(I18n.text("nativeFileChooser.fileType.images"), Vector("png", "jpg", "jpeg", "bmp"))
  def DbpfPackages: FileType = FileType(I18n.text("nativeFileChooser.fileType.dbpfPackages"), Vector("dat"))

  def openFile(
      owner: Window,
      title: String,
      fileType: Option[FileType] = None,
      initial: Option[Path] = None
  ): Option[Path] =
    chooseNativePath(owner, title, FileDialog.LOAD, fileType, initial)
      .getOrElse(chooseSwingFile(owner, title, JFileChooser.OPEN_DIALOG, JFileChooser.FILES_ONLY, fileType, initial))

  def saveFile(
      owner: Window,
      title: String,
      selectedFile: Path,
      fileType: Option[FileType] = None
  ): Option[Path] =
    saveFileSelection(owner, title, selectedFile, fileType).map(_.path)

  def saveFileSelection(
      owner: Window,
      title: String,
      selectedFile: Path,
      fileType: Option[FileType] = None
  ): Option[SaveSelection] =
    val initial = Some(selectedFile)
    lazy val swingSave =
      chooseSwingFile(owner, title, JFileChooser.SAVE_DIALOG, JFileChooser.FILES_ONLY, fileType, initial)
        .map(path => SaveSelection(path, overwriteConfirmedByChooser = false))
    if useNativeSaveDialog then chooseNativeSavePath(owner, title, fileType, initial).getOrElse(swingSave)
    else swingSave

  def chooseDirectory(owner: Window, title: String, initial: Option[Path] = None): Option[Path] =
    chooseNativeDirectory(owner, title, initial)
      .getOrElse(chooseSwingFile(owner, title, JFileChooser.OPEN_DIALOG, JFileChooser.DIRECTORIES_ONLY, None, initial))

  private def chooseNativeDirectory(owner: Window, title: String, initial: Option[Path]): Option[Option[Path]] =
    if !isMacOs then None
    else
      val property = "apple.awt.fileDialogForDirectories"
      val previous = Option(System.getProperty(property))
      try
        System.setProperty(property, "true")
        chooseNativePath(owner, title, FileDialog.LOAD, None, initial)
      finally
        previous match
          case Some(value) => System.setProperty(property, value)
          case None        => System.clearProperty(property)

  private def chooseNativePath(
      owner: Window,
      title: String,
      mode: Int,
      fileType: Option[FileType],
      initial: Option[Path]
  ): Option[Option[Path]] =
    if GraphicsEnvironment.isHeadless then None
    else
      try
        val dialog = nativeDialog(owner, title, mode)
        try
          configureInitialPath(dialog, initial)
          fileType.foreach { acceptedType =>
            dialog.setFilenameFilter(new FilenameFilter:
              override def accept(dir: File, name: String): Boolean =
                acceptedType.accepts(name)
            )
          }
          dialog.setVisible(true)
          Some(selectedPath(dialog))
        finally dialog.dispose()
      catch
        case NonFatal(_) => None

  private def chooseNativeSavePath(
      owner: Window,
      title: String,
      fileType: Option[FileType],
      initial: Option[Path]
  ): Option[Option[SaveSelection]] =
    chooseNativePath(owner, title, FileDialog.SAVE, fileType, initial).map(
      _.map(path => SaveSelection(path, overwriteConfirmedByChooser = nativeSaveDialogConfirmsOverwrite && Files.exists(path)))
    )

  private def nativeDialog(owner: Window, title: String, mode: Int): FileDialog =
    owner match
      case frame: Frame   => new FileDialog(frame, title, mode)
      case dialog: Dialog => new FileDialog(dialog, title, mode)
      case _              => new FileDialog(null.asInstanceOf[Frame], title, mode)

  private def configureInitialPath(dialog: FileDialog, initial: Option[Path]): Unit =
    initial.foreach { path =>
      val target =
        try path.toAbsolutePath
        catch case _: InvalidPathException => path
      if Files.isDirectory(target) then
        dialog.setDirectory(target.toString + File.separator)
      else
        Option(target.getParent).foreach(parent => dialog.setDirectory(parent.toString + File.separator))
        Option(target.getFileName).foreach(fileName => dialog.setFile(fileName.toString))
    }

  private def selectedPath(dialog: FileDialog): Option[Path] =
    Option(dialog.getFile).map { fileName =>
      Option(dialog.getDirectory) match
        case Some(directory) => Path.of(directory, fileName)
        case None            => Path.of(fileName)
    }

  private def chooseSwingFile(
      owner: Window,
      title: String,
      dialogType: Int,
      selectionMode: Int,
      fileType: Option[FileType],
      initial: Option[Path]
  ): Option[Path] =
    val chooser = JFileChooser()
    chooser.setDialogTitle(title)
    chooser.setDialogType(dialogType)
    chooser.setFileSelectionMode(selectionMode)
    initial.foreach { path =>
      val target =
        try path.toAbsolutePath
        catch case _: InvalidPathException => path
      if Files.isDirectory(target) then chooser.setCurrentDirectory(target.toFile)
      else
        Option(target.getParent).foreach(parent => chooser.setCurrentDirectory(parent.toFile))
        chooser.setSelectedFile(target.toFile)
    }
    fileType.foreach { acceptedType =>
      chooser.setFileFilter(FileNameExtensionFilter(acceptedType.description, acceptedType.normalizedExtensions*))
    }
    val result =
      if dialogType == JFileChooser.SAVE_DIALOG then chooser.showSaveDialog(owner)
      else chooser.showOpenDialog(owner)
    Option.when(result == JFileChooser.APPROVE_OPTION)(chooser.getSelectedFile.toPath)

  private def isMacOs: Boolean =
    isMacOsName(System.getProperty("os.name", ""))

  private def nativeSaveDialogConfirmsOverwrite: Boolean =
    nativeSaveDialogConfirmsOverwrite(System.getProperty("os.name", ""))

  private def useNativeSaveDialog: Boolean =
    useNativeSaveDialog(System.getProperty("os.name", ""))

  private[sc4menu] def useNativeSaveDialog(osName: String): Boolean =
    nativeSaveDialogConfirmsOverwrite(osName)

  private[sc4menu] def nativeSaveDialogConfirmsOverwrite(osName: String): Boolean =
    // AWT FileDialog does not expose an overwrite-prompt toggle. On macOS the native NSSavePanel
    // asks before returning an existing file, so the caller should not ask a second time.
    //
    // On Windows, FileDialog may also ask before returning an existing file, but Java does not
    // expose enough state to know that it happened. Use Swing save selection there so the SC4 Menu
    // Builder confirmation remains the only overwrite prompt.
    isMacOsName(osName)

  private def isMacOsName(osName: String): Boolean =
    osName.toLowerCase(Locale.ROOT).contains("mac")
end NativeFileChooser
