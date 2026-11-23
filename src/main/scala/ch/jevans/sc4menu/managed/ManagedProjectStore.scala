package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.util.{OutputWriteAdmission, PathSaveOrdering}
import java.io.{InputStream, OutputStream}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardCopyOption}
import java.security.MessageDigest
import java.util.Properties
import scala.util.control.NonFatal

final case class ManagedProjectLoad(
    project: ManagedMenuProject,
    path: Path,
    existed: Boolean,
    diagnostics: Vector[String]
)

object ManagedProjectStore:
  private val saveOrdering = PathSaveOrdering()
  val FileName = "sc4-menu-builder.project.properties"

  def defaultPath(outputFolder: Path): Path =
    outputFolder.resolve(FileName)

  def projectIdFor(outputFolder: Path): String =
    val normalized = outputFolder.toAbsolutePath.normalize().toString
    val digest = MessageDigest.getInstance("SHA-256")
    val bytes = digest.digest(normalized.getBytes(StandardCharsets.UTF_8))
    "project-" + bytes.take(8).map(byte => f"${byte & 0xff}%02x").mkString

  def loadOrCreate(outputFolder: Path): ManagedProjectLoad =
    val path = defaultPath(outputFolder)
    if Files.exists(path) then
      load(path) match
        case Right(project) =>
          ManagedProjectLoad(project.withDefaultExportSet(updateOutputFileName = false), path, existed = true, Vector.empty)
        case Left(error) =>
          ManagedProjectLoad(
            ManagedMenuProject.empty(projectIdFor(outputFolder)),
            path,
            existed = true,
            Vector(error)
          )
    else
      ManagedProjectLoad(
        ManagedMenuProject.empty(projectIdFor(outputFolder)),
        path,
        existed = false,
        Vector.empty
      )

  def load(path: Path): Either[String, ManagedMenuProject] =
    val props = Properties()
    var input: InputStream = null
    try
      input = Files.newInputStream(path)
      props.load(input)
      ManagedProjectCodec.decode(props)
    catch
      case NonFatal(error) =>
        Left(s"Could not read managed project file $path: ${message(error)}")
    finally
      if input != null then input.close()

  def save(project: ManagedMenuProject, path: Path): Either[String, Unit] =
    saveWithStore(project, path) { (props, output) =>
      props.store(output, "SC4 Menu Builder managed project")
    }

  private[sc4menu] def saveIfCurrent(project: ManagedMenuProject, path: Path,
      authority: ManagedProjectReplacementAuthority): Either[String, Unit] =
    saveWithStore(project, path, authority = Some(authority))((props, output) =>
      props.store(output, "SC4 Menu Builder managed project"))

  private[managed] def saveStaged(project: ManagedMenuProject, path: Path,
      permit: OutputWriteAdmission.shared.StagedWritePermit): Either[String, Unit] =
    saveWithStore(project, path, Some(permit))((props, output) => props.store(output, "SC4 Menu Builder managed project"))

  private[sc4menu] def saveWithStore(
      project: ManagedMenuProject,
      path: Path,
      permit: Option[OutputWriteAdmission.shared.StagedWritePermit] = None,
      authority: Option[ManagedProjectReplacementAuthority] = None,
      replace: (Path, Path) => Unit = moveIntoPlace
  )(store: (Properties, OutputStream) => Unit): Either[String, Unit] =
    OutputWriteAdmission.shared.reserveWrite(path, permit).flatMap { admission =>
      try saveAdmitted(project, path, authority, replace)(store)
      finally admission.close()
    }

  private def saveAdmitted(project: ManagedMenuProject, path: Path, authority: Option[ManagedProjectReplacementAuthority], replace: (Path, Path) => Unit)(
      store: (Properties, OutputStream) => Unit): Either[String, Unit] =
    val absolutePath = path.toAbsolutePath.normalize()
    val reservation = saveOrdering.reserve(absolutePath)
    var temp: Path = null
    try
      val props = ManagedProjectCodec.encode(project)
      val parent = absolutePath.getParent
      Option(parent).foreach(Files.createDirectories(_))
      temp = Files.createTempFile(parent, s".${absolutePath.getFileName}.", ".tmp")
      var output: OutputStream = null
      try
        output = Files.newOutputStream(temp)
        store(props, output)
      finally if output != null then output.close()
      // Root suppliers may block or bridge threads; never evaluate them under ordering locks.
      if !authority.forall(_.prepareReplacement()) then
        return Left(s"Managed project save origin changed before replacement: $path")
      if reservation.commitIfCurrent(() => authority match
          case Some(value) => value.replaceIfCurrent(() => replace(temp, absolutePath))
          case None => replace(temp, absolutePath); true) then
        temp = null
        Right(())
      else Left(s"Managed project save was superseded by a newer successful save or its session changed: $path")
    catch
      case NonFatal(error) =>
        Left(s"Could not save managed project file $path: ${message(error)}")
    finally
      try
        if temp != null then
          try Files.deleteIfExists(temp)
          catch case NonFatal(_) => ()
      finally reservation.close()

  private def moveIntoPlace(temp: Path, output: Path): Unit =
    try Files.move(temp, output, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
    catch case _: java.nio.file.AtomicMoveNotSupportedException =>
      Files.move(temp, output, StandardCopyOption.REPLACE_EXISTING)

  private def message(error: Throwable): String =
    Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName)
