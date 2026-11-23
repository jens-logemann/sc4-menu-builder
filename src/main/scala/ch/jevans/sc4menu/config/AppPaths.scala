package ch.jevans.sc4menu.config

import java.nio.file.{Files, Path}
import scala.annotation.tailrec
import scala.util.Try

object AppPaths:
  val HomeProperty: String = "sc4.menu.builder.home"
  val HomeEnvironmentVariable: String = "SC4_MENU_BUILDER_HOME"

  lazy val baseDirectory: Path =
    configuredBaseDirectory
      .orElse(codeSourcePath.map(path => baseDirectoryFrom(path, userDirectory)))
      .getOrElse(userDirectory)
      .toAbsolutePath
      .normalize()

  def settingsFile: Path =
    baseDirectory.resolve("config").resolve("settings.properties")

  def logFile: Path =
    baseDirectory.resolve("logs").resolve("sc4-menu-builder.log")

  def cacheDirectory: Path =
    baseDirectory.resolve("cache")

  def baseDirectoryFrom(codeSource: Path, userDir: Path): Path =
    val source = codeSource.toAbsolutePath.normalize()
    val sourceDir =
      if Files.isRegularFile(source) then source.getParent
      else source

    findAncestorContaining(sourceDir, "build.sbt")
      .getOrElse(Option(sourceDir).getOrElse(userDir.toAbsolutePath.normalize()))

  private def configuredBaseDirectory: Option[Path] =
    sys.props
      .get(HomeProperty)
      .orElse(sys.env.get(HomeEnvironmentVariable))
      .map(_.trim)
      .filter(_.nonEmpty)
      .map(Path.of(_))

  private def codeSourcePath: Option[Path] =
    for
      source <- Option(getClass.getProtectionDomain).flatMap(domain => Option(domain.getCodeSource))
      location <- Option(source.getLocation)
      path <- Try(Path.of(location.toURI)).toOption
    yield path

  private def userDirectory: Path =
    Path.of(System.getProperty("user.dir", ".")).toAbsolutePath.normalize()

  @tailrec
  private def findAncestorContaining(start: Path, fileName: String): Option[Path] =
    if start == null then None
    else if Files.exists(start.resolve(fileName)) then Some(start)
    else findAncestorContaining(start.getParent, fileName)
