package ch.jevans.sc4menu.config

import java.nio.file.{Files, Path}

final case class ConfigPathIssue(label: String, path: Path, expected: String):
  def message: String = s"$label was not found: $path ($expected)"

object AppConfigPathValidator:
  def loadBlockingIssues(config: AppConfig): Vector[ConfigPathIssue] =
    Vector(
      directoryIssue("Plugins folder", config.pluginsFolder),
      config.gameDataFolder.flatMap(path => directoryIssue("Core game data folder", path)),
      config.localeDatFile.flatMap(path => fileIssue("Locale DAT file", path))
    ).flatten

  def formatIssues(issues: Vector[ConfigPathIssue]): String =
    issues.map(issue => s"- ${issue.message}").mkString(System.lineSeparator())

  private def directoryIssue(label: String, path: Path): Option[ConfigPathIssue] =
    Option.when(!Files.isDirectory(path))(ConfigPathIssue(label, path, "expected an existing folder"))

  private def fileIssue(label: String, path: Path): Option[ConfigPathIssue] =
    Option.when(!Files.isRegularFile(path))(ConfigPathIssue(label, path, "expected an existing file"))
