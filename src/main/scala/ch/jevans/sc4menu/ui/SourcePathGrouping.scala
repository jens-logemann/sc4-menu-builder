package ch.jevans.sc4menu.ui

import java.nio.file.Path
import java.util.Locale

object SourcePathGrouping:
  def normalized(path: Path): String =
    path.normalize().toString.toLowerCase(Locale.ROOT)

  def normalizedParent(path: Path): Option[String] =
    Option(path.normalize().getParent).map(normalized)

  def normalizedFolderKeys(path: Path): Set[String] =
    normalizedParent(path).toSet ++ normalizedSc4PacRoot(path).toSet

  def samePackage(left: Path, right: Path): Boolean =
    normalized(left) == normalized(right)

  def sameFolder(left: Path, right: Path): Boolean =
    normalizedFolderKeys(left).exists(normalizedFolderKeys(right).contains)

  private def normalizedSc4PacRoot(path: Path): Option[String] =
    val normalizedPath = path.normalize()
    val iterator = normalizedPath.iterator()
    var current: Path = normalizedPath.getRoot
    var found: Option[Path] = None
    while iterator.hasNext do
      val segment = iterator.next()
      current = if current == null then segment else current.resolve(segment)
      if segment.toString.toLowerCase(Locale.ROOT).endsWith(".sc4pac") then
        found = Some(current)
    found.map(normalized)
end SourcePathGrouping
