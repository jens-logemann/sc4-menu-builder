package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.{TgiLookup, TgiOccurrence}
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.model.TgiKey

import java.nio.file.Path

final case class TgiOverrideDetails(overrides: Vector[Path], overwrittenBy: Vector[Path]):
  def isEmpty: Boolean =
    overrides.isEmpty && overwrittenBy.isEmpty

  def detailLines: Vector[String] =
    Vector(
      Option.when(overrides.nonEmpty)(I18n.text("details.fact.overrides", formatPaths(overrides))),
      Option.when(overwrittenBy.nonEmpty)(I18n.text("details.fact.overwrittenBy", formatPaths(overwrittenBy)))
    ).flatten

  private def formatPaths(paths: Vector[Path]): String =
    paths.map(_.toString).mkString("; ")

object TgiOverrideDetails:
  val Empty: TgiOverrideDetails =
    TgiOverrideDetails(Vector.empty, Vector.empty)

  def fromLookup(
      lookup: TgiLookup,
      tgi: TgiKey,
      currentPath: Option[Path],
      currentLoadOrder: Option[(Int, Int)]
  ): TgiOverrideDetails =
    val occurrences = lookup.occurrences(tgi)
    if occurrences.size <= 1 then Empty
    else
      currentIndex(occurrences, currentPath, currentLoadOrder)
        .map { index =>
          TgiOverrideDetails(
            overrides = distinctDisplayPaths(occurrences.take(index)),
            overwrittenBy = distinctDisplayPaths(occurrences.drop(index + 1))
          )
        }
        .getOrElse(Empty)

  private def currentIndex(
      occurrences: Vector[TgiOccurrence],
      currentPath: Option[Path],
      currentLoadOrder: Option[(Int, Int)]
  ): Option[Int] =
    currentLoadOrder
      .flatMap(loadOrder => indexWhere(occurrences, _.loadOrderKey == loadOrder))
      .orElse(currentPath.flatMap(path => indexWhere(occurrences, matchesPath(_, path), preferLast = true)))

  private def indexWhere(
      occurrences: Vector[TgiOccurrence],
      predicate: TgiOccurrence => Boolean,
      preferLast: Boolean = false
  ): Option[Int] =
    val index =
      if preferLast then occurrences.lastIndexWhere(predicate)
      else occurrences.indexWhere(predicate)
    Option.when(index >= 0)(index)

  private def matchesPath(occurrence: TgiOccurrence, path: Path): Boolean =
    val normalized = path.normalize()
    val relative = occurrence.file.relativePath.normalize()
    val absolute = occurrence.file.path.normalize()
    relative == normalized ||
      absolute == normalized ||
      (!normalized.isAbsolute && absolute.endsWith(normalized)) ||
      (normalized.isAbsolute && normalized.endsWith(relative))

  private def distinctDisplayPaths(occurrences: Vector[TgiOccurrence]): Vector[Path] =
    occurrences
      .map(_.file.relativePath.normalize())
      .distinct
end TgiOverrideDetails
