package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.TgiLookup
import ch.jevans.sc4menu.model.TgiKey

import java.nio.file.{Files, Path}

object GeneratedEntryAliasSourceLookup:
  final case class Attempt(source: String, path: Option[Path], usable: Boolean):
    def summary: String =
      val pathText = path.map(_.toString).getOrElse("not found")
      s"$source=$pathText/${if usable then "usable" else "unusable"}"

  final case class Result(path: Option[Path], attempts: Vector[Attempt]):
    def summary: String =
      attempts.map(_.summary).mkString("; ")

  def sourceFile(
      targetTgi: TgiKey,
      sourceRowPath: Option[Path],
      metadataLookup: Option[TgiLookup],
      currentLookup: Option[TgiLookup],
      coreLookup: () => Option[TgiLookup],
      loadPluginLookup: () => Option[TgiLookup],
      isRegularFile: Path => Boolean = Files.isRegularFile(_)
  ): Result =
    val attempts = Vector.newBuilder[Attempt]

    def candidate(source: String, path: Option[Path]): Option[Path] =
      val normalized = path.map(_.toAbsolutePath.normalize())
      val usable = normalized.exists(isRegularFile)
      attempts += Attempt(source, normalized, usable)
      normalized.filter(_ => usable)

    def lookup(source: String, value: Option[TgiLookup]): Option[Path] =
      candidate(source, value.flatMap(_.effectiveOccurrence(targetTgi)).map(_.file.path))

    val path =
      candidate("source-row", sourceRowPath)
        .orElse(lookup("plugin-metadata-index", metadataLookup))
        .orElse(lookup("loaded-plugin-analysis", currentLookup))
        .orElse(lookup("core-game-index", coreLookup()))
        .orElse(lookup("plugin-analysis-load", loadPluginLookup()))

    Result(path, attempts.result())
end GeneratedEntryAliasSourceLookup
