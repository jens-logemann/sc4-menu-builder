package ch.jevans.sc4menu.managed

import java.nio.file.{Files, Path}
import java.time.Instant

/** Each method observes fresh filesystem evidence; phases intentionally do not share a cached snapshot. */
private[managed] final class ManagedProjectHealthOutputEvidence(
    exists: Path => Boolean,
    modifiedAt: Path => Instant
):
  def missingOutputFiles(outputFiles: Vector[Path]): Vector[Path] =
    outputFiles.filterNot(exists)

  def hasExistingOutput(outputFiles: Vector[Path]): Boolean =
    outputFiles.exists(exists)

  def existingOutputFiles(outputFiles: Vector[Path]): Vector[Path] =
    outputFiles.filter(exists)

  def latestExistingOutputModifiedAt(outputFiles: Vector[Path]): Option[Instant] =
    outputFiles
      .filter(exists)
      .flatMap(path =>
        try Some(modifiedAt(path))
        catch case _: Exception => None
      )
      .reduceOption((left, right) => if left.isAfter(right) then left else right)

private[managed] object ManagedProjectHealthOutputEvidence:
  val FileSystem: ManagedProjectHealthOutputEvidence = ManagedProjectHealthOutputEvidence(
    exists = path => Files.exists(path),
    modifiedAt = path => Files.getLastModifiedTime(path).toInstant
  )
