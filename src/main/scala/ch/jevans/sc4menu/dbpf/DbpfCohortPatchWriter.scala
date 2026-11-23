package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.model.TgiKey

import java.nio.file.Path

final case class DbpfCohortPatch(
    entryTgi: TgiKey,
    targetPairs: Vector[(Int, Int)],
    properties: Vector[DbpfWritableProperty]
)

enum DbpfWritableProperty:
  case U32Single(id: Int, value: Int)
  case U32Multi(id: Int, values: Vector[Int])
  case StringSingle(id: Int, value: String)

final case class DbpfWriteResult(output: Path, entryCount: Int)

object DbpfCohortPatchWriter:
  def write(output: Path, patches: Vector[DbpfCohortPatch]): Either[String, DbpfWriteResult] =
    DbpfPackageWriter.write(output, patches.map(DbpfWritableEntry.CohortPatch.apply))
