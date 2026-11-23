package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.{DbpfIndexReader, DbpfPropertyValue}
import ch.jevans.sc4menu.model.{Hex, TgiKey}

import java.nio.file.Path

object ExemplarPropertyInspectCli:
  def main(args: Array[String]): Unit =
    val parts = args.toVector
    val firstTarget = parts.indexWhere(TgiKey.parseHex(_).isRight)
    if parts.isEmpty || firstTarget == 0 then
        println("Usage: runMain ch.jevans.sc4menu.ui.ExemplarPropertyInspectCli <dbpf-path> [tgi ...]")
    else
      val pathParts = if firstTarget < 0 then parts else parts.take(firstTarget)
      val targetParts = if firstTarget < 0 then Vector.empty else parts.drop(firstTarget)
      val targets = targetParts.flatMap(TgiKey.parseHex(_).toOption).toSet
      inspect(Path.of(pathParts.mkString(" ")), targets)

  private def inspect(path: Path, targets: Set[TgiKey]): Unit =
    println(s"DBPF: $path")
    DbpfIndexReader.readExemplarSnapshots(path, Set.empty) match
      case Right(snapshots) =>
        snapshots
          .filter(snapshot => targets.isEmpty || targets.contains(snapshot.entryTgi))
          .foreach { snapshot =>
            println(s"- ${if snapshot.isCohort then "Cohort" else "Exemplar"} ${snapshot.entryTgi.display}")
            println(s"  parent=${snapshot.parent.display}; ordinal=${snapshot.entryOrdinal}")
            snapshot.properties.toVector.sortBy(_._1).foreach { case (propertyId, value) =>
              println(s"  ${Hex.u32(propertyId)}=${display(value)}")
            }
          }
      case Left(diagnostic) =>
        println(s"Diagnostic: ${diagnostic.severity}/${diagnostic.code}: ${diagnostic.message}")

  private def display(value: DbpfPropertyValue): String =
    value match
      case DbpfPropertyValue.Single(atom)  => atom
      case DbpfPropertyValue.Multi(values) => values.mkString("[", ", ", "]")
