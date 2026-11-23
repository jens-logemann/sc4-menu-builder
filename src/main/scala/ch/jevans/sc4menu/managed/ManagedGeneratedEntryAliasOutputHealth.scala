package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.dbpf.{DbpfIndexReader, DbpfPropertyValue, DbpfWritableEntry, ExemplarPropertySnapshot}
import ch.jevans.sc4menu.menu.{GeneratedEntryAlias, GeneratedMenuButton}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import io.github.memo33.scdbpf.compat.strategy.throwExceptions
import io.github.memo33.scdbpf.{DbpfFile, Exemplar, Tgi}

import java.nio.file.{Files, Path}
import scala.util.control.NonFatal

final case class ManagedGeneratedEntryAliasOutputFindings(
    staleAliases: Int,
    extraAliases: Int,
    staleChangeIds: Set[String],
    diagnostics: Vector[String]
)

object ManagedGeneratedEntryAliasOutputFindings:
  val Empty: ManagedGeneratedEntryAliasOutputFindings =
    ManagedGeneratedEntryAliasOutputFindings(
      staleAliases = 0,
      extraAliases = 0,
      staleChangeIds = Set.empty,
      diagnostics = Vector.empty
    )

object ManagedGeneratedEntryAliasOutputHealth:
  private val Marker = "SC4 Menu Builder alias"
  private val InterestingProperties: Set[Int] =
    Set(
      Sc4SubmenuProperties.ExemplarId,
      Sc4SubmenuProperties.ExemplarName,
      Sc4SubmenuProperties.ItemSubmenuParentId,
      Sc4SubmenuProperties.ItemButtonClass,
      Sc4SubmenuProperties.ItemOrder
    )

  def evaluate(
      expectedAliases: Vector[ManagedGeneratedEntryAlias],
      outputFiles: Vector[Path]
  ): ManagedGeneratedEntryAliasOutputFindings =
    val existingOutputFiles = outputFiles.filter(Files.exists(_))
    if expectedAliases.isEmpty && existingOutputFiles.isEmpty then ManagedGeneratedEntryAliasOutputFindings.Empty
    else if existingOutputFiles.isEmpty then
      ManagedGeneratedEntryAliasOutputFindings(
        staleAliases = expectedAliases.size,
        extraAliases = 0,
        staleChangeIds = expectedAliases.map(_.changeId).toSet,
        diagnostics = Vector.empty
      )
    else
      val read = readOutput(existingOutputFiles)
      val expectedExemplars = expectedAliases.map(expected => expected -> expectedExemplar(expected.alias))
      val staleIds =
        expectedExemplars.collect {
          case (expected, Left(_)) => expected.changeId
          case (expected, Right(exemplar)) if read.aliases.get(expected.alias.entryTgi).forall(existing => !sameExemplar(existing, exemplar)) => expected.changeId
        }.toSet
      val expectedTgis = expectedAliases.map(_.alias.entryTgi).toSet
      val extraAliases = read.aliases.keySet.diff(expectedTgis).size
      val sourceDiagnostics = expectedExemplars.collect { case (expected, Left(message)) =>
        s"Could not evaluate generated alias ${expected.alias.entryTgi.display}: $message"
      }
      ManagedGeneratedEntryAliasOutputFindings(
        staleAliases = staleIds.size,
        extraAliases = extraAliases,
        staleChangeIds = staleIds,
        diagnostics = read.diagnostics ++ sourceDiagnostics
      )

  private def readOutput(outputFiles: Vector[Path]): OutputRead =
    val aliases = scala.collection.mutable.LinkedHashMap.empty[TgiKey, Exemplar]
    val diagnostics = Vector.newBuilder[String]

    outputFiles.foreach { output =>
      DbpfIndexReader.readExemplarSnapshotsDetailed(output, InterestingProperties) match
        case Right(resources) =>
          diagnostics ++= resources.failures.map(f => s"${f.diagnostic(output).message}: $output")
          val aliasTgis = resources.snapshots.filter(isGeneratedAlias).map(_.entryTgi).toSet
          if aliasTgis.nonEmpty then
            try
              DbpfFile
                .read(output.toFile)
                .entries
                .foreach { entry =>
                  val entryTgi = toKey(entry.tgi)
                  if aliasTgis.contains(entryTgi) then
                    aliases += entryTgi -> entry.toBufferedEntry.convertContentTo(Exemplar).content
                }
            catch
              case NonFatal(error) =>
                diagnostics += s"Could not read generated alias exemplars from $output: ${message(error)}"
        case Left(diagnostic) =>
          diagnostics += s"${diagnostic.message}: $output"
    }

    OutputRead(aliases.toMap, diagnostics.result())

  private def isGeneratedAlias(snapshot: ExemplarPropertySnapshot): Boolean =
    snapshot.entryTgi.tid == TgiKey.ExemplarType &&
      snapshot.entryTgi.gid != GeneratedMenuButton.ExemplarGroupId &&
      !snapshot.isCohort &&
      singleString(snapshot, Sc4SubmenuProperties.ExemplarName).exists(_.contains(Marker))

  private def expectedExemplar(alias: GeneratedEntryAlias): Either[String, Exemplar] =
    alias.writableEntries.flatMap { entries =>
      entries.collectFirst {
        case DbpfWritableEntry.NativeExemplar(entryTgi, exemplar) if entryTgi == alias.entryTgi => exemplar
      }.toRight(s"Generated alias ${alias.entryTgi.display} produced no native exemplar")
    }

  private def sameExemplar(left: Exemplar, right: Exemplar): Boolean =
    left.parent == right.parent &&
      left.isCohort == right.isCohort &&
      left.properties == right.properties

  private def singleString(snapshot: ExemplarPropertySnapshot, propertyId: Int): Option[String] =
    snapshot.property(propertyId).collect {
      case DbpfPropertyValue.Single(value) => value
    }

  private def toKey(tgi: Tgi): TgiKey =
    TgiKey(tgi.tid, tgi.gid, tgi.iid)

  private def message(error: Throwable): String =
    Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName)

  private final case class OutputRead(
      aliases: Map[TgiKey, Exemplar],
      diagnostics: Vector[String]
  )
