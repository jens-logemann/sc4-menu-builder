package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.util.OutputWriteAdmission
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import io.github.memo33.passera.unsigned.UInt
import io.github.memo33.scdbpf.compat.strategy.throwExceptions
import io.github.memo33.scdbpf.{BufferedEntry, DbpfEntry, DbpfFile, DbpfProperty, Exemplar, LText, RawType, Tgi}

import java.nio.file.{Files, Path, StandardCopyOption}
import scala.collection.mutable
import scala.util.control.NonFatal

final case class DbpfLTextResource(entryTgi: TgiKey, text: String)
final case class DbpfPngResource(entryTgi: TgiKey, bytes: Array[Byte])
final case class DbpfExemplarResource(
    entryTgi: TgiKey,
    parent: TgiKey,
    isCohort: Boolean,
    properties: Vector[DbpfWritableProperty]
)

enum DbpfWritableEntry:
  case CohortPatch(patch: DbpfCohortPatch)
  case Exemplar(resource: DbpfExemplarResource)
  case NativeExemplar(entryTgi: TgiKey, exemplar: io.github.memo33.scdbpf.Exemplar)
  case LText(resource: DbpfLTextResource)
  case Png(resource: DbpfPngResource)

object DbpfPackageWriter:
  def write(output: Path, entries: Vector[DbpfWritableEntry]): Either[String, DbpfWriteResult] =
    val duplicates = duplicateTgis(entries)
    if duplicates.nonEmpty then
      Left(s"Could not write DBPF package: duplicate output TGI${if duplicates.size == 1 then "" else "s"}: ${duplicates.map(_.display).mkString(", ")}")
    else
      writeAtomically(output, entries.size)(temp => DbpfFile.write(entries.map(bufferedEntry), temp.toFile))

  private[sc4menu] def writeAtomically(output: Path, entryCount: Int)(encode: Path => Unit): Either[String, DbpfWriteResult] =
    OutputWriteAdmission.shared.reserveWrite(output).flatMap { admission =>
      try writeAdmitted(output, entryCount)(encode)
      finally admission.close()
    }

  private def writeAdmitted(output: Path, entryCount: Int)(encode: Path => Unit): Either[String, DbpfWriteResult] =
    try
      Files.createDirectories(output.toAbsolutePath.getParent)
      val temp = Files.createTempFile(output.toAbsolutePath.getParent, output.getFileName.toString, ".tmp")
      try
        encode(temp)
        moveIntoPlace(temp, output)
        Right(DbpfWriteResult(output, entryCount))
      catch
        case NonFatal(error) =>
          Files.deleteIfExists(temp)
          Left(s"Could not write DBPF package: ${message(error)}")
    catch
      case NonFatal(error) =>
        Left(s"Could not prepare DBPF output path: ${message(error)}")

  private def duplicateTgis(entries: Vector[DbpfWritableEntry]): Vector[TgiKey] =
    val counts = mutable.LinkedHashMap.empty[TgiKey, Int]
    entries.foreach { entry =>
      val tgi = entryTgi(entry)
      counts.update(tgi, counts.getOrElse(tgi, 0) + 1)
    }
    counts.iterator.collect { case (tgi, count) if count > 1 => tgi }.toVector

  private def entryTgi(entry: DbpfWritableEntry): TgiKey =
    entry match
      case DbpfWritableEntry.CohortPatch(patch)               => patch.entryTgi
      case DbpfWritableEntry.Exemplar(resource)               => resource.entryTgi
      case DbpfWritableEntry.NativeExemplar(entryTgi, _)      => entryTgi
      case DbpfWritableEntry.LText(resource)                  => resource.entryTgi
      case DbpfWritableEntry.Png(resource)                    => resource.entryTgi

  private def bufferedEntry(entry: DbpfWritableEntry): DbpfEntry =
    entry match
      case DbpfWritableEntry.CohortPatch(patch) =>
        BufferedEntry(
          toTgi(patch.entryTgi),
          Exemplar(
            Tgi(0, 0, 0),
            isCohort = true,
            patchProperties(patch)
          ),
          compressed = false
        )
      case DbpfWritableEntry.Exemplar(resource) =>
        BufferedEntry(
          toTgi(resource.entryTgi),
          Exemplar(
            toTgi(resource.parent),
            isCohort = resource.isCohort,
            writableProperties(resource.properties)
          ),
          compressed = false
        )
      case DbpfWritableEntry.NativeExemplar(entryTgi, nativeExemplar) =>
        BufferedEntry(
          toTgi(entryTgi),
          nativeExemplar,
          compressed = false
        )
      case DbpfWritableEntry.LText(resource) =>
        BufferedEntry(
          toTgi(resource.entryTgi),
          LText(resource.text),
          compressed = false
        )
      case DbpfWritableEntry.Png(resource) =>
        BufferedEntry(
          toTgi(resource.entryTgi),
          RawType(resource.bytes),
          compressed = false
        )

  private def patchProperties(patch: DbpfCohortPatch) =
    val targetValues = patch.targetPairs.flatMap { case (groupId, instanceId) => Vector(groupId, instanceId) }
    val allProperties =
      DbpfWritableProperty.U32Multi(
        Sc4SubmenuProperties.ExemplarPatchTargets,
        targetValues
      ) +: patch.properties

    writableProperties(allProperties)

  private def writableProperties(properties: Vector[DbpfWritableProperty]) =
    properties.map {
      case DbpfWritableProperty.U32Single(id, value) =>
        UInt(id) -> DbpfProperty(UInt(value))(using DbpfProperty.ValueType.Uint32)
      case DbpfWritableProperty.U32Multi(id, values) =>
        UInt(id) -> DbpfProperty(values.map(UInt(_)))(using DbpfProperty.ValueType.Uint32)
      case DbpfWritableProperty.StringSingle(id, value) =>
        UInt(id) -> DbpfProperty(value)(using DbpfProperty.ValueType.String)
    }

  private def toTgi(key: TgiKey): Tgi =
    Tgi(key.tid, key.gid, key.iid)

  private def moveIntoPlace(temp: Path, output: Path): Unit =
    try Files.move(temp, output, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
    catch case _: java.nio.file.AtomicMoveNotSupportedException =>
      Files.move(temp, output, StandardCopyOption.REPLACE_EXISTING)

  private def message(error: Throwable): String =
    Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName)
