package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfWritableEntry, TgiLookup}
import ch.jevans.sc4menu.model.{Hex, ItemButtonClass, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.util.StableInstanceIds
import io.github.memo33.passera.unsigned.UInt
import io.github.memo33.scdbpf.compat.strategy.throwExceptions
import io.github.memo33.scdbpf.{DbpfFile, DbpfProperty, Exemplar, Tgi}

import java.nio.file.{Files, Path}
import java.util.Locale
import scala.util.control.NonFatal

final case class GeneratedEntryAliasSpec(
    sourceEntry: MenuEntryRef,
    sourceFile: Path,
    targetParentId: Int,
    itemOrder: Option[Int],
    labelHint: String,
    seed: Option[String] = None,
    sourceEntryOrdinal: Option[Int] = None
):
  def allocationSeed: String =
    seed.map(_.trim).filter(_.nonEmpty).getOrElse {
      Vector(
        sourceEntry.targetTgi.display,
        sourceFile.toString,
        sourceEntryOrdinal.map(_.toString).getOrElse(""),
        Hex.u32(targetParentId),
        labelHint
      ).mkString("|")
    }

final case class GeneratedEntryAliasReservations(tgis: Set[TgiKey] = Set.empty):
  def conflictsWith(candidate: TgiKey): Boolean =
    candidate.iid == 0 || tgis.contains(candidate)

final case class GeneratedEntryAlias(entryTgi: TgiKey, spec: GeneratedEntryAliasSpec):
  def entryRef: MenuEntryRef =
    MenuEntryRef(
      spec.sourceEntry.itemKind,
      PatchTargetReference(entryTgi.gid, entryTgi.iid),
      GeneratedEntryAlias.itemButtonClass(spec.sourceEntry)
    )

  def targetParentIdHex: String =
    Hex.u32(spec.targetParentId)

  def label: String =
    spec.labelHint.trim match
      case ""    => entryTgi.display
      case value => value

  def writableEntries: Either[String, Vector[DbpfWritableEntry]] =
    readSourceExemplar().map { source =>
      Vector(DbpfWritableEntry.NativeExemplar(entryTgi, patchedExemplar(source)))
    }

  def resolvingUnavailableSourceWith(lookup: TgiLookup): GeneratedEntryAlias =
    if Files.isRegularFile(spec.sourceFile) then this
    else
      lookup.prefetch(Set(spec.sourceEntry.targetTgi))
      val usableOccurrences =
        lookup
          .occurrences(spec.sourceEntry.targetTgi)
          .filter(occurrence => Files.isRegularFile(occurrence.file.path))
          .distinctBy(occurrence => occurrence.file.path.toAbsolutePath.normalize())
      val pathMatches = usableOccurrences.filter(occurrence => matchesPersistedSource(occurrence.file.path, occurrence.file.relativePath))
      val selected =
        pathMatches match
          case Vector(occurrence) => Some(occurrence)
          case Vector() if usableOccurrences.size == 1 => usableOccurrences.headOption
          case _ => None
      selected
        .map(_.file.path.toAbsolutePath.normalize())
        .map(path => copy(spec = spec.copy(sourceFile = path)))
        .getOrElse(this)

  private def matchesPersistedSource(absolutePath: Path, relativePath: Path): Boolean =
    val persisted = portablePathKey(spec.sourceFile)
    val absolute = portablePathKey(absolutePath)
    val relative = portablePathKey(relativePath)
    samePathOrSuffix(persisted, absolute) || samePathOrSuffix(persisted, relative)

  private def samePathOrSuffix(left: String, right: String): Boolean =
    left.nonEmpty && right.nonEmpty &&
      (left == right || left.endsWith(s"/$right") || right.endsWith(s"/$left"))

  private def portablePathKey(path: Path): String =
    path.toString
      .trim
      .replace('\\', '/')
      .split('/')
      .iterator
      .filter(_.nonEmpty)
      .mkString("/")
      .toLowerCase(Locale.ROOT)

  private def readSourceExemplar(): Either[String, Exemplar] =
    try
      val dbpf = DbpfFile.read(spec.sourceFile.toFile)
      val matching =
        dbpf.entries.toVector.zipWithIndex.filter { case (entry, _) =>
          GeneratedEntryAlias.toKey(entry.tgi) == spec.sourceEntry.targetTgi
        }
      val selected =
        spec.sourceEntryOrdinal match
          case Some(entryOrdinal) =>
            matching.find(_._2 == entryOrdinal).orElse(Option.when(matching.size == 1)(matching.head))
          case None =>
            matching.lastOption
      selected
        .toRight(
          spec.sourceEntryOrdinal match
            case Some(entryOrdinal) =>
              s"Could not find source exemplar ${spec.sourceEntry.targetTgi.display} at entry $entryOrdinal in ${spec.sourceFile}"
            case None =>
              s"Could not find source exemplar ${spec.sourceEntry.targetTgi.display} in ${spec.sourceFile}"
        )
        .map(_._1.toBufferedEntry.convertContentTo(Exemplar).content)
    catch
      case NonFatal(error) =>
        Left(s"Could not read source exemplar ${spec.sourceEntry.targetTgi.display} from ${spec.sourceFile}: ${message(error)}")

  private def patchedExemplar(source: Exemplar): Exemplar =
    val base =
      source.properties
        .updated(UInt(Sc4SubmenuProperties.ExemplarId), GeneratedEntryAlias.u32(entryTgi.iid))
        .updated(UInt(Sc4SubmenuProperties.ItemSubmenuParentId), GeneratedEntryAlias.u32(spec.targetParentId))
    val withButtonClass =
      GeneratedEntryAlias.itemButtonClass(spec.sourceEntry)
        .map(value => base.updated(UInt(Sc4SubmenuProperties.ItemButtonClass), GeneratedEntryAlias.u32(value)))
        .getOrElse(base)
    val withButtonId =
      if withButtonClass.contains(UInt(Sc4SubmenuProperties.ItemButtonId)) then
        withButtonClass.updated(UInt(Sc4SubmenuProperties.ItemButtonId), GeneratedEntryAlias.u32(entryTgi.iid))
      else withButtonClass
    val withOrder =
      spec.itemOrder
        .map(value => withButtonId.updated(UInt(Sc4SubmenuProperties.ItemOrder), GeneratedEntryAlias.u32(value)))
        .getOrElse(withButtonId)
    val diagnosticName =
      spec.labelHint.trim match
        case ""    => s"${entryTgi.display} (SC4 Menu Builder alias)"
        case value => s"$value (SC4 Menu Builder alias)"
    val withName =
      withOrder.updated(
        UInt(Sc4SubmenuProperties.ExemplarName),
        DbpfProperty(diagnosticName)(using DbpfProperty.ValueType.String)
      )

    source.copy(isCohort = false, properties = withName)

  private def message(error: Throwable): String =
    Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName)

object GeneratedEntryAlias:
  def allocate(spec: GeneratedEntryAliasSpec, reservations: GeneratedEntryAliasReservations): GeneratedEntryAlias =
    Iterator
      .iterate(0)(_ + 1)
      .map { attempt =>
        val iid = StableInstanceIds.stable(s"sc4-menu-builder-entry-alias|${spec.allocationSeed}|$attempt")
        spec.sourceEntry.targetTgi.copy(iid = iid)
      }
      .find(candidate => !reservations.conflictsWith(candidate))
      .map(tgi => GeneratedEntryAlias(tgi, spec))
      .getOrElse(throw IllegalStateException("Could not allocate generated entry alias TGI"))

  def itemButtonClass(entry: MenuEntryRef): Option[Int] =
    entry.buttonClass.orElse(
      entry.itemKind match
        case PatchedItemKind.Building => Some(ItemButtonClass.BuildingUnhiddenInSubmenu.id)
        case PatchedItemKind.Network  => Some(ItemButtonClass.NetworkItemInSubmenu.id)
        case PatchedItemKind.Flora    => Some(ItemButtonClass.FloraItemInSubmenu.id)
        case PatchedItemKind.Unknown  => None
    )

  private def u32(value: Int) =
    DbpfProperty(UInt(value))(using DbpfProperty.ValueType.Uint32)

  private def toKey(tgi: Tgi): TgiKey =
    TgiKey(tgi.tid, tgi.gid, tgi.iid)
