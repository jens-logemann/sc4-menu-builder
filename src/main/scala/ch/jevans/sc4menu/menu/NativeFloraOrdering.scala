package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfPackageIndex, ExemplarProperties, ExemplarPropertySnapshot, TgiLookup}
import ch.jevans.sc4menu.model.{ExemplarTypes, Sc4SubmenuProperties, TgiKey}

import java.nio.file.Path

/** Approximation of the native Flora service candidate vector used as a tie-breaker by SimCity 4. */
final case class NativeFloraOrdering(orderByTarget: Map[TgiKey, Long]):
  def orderKey(itemKind: PatchedItemKind, targetTgi: TgiKey): Option[Long] =
    itemKind match
      case PatchedItemKind.Flora => orderByTarget.get(targetTgi)
      case _                     => None

object NativeFloraOrdering:
  val Empty: NativeFloraOrdering =
    NativeFloraOrdering(Map.empty)

  def fromResolvedSnapshots(
      resolvedPackageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
      tgiIndex: TgiLookup
  ): NativeFloraOrdering =
    val keys =
      resolvedPackageSnapshots.flatMap { case (packageIndex, snapshots) =>
        val bucketCount =
          NativeResourceHashOrdering.bucketCountForCandidateCount(packageIndex.entryCount)
        val effectiveFlora =
          snapshots
            .filterNot(_.isCohort)
            .filter(isFlora)
            .filter(snapshot =>
              tgiIndex.effectiveOccurrence(snapshot.entryTgi).exists(occurrence =>
                occurrence.file.path == packageIndex.file.path &&
                occurrence.entryOrdinal == snapshot.entryOrdinal
              )
            )
            .sortBy(snapshot => nativeSourceOrder(snapshot.entryTgi, bucketCount, snapshot.entryOrdinal))

        effectiveFlora.zipWithIndex.map { case (snapshot, index) =>
          snapshot.entryTgi -> index.toLong
        }
      }.toMap

    NativeFloraOrdering(keys)

  def fromVanillaIndex(
      index: VanillaMenuEntryIndex,
      packageEntryCounts: Map[Path, Int] = Map.empty
  ): NativeFloraOrdering =
    val keys =
      index.allEntries
        .filter(_.itemKind == PatchedItemKind.Flora)
        .groupBy(_.sourcePath)
        .valuesIterator
        .flatMap(entries =>
          val bucketCount =
            NativeResourceHashOrdering.bucketCountForCandidateCount(
              packageEntryCounts.getOrElse(entries.head.sourcePath, entries.size)
            )
          entries
            .sortBy(entry => nativeSourceOrder(entry.targetTgi, bucketCount, entry.entryOrdinal))
            .zipWithIndex
            .map { case (entry, index) => entry.targetTgi -> index.toLong }
        )
        .toMap

    NativeFloraOrdering(keys)

  private def isFlora(snapshot: ExemplarPropertySnapshot): Boolean =
    ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ExemplarType)
      .contains(ExemplarTypes.Flora)

  private def nativeSourceOrder(tgi: TgiKey, bucketCount: Int, entryOrdinal: Int): (Long, Long, Long, Long, Long) =
    (
      NativeResourceHashOrdering.bucketIndex(tgi.iid, bucketCount),
      -entryOrdinal.toLong,
      MenuDisplayOrdering.unsigned(tgi.tid),
      MenuDisplayOrdering.unsigned(tgi.gid),
      MenuDisplayOrdering.unsigned(tgi.iid)
    )
