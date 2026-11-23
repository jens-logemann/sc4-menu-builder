package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfPackageIndex, ExemplarProperties, ExemplarPropertySnapshot, TgiLookup}
import ch.jevans.sc4menu.model.{ExemplarTypes, Sc4SubmenuProperties, TgiKey}

/** Approximation of the native building catalog candidate enumeration used as a tie-breaker by SimCity 4. */
final case class NativeBuildingOrdering(buildingCount: Int, bucketCount: Int):
  def orderKey(itemKind: PatchedItemKind, targetTgi: TgiKey): Option[Long] =
    itemKind match
      case PatchedItemKind.Building if bucketCount > 0 => Some(candidateBucket(targetTgi))
      case _                                           => None

  def candidateBucket(targetTgi: TgiKey): Long =
    NativeResourceHashOrdering.bucketIndex(targetTgi.iid, bucketCount)

object NativeBuildingOrdering:
  def fromResolvedSnapshots(
      resolvedPackageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
      tgiIndex: TgiLookup
  ): NativeBuildingOrdering =
    val buildingIds =
      resolvedPackageSnapshots.flatMap { case (packageIndex, snapshots) =>
        snapshots.iterator
          .filterNot(_.isCohort)
          .filter(isBuilding)
          .filter(snapshot =>
            tgiIndex.effectiveOccurrence(snapshot.entryTgi).exists(occurrence =>
              occurrence.file.path == packageIndex.file.path &&
                occurrence.entryOrdinal == snapshot.entryOrdinal
            )
          )
          .map(snapshot => snapshot.entryTgi.iid)
      }.distinct

    NativeBuildingOrdering(
      buildingCount = buildingIds.size,
      bucketCount = bucketCountForBuildingCount(buildingIds.size)
    )

  def fromVanillaIndex(index: VanillaMenuEntryIndex): NativeBuildingOrdering =
    val buildingIds =
      index.allEntries
        .iterator
        .filter(_.itemKind == PatchedItemKind.Building)
        .map(_.targetTgi.iid)
        .toSet
    NativeBuildingOrdering(
      buildingCount = buildingIds.size,
      bucketCount = bucketCountForBuildingCount(buildingIds.size)
    )

  def bucketCountForBuildingCount(buildingCount: Int): Int =
    NativeResourceHashOrdering.bucketCountForCandidateCount(buildingCount)

  private def isBuilding(snapshot: ExemplarPropertySnapshot): Boolean =
    ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ExemplarType)
      .contains(ExemplarTypes.Building)

  val Empty: NativeBuildingOrdering =
    NativeBuildingOrdering(0, bucketCountForBuildingCount(0))
