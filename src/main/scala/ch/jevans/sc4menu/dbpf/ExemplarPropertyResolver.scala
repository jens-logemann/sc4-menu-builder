package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.model.TgiKey

import scala.collection.mutable

/** Resolves effective exemplar properties by following parent-cohort TGIs through the load-order index. */
object ExemplarPropertyResolver:
  private val NoParent: TgiKey = TgiKey(0, 0, 0)

  def resolve(
      packageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
      tgiIndex: TgiLookup
  ): Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])] =
    val effectiveSnapshots = effectiveSnapshotsByTgi(packageSnapshots, tgiIndex)
    val effectiveMemo = mutable.Map.empty[TgiKey, ExemplarPropertySnapshot]

    def inheritedParent(parent: TgiKey, seen: Set[TgiKey]): Option[ExemplarPropertySnapshot] =
      if parent == NoParent || seen.contains(parent) then None
      else
        effectiveSnapshots
          .get(parent)
          .map(parentSnapshot =>
            effectiveMemo.getOrElseUpdate(parent, resolveOne(parentSnapshot, seen + parent))
          )

    def resolveOne(snapshot: ExemplarPropertySnapshot, seen: Set[TgiKey]): ExemplarPropertySnapshot =
      val inheritedProperties =
        inheritedParent(snapshot.parent, seen).map(_.properties).getOrElse(Map.empty)
      snapshot.copy(properties = inheritedProperties ++ snapshot.properties)

    packageSnapshots.map { case (packageIndex, snapshots) =>
      packageIndex -> snapshots.map(snapshot => resolveOne(snapshot, Set(snapshot.entryTgi)))
    }

  private def effectiveSnapshotsByTgi(
      packageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
      tgiIndex: TgiLookup
  ): Map[TgiKey, ExemplarPropertySnapshot] =
    val effective = Map.newBuilder[TgiKey, ExemplarPropertySnapshot]
    packageSnapshots.foreach { case (packageIndex, snapshots) =>
      snapshots.foreach { snapshot =>
        val isEffective =
          tgiIndex.effectiveOccurrence(snapshot.entryTgi).exists(occurrence =>
            occurrence.file.path == packageIndex.file.path &&
              occurrence.entryOrdinal == snapshot.entryOrdinal
          )
        if isEffective then effective += snapshot.entryTgi -> snapshot
      }
    }
    effective.result()
