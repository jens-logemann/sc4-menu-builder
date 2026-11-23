package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfPackageIndex, ExemplarProperties, ExemplarPropertySnapshot, TgiLookup, TgiOccurrence}
import ch.jevans.sc4menu.model.{ExemplarTypes, Sc4SubmenuProperties, TgiKey}

final case class CatalogLotSize(width: Int, depth: Int):
  def sortKey: (Int, Int, Int) =
    (width * depth, width, depth)

enum EntryBlockedReason:
  case UserHidden
  case MissingLotResourceKey
  case ZeroLotResourceKey
  case InvalidLotResource
  case EffectiveLotBinding

object EntryBlockedReason:
  def label(reason: EntryBlockedReason): String =
    reason match
      case EntryBlockedReason.UserHidden            => "blocked by legacy visibility flag"
      case EntryBlockedReason.MissingLotResourceKey => "blocked by missing Lot Resource Key"
      case EntryBlockedReason.ZeroLotResourceKey    => "blocked by zero Lot Resource Key"
      case EntryBlockedReason.InvalidLotResource    => "blocked by invalid Lot Resource Key"
      case EntryBlockedReason.EffectiveLotBinding   => "blocked by effective lot binding"

final case class CatalogLoadOrder(packageOrdinal: Int, entryOrdinal: Int):
  def before(other: CatalogLoadOrder): Boolean =
    packageOrdinal < other.packageOrdinal ||
      (packageOrdinal == other.packageOrdinal && entryOrdinal < other.entryOrdinal)

final case class CatalogLotBindingIndex(
    buildingIidsByLotResourceKey: Map[Int, Set[Int]],
    lotSizesByLotResourceKey: Map[Int, CatalogLotSize],
    effectiveBuildingIidsByLotResourceKey: Map[Int, Set[Int]] = Map.empty,
    invalidLotResourceKeys: Set[Int] = Set.empty,
    effectiveBuildingLoadOrderByTgi: Map[TgiKey, CatalogLoadOrder] = Map.empty,
    effectiveBuildingLoadOrderByLotResourceKey: Map[Int, Map[Int, CatalogLoadOrder]] = Map.empty,
    blockUnknownBuildingBindings: Boolean = true
):
  def blocks(entry: VanillaMenuEntry): Boolean =
    blockReason(entry).nonEmpty

  def blockReason(entry: VanillaMenuEntry): Option[EntryBlockedReason] =
    blockReasonForLotKeys(
      entry.itemKind,
      entry.targetTgi,
      entry.lotResourceKeys
    )

  def blocks(itemKind: PatchedItemKind, targetTgi: TgiKey, snapshot: ExemplarPropertySnapshot): Boolean =
    blockReason(itemKind, targetTgi, snapshot).nonEmpty

  def blockReason(
      itemKind: PatchedItemKind,
      targetTgi: TgiKey,
      snapshot: ExemplarPropertySnapshot
  ): Option[EntryBlockedReason] =
    blockReasonForLotKeys(
      itemKind,
      targetTgi,
      CatalogLotBindingIndex.lotResourceKeys(snapshot)
    )

  def blocks(itemKind: PatchedItemKind, targetTgi: TgiKey, lotResourceKeys: Vector[Int]): Boolean =
    blockReasonForLotKeys(itemKind, targetTgi, lotResourceKeys).nonEmpty

  private def blockReasonForLotKeys(
      itemKind: PatchedItemKind,
      targetTgi: TgiKey,
      lotResourceKeys: Vector[Int]
  ): Option[EntryBlockedReason] =
    val knownBuildingIids = knownBuildingIidsFor(lotResourceKeys)
    val lotBindingConflict = knownBuildingIids.nonEmpty && !knownBuildingIids.contains(targetTgi.iid)
    val laterLotAlias = lotBindingConflict && isLaterLotAlias(targetTgi, lotResourceKeys, knownBuildingIids)
    val invalidLotResource =
      lotResourceKeys.exists(key => key != 0 && invalidLotResourceKeys.contains(key))
    if itemKind != PatchedItemKind.Building then None
    else
      if lotResourceKeys.isEmpty then Option.when(blockUnknownBuildingBindings)(EntryBlockedReason.MissingLotResourceKey)
      else if lotResourceKeys.forall(_ == 0) then Option.when(blockUnknownBuildingBindings)(EntryBlockedReason.ZeroLotResourceKey)
      else if invalidLotResource then Option.when(blockUnknownBuildingBindings)(EntryBlockedReason.InvalidLotResource)
      else Option.when(lotBindingConflict && !laterLotAlias)(EntryBlockedReason.EffectiveLotBinding)

  def lotSizeFor(snapshot: ExemplarPropertySnapshot): Option[CatalogLotSize] =
    CatalogLotBindingIndex.lotResourceKeys(snapshot)
      .flatMap(lotSizesByLotResourceKey.get)
      .headOption

  private def knownBuildingIidsFor(lotResourceKeys: Vector[Int]): Set[Int] =
    lotResourceKeys
      .filter(_ != 0)
      .flatMap { key =>
        val lotObjectBuildingIids = buildingIidsByLotResourceKey.getOrElse(key, Set.empty)
        effectiveBuildingIidsByLotResourceKey.get(key) match
          case Some(effectiveBuildingIids) => lotObjectBuildingIids.filter(effectiveBuildingIids.contains)
          case None if effectiveBuildingIidsByLotResourceKey.isEmpty => lotObjectBuildingIids
          case None => Set.empty[Int]
      }
      .toSet

  private def isLaterLotAlias(targetTgi: TgiKey, lotResourceKeys: Vector[Int], knownBuildingIids: Set[Int]): Boolean =
    effectiveBuildingLoadOrderByTgi.get(targetTgi).exists { targetOrder =>
      val boundOrders =
        lotResourceKeys
          .filter(_ != 0)
          .flatMap { key =>
            val ordersByIid = effectiveBuildingLoadOrderByLotResourceKey.getOrElse(key, Map.empty)
            knownBuildingIids.toVector.flatMap(ordersByIid.get)
          }
          .distinct
      boundOrders.nonEmpty && boundOrders.forall(_.before(targetOrder))
    }

object CatalogLotBindingIndex:
  val Empty: CatalogLotBindingIndex = CatalogLotBindingIndex(Map.empty, Map.empty)
  val Unresolved: CatalogLotBindingIndex =
    CatalogLotBindingIndex(Map.empty, Map.empty, blockUnknownBuildingBindings = false)
  private val LotConfigurationGroup = 0xa8fbd372

  def fromSnapshots(
      packageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
      tgiIndex: TgiLookup
  ): CatalogLotBindingIndex =
    val effectiveSnapshotOccurrences =
      packageSnapshots.flatMap { case (packageIndex, snapshots) =>
        snapshots.filter { snapshot =>
          tgiIndex.effectiveOccurrence(snapshot.entryTgi).exists(occurrence =>
            occurrence.file.path == packageIndex.file.path &&
              occurrence.entryOrdinal == snapshot.entryOrdinal
          )
        }.flatMap(snapshot => tgiIndex.effectiveOccurrence(snapshot.entryTgi).map(snapshot -> _))
      }
    val effectiveSnapshots = effectiveSnapshotOccurrences.map(_._1)
    fromEffectiveSnapshots(
      effectiveSnapshots.filter(isLotConfiguration),
      effectiveBuildingIidsByLotResourceKey(effectiveSnapshots),
      effectiveBuildingLoadOrderByTgi(effectiveSnapshotOccurrences),
      effectiveBuildingLoadOrderByLotResourceKey(effectiveSnapshotOccurrences)
    )

  def fromEffectiveSnapshots(
      snapshots: Vector[ExemplarPropertySnapshot],
      effectiveBuildingIidsByLotResourceKey: Map[Int, Set[Int]] = Map.empty,
      effectiveBuildingLoadOrderByTgi: Map[TgiKey, CatalogLoadOrder] = Map.empty,
      effectiveBuildingLoadOrderByLotResourceKey: Map[Int, Map[Int, CatalogLoadOrder]] = Map.empty
  ): CatalogLotBindingIndex =
    val lotConfigurations = snapshots.filter(isLotConfiguration)
    val bindingsByLot =
      lotConfigurations.map(snapshot => snapshot.entryTgi.iid -> lotBuildingIids(snapshot)).toMap
    val bindings =
      bindingsByLot
        .flatMap { case (lotResourceKey, buildingIids) =>
          Option.when(buildingIids.nonEmpty)(lotResourceKey -> buildingIids)
        }
        .groupMapReduce(_._1)(_._2)(_ ++ _)

    val sizes =
      lotConfigurations
        .flatMap(snapshot => lotSize(snapshot).map(snapshot.entryTgi.iid -> _))
        .toMap
    val invalidLotResourceKeys =
      bindingsByLot.keySet.diff(sizes.keySet).filter(key => bindingsByLot.getOrElse(key, Set.empty).isEmpty)

    CatalogLotBindingIndex(
      bindings,
      sizes,
      effectiveBuildingIidsByLotResourceKey,
      invalidLotResourceKeys,
      effectiveBuildingLoadOrderByTgi,
      effectiveBuildingLoadOrderByLotResourceKey
    )

  private def isLotConfiguration(snapshot: ExemplarPropertySnapshot): Boolean =
    snapshot.entryTgi.gid == LotConfigurationGroup ||
      ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ExemplarType)
        .contains(ExemplarTypes.LotConfiguration)

  private def isBuildingExemplar(snapshot: ExemplarPropertySnapshot): Boolean =
    ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ExemplarType)
      .contains(ExemplarTypes.Building)

  private def effectiveBuildingIidsByLotResourceKey(
      snapshots: Vector[ExemplarPropertySnapshot]
  ): Map[Int, Set[Int]] =
    snapshots
      .filter(isBuildingExemplar)
      .flatMap(snapshot => lotResourceKeys(snapshot).filter(_ != 0).map(_ -> snapshot.entryTgi.iid))
      .groupMapReduce(_._1)(entry => Set(entry._2))(_ ++ _)

  private def effectiveBuildingLoadOrderByTgi(
      snapshots: Vector[(ExemplarPropertySnapshot, TgiOccurrence)]
  ): Map[TgiKey, CatalogLoadOrder] =
    snapshots
      .filter { case (snapshot, _) => isBuildingExemplar(snapshot) }
      .map { case (snapshot, occurrence) =>
        snapshot.entryTgi -> CatalogLoadOrder(occurrence.packageOrdinal, occurrence.entryOrdinal)
      }
      .toMap

  private def effectiveBuildingLoadOrderByLotResourceKey(
      snapshots: Vector[(ExemplarPropertySnapshot, TgiOccurrence)]
  ): Map[Int, Map[Int, CatalogLoadOrder]] =
    snapshots
      .filter { case (snapshot, _) => isBuildingExemplar(snapshot) }
      .flatMap { case (snapshot, occurrence) =>
        val order = CatalogLoadOrder(occurrence.packageOrdinal, occurrence.entryOrdinal)
        lotResourceKeys(snapshot).filter(_ != 0).map(_ -> (snapshot.entryTgi.iid -> order))
      }
      .groupMap(_._1)(_._2)
      .view
      .mapValues(_.toMap)
      .toMap

  private def lotBuildingIids(snapshot: ExemplarPropertySnapshot): Set[Int] =
    Sc4SubmenuProperties.LotObjectProperties
      .flatMap(propertyId => ExemplarProperties.valueGroups(snapshot, propertyId))
      .flatMap(parseBuildingLotObject)

  private def parseBuildingLotObject(values: Vector[String]): Option[Int] =
    val parsed = values.flatMap(ExemplarProperties.parseU32)
    Option.when(parsed.size >= 13 && parsed.headOption.contains(0))(parsed.last)

  private def lotSize(snapshot: ExemplarPropertySnapshot): Option[CatalogLotSize] =
    val values = ExemplarProperties.values(snapshot, Sc4SubmenuProperties.LotConfigSize).flatMap(parseNaturalInt)
    for
      width <- values.lift(0)
      depth <- values.lift(1)
    yield CatalogLotSize(width, depth)

  private def parseNaturalInt(value: String): Option[Int] =
    value.toIntOption.orElse(ExemplarProperties.parseU32(value))

  def lotResourceKeys(snapshot: ExemplarPropertySnapshot): Vector[Int] =
    ExemplarProperties.u32Values(snapshot, Sc4SubmenuProperties.LotResourceKey).distinct

  def userVisible(snapshot: ExemplarPropertySnapshot): Option[Boolean] =
    ExemplarProperties.firstBoolean(snapshot, Sc4SubmenuProperties.UserVisible)
