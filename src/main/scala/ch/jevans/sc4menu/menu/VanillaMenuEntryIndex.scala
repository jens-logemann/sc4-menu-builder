package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.DbpfResourceSnapshots
import ch.jevans.sc4menu.dbpf.{DbpfIndexReader, DbpfPackageIndex, DbpfPropertyValue, ExemplarProperties, ExemplarPropertyResolver, ExemplarPropertySnapshot, TgiLookup}
import ch.jevans.sc4menu.model.{ExemplarTypes, ItemButtonClass, ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFileState, ScanDiagnostic}
import ch.jevans.sc4menu.util.{ParallelTasks, Parallelism}

import java.nio.file.Path

final case class VanillaMenuEntry(
    parentId: String,
    itemKind: PatchedItemKind,
    placement: VanillaMenuPlacement,
    targetTgi: TgiKey,
    sourcePath: Path,
    sourceFile: Path,
    sourceState: PluginFileState,
    sourcePropertyId: Int,
    displayProperties: Map[Int, DbpfPropertyValue],
    entryOrdinal: Int,
    userVisible: Option[Boolean] = None,
    blockedReason: Option[EntryBlockedReason] = None
):
  def sourceLabel: String =
    placement.source match
      case VanillaMenuPlacementSource.ItemSubmenu         => "vanilla item submenu"
      case VanillaMenuPlacementSource.OccupantGroups      => "vanilla occupant group"
      case VanillaMenuPlacementSource.BuildingSubmenus    => "building submenu property"
      case VanillaMenuPlacementSource.ItemSubmenuParentId => "item submenu parent property"
      case VanillaMenuPlacementSource.FloraCatalog        => "vanilla flora catalog"
      case VanillaMenuPlacementSource.ToolCatalogGroup    => "tool catalog group"
      case VanillaMenuPlacementSource.ImplicitSubmenuCategory =>
        "implicit submenu category"

  def lotResourceKeys: Vector[Int] =
    displayProperties
      .get(Sc4SubmenuProperties.LotResourceKey)
      .toVector
      .flatMap(ExemplarProperties.values)
      .flatMap(ExemplarProperties.parseU32)

final case class VanillaMenuEntryIndex(
    entries: Vector[VanillaMenuEntry],
    overwrittenEntries: Vector[VanillaMenuEntry],
    blockedEntries: Vector[VanillaMenuEntry],
    diagnostics: Vector[ScanDiagnostic]
):
  def size: Int = entries.size

  def allEntries: Vector[VanillaMenuEntry] =
    entries ++ overwrittenEntries ++ blockedEntries

  def entriesForParent(parentId: String): Vector[VanillaMenuEntry] =
    entriesByParentId.getOrElse(parentId, Vector.empty)

  def overwrittenEntriesForParent(parentId: String): Vector[VanillaMenuEntry] =
    overwrittenEntriesByParentId.getOrElse(parentId, Vector.empty)

  def blockedEntriesForParent(parentId: String): Vector[VanillaMenuEntry] =
    blockedEntriesByParentId.getOrElse(parentId, Vector.empty)

  def distinctParentIds: Set[String] =
    entriesByParentId.keySet

  def matchingTargets(targets: Set[TgiKey]): VanillaMenuEntryIndex =
    if targets.isEmpty then VanillaMenuEntryIndex.Empty
    else
      copy(
        entries = entries.filter(entry => targets.contains(entry.targetTgi)),
        overwrittenEntries = overwrittenEntries.filter(entry => targets.contains(entry.targetTgi)),
        blockedEntries = blockedEntries.filter(entry => targets.contains(entry.targetTgi)),
        diagnostics = Vector.empty
      )

  def withoutTargets(targets: Set[TgiKey]): VanillaMenuEntryIndex =
    if targets.isEmpty then this
    else
      copy(
        entries = entries.filterNot(entry => targets.contains(entry.targetTgi)),
        overwrittenEntries = overwrittenEntries.filterNot(entry => targets.contains(entry.targetTgi)),
        blockedEntries = blockedEntries.filterNot(entry => targets.contains(entry.targetTgi))
      )

  def reclassify(
      tgiIndex: TgiLookup,
      lotBindingIndex: CatalogLotBindingIndex = CatalogLotBindingIndex.Empty
  ): VanillaMenuEntryIndex =
    val candidates = allEntries.distinct
    val (effective, overwritten) = candidates.partition(VanillaMenuEntryIndex.isEffective(_, tgiIndex))
    val effectiveWithBlockState =
      effective.map(entry => entry.copy(blockedReason = lotBindingIndex.blockReason(entry)))
    val (blocked, active) = effectiveWithBlockState.partition(_.blockedReason.nonEmpty)
    copy(entries = active, overwrittenEntries = overwritten, blockedEntries = blocked)

  lazy val entriesByParentId: Map[String, Vector[VanillaMenuEntry]] =
    entries
      .groupBy(_.parentId)
      .view
      .mapValues(_.sortBy(entry => (entry.sourceLabel, entry.targetTgi.display, entry.sourceFile.toString)))
      .toMap

  lazy val overwrittenEntriesByParentId: Map[String, Vector[VanillaMenuEntry]] =
    overwrittenEntries
      .groupBy(_.parentId)
      .view
      .mapValues(_.sortBy(entry => (entry.sourceLabel, entry.targetTgi.display, entry.sourceFile.toString)))
      .toMap

  lazy val blockedEntriesByParentId: Map[String, Vector[VanillaMenuEntry]] =
    blockedEntries
      .groupBy(_.parentId)
      .view
      .mapValues(_.sortBy(entry => (entry.sourceLabel, entry.targetTgi.display, entry.sourceFile.toString)))
      .toMap

object VanillaMenuEntryIndex:
  val Empty: VanillaMenuEntryIndex = VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty)

  private def isEffective(entry: VanillaMenuEntry, tgiIndex: TgiLookup): Boolean =
    tgiIndex.effectiveOccurrence(entry.targetTgi).exists(occurrence =>
      occurrence.file.path == entry.sourcePath &&
        occurrence.entryOrdinal == entry.entryOrdinal
    )

final class VanillaMenuEntryIndexer(parallelism: Int = VanillaMenuEntryIndexer.defaultParallelism):
  def index(packages: Vector[DbpfPackageIndex], tgiIndex: TgiLookup): VanillaMenuEntryIndex =
    val candidates = packages.filter(_.hasKind(ResourceKind.Exemplar))
    val snapshotResults =
      if parallelism <= 1 || candidates.size <= 1 then indexSequential(candidates)
      else indexParallel(candidates)

    val packageSnapshots = snapshotResults.collect { case Right((pkg, value)) => pkg -> value.snapshots }
    val diagnostics = snapshotResults.collect { case Left(diagnostic) => diagnostic } ++
      snapshotResults.collect { case Right((pkg, value)) => value.failures.map(_.diagnostic(pkg.file.path)) }.flatten
    val index = indexSnapshots(packageSnapshots, tgiIndex)
    index.copy(diagnostics = diagnostics ++ index.diagnostics)

  def indexSnapshots(
      packageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
      tgiIndex: TgiLookup,
      lotBindingIndex: CatalogLotBindingIndex = CatalogLotBindingIndex.Empty
  ): VanillaMenuEntryIndex =
    val resolvedPackageSnapshots = ExemplarPropertyResolver.resolve(packageSnapshots, tgiIndex)
    indexResolvedSnapshots(resolvedPackageSnapshots, tgiIndex, lotBindingIndex)

  def indexResolvedSnapshots(
      resolvedPackageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
      tgiIndex: TgiLookup,
      lotBindingIndex: CatalogLotBindingIndex = CatalogLotBindingIndex.Empty
  ): VanillaMenuEntryIndex =
    val results =
      resolvedPackageSnapshots.map { case (packageIndex, snapshots) =>
        Right(
          VanillaMenuEntryIndexer.entriesFromSnapshots(
            sourcePath = packageIndex.file.path,
            sourceFile = packageIndex.file.relativePath,
            sourceState = packageIndex.file.state,
            snapshots = snapshots,
            isEffective = snapshot =>
              tgiIndex.effectiveOccurrence(snapshot.entryTgi).exists(occurrence =>
                occurrence.file.path == packageIndex.file.path &&
                  occurrence.entryOrdinal == snapshot.entryOrdinal
              ),
            lotBindingIndex = lotBindingIndex
          )
        )
      }
    VanillaMenuEntryIndexer.fromEntryStateResults(results)

  private def indexSequential(
      packages: Vector[DbpfPackageIndex]
  ): Vector[Either[ScanDiagnostic, (DbpfPackageIndex, DbpfResourceSnapshots[ExemplarPropertySnapshot])]] =
    packages.map(indexOne)

  private def indexParallel(
      packages: Vector[DbpfPackageIndex]
  ): Vector[Either[ScanDiagnostic, (DbpfPackageIndex, DbpfResourceSnapshots[ExemplarPropertySnapshot])]] =
    ParallelTasks.mapOrdered(packages, parallelism)(indexOne)

  private def indexOne(
      packageIndex: DbpfPackageIndex
  ): Either[ScanDiagnostic, (DbpfPackageIndex, DbpfResourceSnapshots[ExemplarPropertySnapshot])] =
    DbpfIndexReader.readExemplarSnapshotsDetailed(packageIndex.file.path, VanillaMenuEntryIndexer.InterestingProperties) match
      case Right(snapshots)  => Right(packageIndex -> snapshots)
      case Left(diagnostic) =>
        Left(diagnostic)

object VanillaMenuEntryIndexer:
  val defaultParallelism: Int =
    Parallelism.defaultDbpfParallelism

  enum EntryState:
    case Active(entry: VanillaMenuEntry)
    case Overwritten(entry: VanillaMenuEntry)
    case Blocked(entry: VanillaMenuEntry)

  val InterestingProperties: Set[Int] =
    VanillaMenuRules.InterestingProperties ++
      Set(
        Sc4SubmenuProperties.ExemplarName,
        Sc4SubmenuProperties.ExemplarType,
        Sc4SubmenuProperties.FloraClusterType,
        Sc4SubmenuProperties.ItemButtonClass,
        Sc4SubmenuProperties.ItemSubmenuParentId,
        Sc4SubmenuProperties.LotResourceKey,
        Sc4SubmenuProperties.LotConfigSize,
        Sc4SubmenuProperties.PlopCost,
        Sc4SubmenuProperties.Worth
      ) ++
      Sc4SubmenuProperties.LotObjectProperties

  def fromEntryStateResults(
      results: Vector[Either[ScanDiagnostic, Vector[EntryState]]]
  ): VanillaMenuEntryIndex =
    val entries = Vector.newBuilder[VanillaMenuEntry]
    val overwrittenEntries = Vector.newBuilder[VanillaMenuEntry]
    val blockedEntries = Vector.newBuilder[VanillaMenuEntry]
    val diagnostics = Vector.newBuilder[ScanDiagnostic]

    results.foreach {
      case Right(packageEntries) =>
        packageEntries.foreach {
          case EntryState.Active(entry)      => entries += entry
          case EntryState.Overwritten(entry) => overwrittenEntries += entry
          case EntryState.Blocked(entry)     => blockedEntries += entry
        }
      case Left(diagnostic) =>
        diagnostics += diagnostic
    }

    VanillaMenuEntryIndex(entries.result(), overwrittenEntries.result(), blockedEntries.result(), diagnostics.result())

  def entriesFromSnapshots(
      sourcePath: Path,
      sourceFile: Path,
      sourceState: PluginFileState,
      snapshots: Vector[ExemplarPropertySnapshot],
      isEffective: ExemplarPropertySnapshot => Boolean,
      lotBindingIndex: CatalogLotBindingIndex = CatalogLotBindingIndex.Empty
  ): Vector[EntryState] =
    snapshots
      .filter(snapshot => !snapshot.isCohort)
      .filterNot(SubmenuPackageDiscovery.isSubmenuButton)
      .flatMap { snapshot =>
        VanillaMenuRules.placements(snapshot).flatMap { placement =>
          val kind = itemKind(snapshot, placement)
          Option.when(isPlayablePlacement(placement, kind)) {
            val entry =
              VanillaMenuEntry(
                parentId = placement.menuId,
                itemKind = kind,
                placement = placement,
                targetTgi = snapshot.entryTgi,
                sourcePath = sourcePath,
                sourceFile = sourceFile,
                sourceState = sourceState,
                sourcePropertyId = sourcePropertyId(placement),
                displayProperties = snapshot.properties,
                entryOrdinal = snapshot.entryOrdinal,
                userVisible = CatalogLotBindingIndex.userVisible(snapshot)
              )
            if !isEffective(snapshot) then EntryState.Overwritten(entry)
            else
              lotBindingIndex.blockReason(entry) match
                case Some(reason) => EntryState.Blocked(entry.copy(blockedReason = Some(reason)))
                case None         => EntryState.Active(entry)
          }
        }
      }
      .distinct

  private def isPlayablePlacement(placement: VanillaMenuPlacement, itemKind: PatchedItemKind): Boolean =
    placement.source != VanillaMenuPlacementSource.ItemSubmenuParentId || itemKind != PatchedItemKind.Unknown

  private def sourcePropertyId(placement: VanillaMenuPlacement): Int =
    placement.sourcePropertyId.getOrElse(defaultSourcePropertyId(placement.source))

  private def defaultSourcePropertyId(source: VanillaMenuPlacementSource): Int =
    source match
      case VanillaMenuPlacementSource.ItemSubmenu         => Sc4SubmenuProperties.ItemSubmenu
      case VanillaMenuPlacementSource.OccupantGroups      => Sc4SubmenuProperties.OccupantGroups
      case VanillaMenuPlacementSource.BuildingSubmenus    => Sc4SubmenuProperties.BuildingSubmenus
      case VanillaMenuPlacementSource.ItemSubmenuParentId => Sc4SubmenuProperties.ItemSubmenuParentId
      case VanillaMenuPlacementSource.FloraCatalog        => Sc4SubmenuProperties.ExemplarType
      case VanillaMenuPlacementSource.ToolCatalogGroup    => Sc4SubmenuProperties.ItemButtonId
      case VanillaMenuPlacementSource.ImplicitSubmenuCategory =>
        Sc4SubmenuProperties.OccupantGroups

  private def itemKind(snapshot: ExemplarPropertySnapshot, placement: VanillaMenuPlacement): PatchedItemKind =
    placement.source match
      case VanillaMenuPlacementSource.OccupantGroups | VanillaMenuPlacementSource.BuildingSubmenus |
          VanillaMenuPlacementSource.ImplicitSubmenuCategory =>
        PatchedItemKind.Building
      case VanillaMenuPlacementSource.ToolCatalogGroup =>
        PatchedItemKind.Network
      case VanillaMenuPlacementSource.FloraCatalog =>
        PatchedItemKind.Flora
      case VanillaMenuPlacementSource.ItemSubmenu | VanillaMenuPlacementSource.ItemSubmenuParentId =>
        ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ItemButtonClass)
          .map {
            case id if id == ItemButtonClass.FloraItemInSubmenu.id             => PatchedItemKind.Flora
            case id if id == ItemButtonClass.NetworkItemInSubmenu.id           => PatchedItemKind.Network
            case id if id == ItemButtonClass.BuildingUnhiddenInSubmenu.id      => PatchedItemKind.Building
            case _                                                             => PatchedItemKind.Unknown
          }
          .getOrElse(itemKindFromExemplarType(snapshot))

  private def itemKindFromExemplarType(snapshot: ExemplarPropertySnapshot): PatchedItemKind =
    ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ExemplarType) match
      case Some(value) if value == ExemplarTypes.Flora    => PatchedItemKind.Flora
      case Some(value) if value == ExemplarTypes.Building => PatchedItemKind.Building
      case _                                             => PatchedItemKind.Unknown
