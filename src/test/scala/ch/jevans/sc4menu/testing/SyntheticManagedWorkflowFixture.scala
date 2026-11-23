package ch.jevans.sc4menu.testing

import ch.jevans.sc4menu.cache.{PluginDirectoryCache, PluginExemplarMetadataCache}
import ch.jevans.sc4menu.dbpf.{DbpfCohortPatch, DbpfExemplarResource, DbpfPackageWriter, DbpfPngResource, DbpfWritableEntry, DbpfWritableProperty}
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuTopology, VanillaMenuEntryIndex, VanillaMenuEntryIndexer}
import ch.jevans.sc4menu.model.{ExemplarTypes, GeneratedPatchIds, Hex, ItemButtonClass, OccupantGroupIds, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.perf.{SyntheticPerformanceFixture, SyntheticPerformanceFixtureOptions}
import ch.jevans.sc4menu.scan.PluginScanner
import ch.jevans.sc4menu.workspace.PluginMenuMetadataAnalysis

import java.nio.file.Path

final case class SyntheticManagedWorkflowSnapshot(
    metadata: PluginMenuMetadataAnalysis,
    vanillaEntries: VanillaMenuEntryIndex,
    assignments: MenuAssignmentIndex,
    topology: MenuTopology
)

final case class SyntheticManagedWorkflowFixture(
    base: SyntheticPerformanceFixture,
    parentIds: Vector[String],
    implicitBuildingTgi: TgiKey,
    explicitPatchTargetTgi: TgiKey,
    directDllEntryTgi: TgiKey,
    blockedBuildingTgi: TgiKey,
    notInstalledTargetTgi: TgiKey
):
  def pluginsFolder: Path = base.pluginsFolder
  def outputFolder: Path = base.outputFolder

  def snapshot(cacheName: String): SyntheticManagedWorkflowSnapshot =
    val scan = PluginScanner().scan(pluginsFolder, includeDisabled = false)
    val cacheRoot = base.root.resolve("test-cache").resolve(cacheName)
    val metadata =
      PluginMenuMetadataAnalysis.build(
        pluginFiles = scan.files,
        includeDisabled = false,
        parallelism = 2,
        directoryCache = Some(PluginDirectoryCache(cacheRoot.resolve("directory"), parallelism = 2)),
        exemplarCache = Some(PluginExemplarMetadataCache(cacheRoot.resolve("exemplars"), parallelism = 2)),
        metadataBundleCache = None
      )
    val vanilla = VanillaMenuEntryIndexer(parallelism = 2).indexSnapshots(metadata.packageSnapshots, metadata.pluginTgiIndex)
    SyntheticManagedWorkflowSnapshot(
      metadata = metadata,
      vanillaEntries = vanilla,
      assignments = MenuAssignmentIndex.fromFacts(metadata.submenuFacts),
      topology = MenuTopology.fromFacts(metadata.submenuFacts)
    )

object SyntheticManagedWorkflowFixture:
  private val OccupantGroupBuildingTgi = TgiKey(TgiKey.ExemplarType, 0x6f100000, 0x7f100000)
  private val DirectDllEntryTgi = TgiKey(TgiKey.ExemplarType, 0x6f100001, 0x7f100001)
  private val BlockedBuildingTgi = TgiKey(TgiKey.ExemplarType, 0x6f100002, 0x7f100002)
  private val NotInstalledTargetTgi = TgiKey(TgiKey.ExemplarType, 0x6f10ffff, 0x7f10ffff)

  def create(root: Path): Either[String, SyntheticManagedWorkflowFixture] =
    SyntheticPerformanceFixture
      .create(
        SyntheticPerformanceFixtureOptions(
          root = root,
          packageCount = 1,
          entriesPerPackage = 4,
          menuCount = 3,
          includeMessyCases = false
        )
      )
      .flatMap { base =>
        val initial = initialSnapshot(base)
        val parents = initial.submenuFacts.flatMap(_.submenuButtons.flatMap(_.buttonId)).distinct.take(3)
        val buildings =
          VanillaMenuEntryIndexer(parallelism = 1)
            .indexSnapshots(initial.packageSnapshots, initial.pluginTgiIndex)
            .entries
            .filter(_.itemKind == ch.jevans.sc4menu.menu.PatchedItemKind.Building)
            .map(_.targetTgi)
            .distinct
        if parents.size < 3 then Left("Synthetic workflow fixture needs three submenu buttons")
        else if buildings.size < 2 then Left("Synthetic workflow fixture needs two building entries for the explicit patch")
        else
          for
            parentValues <- parseParents(parents)
            _ <- writeDirectAndBlockedEntries(base.pluginsFolder, parentValues.head)
            _ <- writeThirdPartyPatch(base.pluginsFolder, buildings(1), parentValues.head)
            _ <- writeNotInstalledPatch(base.pluginsFolder, parentValues.head)
          yield SyntheticManagedWorkflowFixture(
            base = base,
            parentIds = parents,
            implicitBuildingTgi = OccupantGroupBuildingTgi,
            explicitPatchTargetTgi = buildings(1),
            directDllEntryTgi = DirectDllEntryTgi,
            blockedBuildingTgi = BlockedBuildingTgi,
            notInstalledTargetTgi = NotInstalledTargetTgi
          )
      }

  private def initialSnapshot(base: SyntheticPerformanceFixture): PluginMenuMetadataAnalysis =
    val scan = PluginScanner().scan(base.pluginsFolder, includeDisabled = false)
    val cacheRoot = base.root.resolve("test-cache/initial")
    PluginMenuMetadataAnalysis.build(
      pluginFiles = scan.files,
      includeDisabled = false,
      parallelism = 2,
      directoryCache = Some(PluginDirectoryCache(cacheRoot.resolve("directory"), parallelism = 2)),
      exemplarCache = Some(PluginExemplarMetadataCache(cacheRoot.resolve("exemplars"), parallelism = 2)),
      metadataBundleCache = None
    )

  private def parseParents(parentIds: Vector[String]): Either[String, Vector[Int]] =
    parentIds.foldLeft[Either[String, Vector[Int]]](Right(Vector.empty)) { (result, parentId) =>
      for
        values <- result
        value <- Hex.parseU32(parentId)
      yield values :+ value
    }

  private def writeDirectAndBlockedEntries(plugins: Path, parentId: Int): Either[String, Unit] =
    val path = plugins.resolve("420-synthetic-workflows/direct-and-blocked.dat")
    val occupantGroupBuilding =
      DbpfWritableEntry.Exemplar(
        DbpfExemplarResource(
          entryTgi = OccupantGroupBuildingTgi,
          parent = TgiKey(0, 0, 0),
          isCohort = false,
          properties = Vector(
            DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ExemplarType, ExemplarTypes.Building),
            DbpfWritableProperty.StringSingle(Sc4SubmenuProperties.ExemplarName, "Synthetic Occupant Group Building"),
            DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemIcon, OccupantGroupBuildingTgi.iid),
            DbpfWritableProperty.U32Single(Sc4SubmenuProperties.LotResourceKey, OccupantGroupBuildingTgi.iid),
            DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.OccupantGroups, Vector(OccupantGroupIds.Park)),
            DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemOrder, -257)
          )
        )
      )
    val direct =
      DbpfWritableEntry.Exemplar(
        DbpfExemplarResource(
          entryTgi = DirectDllEntryTgi,
          parent = TgiKey(0, 0, 0),
          isCohort = false,
          properties = Vector(
            DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ExemplarType, ExemplarTypes.Building),
            DbpfWritableProperty.StringSingle(Sc4SubmenuProperties.ExemplarName, "Synthetic Direct DLL Entry"),
            DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemButtonClass, ItemButtonClass.BuildingUnhiddenInSubmenu.id),
            DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemSubmenuParentId, parentId),
            DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemOrder, -256),
            DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemIcon, DirectDllEntryTgi.iid),
            DbpfWritableProperty.U32Single(Sc4SubmenuProperties.LotResourceKey, DirectDllEntryTgi.iid)
          )
        )
      )
    val blocked =
      DbpfWritableEntry.Exemplar(
        DbpfExemplarResource(
          entryTgi = BlockedBuildingTgi,
          parent = TgiKey(0, 0, 0),
          isCohort = false,
          properties = Vector(
            DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ExemplarType, ExemplarTypes.Building),
            DbpfWritableProperty.StringSingle(Sc4SubmenuProperties.ExemplarName, "Synthetic Blocked Building"),
            DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.BuildingSubmenus, Vector(parentId)),
            DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemIcon, BlockedBuildingTgi.iid),
            DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemOrder, -255)
          )
        )
      )
    val iconBytes = SyntheticPng.bytes(176, 44)
    val icons =
      Vector(OccupantGroupBuildingTgi, DirectDllEntryTgi, BlockedBuildingTgi).map(target =>
        DbpfWritableEntry.Png(DbpfPngResource(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, target.iid), iconBytes))
      )
    DbpfPackageWriter.write(path, Vector(occupantGroupBuilding, direct, blocked) ++ icons).map(_ => ())

  private def writeThirdPartyPatch(plugins: Path, target: TgiKey, parentId: Int): Either[String, Unit] =
    val path = plugins.resolve("430-synthetic-workflows/third-party-patch.dat")
    val patch =
      DbpfCohortPatch(
        entryTgi = TgiKey(TgiKey.CohortType, GeneratedPatchIds.ExemplarPatchGroupId, 0x7f110001),
        targetPairs = Vector(target.gid -> target.iid),
        properties = Vector(
          DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.BuildingSubmenus, Vector(parentId)),
          DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemOrder, -128)
        )
      )
    DbpfPackageWriter.write(path, Vector(DbpfWritableEntry.CohortPatch(patch))).map(_ => ())

  private def writeNotInstalledPatch(plugins: Path, parentId: Int): Either[String, Unit] =
    val path = plugins.resolve("430-synthetic-workflows/not-installed-patch.dat")
    val patch =
      DbpfCohortPatch(
        entryTgi = TgiKey(TgiKey.CohortType, GeneratedPatchIds.ExemplarPatchGroupId, 0x7f110002),
        targetPairs = Vector(NotInstalledTargetTgi.gid -> NotInstalledTargetTgi.iid),
        properties = Vector(DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.BuildingSubmenus, Vector(parentId)))
      )
    DbpfPackageWriter.write(path, Vector(DbpfWritableEntry.CohortPatch(patch))).map(_ => ())
