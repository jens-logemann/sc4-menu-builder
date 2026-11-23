package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{
  PluginDirectoryCache,
  PluginDirectoryCacheStats,
  PluginExemplarMetadataCache,
  PluginExemplarMetadataCacheStats,
  PluginPackageMetadataCacheRefresh
}
import ch.jevans.sc4menu.config.AppConfigStore
import ch.jevans.sc4menu.config.AppPaths
import ch.jevans.sc4menu.dbpf.{
  DbpfIndexReader,
  DbpfPackageIndex,
  DbpfPackageIndexResult,
  DbpfPackageIndexer,
  DbpfPropertyValue,
  ExemplarProperties,
  ExemplarPropertyResolver,
  ExemplarPropertySnapshot,
  TgiIndex
}
import ch.jevans.sc4menu.logging.AppLogger
import ch.jevans.sc4menu.menu.{
  CatalogLotBindingIndex,
  EntryDisplayKey,
  EntryDisplayResolver,
  MenuAssignmentIndex,
  MenuDisplayOrdering,
  NativeBuildingOrdering,
  NativeFloraOrdering,
  PatchCohortDefinition,
  VanillaMenuEntry,
  VanillaMenuEntryIndex,
  VanillaMenuEntryIndexer
}
import ch.jevans.sc4menu.model.{ExemplarTypes, Hex, Sc4SubmenuProperties, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.scan.{CoreGameScanner, PluginScanner}
import ch.jevans.sc4menu.workspace.PluginMenuMetadataAnalysis

object VanillaMenuInspectCli:
  def main(args: Array[String]): Unit =
    AppLogger.configure()
    val options = VanillaInspectOptions.parse(args.toVector)
    val config = AppConfigStore.load().config
    val vanillaIndexer = VanillaMenuEntryIndexer()
    val parallelism = options.parallelism.getOrElse(PluginDirectoryCache.defaultParallelism)

    val coreScanner = CoreGameScanner()
    val coreFiles = options.source match
      case VanillaInspectSource.Plugins => Vector.empty
      case _ =>
        coreScanner.scan(config.gameDataFolder).files ++
          coreScanner.scanLocale(config.localeDatFile).files
    val pluginFiles = options.source match
      case VanillaInspectSource.Core => Vector.empty
      case _ =>
        PluginScanner()
          .scan(options.subfolder.map(config.pluginsFolder.resolve).getOrElse(config.pluginsFolder), config.includeDisabledFiles)
          .files

    val coreIndex =
      DbpfPackageIndexer(parallelism).index(coreFiles, includeDisabled = true)
    val (pluginIndex, pluginSnapshots, pluginDirectoryStats, pluginExemplarStats) =
      pluginAnalysisInputs(pluginFiles, includeDisabled = config.includeDisabledFiles, parallelism = parallelism, options = options)
    val packages =
      DbpfPackageIndexResult(
        packages = coreIndex.packages ++ pluginIndex.packages,
        diagnostics = coreIndex.diagnostics ++ pluginIndex.diagnostics
      )
    val tgiIndex = TgiIndex.fromPackages(packages.packages)
    val coreSnapshots =
      coreIndex.packages
        .map(packageIndex =>
          DbpfIndexReader
            .readExemplarSnapshots(packageIndex.file.path, InspectProperties)
            .map(packageIndex -> _)
        )
        .collect { case Right(value) => value }
    val packageSnapshots = coreSnapshots ++ pluginSnapshots
    val resolvedPackageSnapshots = ExemplarPropertyResolver.resolve(packageSnapshots, tgiIndex)
    val nativeBuildingOrdering = NativeBuildingOrdering.fromResolvedSnapshots(resolvedPackageSnapshots, tgiIndex)
    val nativeFloraOrdering = NativeFloraOrdering.fromResolvedSnapshots(resolvedPackageSnapshots, tgiIndex)
    val lotBindingIndex = CatalogLotBindingIndex.fromSnapshots(resolvedPackageSnapshots, tgiIndex)
    val lotSnapshotsByIid = effectiveLotSnapshotsByIid(resolvedPackageSnapshots, tgiIndex)
    val vanilla = vanillaIndexer.indexResolvedSnapshots(resolvedPackageSnapshots, tgiIndex, lotBindingIndex)
    val submenuMetadata =
      if options.suppressPatched || options.targets.nonEmpty then
        val allPluginFiles = PluginScanner().scan(config.pluginsFolder, config.includeDisabledFiles).files
        val directoryCache = PluginDirectoryCache(parallelism = parallelism)
        val exemplarCache = PluginExemplarMetadataCache(parallelism = parallelism)
        if options.rebuildCache then
          directoryCache.clear()
          exemplarCache.clear()
        Some(
          PluginMenuMetadataAnalysis.build(
            allPluginFiles,
            includeDisabled = config.includeDisabledFiles,
            parallelism = parallelism,
            directoryCache = Some(directoryCache),
            exemplarCache = Some(exemplarCache),
            progress = message => if options.progress then println(message)
          )
        )
      else None
    val patchedTargetTgis =
      if options.suppressPatched then
        submenuMetadata
          .map(metadata => MenuAssignmentIndex.fromFacts(metadata.submenuFacts).assignments.map(_.targetTgi).toSet)
          .getOrElse(Set.empty)
      else Set.empty
    val patchPropertiesByTarget =
      submenuMetadata
        .map(metadata => patchedPropertiesByTarget(metadata.submenuFacts.flatMap(_.patchCohorts)))
        .getOrElse(Map.empty)
    val visibleVanilla =
      vanilla.withoutTargets(patchedTargetTgis)
    val scoped = options.parentId match
      case Some(parent) =>
        VanillaMenuEntryIndex(
          entries = visibleVanilla.entriesForParent(parent),
          overwrittenEntries = visibleVanilla.overwrittenEntriesForParent(parent),
          blockedEntries = visibleVanilla.blockedEntriesForParent(parent),
          diagnostics = visibleVanilla.diagnostics
        )
      case None =>
        visibleVanilla

    val rows =
      scoped.entries.map(_ -> "active") ++
        scoped.overwrittenEntries.map(_ -> "overwritten") ++
        scoped.blockedEntries.map(_ -> "blocked")
    val displays = EntryDisplayResolver.resolveVanilla(scoped.allEntries, tgiIndex, lotBindingIndex)
    val orderedRows =
      if options.displayOrder then
        rows.sortBy { case (entry, state) =>
          val display = displays.displayForKey(EntryDisplayKey(entry.itemKind, entry.targetTgi))
          (
            if state == "active" then 0 else if state == "overwritten" then 1 else 2,
            MenuDisplayOrdering.entrySortKey(
              display.key.itemKind,
              display.itemOrder,
              display.plopCost,
              display.sourceLoadOrder,
              None,
              nativeBuildingOrdering
                .orderKey(display.key.itemKind, display.key.targetTgi)
                .orElse(nativeFloraOrdering.orderKey(display.key.itemKind, display.key.targetTgi)),
              display.key.targetTgi,
              display.label
            )
          )
        }
      else rows

    println(s"Source: ${options.source}")
    println(s"Parent: ${options.parentId.getOrElse("all")}")
    println(s"Suppressed patched targets: ${patchedTargetTgis.size}")
    println(s"Packages: ${packages.packages.size}; diagnostics: ${packages.diagnostics.size + vanilla.diagnostics.size}")
    println(
      s"Inspect cache: directory ${pluginDirectoryStats.map(stats => s"${stats.cacheHits} hits/${stats.cacheMisses} misses").getOrElse("n/a")}, " +
        s"exemplars ${pluginExemplarStats.map(stats => s"${stats.cacheHits} hits/${stats.cacheMisses} misses").getOrElse("n/a")}"
    )
    println(s"Native building ordering: ${nativeBuildingOrdering.buildingCount} buildings; ${nativeBuildingOrdering.bucketCount} buckets")
    println(s"Native Flora ordering: ${nativeFloraOrdering.orderByTarget.size} effective Flora resources")
    println(
      s"Active entries: ${scoped.entries.size}; overwritten entries: ${scoped.overwrittenEntries.size}; " +
        s"blocked entries: ${scoped.blockedEntries.size}"
    )
    println(s"Active entries without nonzero ItemIcon: ${scoped.entries.count(entry => !hasNonZeroItemIcon(entry))}")
    println()

    val displayedRows =
      if options.labels.isEmpty && options.targets.isEmpty then orderedRows
      else
        orderedRows.filter { case (entry, _) =>
          val key = EntryDisplayKey(entry.itemKind, entry.targetTgi)
          options.targets.contains(entry.targetTgi) || options.labels.contains(displays.displayForKey(key).label)
        }

    displayedRows.take(options.limit).foreach { case (entry, state) =>
      val key = EntryDisplayKey(entry.itemKind, entry.targetTgi)
      val display = displays.displayForKey(key)
      val exemplarName = single(entry, Sc4SubmenuProperties.ExemplarName).getOrElse("<none>")
      val exemplarId = single(entry, Sc4SubmenuProperties.ExemplarId).getOrElse("<none>")
      val itemName = single(entry, Sc4SubmenuProperties.ItemName).getOrElse("<none>")
      val iconProperty = single(entry, Sc4SubmenuProperties.ItemIcon).getOrElse("<none>")
      val itemOrder = single(entry, Sc4SubmenuProperties.ItemOrder).getOrElse("<none>")
      val plopCost = single(entry, Sc4SubmenuProperties.PlopCost).getOrElse("<none>")
      val worth = single(entry, Sc4SubmenuProperties.Worth).getOrElse("<none>")
      val capacity = property(entry, Sc4SubmenuProperties.CapacitySatisfied).getOrElse("<none>")
      val occupantSize = property(entry, 0x27812810).getOrElse("<none>")
      val wealth = single(entry, 0x27812832).getOrElse("<none>")
      val purpose = single(entry, 0x27812833).getOrElse("<none>")
      val occupantTypes = property(entry, 0x8cb3511f).getOrElse("<none>")
      val occupantGroups = property(entry, 0xaa1dd396).getOrElse("<none>")
      val exemplarCategory = single(entry, 0x2c8f8746).getOrElse("<none>")
      val pluginPackId = single(entry, 0x6a871b82).getOrElse("<none>")
      val buildingValue = single(entry, 0xe91a0b5f).getOrElse("<none>")
      val bulldozeCost = single(entry, 0x099afacd).getOrElse("<none>")
      val power = single(entry, 0x27812854).getOrElse("<none>")
      val water = single(entry, 0xc8ed2d84).getOrElse("<none>")
      val flammability = single(entry, 0x29244db5).getOrElse("<none>")
      val maxFireStage = single(entry, 0x49beda31).getOrElse("<none>")
      val resourceKey = property(entry, 0x27812821).getOrElse("<none>")
      val lotResourceKey = property(entry, 0xea260589).getOrElse("<none>")
      val queryGuid = single(entry, 0x2a499f85).getOrElse("<none>")
      val catalogCapacity = single(entry, 0x4aa60ebc).getOrElse("<none>")
      val maxCatalogCapacity = single(entry, 0x4aa60ebd).getOrElse("<none>")
      val maxCatalogCost = single(entry, 0x4aa60ebe).getOrElse("<none>")
      val catalogMonthlyCost = property(entry, 0x6ad54804).getOrElse("<none>")
      val buttonId = single(entry, Sc4SubmenuProperties.ItemButtonId).getOrElse("<none>")
      val nameKey = property(entry, Sc4SubmenuProperties.UserVisibleNameKey).getOrElse("<none>")
      val descriptionKey = property(entry, Sc4SubmenuProperties.ItemDescriptionKey).getOrElse("<none>")
      val lotSize = display.catalogLotSize.map(size => s"${size.width}x${size.depth}").getOrElse("<none>")
      val lotSnapshot = entry.lotResourceKeys.flatMap(lotSnapshotsByIid.get).headOption
      val lotName = lotSnapshot.flatMap(snapshot => single(snapshot, Sc4SubmenuProperties.ExemplarName)).getOrElse("<none>")
      val lotZoneTypes = property(lotSnapshot, 0x88edc793).getOrElse("<none>")
      val lotWealthTypes = property(lotSnapshot, 0x88edc795).getOrElse("<none>")
      val lotPurposeTypes = property(lotSnapshot, 0x88edc796).getOrElse("<none>")
      val lotGrowthStage = property(lotSnapshot, Sc4SubmenuProperties.GrowthStage).getOrElse("<none>")
      val lotRequiredRoads = property(lotSnapshot, 0x4a4a88f0).getOrElse("<none>")
      val lotFoundation = property(lotSnapshot, 0x88fcd877).getOrElse("<none>")
      val patchProperties = patchPropertiesByTarget
        .getOrElse(entry.targetTgi, Vector.empty)
        .map { case (patchTgi, properties) => s"${patchTgi.display}:${properties.map(Hex.u32).toVector.sorted.mkString("[", ",", "]")}" }
        .mkString("[", "; ", "]")
      val loadOrder = display.sourceLoadOrder.map { case (pkg, ordinal) => s"$pkg/$ordinal" }.getOrElse("<none>")
      println(
          s"[$state] ${display.label} | ${entry.targetTgi.display} | iconProperty=$iconProperty | " +
          s"exemplarId=$exemplarId | exemplarName=$exemplarName | itemName=$itemName | " +
          s"resolvedIcon=${display.icon.map(_.entryTgi.display).getOrElse("<none>")} | itemOrder=$itemOrder | " +
          s"plopCost=$plopCost | worth=$worth | lotSize=$lotSize | loadOrder=$loadOrder | " +
          s"lotName=$lotName | lotZoneTypes=$lotZoneTypes | lotWealthTypes=$lotWealthTypes | " +
          s"lotPurposeTypes=$lotPurposeTypes | lotGrowthStage=$lotGrowthStage | lotRequiredRoads=$lotRequiredRoads | " +
          s"lotFoundation=$lotFoundation | patchProperties=$patchProperties | " +
          s"capacity=$capacity | occupantSize=$occupantSize | wealth=$wealth | purpose=$purpose | " +
          s"occupantTypes=$occupantTypes | occupantGroups=$occupantGroups | exemplarCategory=$exemplarCategory | " +
          s"pluginPackId=$pluginPackId | buildingValue=$buildingValue | bulldozeCost=$bulldozeCost | " +
          s"power=$power | water=$water | flammability=$flammability | maxFireStage=$maxFireStage | " +
          s"resourceKey=$resourceKey | lotResourceKey=$lotResourceKey | queryGuid=$queryGuid | " +
          s"catalogCapacity=$catalogCapacity | maxCatalogCapacity=$maxCatalogCapacity | maxCatalogCost=$maxCatalogCost | " +
          s"catalogMonthlyCost=$catalogMonthlyCost | " +
          s"buttonId=$buttonId | nameKey=$nameKey | descKey=$descriptionKey | source=${entry.sourceFile} | ordinal=${entry.entryOrdinal}"
      )
    }

  private def single(entry: VanillaMenuEntry, propertyId: Int): Option[String] =
    property(entry, propertyId).flatMap {
      case value if value.startsWith("[") => None
      case value                          => Some(value)
    }

  private def single(snapshot: ExemplarPropertySnapshot, propertyId: Int): Option[String] =
    property(snapshot, propertyId).flatMap {
      case value if value.startsWith("[") => None
      case value                          => Some(value)
    }

  private def property(entry: VanillaMenuEntry, propertyId: Int): Option[String] =
    entry.displayProperties.get(propertyId).flatMap {
      case DbpfPropertyValue.Single(value) => Some(value)
      case DbpfPropertyValue.Multi(values) => Some(values.mkString("[", ", ", "]"))
    }

  private def property(snapshot: Option[ExemplarPropertySnapshot], propertyId: Int): Option[String] =
    snapshot.flatMap(property(_, propertyId))

  private def property(snapshot: ExemplarPropertySnapshot, propertyId: Int): Option[String] =
    snapshot.properties.get(propertyId).flatMap {
      case DbpfPropertyValue.Single(value) => Some(value)
      case DbpfPropertyValue.Multi(values) => Some(values.mkString("[", ", ", "]"))
    }

  private def hasNonZeroItemIcon(entry: VanillaMenuEntry): Boolean =
    single(entry, Sc4SubmenuProperties.ItemIcon)
      .flatMap(Hex.parseU32(_).toOption)
      .exists(_ != 0)

  private def effectiveLotSnapshotsByIid(
      packageSnapshots: Vector[(ch.jevans.sc4menu.dbpf.DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
      tgiIndex: TgiIndex
  ): Map[Int, ExemplarPropertySnapshot] =
    packageSnapshots.flatMap { case (packageIndex, snapshots) =>
      snapshots.filter(isLotConfiguration).filter { snapshot =>
        tgiIndex.effectiveOccurrence(snapshot.entryTgi).exists(occurrence =>
          occurrence.file.path == packageIndex.file.path &&
            occurrence.entryOrdinal == snapshot.entryOrdinal
        )
      }.map(snapshot => snapshot.entryTgi.iid -> snapshot)
    }.toMap

  private def isLotConfiguration(snapshot: ExemplarPropertySnapshot): Boolean =
    ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ExemplarType)
      .contains(ExemplarTypes.LotConfiguration)

  private def patchedPropertiesByTarget(
      cohorts: Vector[PatchCohortDefinition]
  ): Map[TgiKey, Vector[(TgiKey, Set[Int])]] =
    cohorts
      .flatMap { cohort =>
        cohort.targetPairs.flatMap { case (groupId, instanceId) =>
          for
            group <- ExemplarProperties.parseU32(groupId)
            instance <- ExemplarProperties.parseU32(instanceId)
          yield TgiKey(TgiKey.ExemplarType, group, instance) -> (cohort.entryTgi -> cohort.patchedProperties)
        }
      }
      .groupMap(_._1)(_._2)

  private def pluginAnalysisInputs(
      pluginFiles: Vector[ch.jevans.sc4menu.scan.PluginFile],
      includeDisabled: Boolean,
      parallelism: Int,
      options: VanillaInspectOptions
  ): (
      DbpfPackageIndexResult,
      Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
      Option[PluginDirectoryCacheStats],
      Option[PluginExemplarMetadataCacheStats]
  ) =
    if pluginFiles.isEmpty then
      (DbpfPackageIndexResult(Vector.empty, Vector.empty), Vector.empty, None, None)
    else if options.noCache then
      val index = DbpfPackageIndexer(parallelism).index(pluginFiles, includeDisabled = includeDisabled)
      val snapshots =
        index.packages
          .map(packageIndex =>
            DbpfIndexReader
              .readExemplarSnapshots(packageIndex.file.path, InspectProperties)
              .map(packageIndex -> _)
          )
          .collect { case Right(value) => value }
      (index, snapshots, None, None)
    else
      val directoryCache = PluginDirectoryCache(parallelism = parallelism)
      val exemplarCache = PluginExemplarMetadataCache(
        cacheRoot = AppPaths.cacheDirectory.resolve("plugin-exemplars-inspect-packed-v1"),
        parallelism = parallelism,
        interestingProperties = InspectProperties
      )
      if options.rebuildCache then
        directoryCache.clear()
        exemplarCache.clear()
      val packageMetadata =
        PluginPackageMetadataCacheRefresh.refresh(
          files = pluginFiles,
          includeDisabled = includeDisabled,
          directoryCache = directoryCache,
          exemplarCache = exemplarCache,
          parallelism = parallelism,
          progress = message => if options.progress then println(message)
        )
      val directoryResult = packageMetadata.directory
      val exemplarResult = packageMetadata.exemplars
      val index = directoryResult.index.copy(diagnostics = directoryResult.index.diagnostics ++ exemplarResult.diagnostics)
      (index, exemplarResult.packageSnapshots, Some(directoryResult.stats), Some(exemplarResult.stats))

  private val InspectProperties: Set[Int] =
    VanillaMenuEntryIndexer.InterestingProperties ++
      Set(
        0x099afacd,
        0x27812821,
        0x27812832,
        0x27812833,
        Sc4SubmenuProperties.GrowthStage,
        Sc4SubmenuProperties.ExemplarId,
        0x27812854,
        0x2a499f85,
        0x29244db5,
        0x2c8f8746,
        0x49beda31,
        0x4a4a88f0,
        0x4aa60ebc,
        0x4aa60ebd,
        0x4aa60ebe,
        0x6a871b82,
        0x6ad54804,
        0x8cb3511f,
        0x88edc793,
        0x88edc795,
        0x88edc796,
        0x88fcd877,
        0xaa1dd396,
        0xc8ed2d84,
        0xe91a0b5f,
        0xea260589
      )

private enum VanillaInspectSource:
  case Core, Plugins, All

private final case class VanillaInspectOptions(
    parentId: Option[String],
    source: VanillaInspectSource,
    subfolder: Option[String],
    limit: Int,
    displayOrder: Boolean,
    suppressPatched: Boolean,
    labels: Set[String],
    targets: Set[TgiKey],
    noCache: Boolean,
    rebuildCache: Boolean,
    progress: Boolean,
    parallelism: Option[Int]
)

private object VanillaInspectOptions:
  def parse(args: Vector[String]): VanillaInspectOptions =
    args.foldLeft(
      VanillaInspectOptions(
        None,
        VanillaInspectSource.Core,
        None,
        80,
        displayOrder = false,
        suppressPatched = false,
        labels = Set.empty,
        targets = Set.empty,
        noCache = false,
        rebuildCache = false,
        progress = false,
        parallelism = None
      )
    ) { (options, arg) =>
      arg match
        case value if value.startsWith("--parent=") =>
          options.copy(parentId = Some(parent(value.stripPrefix("--parent="))))
        case "--airport" | "airport" =>
          options.copy(parentId = Some(Hex.u32(TopLevelMenuIds.Airport)))
        case "--fire" | "fire" =>
          options.copy(parentId = Some(Hex.u32(TopLevelMenuIds.Fire)))
        case "--core" =>
          options.copy(source = VanillaInspectSource.Core)
        case "--plugins" =>
          options.copy(source = VanillaInspectSource.Plugins)
        case "--all" =>
          options.copy(source = VanillaInspectSource.All)
        case value if value.startsWith("--subfolder=") =>
          options.copy(subfolder = Some(value.stripPrefix("--subfolder=").trim).filter(_.nonEmpty))
        case value if value.startsWith("--limit=") =>
          options.copy(limit = value.stripPrefix("--limit=").toIntOption.getOrElse(options.limit))
        case "--display-order" =>
          options.copy(displayOrder = true)
        case "--suppress-patched" =>
          options.copy(suppressPatched = true)
        case "--no-cache" =>
          options.copy(noCache = true, rebuildCache = false)
        case "--rebuild-cache" =>
          options.copy(rebuildCache = true, noCache = false)
        case "--progress" =>
          options.copy(progress = true)
        case value if value.startsWith("--parallelism=") =>
          options.copy(parallelism = value.stripPrefix("--parallelism=").toIntOption.filter(_ > 0))
        case value if value.startsWith("--labels=") =>
          options.copy(labels = value.stripPrefix("--labels=").split("\\|").iterator.map(_.trim).filter(_.nonEmpty).toSet)
        case value if value.startsWith("--targets=") =>
          val targets =
            value.stripPrefix("--targets=").split(",").iterator
              .flatMap(value => TgiKey.parseHex(value.trim).toOption)
              .toSet
          options.copy(targets = targets)
        case _ =>
          options
    }

  private def parent(value: String): String =
    value.trim.toLowerCase(java.util.Locale.ROOT) match
      case "airport" => Hex.u32(TopLevelMenuIds.Airport)
      case "fire"    => Hex.u32(TopLevelMenuIds.Fire)
      case other     => Hex.parseU32(other).map(Hex.u32).getOrElse(value.trim)
