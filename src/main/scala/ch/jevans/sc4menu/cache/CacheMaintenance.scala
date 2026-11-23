package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.dbpf.{ExemplarPropertyResolver, TgiIndex}
import ch.jevans.sc4menu.menu.{ButtonResourcePayloadReader, MenuDefinitionFacts}
import ch.jevans.sc4menu.scan.{DiagnosticSeverity, PluginScanResult, PluginScanner, ScanDiagnostic}
import ch.jevans.sc4menu.util.Parallelism

import java.nio.file.{Files, Path}
import scala.concurrent.duration.Duration
import scala.util.control.NonFatal

final case class CacheLayerStatus(
    label: String,
    path: Path,
    recordCount: Int,
    totalBytes: Long
)

final case class CacheStatus(
    directory: CacheLayerStatus,
    exemplar: CacheLayerStatus,
    coreDirectory: CacheLayerStatus,
    coreExemplar: CacheLayerStatus,
    coreMenuIcons: CacheLayerStatus,
    pluginManifest: CacheLayerStatus,
    pluginMetadataBundle: CacheLayerStatus,
    pluginVanillaGraph: CacheLayerStatus,
    buttonResources: CacheLayerStatus,
    startupMenuGraph: CacheLayerStatus,
    treeEntrySummary: CacheLayerStatus,
    entryDisplayResources: CacheLayerStatus,
    entryDisplayNameSearch: CacheLayerStatus,
    entryRowSearch: CacheLayerStatus
):
  def totalRecords: Int =
    directory.recordCount + exemplar.recordCount + coreDirectory.recordCount + coreExemplar.recordCount + coreMenuIcons.recordCount + pluginManifest.recordCount +
      pluginMetadataBundle.recordCount + pluginVanillaGraph.recordCount + buttonResources.recordCount + startupMenuGraph.recordCount +
      treeEntrySummary.recordCount + entryDisplayResources.recordCount + entryDisplayNameSearch.recordCount + entryRowSearch.recordCount
  def totalBytes: Long =
    directory.totalBytes + exemplar.totalBytes + coreDirectory.totalBytes + coreExemplar.totalBytes + coreMenuIcons.totalBytes + pluginManifest.totalBytes +
      pluginMetadataBundle.totalBytes + pluginVanillaGraph.totalBytes + buttonResources.totalBytes + startupMenuGraph.totalBytes +
      treeEntrySummary.totalBytes + entryDisplayResources.totalBytes + entryDisplayNameSearch.totalBytes + entryRowSearch.totalBytes

  def summary: String =
    f"Local cache: $totalRecords%d cache files, ${totalBytes.toDouble / (1024.0 * 1024.0)}%.1f MiB"

final case class CacheObsoleteVersionGroup(current: Path, obsolete: Vector[Path])

final case class CachePruneResult(deleted: Vector[Path], skipped: Vector[Path]):
  def deletedCount: Int = deleted.size

final case class CacheRebuildResult(
    pluginScan: PluginScanResult,
    directoryStats: PluginDirectoryCacheStats,
    exemplarStats: PluginExemplarMetadataCacheStats,
    manifestSaved: Boolean,
    buttonResourcesSaved: Boolean,
    startupMenuGraphSaved: Boolean,
    menuDefinitionPackageCount: Int,
    diagnostics: Vector[ScanDiagnostic],
    elapsed: Duration
):
  def fileCount: Int = pluginScan.files.size

final class CacheMaintenance(
    directoryCache: PluginDirectoryCache = PluginDirectoryCache(),
    exemplarCache: PluginExemplarMetadataCache = PluginExemplarMetadataCache(),
    coreDirectoryCache: CoreDirectoryCache = CoreDirectoryCache(),
    coreExemplarCache: CoreExemplarMetadataCache = CoreExemplarMetadataCache(),
    manifestCache: PluginManifestCache = PluginManifestCache(),
    metadataBundleCache: PluginMenuMetadataBundleCache = PluginMenuMetadataBundleCache(),
    pluginVanillaGraphCache: PluginVanillaGraphCache = PluginVanillaGraphCache(),
    buttonResourceCache: ButtonResourceCache = ButtonResourceCache(),
    startupMenuGraphCache: StartupMenuGraphCache = StartupMenuGraphCache(),
    treeEntrySummaryCache: TreeEntrySummaryCache = TreeEntrySummaryCache(),
    entryDisplayResourceStore: EntryDisplayResourceStore = EntryDisplayResourceStore(Vector.empty),
    entryDisplayNameSearchStore: EntryDisplayNameSearchStore = EntryDisplayNameSearchStore(Vector.empty),
    entryRowSearchStore: EntryRowSearchStore = EntryRowSearchStore(Vector.empty),
    parallelism: Int = Parallelism.defaultDbpfParallelism,
    coreMenuIconCache: CoreMenuIconCache = CoreMenuIconCache()
):
  def status(): CacheStatus =
    CacheStatus(
      directory = layerStatus("DBPF directory", directoryCache.cacheRoot),
      exemplar = layerStatus("Exemplar metadata", exemplarCache.cacheRoot),
      coreDirectory = layerStatus("Core DBPF directory", coreDirectoryCache.cacheRoot),
      coreExemplar = layerStatus("Core exemplar metadata", coreExemplarCache.cacheRoot),
      coreMenuIcons = layerStatus("Core menu icons", coreMenuIconCache.cachePath),
      pluginManifest = layerStatus("Plugin file manifest", manifestCache.cacheRoot),
      pluginMetadataBundle = layerStatus("Plugin metadata bundle", metadataBundleCache.cachePath),
      pluginVanillaGraph = layerStatus("Plugin vanilla graph", pluginVanillaGraphCache.cachePath),
      buttonResources = layerStatus("Submenu button resources", buttonResourceCache.cachePath),
      startupMenuGraph = layerStatus("Startup menu graph", startupMenuGraphCache.cachePath),
      treeEntrySummary = layerStatus("Tree entry summary", treeEntrySummaryCache.cachePath),
      entryDisplayResources = layerStatus("Entry display resources", entryDisplayResourceStore.cacheRoot),
      entryDisplayNameSearch = layerStatus("Entry display-name search", entryDisplayNameSearchStore.cachePath),
      entryRowSearch = layerStatus("Entry row search", entryRowSearchStore.cachePath)
    )

  def clearAll(): Unit =
    directoryCache.clear()
    exemplarCache.clear()
    coreDirectoryCache.clear()
    coreExemplarCache.clear()
    coreMenuIconCache.clear()
    manifestCache.clear()
    metadataBundleCache.clear()
    pluginVanillaGraphCache.clear()
    buttonResourceCache.clear()
    startupMenuGraphCache.clear()
    treeEntrySummaryCache.clear()
    entryDisplayResourceStore.clear()
    entryDisplayNameSearchStore.clear()
    entryRowSearchStore.clear()

  def pruneObsoleteVersions(): CachePruneResult =
    val deleted = Vector.newBuilder[Path]
    val skipped = Vector.newBuilder[Path]
    obsoleteVersionGroups.foreach { group =>
      val currentReady = cacheHasContent(group.current)
      group.obsolete.distinct.foreach { obsolete =>
        if currentReady && isSafeObsoletePath(group.current, obsolete) && Files.exists(obsolete) then
          deleteObsolete(obsolete)
          deleted += obsolete
        else if Files.exists(obsolete) then skipped += obsolete
      }
    }
    val manifestProfiles = manifestCache.pruneStaleTemporaryProfiles()
    CachePruneResult(
      deleted.result() ++ manifestProfiles.deleted,
      skipped.result() ++ manifestProfiles.skipped
    )

  def rebuildPluginCaches(config: AppConfig, progress: String => Unit = _ => ()): CacheRebuildResult =
    val started = System.nanoTime()

    progress("Clearing cache records...")
    clearAll()

    // Capture after our own clear, before scan/progress; later maintenance still revokes publication.
    val request = manifestCache.prepareSave(config.pluginsFolder, config.includeDisabledFiles)
    request.run(writer => rebuildAfterClear(config, progress, started, writer))

  private def rebuildAfterClear(config: AppConfig, progress: String => Unit, started: Long,
      manifestWriter: PluginManifestSaveWriter): CacheRebuildResult =
    progress("Scanning plugin files...")
    val pluginScan = PluginScanner().scan(config.pluginsFolder, config.includeDisabledFiles, progress = progress)

    progress(s"Indexing and caching metadata for ${pluginScan.files.size} plugin files...")
    val metadataResult =
      PluginPackageMetadataCacheRefresh.refresh(
        pluginScan.files,
        includeDisabled = config.includeDisabledFiles,
        directoryCache = directoryCache,
        exemplarCache = exemplarCache,
        parallelism = parallelism,
        progress = progress
      )
    val directoryResult = metadataResult.directory
    val exemplarResult = metadataResult.exemplars
    progress("Building plugin TGI index for bundle cache...")
    val pluginTgiIndex = TgiIndex.fromPackages(directoryResult.index.packages)
    progress("Saving plugin metadata bundle cache...")
    val bundleSave =
      metadataBundleCache.save(
        pluginFiles = pluginScan.files,
        includeDisabled = config.includeDisabledFiles,
        pluginIndex = directoryResult.index,
        pluginTgiIndex = pluginTgiIndex,
        packageSnapshots = exemplarResult.packageSnapshots,
        exemplarDiagnostics = exemplarResult.diagnostics
      )
    progress("Saving plugin manifest cache...")
    val manifestSave =
      if pluginScan.diagnostics.exists(_.severity == DiagnosticSeverity.Error) then
        Left("Plugins scan failed; manifest cache was not updated")
      else manifestWriter.saveInventory(pluginScan.files, pluginScan.directories).toEither
    progress("Deriving startup menu graph cache...")
    val resolvedSnapshots = ExemplarPropertyResolver.resolve(exemplarResult.packageSnapshots, pluginTgiIndex)
    val submenuFacts = MenuDefinitionFacts.fromPackageSnapshots(resolvedSnapshots)
    progress(s"Reading submenu button resources for ${submenuFacts.size} menu definition packages...")
    val (textPayload, iconPayload) = ButtonResourcePayloadReader.readPayloads(submenuFacts, directoryResult.index.packages)
    val buttonResourcePayload = ButtonResourceCachePayload(textPayload, iconPayload)
    progress("Saving submenu button resource cache...")
    val buttonResourceSave = buttonResourceCache.save(submenuFacts, directoryResult.index.packages, buttonResourcePayload)
    progress("Saving startup menu graph cache...")
    val startupGraphSave =
      startupMenuGraphCache.save(
        pluginFiles = pluginScan.files,
        includeDisabled = config.includeDisabledFiles,
        pluginPackageCount = directoryResult.index.packages.size,
        submenuFacts = submenuFacts,
        buttonResources = buttonResourcePayload,
        metadataDiagnostics = directoryResult.index.diagnostics ++ exemplarResult.diagnostics
      )
    pruneObsoleteVersions()

    CacheRebuildResult(
      pluginScan = pluginScan,
      directoryStats = directoryResult.stats,
      exemplarStats = exemplarResult.stats,
      manifestSaved = manifestSave.isRight,
      buttonResourcesSaved = buttonResourceSave.getOrElse(false),
      startupMenuGraphSaved = startupGraphSave.getOrElse(false),
      menuDefinitionPackageCount = submenuFacts.size,
      diagnostics = pluginScan.diagnostics ++ directoryResult.index.diagnostics ++ exemplarResult.diagnostics ++
        textPayload.diagnostics ++ iconPayload.diagnostics ++
        bundleSave.left.toOption.map(message =>
          ScanDiagnostic(Some(metadataBundleCache.cachePath), DiagnosticSeverity.Warning, s"Could not save plugin metadata bundle cache: $message")
        ).toVector ++
        manifestSave.left.toOption.map(message =>
          ScanDiagnostic(Some(manifestCache.cachePath), DiagnosticSeverity.Warning, s"Could not save plugin manifest cache: $message")
        ).toVector ++
        buttonResourceSave.left.toOption.map(message =>
          ScanDiagnostic(Some(buttonResourceCache.cachePath), DiagnosticSeverity.Warning, s"Could not save submenu button resource cache: $message")
        ).toVector ++
        startupGraphSave.left.toOption.map(message =>
          ScanDiagnostic(Some(startupMenuGraphCache.cachePath), DiagnosticSeverity.Warning, s"Could not save startup menu graph cache: $message")
        ).toVector,
      elapsed = Duration.fromNanos(System.nanoTime() - started)
    )

  private def obsoleteVersionGroups: Vector[CacheObsoleteVersionGroup] =
    Vector(
      CacheObsoleteVersionGroup(directoryCache.cacheRoot, directoryCache.obsoletePaths),
      CacheObsoleteVersionGroup(exemplarCache.cacheRoot, exemplarCache.obsoletePaths),
      CacheObsoleteVersionGroup(manifestCache.cacheRoot, manifestCache.obsoletePaths),
      CacheObsoleteVersionGroup(metadataBundleCache.cachePath, metadataBundleCache.obsoletePaths),
      CacheObsoleteVersionGroup(pluginVanillaGraphCache.cachePath, pluginVanillaGraphCache.obsoletePaths),
      CacheObsoleteVersionGroup(treeEntrySummaryCache.cachePath, treeEntrySummaryCache.obsoletePaths),
      CacheObsoleteVersionGroup(entryDisplayResourceStore.cacheRoot, entryDisplayResourceStore.obsoletePaths),
      CacheObsoleteVersionGroup(entryDisplayNameSearchStore.cachePath, entryDisplayNameSearchStore.obsoletePaths),
      CacheObsoleteVersionGroup(entryRowSearchStore.cachePath, entryRowSearchStore.obsoletePaths)
    ).filter(_.obsolete.nonEmpty)

  private def cacheHasContent(path: Path): Boolean =
    if !Files.exists(path) then false
    else if Files.isRegularFile(path) then true
    else if Files.isDirectory(path) then
      var stream: java.util.stream.Stream[Path] = null
      try
        stream = Files.walk(path)
        val iterator = stream.iterator()
        var found = false
        while !found && iterator.hasNext do
          found = Files.isRegularFile(iterator.next())
        found
      catch case NonFatal(_) => false
      finally if stream != null then stream.close()
    else false

  private def isSafeObsoletePath(current: Path, obsolete: Path): Boolean =
    val normalizedCurrent = current.toAbsolutePath.normalize()
    val normalizedObsolete = obsolete.toAbsolutePath.normalize()
    normalizedCurrent != normalizedObsolete &&
      Option(normalizedCurrent.getParent).exists(parent => normalizedObsolete.startsWith(parent))

  private def deleteObsolete(path: Path): Unit =
    if Files.isDirectory(path) then ShardedCacheStore.deleteTree(path)
    else ShardedCacheStore.deleteIfExists(path)

  private def layerStatus(label: String, root: Path): CacheLayerStatus =
    if !Files.exists(root) then CacheLayerStatus(label, root, 0, 0L)
    else if Files.isRegularFile(root) then CacheLayerStatus(label, root, 1, Files.size(root))
    else
      var stream: java.util.stream.Stream[Path] = null
      try
        stream = Files.walk(root)
        val iterator = stream.iterator()
        var records = 0
        var bytes = 0L
        while iterator.hasNext do
          val path = iterator.next()
          if Files.isRegularFile(path) then
            records += 1
            bytes += Files.size(path)
        CacheLayerStatus(label, root, records, bytes)
      catch
        case NonFatal(_) => CacheLayerStatus(label, root, 0, 0L)
      finally if stream != null then stream.close()
