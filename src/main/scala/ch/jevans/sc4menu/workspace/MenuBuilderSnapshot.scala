package ch.jevans.sc4menu.workspace

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.cache.{
  ButtonResourceCache,
  ButtonResourceCachePayload,
  CacheMaintenance,
  CoreDirectoryCache,
  CoreMenuIconCache,
  CoreMenuIconCacheStatus,
  PluginDirectoryCache,
  PluginManifestCache,
  PluginManifestCacheStatus,
  PluginManifestSaveWriter,
  PluginManifestSaveResult,
  CanonicalTreeCache,
  StartupMenuGraphCache
}
import ch.jevans.sc4menu.dbpf.{CompositeTgiLookup, DbpfPackageIndexResult, TgiIndex, TgiLookup}
import ch.jevans.sc4menu.menu.{
  ButtonIconResolution,
  ButtonIconResolver,
  ButtonResourceResolution,
  ButtonResourcePayloadReader,
  ButtonResourceResolver,
  CoreMenuIconResolution,
  MenuAssignmentIndex,
  MenuExportBaseState,
  MenuTopology,
  CanonicalTree,
  CanonicalTreeScanner,
  SubmenuPackageFacts
}
import ch.jevans.sc4menu.scan.{CoreGameScanner, DiagnosticSeverity, PluginScanResult, PluginScanner, ScanDiagnostic}
import ch.jevans.sc4menu.perf.{PerformanceSpan, PerformanceSpanRecorder}

import java.nio.file.Files
import scala.concurrent.duration.Duration

final case class MenuBuilderSnapshot(
    config: AppConfig,
    coreGameScan: PluginScanResult,
    localeScan: PluginScanResult,
    coreMenuIconIndex: DbpfPackageIndexResult,
    coreMenuIcons: CoreMenuIconResolution,
    pluginsScan: PluginScanResult,
    menuMetadataSource: PluginMenuMetadataSource,
    submenuIndex: DbpfPackageIndexResult,
    submenuTgiIndex: TgiIndex,
    submenuFacts: Vector[SubmenuPackageFacts],
    buttonTexts: ButtonResourceResolution,
    buttonIcons: ButtonIconResolution,
    assignmentIndex: MenuAssignmentIndex,
    canonicalTree: Option[CanonicalTree],
    topology: MenuTopology,
    elapsed: Duration,
    startupMenuGraphDiagnostics: Vector[ScanDiagnostic] = Vector.empty,
    phaseTimings: Vector[PerformanceSpan] = Vector.empty
):
  def diagnostics: Vector[ScanDiagnostic] =
    coreGameScan.diagnostics ++ localeScan.diagnostics ++ coreMenuIconIndex.diagnostics ++ coreMenuIcons.diagnostics ++
      pluginsScan.diagnostics ++ menuMetadataSource.diagnostics ++ submenuFacts.flatMap(_.diagnostics) ++
      buttonTexts.diagnostics ++ buttonIcons.diagnostics ++ canonicalTree.toVector.flatMap(_.diagnostics) ++
      startupMenuGraphDiagnostics

  def loadMenuMetadata(progress: String => Unit = _ => (), cancelIfRequested: () => Unit = () => ()): PluginMenuMetadataAnalysis =
    menuMetadataSource.load(progress, cancelIfRequested)

  def loadedMenuMetadata: Option[PluginMenuMetadataAnalysis] =
    menuMetadataSource.loadedMetadata

  lazy val coreTgiIndex: TgiIndex =
    TgiIndex.fromPackages(coreMenuIconIndex.packages)

  def loadedCombinedTgiLookup: Option[TgiLookup] =
    loadedMenuMetadata.map { metadata =>
      if coreMenuIconIndex.packages.isEmpty then metadata.pluginTgiIndex
      else CompositeTgiLookup(coreTgiIndex, metadata.pluginTgiIndex, coreMenuIconIndex.packages.size)
    }

  def pluginPackageCount: Int =
    menuMetadataSource.pluginPackageCount

  def pluginMetadataStatsView: PluginMenuMetadataStatsView =
    menuMetadataSource.statsView

  def patchCohorts =
    submenuFacts.flatMap(_.patchCohorts)

  def submenuButtonCount: Int =
    submenuFacts.map(_.submenuButtonCount).sum

  def completeButtonPackageCount: Int =
    submenuFacts.flatMap(_.buttonDatComposition).count(_.isCompleteButtonPackage)

  def submenuPatchPackageCount: Int =
    submenuFacts.count(_.patchCohortCount > 0)

  lazy val menuExportBaseState: MenuExportBaseState =
    MenuExportBaseState.fromIndex(assignmentIndex)

enum PluginManifestStartupMode:
  case ScanAndCompare
  case UseCachedIfAvailable
  case ForceScan

object MenuBuilderSnapshot:
  def load(
      config: AppConfig,
      progress: String => Unit = _ => (),
      pluginManifestMode: PluginManifestStartupMode = PluginManifestStartupMode.ScanAndCompare,
      parallelism: Int = PluginDirectoryCache.defaultParallelism
  ): MenuBuilderSnapshot =
    val manifestCache = PluginManifestCache()
    val request = manifestCache.prepareSave(config.pluginsFolder, config.includeDisabledFiles)
    request.run(writer => loadPrepared(config, progress, pluginManifestMode, parallelism, manifestCache, writer))

  private[sc4menu] def loadPrepared(
      config: AppConfig,
      progress: String => Unit,
      pluginManifestMode: PluginManifestStartupMode,
      parallelism: Int,
      manifestCache: PluginManifestCache,
      manifestWriter: PluginManifestSaveWriter
  ): MenuBuilderSnapshot =
    require(manifestWriter.matchesProfile(config.pluginsFolder, config.includeDisabledFiles) && manifestWriter.matchesCache(manifestCache),
      "Snapshot manifest admission belongs to different Plugins settings")
    val started = System.nanoTime()
    val phases = PerformanceSpanRecorder()
    val scanner = PluginScanner()
    val coreScanner = CoreGameScanner()
    progress("Scanning core game data...")
    val coreGameScan =
      phases.timeWith("snapshot: core game scan") {
        coreScanner.scan(config.gameDataFolder)
      }(scan => Vector("files" -> scan.files.size, "diagnostics" -> scan.diagnostics.size))
    progress("Scanning locale resources...")
    val localeScan =
      phases.timeWith("snapshot: locale scan") {
        coreScanner.scanLocale(config.localeDatFile)
      }(scan => Vector("files" -> scan.files.size, "diagnostics" -> scan.diagnostics.size))
    progress(s"Indexing ${coreGameScan.files.size} core game DAT files...")
    val coreDirectoryResult =
      phases.timeWith("snapshot: core game DAT index") {
        CoreDirectoryCache(parallelism = parallelism).refresh(coreGameScan.files, progress)
      }(result =>
        Vector(
          "packages" -> result.index.packages.size,
          "entries" -> result.index.entryCount,
          "diagnostics" -> result.index.diagnostics.size,
          "cacheHits" -> result.stats.cacheHits,
          "cacheMisses" -> result.stats.cacheMisses
        )
      )
    phases.addSpans(coreDirectoryResult.stats.phaseTimings)
    val coreMenuIconIndex = coreDirectoryResult.index
    progress("Resolving core menu icons...")
    val (coreMenuIcons, _) =
      phases.timeWith("snapshot: core menu icon resolution") {
        val result = CoreMenuIconCache().refresh(config.gameDataFolder, coreGameScan, coreMenuIconIndex)
        result.icons -> (if result.status == CoreMenuIconCacheStatus.Hit then "local cache" else s"core DAT (${result.status})")
      } { case (icons, source) =>
        Vector(
          "source" -> source,
          "parentIcons" -> icons.parentIcons.size,
          "groupIcons" -> icons.groupIcons.size,
          "diagnostics" -> icons.diagnostics.size
        )
      }
    progress("Checking cached Plugins manifest...")
    val cachedManifest =
      phases.timeWith("snapshot: plugin manifest cache load") {
        manifestCache.load(config.pluginsFolder, config.includeDisabledFiles)
      }(load =>
        Vector(
          "status" -> load.status,
          "files" -> load.result.map(_.files.size).getOrElse(0),
          "message" -> load.message.getOrElse("")
        ).filter(_._2.toString.nonEmpty)
      )
    val pluginsScan =
      if pluginManifestMode == PluginManifestStartupMode.UseCachedIfAvailable && cachedManifest.result.nonEmpty then
        progress("Using cached Plugins manifest; validating Plugins folder in the background...")
        phases.timeWith("snapshot: plugin manifest selection") {
          cachedManifest.result.get
        }(scan =>
          Vector(
            "mode" -> pluginManifestMode,
            "source" -> scan.source,
            "files" -> scan.files.size,
            "diagnostics" -> scan.diagnostics.size
          )
        )
      else
        val scanReason =
          pluginManifestMode match
            case PluginManifestStartupMode.ForceScan => "forced"
            case PluginManifestStartupMode.ScanAndCompare => "configured"
            case PluginManifestStartupMode.UseCachedIfAvailable =>
              cachedManifest.message.getOrElse {
                cachedManifest.status match
                  case PluginManifestCacheStatus.Missing  => "cache missing"
                  case PluginManifestCacheStatus.Mismatch => "cache belongs to different settings"
                  case PluginManifestCacheStatus.Corrupt  => "cache corrupt"
                  case PluginManifestCacheStatus.Hit      => "cache unavailable"
              }
        progress(s"Scanning Plugins folder ($scanReason)...")
        val scannedPlugins =
          phases.timeWith("snapshot: plugins file scan") {
            scanner.scan(config.pluginsFolder, config.includeDisabledFiles, progress = progress)
          }(scan => Vector("files" -> scan.files.size, "diagnostics" -> scan.diagnostics.size))
        val manifestComparison =
          phases.timeWith("snapshot: plugin manifest comparison") {
            cachedManifest.result match
              case Some(cached) if PluginManifestCache.sameFiles(cached.files, scannedPlugins.files) => "match"
              case Some(_)                                                                          => "changed"
              case None if cachedManifest.status == PluginManifestCacheStatus.Missing                => "missing"
              case None if cachedManifest.status == PluginManifestCacheStatus.Mismatch               => "settings mismatch"
              case None                                                                              => "unavailable"
          }(status =>
            Vector(
              "status" -> status,
              "cachedFiles" -> cachedManifest.result.map(_.files.size).getOrElse(0),
              "scannedFiles" -> scannedPlugins.files.size
            )
          )
        val manifestNeedsDirectoryUpgrade =
          cachedManifest.result.exists(_.directories.isEmpty) && scannedPlugins.directories.nonEmpty
        val manifestSave =
          phases.timeWith("snapshot: plugin manifest cache save") {
            val unchanged = cachedManifest.result.exists(cached =>
              manifestComparison == "match" && cached.directories == scannedPlugins.directories)
            if scannedPlugins.diagnostics.exists(_.severity == DiagnosticSeverity.Error) then
              PluginManifestSaveResult.Rejected("Plugins scan failed; manifest cache was not updated")
            else
              manifestWriter.saveInventory(scannedPlugins.files, scannedPlugins.directories,
                unchangedFromPreparedBaseline = unchanged)
          } {
            case saved @ (PluginManifestSaveResult.Saved | PluginManifestSaveResult.Unchanged) =>
              Vector(
                "status" -> (if saved == PluginManifestSaveResult.Unchanged then "unchanged" else "saved"),
                "comparison" -> manifestComparison,
                "directoryUpgrade" -> manifestNeedsDirectoryUpgrade
              )
            case PluginManifestSaveResult.Rejected(message) =>
              Vector("status" -> "failed", "message" -> message, "comparison" -> manifestComparison, "directoryUpgrade" -> manifestNeedsDirectoryUpgrade)
          }
        manifestSave.toEither match
          case Right(_) => scannedPlugins
          case Left(message) =>
            scannedPlugins.copy(
              diagnostics = scannedPlugins.diagnostics :+
                ScanDiagnostic(
                  Some(manifestCache.cachePath),
                  DiagnosticSeverity.Warning,
                  s"Could not save Plugins manifest cache: $message"
                )
            )
    progress("Checking startup menu graph cache...")
    val startupGraphCache = StartupMenuGraphCache()
    val startupGraphLoad =
      phases.timeWith("snapshot: startup menu graph cache load") {
        startupGraphCache.load(pluginsScan.files, config.includeDisabledFiles)
      }(load =>
        Vector(
          "status" -> load.status,
          "submenuFacts" -> load.graph.map(_.submenuFacts.size).getOrElse(0),
          "pluginPackages" -> load.graph.map(_.pluginPackageCount).getOrElse(0),
          "texts" -> load.graph.map(_.buttonResources.text.textsByTgi.size).getOrElse(0),
          "icons" -> load.graph.map(_.buttonResources.icons.images.size).getOrElse(0),
          "message" -> load.message.getOrElse("")
        ).filter(_._2.toString.nonEmpty)
      )
    val menuGraph =
      startupGraphLoad.graph match
        case Some(graph) =>
          progress("Using startup menu graph cache; full plugin metadata will hydrate in the background...")
          val submenuIndex = graph.menuPackageIndex
          val submenuFacts = graph.submenuFacts
          val submenuTgiIndex =
            phases.timeWith("snapshot: startup graph menu TGI index") {
              TgiIndex.fromPackages(submenuIndex.packages)
            }(index => Vector("uniqueTgis" -> index.size, "overwritten" -> index.overwrittenOccurrences.size))
          val buttonTexts =
            phases.timeWith("snapshot: startup graph submenu text resolution") {
              ButtonResourceResolver.resolveFromPayload(submenuFacts, graph.buttonResources.text)
            }(texts => Vector("buttons" -> texts.buttonCount, "names" -> texts.nameCount, "descriptions" -> texts.descriptionCount))
          val buttonIcons =
            phases.timeWith("snapshot: startup graph submenu icon resolution") {
              ButtonIconResolver.resolveFromPayload(submenuFacts, graph.buttonResources.icons)
            }(icons => Vector("buttons" -> icons.buttonCount, "resolved" -> icons.resolvedIconCount))
          ResolvedMenuGraph(
            menuMetadataSource = PluginMenuMetadataSource.lazyFromStartupGraph(
              pluginFiles = pluginsScan.files,
              includeDisabled = config.includeDisabledFiles,
              pluginPackageCountValue = graph.pluginPackageCount,
              initialDiagnostics = graph.metadataDiagnostics
            ),
            submenuIndex = submenuIndex,
            submenuTgiIndex = submenuTgiIndex,
            submenuFacts = submenuFacts,
            buttonTexts = buttonTexts,
            buttonIcons = buttonIcons,
            startupMenuGraphDiagnostics = Vector.empty
          )
        case None =>
          val menuMetadata =
            phases.timeWith("snapshot: plugin metadata analysis") {
              PluginMenuMetadataAnalysis.build(
                pluginFiles = pluginsScan.files,
                includeDisabled = config.includeDisabledFiles,
                parallelism = parallelism,
                progress = message => progress(s"Loading plugin and submenu indexes: $message")
              )
            }(metadata =>
              Vector(
                "pluginPackages" -> metadata.pluginIndex.packages.size,
                "submenuFacts" -> metadata.submenuFacts.size,
                "assignments" -> metadata.submenuFacts.flatMap(_.patchCohorts).flatMap(_.assignments).size,
                "diagnostics" -> metadata.diagnostics.size
              )
            )
          val submenuIndex = menuMetadata.menuPackageIndex
          val submenuTgiIndex = menuMetadata.menuTgiIndex
          val submenuFacts = menuMetadata.submenuFacts
          progress("Checking submenu resource cache...")
          val buttonResourceCache = ButtonResourceCache()
          val cachedButtonResources =
            phases.timeWith("snapshot: submenu resource cache load") {
              buttonResourceCache.load(submenuFacts, menuMetadata.pluginIndex.packages)
            }(load =>
              Vector(
                "status" -> load.status,
                "texts" -> load.payload.map(_.text.textsByTgi.size).getOrElse(0),
                "images" -> load.payload.map(_.icons.images.size).getOrElse(0),
                "message" -> load.message.getOrElse("")
              ).filter(_._2.toString.nonEmpty)
            )
          val liveButtonResources =
            cachedButtonResources.payload match
              case Some(_) => None
              case None =>
                progress("Reading submenu button resources...")
                Some(
                  phases.timeWith("snapshot: submenu resource live read") {
                    ButtonResourcePayloadReader.readPayloads(submenuFacts, menuMetadata.pluginIndex.packages)
                  } { case (textPayload, iconPayload) =>
                    Vector(
                      "texts" -> textPayload.textsByTgi.size,
                      "textDiagnostics" -> textPayload.diagnostics.size,
                      "images" -> iconPayload.images.size,
                      "imageDiagnostics" -> iconPayload.diagnostics.size
                    )
                  }
                )
          progress("Resolving submenu text resources...")
          val (rawButtonTexts, textPayloadForCache) =
            phases.timeWith("snapshot: submenu text resolution") {
              cachedButtonResources.payload match
                case Some(payload) =>
                  ButtonResourceResolver.resolveFromPayload(submenuFacts, payload.text) -> payload.text
                case None =>
                  val payload = liveButtonResources.map(_._1).getOrElse(ButtonResourcePayloadReader.readPayloads(submenuFacts, menuMetadata.pluginIndex.packages)._1)
                  ButtonResourceResolver.resolveFromPayload(submenuFacts, payload) -> payload
            } { case (texts, payload) =>
              Vector(
                "source" -> (if cachedButtonResources.isHit then "cache" else "live"),
                "buttons" -> texts.buttonCount,
                "names" -> texts.nameCount,
                "descriptions" -> texts.descriptionCount,
                "texts" -> payload.textsByTgi.size,
                "diagnostics" -> texts.diagnostics.size
              )
            }
          progress("Resolving submenu icon resources...")
          val (buttonIcons, iconPayloadForCache) =
            phases.timeWith("snapshot: submenu icon resolution") {
              cachedButtonResources.payload match
                case Some(payload) =>
                  ButtonIconResolver.resolveFromPayload(submenuFacts, payload.icons) -> payload.icons
                case None =>
                  val payload = liveButtonResources.map(_._2).getOrElse(ButtonResourcePayloadReader.readPayloads(submenuFacts, menuMetadata.pluginIndex.packages)._2)
                  ButtonIconResolver.resolveFromPayload(submenuFacts, payload) -> payload
            } { case (icons, payload) =>
              Vector(
                "source" -> (if cachedButtonResources.isHit then "cache" else "live"),
                "buttons" -> icons.buttonCount,
                "resolved" -> icons.resolvedIconCount,
                "images" -> payload.images.size,
                "diagnostics" -> icons.diagnostics.size
              )
            }
          val buttonResourceCacheSave =
            phases.timeWith("snapshot: submenu resource cache save") {
              if cachedButtonResources.isHit then Right(false)
              else
                buttonResourceCache.save(
                  submenuFacts,
                  menuMetadata.pluginIndex.packages,
                  ButtonResourceCachePayload(textPayloadForCache, iconPayloadForCache)
                )
            } {
              case Right(saved) =>
                Vector("status" -> (if cachedButtonResources.isHit then "unchanged" else if saved then "saved" else "skipped-incomplete"))
              case Left(message) =>
                Vector("status" -> "failed", "message" -> message)
            }
          val buttonTexts =
            buttonResourceCacheSave.left.toOption match
              case Some(message) =>
                rawButtonTexts.copy(
                  diagnostics = rawButtonTexts.diagnostics :+
                    ScanDiagnostic(
                      Some(buttonResourceCache.cachePath),
                      DiagnosticSeverity.Warning,
                      s"Could not save submenu resource cache: $message"
                    )
                )
              case None => rawButtonTexts
          val startupGraphSave =
            phases.timeWith("snapshot: startup menu graph cache save") {
              startupGraphCache.save(
                pluginFiles = pluginsScan.files,
                includeDisabled = config.includeDisabledFiles,
                pluginPackageCount = menuMetadata.pluginIndex.packages.size,
                submenuFacts = submenuFacts,
                buttonResources = ButtonResourceCachePayload(textPayloadForCache, iconPayloadForCache),
                metadataDiagnostics = menuMetadata.diagnostics
              )
            } {
              case Right(saved)  => Vector("status" -> (if saved then "saved" else "skipped-incomplete"))
              case Left(message) => Vector("status" -> "failed", "message" -> message)
            }
          val startupGraphDiagnostics =
            startupGraphSave.left.toOption.map { message =>
              ScanDiagnostic(
                Some(startupGraphCache.cachePath),
                DiagnosticSeverity.Warning,
                s"Could not save startup menu graph cache: $message"
              )
            }.toVector
          ResolvedMenuGraph(
            menuMetadataSource = PluginMenuMetadataSource.eager(menuMetadata),
            submenuIndex = submenuIndex,
            submenuTgiIndex = submenuTgiIndex,
            submenuFacts = submenuFacts,
            buttonTexts = buttonTexts,
            buttonIcons = buttonIcons,
            startupMenuGraphDiagnostics = startupGraphDiagnostics
          )
    val submenuIndex = menuGraph.submenuIndex
    val submenuTgiIndex = menuGraph.submenuTgiIndex
    val submenuFacts = menuGraph.submenuFacts
    val buttonTexts = menuGraph.buttonTexts
    val buttonIcons = menuGraph.buttonIcons
    progress("Building menu assignment index...")
    val assignmentIndex =
      phases.timeWith("snapshot: menu assignment index") {
        MenuAssignmentIndex.fromFacts(submenuFacts)
      }(index => Vector("assignments" -> index.assignments.size, "overridden" -> index.overriddenAssignments.size))
    progress("Loading canonical menu tree...")
    val canonicalTree =
      config.canonicalTreeSourceFolder.filter(Files.exists(_)) match
        case None =>
          phases.timeWith("snapshot: canonical tree cache load") {
            Option.empty[CanonicalTree]
          }(_ => Vector("status" -> "unconfigured", "loaded" -> false))
        case Some(root) =>
          val cache = CanonicalTreeCache()
          val cachedTree =
            phases.timeWith("snapshot: canonical tree cache load") {
              cache.load(root)
            }(load =>
              Vector(
                "status" -> load.status,
                "directories" -> load.result.map(_.directoryCount).getOrElse(0),
                "buttons" -> load.result.map(_.buttonCount).getOrElse(0),
                "message" -> load.message.getOrElse("")
              ).filter(_._2.toString.nonEmpty)
            )
          cachedTree.result.orElse {
            progress("Scanning canonical menu tree...")
            val scanned =
              phases.timeWith("snapshot: canonical tree scan") {
                CanonicalTreeScanner().scan(root)
              }(tree => Vector("directories" -> tree.directoryCount, "buttons" -> tree.buttonCount, "diagnostics" -> tree.diagnostics.size))
            val saved =
              phases.timeWith("snapshot: canonical tree cache save") {
                cache.save(root, scanned)
              } {
                case Right(_)      => Vector("status" -> "saved")
                case Left(message) => Vector("status" -> "failed", "message" -> message)
              }
            Some(
              saved.left.toOption match
                case Some(message) =>
                  scanned.copy(
                    diagnostics = scanned.diagnostics :+
                      ScanDiagnostic(
                        Some(cache.cachePath),
                        DiagnosticSeverity.Warning,
                        s"Could not save canonical tree cache: $message"
                      )
                  )
                case None => scanned
            )
          }
    progress("Building submenu topology...")
    val topology =
      phases.timeWith("snapshot: menu topology") {
        MenuTopology.fromFacts(submenuFacts, canonicalTree.map(_.parentRefs).getOrElse(Vector.empty))
      }(tree => Vector("buttons" -> tree.buttons.size, "parents" -> tree.childrenByParentId.size, "orphans" -> tree.orphanEntries.size))
    phases.timeWith("snapshot: obsolete cache pruning") {
      CacheMaintenance().pruneObsoleteVersions()
    }(result => Vector("deleted" -> result.deletedCount, "skipped" -> result.skipped.size))
    progress("Snapshot indexes ready; rendering startup view...")
    val elapsed = Duration.fromNanos(System.nanoTime() - started)

    MenuBuilderSnapshot(
      config = config,
      coreGameScan = coreGameScan,
      localeScan = localeScan,
      coreMenuIconIndex = coreMenuIconIndex,
      coreMenuIcons = coreMenuIcons,
      pluginsScan = pluginsScan,
      menuMetadataSource = menuGraph.menuMetadataSource,
      submenuIndex = submenuIndex,
      submenuTgiIndex = submenuTgiIndex,
      submenuFacts = submenuFacts,
      buttonTexts = buttonTexts,
      buttonIcons = buttonIcons,
      assignmentIndex = assignmentIndex,
      canonicalTree = canonicalTree,
      topology = topology,
      elapsed = elapsed,
      startupMenuGraphDiagnostics = menuGraph.startupMenuGraphDiagnostics,
      phaseTimings = phases.result ++ menuGraph.menuMetadataSource.phaseTimings
    )

  private final case class ResolvedMenuGraph(
      menuMetadataSource: PluginMenuMetadataSource,
      submenuIndex: DbpfPackageIndexResult,
      submenuTgiIndex: TgiIndex,
      submenuFacts: Vector[SubmenuPackageFacts],
      buttonTexts: ButtonResourceResolution,
      buttonIcons: ButtonIconResolution,
      startupMenuGraphDiagnostics: Vector[ScanDiagnostic]
  )
