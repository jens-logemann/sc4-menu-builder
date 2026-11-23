package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfigStore
import ch.jevans.sc4menu.cache.{
  PluginDirectoryCache,
  PluginExemplarMetadataCache,
  PluginPackageMetadataCacheRefresh
}
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexer, TgiIndex}
import ch.jevans.sc4menu.logging.AppLogger
import ch.jevans.sc4menu.menu.VanillaMenuEntryIndexer
import ch.jevans.sc4menu.model.{Hex, TopLevelMenuIds}
import ch.jevans.sc4menu.scan.PluginScanner
import ch.jevans.sc4menu.util.Parallelism
import ch.jevans.sc4menu.workspace.{PluginMenuMetadataAnalysis, PluginVanillaAnalysis}

import java.nio.file.Path
import scala.concurrent.duration.Duration

object PluginVanillaScanBenchmarkCli:
  def main(args: Array[String]): Unit =
    AppLogger.configure()

    val options = BenchmarkOptions.parse(args.toVector)
    val config = AppConfigStore.load().config
    val scanRoot = options.scanRoot(config.pluginsFolder)
    val parallelism = options.parallelism.getOrElse(DbpfPackageIndexer.defaultParallelism)
    val useCache = options.useDirectoryCache || options.rebuildCache
    val directoryCache = PluginDirectoryCache(parallelism = parallelism)
    val exemplarCache = PluginExemplarMetadataCache(parallelism = parallelism)
    if options.rebuildCache then
      directoryCache.clear()
      exemplarCache.clear()

    println("Plugin vanilla scan benchmark")
    println(s"Plugins: ${config.pluginsFolder}")
    println(s"Scan root: $scanRoot")
    println(s"Include disabled: ${config.includeDisabledFiles}")
    println(s"Native CPU threads: ${Parallelism.nativeThreadCount}")
    println(s"Parallelism: $parallelism")
    println(s"Directory/exemplar cache: ${if useCache then "enabled" else "disabled"}")
    if options.metadataReuse then println("Metadata reuse: enabled")
    if options.rebuildCache then println("Cache rebuild: requested")
    options.limit.foreach(limit => println(s"File limit: $limit"))
    options.parentId.foreach(parent => println(s"Parent filter: $parent"))
    println()

    val (scan, scanTime) =
      timed("File walk") {
        PluginScanner().scan(scanRoot, config.includeDisabledFiles)
      }
    val files = options.limit.map(scan.files.take).getOrElse(scan.files)
    println(s"Plugin files: ${scan.files.size}; benchmark files: ${files.size}; scan diagnostics: ${scan.diagnostics.size}")

    if options.metadataReuse then
      runMetadataReuseBenchmark(
        files = files,
        includeDisabled = config.includeDisabledFiles,
        parallelism = parallelism,
        directoryCache = directoryCache,
        exemplarCache = exemplarCache,
        parentId = options.parentId,
        scanTime = scanTime
      )
      return

    val ((index, cachedExemplarResult), indexTime) =
      timed(if useCache then "Plugin package metadata cache" else "DBPF directory index") {
        if useCache then
          val result =
            PluginPackageMetadataCacheRefresh.refresh(
              files = files,
              includeDisabled = config.includeDisabledFiles,
              directoryCache = directoryCache,
              exemplarCache = exemplarCache,
              parallelism = parallelism
            )
          println(
            f"Directory cache: hits=${result.directory.stats.cacheHits}, misses=${result.directory.stats.cacheMisses}, " +
              f"parsed=${result.directory.stats.parsedFiles}, stale=${result.directory.stats.staleOrUnreadableRecords}, " +
              f"hitRate=${result.directory.stats.hitRate * 100.0}%.1f%%"
          )
          println(
            f"Exemplar cache: hits=${result.exemplars.stats.cacheHits}, misses=${result.exemplars.stats.cacheMisses}, " +
              f"parsed=${result.exemplars.stats.parsedPackages}, stale=${result.exemplars.stats.staleOrUnreadableRecords}, " +
              f"hitRate=${result.exemplars.stats.hitRate * 100.0}%.1f%%"
          )
          result.directory.index -> Some(result.exemplars)
        else DbpfPackageIndexer(parallelism).index(files, includeDisabled = config.includeDisabledFiles) -> None
      }
    println(
      s"Indexed packages: ${index.packages.size}; entries: ${index.entryCount}; " +
        s"index diagnostics: ${index.diagnostics.size}"
    )

    val (tgiIndex, tgiTime) =
      timed("TGI override index") {
        TgiIndex.fromPackages(index.packages)
      }
    println(s"Unique TGIs: ${tgiIndex.size}; overwritten occurrences: ${tgiIndex.overwrittenOccurrences.size}")

    val (vanilla, vanillaTime) =
      timed("Vanilla exemplar decode") {
        cachedExemplarResult match
          case Some(result) =>
            val vanilla = VanillaMenuEntryIndexer(parallelism).indexSnapshots(result.packageSnapshots, tgiIndex)
            vanilla.copy(diagnostics = vanilla.diagnostics ++ result.diagnostics)
          case None =>
            VanillaMenuEntryIndexer(parallelism).index(index.packages, tgiIndex)
      }

    val scopedEntries = options.parentId match
      case Some(parentId) => vanilla.entriesForParent(parentId)
      case None           => vanilla.entries
    println(
      s"Vanilla entries: ${vanilla.entries.size}; scoped entries: ${scopedEntries.size}; " +
        s"overwritten vanilla entries: ${vanilla.overwrittenEntries.size}; vanilla diagnostics: ${vanilla.diagnostics.size}"
    )
    println()
    println("Top parents:")
    vanilla.entriesByParentId.toVector
      .sortBy { case (parent, entries) => (-entries.size, parent) }
      .take(20)
      .foreach { case (parent, entries) =>
        println(f"- $parent%-12s ${entries.size}%6d")
      }

    println()
    println("Timings:")
    println(s"- file walk:             ${scanTime.toMillis} ms")
    println(s"- DBPF metadata/index:   ${indexTime.toMillis} ms")
    println(s"- TGI override index:    ${tgiTime.toMillis} ms")
    println(s"- vanilla exemplar scan: ${vanillaTime.toMillis} ms")
    println(s"- total measured:        ${(scanTime + indexTime + tgiTime + vanillaTime).toMillis} ms")
    println(s"- used heap:             ${usedHeapMiB} MiB")

  private def runMetadataReuseBenchmark(
      files: Vector[ch.jevans.sc4menu.scan.PluginFile],
      includeDisabled: Boolean,
      parallelism: Int,
      directoryCache: PluginDirectoryCache,
      exemplarCache: PluginExemplarMetadataCache,
      parentId: Option[String],
      scanTime: Duration
  ): Unit =
    val (metadata, metadataTime) =
      timed("Startup plugin metadata analysis") {
        PluginMenuMetadataAnalysis.build(
          pluginFiles = files,
          includeDisabled = includeDisabled,
          parallelism = parallelism,
          directoryCache = Some(directoryCache),
          exemplarCache = Some(exemplarCache)
        )
      }
    println(
      f"Directory cache: hits=${metadata.directoryStats.cacheHits}, misses=${metadata.directoryStats.cacheMisses}, " +
        f"parsed=${metadata.directoryStats.parsedFiles}, stale=${metadata.directoryStats.staleOrUnreadableRecords}, " +
        f"hitRate=${metadata.directoryStats.hitRate * 100.0}%.1f%%"
    )
    println(
      f"Exemplar cache: hits=${metadata.exemplarStats.cacheHits}, misses=${metadata.exemplarStats.cacheMisses}, " +
        f"parsed=${metadata.exemplarStats.parsedPackages}, stale=${metadata.exemplarStats.staleOrUnreadableRecords}, " +
        f"hitRate=${metadata.exemplarStats.hitRate * 100.0}%.1f%%"
    )
    println(
      s"Plugin packages: ${metadata.pluginIndex.packages.size}; menu packages: ${metadata.menuPackageIndex.packages.size}; " +
        s"submenu facts: ${metadata.submenuFacts.size}; diagnostics: ${metadata.diagnostics.size}"
    )

    val (analysis, vanillaTime) =
      timed("Vanilla analysis from startup metadata") {
        PluginVanillaAnalysis.fromMetadata(
          metadata = metadata,
          corePackages = Vector.empty,
          parallelism = parallelism
        )
      }
    val scopedEntries = parentId match
      case Some(parent) => analysis.vanillaEntries.entriesForParent(parent)
      case None         => analysis.vanillaEntries.entries
    println(
      s"Vanilla entries: ${analysis.vanillaEntries.entries.size}; scoped entries: ${scopedEntries.size}; " +
        s"overwritten vanilla entries: ${analysis.vanillaEntries.overwrittenEntries.size}; diagnostics: ${analysis.diagnostics.size}"
    )
    println()
    println("Timings:")
    println(s"- file walk:              ${scanTime.toMillis} ms")
    println(s"- plugin metadata model:  ${metadataTime.toMillis} ms")
    println(s"- vanilla from metadata:  ${vanillaTime.toMillis} ms")
    println(s"- total measured:         ${(scanTime + metadataTime + vanillaTime).toMillis} ms")
    println(s"- used heap:              ${usedHeapMiB} MiB")

  private def timed[A](label: String)(body: => A): (A, Duration) =
    val started = System.nanoTime()
    val value = body
    val elapsed = Duration.fromNanos(System.nanoTime() - started)
    println(s"$label completed in ${elapsed.toMillis} ms")
    value -> elapsed

  private def usedHeapMiB: Long =
    val runtime = Runtime.getRuntime
    (runtime.totalMemory() - runtime.freeMemory()) / (1024L * 1024L)

private final case class BenchmarkOptions(
    limit: Option[Int],
    parentId: Option[String],
    parallelism: Option[Int],
    subfolder: Option[String],
    root: Option[Path],
    useDirectoryCache: Boolean,
    rebuildCache: Boolean,
    metadataReuse: Boolean
):
  def scanRoot(defaultPluginsRoot: Path): Path =
    root.getOrElse(subfolder.map(defaultPluginsRoot.resolve).getOrElse(defaultPluginsRoot))

private object BenchmarkOptions:
  def parse(args: Vector[String]): BenchmarkOptions =
    args.foldLeft(
      BenchmarkOptions(None, None, None, None, None, useDirectoryCache = false, rebuildCache = false, metadataReuse = false)
    ) { (options, arg) =>
      arg match
        case value if value.startsWith("--limit=") =>
          options.copy(limit = value.stripPrefix("--limit=").toIntOption)
        case value if value.startsWith("--parent=") =>
          options.copy(parentId = Some(parent(value.stripPrefix("--parent="))))
        case value if value.startsWith("--parallelism=") =>
          options.copy(parallelism = value.stripPrefix("--parallelism=").toIntOption.filter(_ > 0))
        case value if value.startsWith("--subfolder=") =>
          options.copy(subfolder = Some(value.stripPrefix("--subfolder=").trim).filter(_.nonEmpty))
        case value if value.startsWith("--root=") =>
          options.copy(root = Some(Path.of(value.stripPrefix("--root=").trim)))
        case "--cache" | "--directory-cache" =>
          options.copy(useDirectoryCache = true)
        case "--rebuild-cache" =>
          options.copy(useDirectoryCache = true, rebuildCache = true)
        case "--metadata-reuse" =>
          options.copy(useDirectoryCache = true, metadataReuse = true)
        case "fire" | "--fire" =>
          options.copy(parentId = Some(Hex.u32(TopLevelMenuIds.Fire)))
        case _ =>
          options
    }

  private def parent(value: String): String =
    value.trim.toLowerCase(java.util.Locale.ROOT) match
      case "fire" => Hex.u32(TopLevelMenuIds.Fire)
      case other  => Hex.parseU32(other).map(Hex.u32).getOrElse(value.trim)
