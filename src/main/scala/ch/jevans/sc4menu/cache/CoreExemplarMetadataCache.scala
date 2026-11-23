package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.config.AppPaths
import ch.jevans.sc4menu.dbpf.DbpfPackageIndex
import ch.jevans.sc4menu.menu.VanillaMenuEntryIndexer

import java.nio.file.Path

final class CoreExemplarMetadataCache(
    val cacheRoot: Path = CoreExemplarMetadataCache.DefaultCacheRoot,
    parallelism: Int = CoreExemplarMetadataCache.defaultParallelism
):
  private val delegate =
    PluginExemplarMetadataCache(
      cacheRoot = cacheRoot,
      parallelism = parallelism,
      interestingProperties = VanillaMenuEntryIndexer.InterestingProperties
    )

  def clear(): Unit =
    delegate.clear()

  def refresh(
      packages: Vector[DbpfPackageIndex],
      progress: String => Unit = _ => ()
  ): PluginExemplarMetadataCacheResult =
    delegate.refresh(packages, progress)

object CoreExemplarMetadataCache:
  val DefaultCacheRoot: Path =
    AppPaths.cacheDirectory.resolve("core-exemplars-packed-v1")

  val defaultParallelism: Int =
    PluginExemplarMetadataCache.defaultParallelism
