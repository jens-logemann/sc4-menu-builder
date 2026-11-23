package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.config.AppPaths
import ch.jevans.sc4menu.scan.PluginFile

import java.nio.file.Path

final class CoreDirectoryCache(
    val cacheRoot: Path = CoreDirectoryCache.DefaultCacheRoot,
    parallelism: Int = CoreDirectoryCache.defaultParallelism
):
  private val delegate =
    PluginDirectoryCache(
      cacheRoot = cacheRoot,
      parallelism = parallelism,
      progressSubject = "core game"
    )

  def clear(): Unit =
    delegate.clear()

  def refresh(
      files: Vector[PluginFile],
      progress: String => Unit = _ => ()
  ): PluginDirectoryCacheResult =
    delegate.refresh(files, includeDisabled = true, progress = progress)

object CoreDirectoryCache:
  val DefaultCacheRoot: Path =
    AppPaths.cacheDirectory.resolve("core-directory-packed-v1")

  val defaultParallelism: Int =
    PluginDirectoryCache.defaultParallelism
