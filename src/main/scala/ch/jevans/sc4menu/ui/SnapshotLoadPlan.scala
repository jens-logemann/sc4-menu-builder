package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.workspace.PluginManifestStartupMode
import ch.jevans.sc4menu.cache.{PluginDirectoryCache, PluginManifestCache, PluginManifestSaveWriter}
import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.managed.{ManagedProjectLoad, ManagedProjectStore}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

import java.nio.file.Path

trait SnapshotLoadOperations:
  def loadSnapshot(config: AppConfig, mode: PluginManifestStartupMode, progress: String => Unit): MenuBuilderSnapshot =
    MenuBuilderSnapshot.load(config, progress, pluginManifestMode = mode)
  def loadManagedProject(outputFolder: Path): ManagedProjectLoad = ManagedProjectStore.loadOrCreate(outputFolder)

object SnapshotLoadOperations:
  val Default: SnapshotLoadOperations = new SnapshotLoadOperations {}

  private[sc4menu] def withManifestWriter(cache: PluginManifestCache, writer: PluginManifestSaveWriter): SnapshotLoadOperations =
    new SnapshotLoadOperations:
      override def loadSnapshot(config: AppConfig, mode: PluginManifestStartupMode, progress: String => Unit): MenuBuilderSnapshot =
        MenuBuilderSnapshot.loadPrepared(config, progress, mode, PluginDirectoryCache.defaultParallelism, cache, writer)

/** One admitted configuration shared by both load stages; construction performs no IO. */
final case class SnapshotLoadPlan(config: AppConfig, manifestMode: PluginManifestStartupMode):
  def build[A](operations: SnapshotLoadOperations, progress: String => Unit)(
      assemble: (MenuBuilderSnapshot, ManagedProjectLoad) => A
  ): A =
    val snapshot = operations.loadSnapshot(config, manifestMode, progress)
    val managedProject = operations.loadManagedProject(config.outputFolder)
    assemble(snapshot, managedProject)
