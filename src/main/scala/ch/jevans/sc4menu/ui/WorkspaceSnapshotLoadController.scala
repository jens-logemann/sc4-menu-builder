package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{PluginManifestCache, PluginManifestSaveWriter}
import ch.jevans.sc4menu.config.{AppConfig, AppConfigPathValidator, ConfigPathIssue}
import ch.jevans.sc4menu.managed.ManagedProjectLoad
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginManifestStartupMode}
import java.util.logging.Logger
import javax.swing.SwingUtilities

private[ui] object WorkspaceSnapshotLoadController:
  trait Host[A]:
    def isOpen: Boolean
    def currentConfig: AppConfig
    def rejectPaths(issues: Vector[ConfigPathIssue]): Unit
    def prepareReload(config: AppConfig, generation: Long, rebuildToken: Long): SnapshotLoadHost[A]
    def assemble(snapshot: MenuBuilderSnapshot, project: ManagedProjectLoad): A

/** Captures one load configuration and transfers manifest lifetime to the existing physical worker. */
private[ui] final class WorkspaceSnapshotLoadController[A](worker: SnapshotLoadWorker[A],
    transitions: WorkspaceTransitionState, rebuild: CacheRebuildRefreshState, logger: Logger,
    host: WorkspaceSnapshotLoadController.Host[A],
    cacheFactory: () => PluginManifestCache = () => PluginManifestCache(),
    operations: (PluginManifestCache, PluginManifestSaveWriter) => SnapshotLoadOperations = SnapshotLoadOperations.withManifestWriter,
    validate: AppConfig => Vector[ConfigPathIssue] = AppConfigPathValidator.loadBlockingIssues):
  def load(forcePluginScan: Boolean): Unit =
    require(SwingUtilities.isEventDispatchThread, "Workspace load admission belongs to EDT")
    if !host.isOpen then return
    val loadConfig = host.currentConfig
    val manifestCache = cacheFactory()
    val manifestRequest = manifestCache.prepareSave(loadConfig.pluginsFolder, loadConfig.includeDisabledFiles)
    var transferred = false
    try
      val rebuildToken = rebuild.reloadToken
      val issues = validate(loadConfig)
      if issues.nonEmpty then
        logger.warning(s"Skipping snapshot load because configured paths are unavailable: ${issues.map(_.path).mkString(", ")}")
        host.rejectPaths(issues)
        return
      val generation = transitions.advanceGeneration()
      logger.info(
        s"Loading snapshot; plugins=${loadConfig.pluginsFolder}; core=${loadConfig.gameDataFolder.getOrElse("not configured")}; " +
          s"locale=${loadConfig.localeDatFile.getOrElse("not configured")}; output=${loadConfig.outputFolder}")
      val loadHost = host.prepareReload(loadConfig, generation, rebuildToken)
      val mode = if forcePluginScan then PluginManifestStartupMode.ForceScan else PluginManifestStartupMode.UseCachedIfAvailable
      val plan = SnapshotLoadPlan(loadConfig, mode)
      transferred = worker.load(
        build = progress => manifestRequest.run(writer => plan.build(operations(manifestCache, writer), progress)(host.assemble)),
        host = loadHost,
        abandonQueued = () => manifestRequest.abandonQueued())
    finally if !transferred then manifestRequest.abandonQueued()
