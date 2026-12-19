package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{
  CacheMaintenance,
  CacheRebuildResult,
  DisplaySnapshotRequest,
  EntryRowSearchCacheLoad,
  EntryRowSearchIndex,
  EntryRowSearchStore,
  PluginVanillaGraphCache,
  PluginManifestCache,
  TreeEntrySummaryCacheLoad,
  TreeEntrySummaryCacheResolution
}
import ch.jevans.sc4menu.config.{
  AppConfig,
  AppConfigAutosaveController,
  AppConfigPathValidator,
  AppConfigStore,
  AppPaths,
  ConfigPathIssue,
  EntryFilterPreferences,
  ExportFilterPreferences,
  IconBuilderPreferences,
  TreeFilterPreferences,
  UiPreferences,
  EntryScopePreferences
}
import ch.jevans.sc4menu.dbpf.{ImageResourceSnapshot, TgiLookup}
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.logging.AppLogger
import ch.jevans.sc4menu.managed.{
  ManagedChangeRemovalResult,
  ManagedDisplayResourceEdit,
  ManagedDisplayResourceEdits,
  ManagedEntryLocationReviewIndex,
  ManagedGeneratedEntryAlias,
  ManagedGeneratedEntryAliases,
  ManagedGeneratedMenuButton,
  ManagedGeneratedMenuButtons,
  ManagedMenuProject,
  ManagedMenuOperation,
  ManagedOutputBaseline,
  PublishedManagedOutputPlanProjection,
  ManagedOutputFolderRepairRecommendation,
  ManagedOutputPath,
  ManagedProjectHealth,
  ManagedProjectLoad,
  ManagedProjectSession,
  ManagedProjectStore
}
import ch.jevans.sc4menu.menu.{
  CoreMenuIconResolution,
  EntryDisplayKey,
  EntryDisplayResolutionBuild,
  EntryDisplayResolveOptions,
  EntryDisplayResourceCache,
  EntryDisplayResolver,
  FloraCycleIndex,
  GeneratedEntryAlias,
  GeneratedEntryAliasReservations,
  GeneratedEntryAliasSpec,
  GeneratedMenuButton,
  LocatedSubmenuButton,
  MenuButtonDraftIndex,
  MenuButtonExportPlan,
  MenuButtonExportTargetPlan,
  MenuButtonOrderPlanner,
  MenuButtonRef,
  MenuAssignmentIndex,
  MenuDisplayOrdering,
  MenuEditDraft,
  MenuEditOperation,
  MenuEntryAssignment,
  MenuEntryRef,
  MenuExportBaseState,
  MenuExportDraftScope,
  MenuExportGeneratedTargetKey,
  MenuExportPlan,
  MenuExportTargetPlan,
  MenuExportWriteFailure,
  MenuRelationshipSemantics,
  MenuOrderPlan,
  MenuOrderPlanner,
  MenuTreeEntrySummary,
  MenuTreeFilter,
  PatchedItemKind,
  ResolvedButtonIcon,
  ResolvedButtonText,
  VanillaMenuEntryIndex
}
import ch.jevans.sc4menu.model.{Hex, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.perf.{PerformanceSpan, PerformanceTiming}
import ch.jevans.sc4menu.resource.{DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField, ButtonOverlayAsset, ButtonOverlayAssetCatalog}
import ch.jevans.sc4menu.workspace.{
  LocaleDatSnapshotRefresh,
  MenuBuilderSnapshot,
  PluginVanillaAnalysis,
  PostExportGeneratedOutputRefresh,
  PostExportGeneratedOutputRefreshResult
}

import java.awt.{BorderLayout, Color, Component, Dimension, FlowLayout, Insets}
import java.awt.event.{InputEvent, KeyEvent, MouseEvent, WindowAdapter, WindowEvent}
import java.nio.file.{Files, InvalidPathException, Path}
import java.util.concurrent.{CancellationException, CountDownLatch, ExecutorService, Executors}
import java.util.logging.Level
import javax.swing.*
import javax.swing.tree.{DefaultMutableTreeNode, DefaultTreeModel, TreePath}
import scala.concurrent.duration.Duration

object MainApp:
  def main(args: Array[String]): Unit =
    Sc4pacLookAndFeel.configurePlatformProperties()
    AppLogger.configure() match
      case Right(path) => ()
      case Left(message) => System.err.println(s"Could not configure log file: $message")
    val logger = AppLogger.loggerFor(MainApp.getClass)
    logger.info(s"Starting ${Sc4pacLookAndFeel.AppName}")
    Sc4pacLookAndFeel.setup()
    val storedConfig = AppConfigStore.load()
    val startupConfig = AppConfig.alignedStandardLocaleDatWithUiLanguage(storedConfig.config)
    if startupConfig.localeDatFile != storedConfig.config.localeDatFile then
      logger.info(
        s"Adjusted standard Locale DAT to match UI language ${startupConfig.uiLanguageTag}: " +
          startupConfig.localeDatFile.map(_.toString).getOrElse("not configured")
      )
      if storedConfig.existed then
        AppConfigStore.save(startupConfig).left.foreach(message => logger.warning(message))
    I18n.setLanguageTag(startupConfig.uiLanguageTag)
    storedConfig.diagnostics.foreach(message => logger.warning(message))
    val closed = CountDownLatch(1)
    SwingUtilities.invokeLater(() => MainWindow(startupConfig, !storedConfig.existed, closed.countDown).show())
    closed.await()

private final class MainWindow(initialConfig: AppConfig, firstLaunch: Boolean, onClosed: () => Unit):
  private final case class CachedPluginAnalysis(
      snapshot: MenuBuilderSnapshot,
      analysis: PluginVanillaAnalysis
  )
  private final case class CachedImplicitExportEntries(
      snapshot: MenuBuilderSnapshot,
      entries: VanillaMenuEntryIndex,
      aliasSourceLookup: TgiLookup,
      floraCycleIndex: FloraCycleIndex
  )
  private final case class CachedEntryExportPlan(
      snapshot: MenuBuilderSnapshot,
      operations: Vector[MenuEditOperation],
      baseState: MenuExportBaseState,
      plan: MenuExportPlan
  )
  private final case class CachedButtonExportPlan(
      snapshot: MenuBuilderSnapshot,
      operations: Vector[MenuEditOperation],
      generatedButtons: Vector[(MenuButtonRef, Option[String], Option[Int], String)],
      plan: MenuButtonExportPlan
  )
  private val logger = AppLogger.loggerFor(classOf[MainWindow])
  private var closeStarted = false
  private val entryDraftState = EntryDraftState()
  private var configValue: AppConfig = initialConfig
  private def config: AppConfig = configValue
  private def config_=(next: AppConfig): Unit =
    if configValue.outputFolder != next.outputFolder || configValue.pluginsFolder != next.pluginsFolder ||
        configValue.gameDataFolder != next.gameDataFolder || configValue.localeDatFile != next.localeDatFile ||
        configValue.canonicalTreeSourceFolder != next.canonicalTreeSourceFolder then entryDraftState.invalidate()
    configValue = next
  private lazy val configAutosave = AppConfigAutosaveController(
    initialConfig,
    onConfigChanged = next => config = next,
    onSaveCompleted = {
      case Right(()) =>
        logger.fine(s"Saved UI preferences to ${AppConfigStore.DefaultPath}")
      case Left(message) =>
        logger.warning(message)
    }
  )
  private val exportReservations = ExportTgiReservationCache[MenuBuilderSnapshot]()
  private var snapshotValue: Option[MenuBuilderSnapshot] = None
  private def snapshot: Option[MenuBuilderSnapshot] = snapshotValue
  private def snapshot_=(next: Option[MenuBuilderSnapshot]): Unit =
    snapshotValue = next
    exportReservations.invalidate()
  private val targetAnalysisSession = TargetAnalysisSession()
  private var entryDisplayResourceCache = EntryDisplayResourceCache()
  private var entryRowSearchStore = EntryRowSearchStore(Vector.empty)
  private var entryRowSearchIndex: Option[EntryRowSearchIndex] = None
  private var entryRowSearchContextFingerprint: String = EntryRowSearchContextFingerprint.Empty
  private var currentEntryParent: Option[String] = None
  private def displayedEntryRows: Vector[EntryTableRow] = entryBrowsing.displayedRows
  private def menuScopeEntryRows: Vector[EntryTableRow] = entryBrowsing.menuRows
  private def globalEntryIconSources: Vector[IconBuilderSource] = globalIconReadiness.sources
  private def globalEntryIconSourcesRequested: Boolean = globalIconReadiness.requested
  private lazy val globalIconReadiness = GlobalEntryIconSources[MenuBuilderSnapshot](targetAnalysisSession,
    () => snapshot, value => pluginPrewarm.queueAllEntryNames(value),
    message => updateBackgroundActivity(entryIconPrewarmActivityKey, message), logger)
  private var visibleThisMenuIconOwners: Set[TgiKey] = Set.empty
  private var visibleAllEntriesIconOwners: Set[TgiKey] = Set.empty
  private var buttonOverlayAssetCache: Option[(Option[Path], Vector[ButtonOverlayAsset])] = None
  private val exportPlanCacheLock = new Object
  private var cachedEntryExportPlan: Option[CachedEntryExportPlan] = None
  private var cachedButtonExportPlanValue: Option[CachedButtonExportPlan] = None
  private val exportPreviewRefreshCache = new ExportPreviewRefreshCache
  private def editDraft: Option[MenuEditDraft] = entryDraftState.draft
  private def editDraft_=(value: Option[MenuEditDraft]): Unit = entryDraftState.draft = value
  private def draftReplacesManagedSession: Boolean = entryDraftState.replacesSession
  private def draftReplacesManagedSession_=(value: Boolean): Unit = entryDraftState.replacesSession = value
  private var managedProjectUndoHistory = ManagedProjectUndoHistory.Empty
  private val managedProjects = ManagedProjectSession(() => config.outputFolder)
  private var draftDisplayRows: Map[MenuEntryRef, EntryTableRow] = Map.empty
  private lazy val treeIcons = TreeIconPresentation(new TreeIconPresentation.Host:
    def coreIcons: Option[CoreMenuIconResolution] = snapshot.map(_.coreMenuIcons)
    def children(parentId: String): Vector[LocatedSubmenuButton] =
      snapshot.map(_.topology.childrenOf(parentId)).getOrElse(Vector.empty)
    def buttonImage(button: LocatedSubmenuButton): Option[ImageResourceSnapshot] =
      snapshot.flatMap(value => buttonImageSnapshot(value, button)))
  private var treeFilters: TreeFilterPreferences = normalizeTreeFilters(initialConfig.treeFilters)
  private def treeEntrySummary: Option[MenuTreeEntrySummary] = treeSummaryCoordinator.summary
  private val projectHealthState = ProjectHealthState()
  private def latestManagedHealth: ManagedProjectHealth = projectHealthState.health
  private var latestManagedOutputProjection: Option[PublishedManagedOutputPlanProjection] = None
  private var exportPreviewHasPendingWork = false
  private val treeEntrySummaryCache = TreeEntrySummaryCacheSupport()
  private lazy val entryRowSnapshotPrewarm = EntryRowSnapshotPrewarmController(logger, () => if !closeStarted then pluginPrewarm.maybeStart())
  private val selectedEntryIconExecutor: ExecutorService =
    Executors.newSingleThreadExecutor((runnable: Runnable) =>
      val thread = Thread(runnable, "sc4-selected-entry-icons")
      thread.setDaemon(true)
      thread
    )
  private val entryRowsBaseCache = EntryRowsBaseCache()
  private val entryRowsProjectionCache = EntryRowsProjectionCache()
  private var pluginFileAvailability = PluginFileAvailability.Empty
  private val batchMoveSourceCache = EntryBatchMoveSourceProjectionCache()
  private val batchMoveProjection = EntryBatchMoveProjectionController(logger)
  private lazy val exportReveal = ExportRevealController(new ExportRevealController.Host:
    def prepareEntryReveal(): Unit =
      entryBrowsing.clearRestoration()
      mainTabs.foreach(_.setSelectedIndex(0))
    def selectEntries(targets: Vector[ExportEntryFocus]): Boolean = selectExportEntryFocusInCurrentRows(targets)
    def selectPreferredParent(targets: Vector[ExportEntryFocus]): Boolean = selectPreferredEntryRevealParentInTree(targets)
    def entryAnalysisReady: Boolean = cachedEntryAnalysis(entryScopeParent, requiredEntryAnalysisMode).nonEmpty
    def revealBroadEntries(targets: Vector[ExportEntryFocus]): Unit = applyBroadEntryReveal(targets)
    def selectButtons(targets: Vector[ExportButtonFocus]): Boolean = selectExportButtonFocusInCurrentTree(targets)
    def revealBroadButtons(targets: Vector[ExportButtonFocus]): Unit = applyBroadButtonReveal(targets)
    def report(outcome: ExportRevealController.Outcome): Unit =
      val text = outcome match
        case ExportRevealController.Outcome.EntryShown(targets) =>
          I18n.text("export.status.showingEntryInEntries", exportEntryFocusLabel(targets))
        case ExportRevealController.Outcome.EntryResolvingMenu(targets) =>
          I18n.text("export.status.resolvingEntryInMenu", exportEntryFocusLabel(targets))
        case ExportRevealController.Outcome.EntryUnavailable(targets) =>
          I18n.text("export.status.entryNotVisibleInEntries", exportEntryFocusLabel(targets))
        case ExportRevealController.Outcome.ButtonShown(targets) =>
          I18n.text("export.status.showingButtonInTree", exportButtonFocusLabel(targets))
        case ExportRevealController.Outcome.ButtonUnavailable(targets) =>
          I18n.text("export.status.buttonNotVisibleInTree", exportButtonFocusLabel(targets))
      statusLabel.setText(text))
  private val workspaceTransitions = WorkspaceTransitionState()
  private def snapshotLoadGeneration: Long = workspaceTransitions.generation
  private def snapshotReloadAutosaveFenceInProgress: Boolean = workspaceTransitions.isFenced
  private val exportWritePreviewRefresh = ExportWritePreviewRefresh()
  @volatile private var coreAnalysisCache: Option[CoreAnalysisCache] = None
  @volatile private var pluginAnalysisCache: Option[CachedPluginAnalysis] = None
  @volatile private var implicitExportEntriesCache: Option[CachedImplicitExportEntries] = None
  private val coreAnalysisLock = new Object
  private val pluginAnalysisLock = new Object
  private val implicitExportEntriesLock = new Object

  private val frame =
    val value = JFrame(Sc4pacLookAndFeel.AppName)
    AppIcon.applyTo(value)
    value
  MacOsIntegration.install(
    showAbout = () => AboutDialog.show(frame),
    showPreferences = () => openSettingsDialog(isFirstLaunch = false),
    logger = logger
  )
  private lazy val maintenanceButton = MaintenanceMenuButton(
    MaintenanceMenuButton.Actions(
      openProjectHealth = () => showProjectHealth(),
      rebuildManagedOutput = () => rebuildManagedOutputFromLatestHealth(),
      rebuildCaches = () => rebuildCachesFromCurrentSettings(frame),
      cleanOldCaches = () => cleanOldCaches(frame),
      refreshIndexes = () => refreshIndexesFromDisk(),
      resetUi = () => resetUiPreferencesToDefaults(frame),
      resetTutorials = () => resetTutorialPages(frame),
      revealOutputFolder = () => openContainingFolder(config.outputFolder, I18n.text("maintenance.revealOutput")),
      revealLogsFolder = () => openContainingFolder(AppPaths.logFile, I18n.text("maintenance.revealLogs")),
      openSettings = () => openSettingsDialog(isFirstLaunch = false),
      showHelp = () => showHelpTopic(HelpTopicIds.Welcome),
      showAbout = () => AboutDialog.show(frame),
      canRebuildManagedOutput = () => canWriteAfterCacheRebuild && latestManagedHealthIsCurrent && latestManagedHealth.canRebuildOutput
    )
  )
  private lazy val helpOnboarding = HelpOnboardingController(
    owner = frame,
    isDismissed = topicId => config.ui.dismissedHelpTopics.contains(topicId),
    dismissTopic = topicId => persistUiPreferences(ui => ui.copy(dismissedHelpTopics = ui.dismissedHelpTopics + topicId)),
    openHelp = topicId => showHelpTopic(topicId)
  )
  private val statusLabel = PulsingLabel(I18n.text("status.idle"))
  private val mainBusyProgress = JProgressBar()
  private val pluginValidationActivityKey = "plugin-validation"
  private val pluginPrewarmActivityKey = "plugin-prewarm"
  private val entryIconPrewarmActivityKey = "entry-icon-prewarm"
  private val startupBackgroundActivityKeys =
    Set(pluginPrewarmActivityKey, entryIconPrewarmActivityKey)
  private var startupEntryRenderPending = false
  private lazy val startupBackgroundCompletion = StartupBackgroundCompletionController(
    startupKeys = startupBackgroundActivityKeys,
    isOpen = () => !closeStarted,
    prewarmIdle = () => pluginPrewarm.isIdle,
    mainBusy = () => mainBusy.isBusy,
    mayPublish = () => pluginRefreshRequiredState.isEmpty && !cacheRebuildRefresh.isRequired,
    onReport = () => publishStartupBackgroundCompletionStatus()
  )
  private val backgroundActivityIndicator =
    BackgroundActivityIndicator(onSnapshotChanged = handleBackgroundActivitySnapshotChanged)
  private lazy val refreshRequiredBanner = RefreshRequiredBanner(() => refreshIndexesFromDisk())
  private var pluginRefreshRequiredState: Option[CachedPluginManifestValidationState] = None
  private lazy val mainBusy = MainWindowBusyController(frame, statusLabel, mainBusyProgress, logger)
  private lazy val snapshotLoadBusy = MainWindowBusySlot(message => mainBusy.begin(message))
  private lazy val snapshotLoader = SnapshotLoadWorker[LoadedWorkspace](logger)
  private lazy val snapshotWorkerReset = SnapshotWorkerReset(new SnapshotWorkerResetHost:
    override def cancelForeground(scope: SnapshotForegroundResetScope): Unit =
      projectHealthWorker.retire()
      foregroundEntryAnalysis.cancelWorker()
      if scope == SnapshotForegroundResetScope.All then
        treeFilterSummary.cancelWorker()
        treeModelBuild.cancelWorker()
      entryRowsRefresh.cancelWorker()
    override def cancelRowSnapshotPrewarm(): Unit = cancelEntryRowSnapshotPrewarm()
    override def finishBusy(): Unit = finishBackgroundBusyOperations()
    override def cancelPluginPrewarm(): Unit = pluginPrewarm.cancel()
    override def cancelManifestValidation(): Unit = pluginManifestValidation.cancel()
    override def forgetForeground(scope: SnapshotForegroundResetScope): Unit =
      foregroundEntryAnalysis.forgetWorker()
      if scope == SnapshotForegroundResetScope.All then
        treeFilterSummary.forgetWorker()
        treeModelBuild.forgetWorker()
      entryRowsRefresh.forgetWorker()
    override def resetManifestValidation(): Unit = pluginManifestValidation.reset()
  )
  private lazy val treeFilterBusy = MainWindowBusySlot(message => mainBusy.begin(message))
  private lazy val treeFilterSummary = treeSummaryCoordinator.worker
  private lazy val treeSummaryCoordinator = TreeEntrySummaryCoordinator[MenuBuilderSnapshot](treeFilterBusy,
    new TreeEntrySummaryCoordinator.Host[MenuBuilderSnapshot]:
      def snapshot: Option[MenuBuilderSnapshot] = MainWindow.this.snapshot
      def needsSummary: Boolean = treeFiltersNeedEntrySummary
      def draft(value: MenuBuilderSnapshot): MenuEditDraft = currentDraft(value)
      def load(value: MenuBuilderSnapshot, draft: MenuEditDraft): TreeEntrySummaryCacheLoad = treeEntrySummaryCache.load(value, draft)
      def resolve(value: MenuBuilderSnapshot, draft: MenuEditDraft, loaded: TreeEntrySummaryCacheLoad,
          progress: String => Unit): TreeEntrySummaryCacheResolution =
        treeEntrySummaryCache.resolveLoadedOrBuildAndSave(value, draft, loaded)(buildTreeEntrySummary(value, draft, progress))
      def save(value: MenuBuilderSnapshot, draft: MenuEditDraft, summary: MenuTreeEntrySummary, sourceComplete: Boolean): Either[String, Boolean] =
        treeEntrySummaryCache.save(value, draft, summary, sourceComplete)
      def cachedInstalledClassifier(value: MenuBuilderSnapshot, requested: DisplaySnapshotRequest): Option[MenuEntryRef => Boolean] =
        currentPluginAnalysis(value, requested).map { plugin =>
          (entry: MenuEntryRef) => plugin.tgiIndex.occurrences(entry.targetTgi).nonEmpty &&
            !plugin.displaySnapshotsByTgi.get(entry.targetTgi).exists(snapshot =>
              plugin.lotBindingIndex.blocks(entry.itemKind, entry.targetTgi, snapshot))
        }
      def entryRef(row: EntryTableRow): MenuEntryRef = MainWindow.this.entryRef(row)
      def preparationDetails: String =
        s"Preparing tree filter summary; hideEmpty=${treeFilters.hideNodesWithoutEntries}; " +
          s"hideNoInstalled=${treeFilters.hideNodesWithoutInstalledEntries}; managedOnly=${treeFilters.showManagedOnly}; " +
          s"canonicalOnly=${treeFilters.showCanonicalOnly}; " +
          s"showMenusWithInstalledEntries=${treeFilters.showMenusWithInstalledEntries}"
      def progress(message: String): Unit = treeBar.setStatus(message, busy = true)
      def failure(): Unit = treeBar.setStatus(I18n.text("tree.status.filterUnavailable"), busy = false)
      def updateFilterUi(): Unit = updateTreeFilterUi()
      def refreshOverview(value: MenuBuilderSnapshot): Unit = refreshDiagnosticsOverview(value)
      def refreshOverview(): Unit = refreshDiagnosticsOverview()
      def render(value: MenuBuilderSnapshot): Unit = renderTree(value)
      def renderWhenReady(value: MenuBuilderSnapshot): Unit = MainWindow.this.renderTreeWhenReady(value)
      def maybeStartPluginPrewarm(): Unit = pluginPrewarm.maybeStart(),
    logger)
  private lazy val treeModelBusy = MainWindowBusySlot(message => mainBusy.begin(message))
  private lazy val treeModelBuild = TreeModelBuildController[MenuTreeModelBuilder.Result](
    busy = treeModelBusy,
    logger = logger,
    onFailure = () => treeBar.setStatus(I18n.text("tree.status.unavailable"), busy = false),
    onCompletion = () => if !closeStarted then pluginPrewarm.maybeStart()
  )
  private lazy val treeBrowsing = TreeBrowsingController[MenuBuilderSnapshot](tree, treeModelBuild, treeModelBusy,
    initialConfig.ui.selections.selectedTreeParentId, new TreeBrowsingController.Host[MenuBuilderSnapshot]:
      def isOpen: Boolean = !closeStarted
      def selectionFacts: TreeBrowsingController.SelectionFacts =
        TreeBrowsingController.SelectionFacts(currentEntryParent, pendingWorkspaceSelectionRestore, config.ui.selections.selectedTreeParentId)
      def expandedParentIds: Option[Set[String]] = config.ui.expandedTreeParentIds
      def needsSummaryPreparation: Boolean = treeSummaryCoordinator.needsPreparation
      def prepareSummaryAndKeepProvisional(value: MenuBuilderSnapshot): Boolean =
        treeSummaryCoordinator.prepareAndKeepProvisional(value, tree.getRowCount)
      def captureBuilder(value: MenuBuilderSnapshot): TreeBrowsingController.Builder = captureTreeModelBuilder(value)
      def isSnapshotCurrent(value: MenuBuilderSnapshot): Boolean = snapshot.exists(sameSnapshot(_, value))
      def renderingStarted(): Unit = treeBar.setStatus(I18n.text("tree.status.renderingFilteredTree"), busy = true)
      def countsPublished(): Unit = updateTreeFilterUi()
      def revealExportButtons(): Boolean = exportReveal.buttonsReady()
      def settleStartupEntries(): Unit = settleStartupEntryRender())
  private lazy val entryRowsBusy = MainWindowBusySlot(message => mainBusy.begin(message))
  private lazy val entryRowsRefresh = EntryRowsRefreshController(
    busy = entryRowsBusy,
    logger = logger,
    onFailure = message => entryBar.setStatus(message, busy = false),
    onRowsReady = () => if !closeStarted then reopenPendingEntryFilterPopup(),
    onCompletion = () => if !closeStarted then pluginPrewarm.maybeStart()
  )
  private lazy val entryBrowsing: EntryBrowsingController[MenuBuilderSnapshot] = EntryBrowsingController[MenuBuilderSnapshot](entryTable, entryTableModel, entryBar,
    entryRowsRefresh, selectedEntryIconExecutor, logger, new EntryBrowsingController.Host[MenuBuilderSnapshot]:
      def prepareContext(): Option[EntryBrowsingController.Admission[MenuBuilderSnapshot]] = snapshot.map { value =>
        pluginManifestValidation.yieldToForegroundWork("entry table refresh")
        ensureEntryRowSearchContext(value)
        EntryBrowsingController.Admission(value, entryScopeParent,
          activePatchSourceFilter.isEmpty && filterEntriesBySelectedNode && currentEntryParent.isEmpty)
      }
      def prepareRows(value: MenuBuilderSnapshot, scope: Option[String]): EntryBrowsingController.Prepared = prepareEntryRows(value, scope)
      def dragSelection: Option[TableSelectionState[EntryBrowsingController.RowKey]] = activeEntryDragSelectionState()
      def rowsInstalled(): Unit = rememberVisibleEntryIconOwners()
      def savedSelection(keys: Vector[EntryBrowsingController.RowKey], selectFirst: Boolean): Option[TableSelectionState[EntryBrowsingController.RowKey]] =
        Option.when(pendingWorkspaceSelectionRestore && !selectFirst)(UiSelectionPreferenceCodec.selectedEntryState(config.ui.selections, keys)).flatten
      def finishSelection(hasRestoredSelection: Boolean, selectFirst: Boolean): Unit =
        val revealed = exportReveal.entriesReady()
        if !revealed && !hasRestoredSelection && !selectFirst then updateEntryDetails()
        if pendingWorkspaceSelectionRestore then pendingWorkspaceSelectionRestore = false
      def updateDetails(): Unit = updateEntryDetails()
      def editorReady: Boolean = allEntryEditorDisplayReady
      def focusEditor(row: EntryTableRow): Unit = focusEntryDisplayEditor(row)
      def rowsReady(): Unit = reopenPendingEntryFilterPopup()
      def cacheHitReady(): Unit =
        reopenPendingEntryFilterPopup()
        pluginPrewarm.maybeStart()
      def isOpen: Boolean = !closeStarted)
  private val cacheMaintenanceAdmission = CacheMaintenanceAdmission()
  private val cacheRebuildRefresh = CacheRebuildRefreshState()
  private lazy val cacheRebuildBusy = MainWindowBusySlot(message => mainBusy.begin(message))
  private lazy val cacheRebuildWorker = CacheMaintenanceWorker[CacheRebuildResult](cacheRebuildBusy, logger, () => !closeStarted, cacheMaintenanceAdmission)
  private lazy val cachePruneBusy = MainWindowBusySlot(message => mainBusy.begin(message))
  private lazy val cachePruneWorker = CacheMaintenanceWorker[ch.jevans.sc4menu.cache.CachePruneResult](cachePruneBusy, logger, () => !closeStarted, cacheMaintenanceAdmission)
  private lazy val projectHealthBusy = MainWindowBusySlot(message => mainBusy.begin(message))
  private lazy val projectHealthWorker = ProjectHealthWorker[ExportPreviewRefreshResult](projectHealthBusy, logger, () => !closeStarted)
  private lazy val entryAnalysisBusy = MainWindowBusySlot(message => mainBusy.begin(message))
  private lazy val foregroundEntryAnalysis = ForegroundEntryAnalysisController[TargetAnalysisResult](entryAnalysisBusy, logger)
  private lazy val pluginPrewarmBusy = MainWindowBusySlot(message => mainBusy.begin(message))
  private lazy val generatedOutputRefreshBusy = MainWindowBusySlot(message => mainBusy.begin(message))
  private lazy val generatedOutputRefreshWorker = GeneratedOutputRefreshWorker[Either[String, PostExportGeneratedOutputRefreshResult]](
    generatedOutputRefreshBusy, () => !closeStarted
  )
  private lazy val managedRestoreBusy = MainWindowBusySlot(message => mainBusy.begin(message))
  private lazy val managedRestore = ManagedProjectRestoreController(
    managedProjects, () => managedAutosave.cancelPendingAndAwait(), managedRestoreBusy, () => !closeStarted, logger)
  private lazy val localeDatRefreshWorker = LocaleDatRefreshWorker(logger, message => mainBusy.begin(message))
  private lazy val backgroundBusySlots =
    Vector(snapshotLoadBusy, treeFilterBusy, treeModelBusy, entryRowsBusy, entryAnalysisBusy, pluginPrewarmBusy)
  private lazy val pluginManifestValidation = CachedPluginManifestValidationController(
    logger = logger,
    currentSnapshot = () => snapshot,
    currentLoadGeneration = () => snapshotLoadGeneration,
    sameSnapshot = sameSnapshot,
    canStart = () =>
      !mainBusy.isBusy &&
        pluginPrewarm.isIdle &&
        foregroundEntryAnalysis.isIdle &&
        !treeFilterSummary.hasWorker &&
        treeModelBuild.isIdle &&
        entryRowsRefresh.isIdle &&
        exportPreviewDisplayController.isIdle,
    onProgress = message => updateBackgroundActivity(pluginValidationActivityKey, message),
    onFinish = handleCachedPluginManifestValidationFinish,
    onCancel = () => clearBackgroundActivity(pluginValidationActivityKey)
  )
  private lazy val pluginPrewarm: PluginAnalysisPrewarmController = PluginAnalysisPrewarmController(
    busy = pluginPrewarmBusy,
    logger = logger,
    currentSnapshot = () => snapshot,
    sameSnapshot = sameSnapshot,
    canRun = () =>
      !startupEntryRenderPending &&
        foregroundEntryAnalysis.isIdle &&
        !treeFilterSummary.hasWorker &&
        treeModelBuild.isIdle &&
        entryRowsRefresh.isIdle &&
        exportPreviewDisplayController.isIdle,
    hasMetadata = value => currentPluginAnalysis(value).nonEmpty,
    hasAllEntryNames = _ => targetAnalysisSession.cache.hasAllEntryNames,
    hasAllEntryIcons = _ => targetAnalysisSession.cache.hasAllEntryIcons,
    loadMetadata = (value, progress, cancelIfRequested) =>
      val core = coreAnalysis(value)
      pluginAnalysis(value, core, progress, cancelIfRequested = cancelIfRequested),
    loadAllEntryNames = (value, candidateScope, progress, cancelIfRequested) =>
      buildAllEntryPrewarmAnalysis(value, progress, cancelIfRequested, EntryDisplayResolveOptions.NamesOnly, candidateScope),
    loadAllEntryIcons = (value, candidateScope, progress, cancelIfRequested) =>
      buildAllEntryPrewarmAnalysis(value, progress, cancelIfRequested, EntryDisplayResolveOptions.IconImagesOnly, candidateScope),
    onMetadataLoaded = (value, _) => backgroundAnalysisCoordinator.metadataLoaded(value),
    onAllEntryNamesLoaded = (value, analysis) => backgroundAnalysisCoordinator.namesLoaded(value, analysis),
    onAllEntryIconsLoaded = (value, analysis) => backgroundAnalysisCoordinator.iconsLoaded(value, analysis),
    passiveStatus = message => updateBackgroundActivity(entryIconPrewarmActivityKey, message),
    passiveFinished = message => finishBackgroundActivity(entryIconPrewarmActivityKey, message)
  )
  private lazy val managedAutosave = ManagedProjectAutosaveController(
    save = (draft, reviewedLocations) => managedProjects.saveDraft(draft, reviewedLocations),
    saveOutcome = Some((draft, reviewedLocations) => managedProjects.saveDraftOutcome(draft, reviewedLocations)),
    statusLabel = statusLabel,
    logger = logger,
    prepareSave = Some(draft => managedProjects.prepareDraftSave(draft))
  )
  private lazy val managedExportSave = ManagedExportSaveCoordinator(
    managedProjects, (draft, recoveryDraft) => managedAutosave.drainPendingForExportWithReceiptAndAwait(draft, recoveryDraft), logger,
    onAccepted = _ =>
      managedProjectUndoHistory = ManagedProjectUndoHistory.Empty
      draftReplacesManagedSession = false,
    acknowledge = managedAutosave.acknowledgeExportReviews,
    restore = managedAutosave.restoreExportReviews
  )
  private lazy val exportWriteController = ExportWriteController(
    owner = frame,
    outputFolder = () => config.outputFolder,
    captureSources = () => captureExportWriteSources(),
    entryLabel = entry => exportEntryLabel(entry),
    parentLabel = parentId => exportParentLabel(parentId),
    onWritten = completion => onExportWritten(completion),
    busy = mainBusy,
    logger = logger,
    canWrite = () => canWriteAfterCacheRebuild,
    isOpen = () => !closeStarted
  )
  private lazy val managedHealthActions = ManagedHealthActionController(
    owner = frame,
    managedProjects = managedProjects,
    pluginsFolder = () => config.pluginsFolder,
    outputFolder = () => config.outputFolder,
    defaultOutputFolder = () => AppConfig.defaultOutputFolder(config.pluginsFolder),
    currentSnapshot = () => snapshot,
    currentDraft = value => currentDraft(value),
    currentPreviewPlan = (value, draft) => latestManagedOutputProjection.map(_.projection.entryPlan).getOrElse(currentPreviewPlan(value, draft)),
    currentButtonPreviewPlan = (value, draft) =>
      latestManagedOutputProjection.map(_.projection.buttonPlan).getOrElse(currentButtonPreviewPlan(value, draft)),
    currentResourceEdits = () => currentResourceEdits,
    currentGeneratedButtons = () => currentGeneratedButtons,
    currentGeneratedAliases = () => currentGeneratedAliases,
    exportWriteController = exportWriteController,
    prepareSaveAfterExport = (draft, replaceCurrentSession) =>
      prepareManagedProjectAfterExport(
        draft,
        replaceCurrentSession,
        preserveDraftOverlay = latestManagedOutputProjection.exists(_.projection.requiresReversibleProvenance)
      ),
    draftReplacesManagedSession = () => draftReplacesManagedSession,
    prepareProjectSave = (project, accepted, failed) => managedRestore.prepare(project,
      I18n.text("managedChange.status.restoring"), captureManagedProjectHostCurrent(), accepted, failed),
    refreshExportPreview = () => refreshExportPreview(),
    switchOutputFolder = recommendation => prepareManagedOutputSwitch(recommendation)(),
    captureOutputSwitch = Some(recommendation => prepareManagedOutputSwitch(recommendation)),
    openFileReference = openDetailFileReference,
    resolveFileTarget = resolveDetailFileTarget,
    statusLabel = statusLabel,
    logger = logger,
    canWrite = () => canWriteAfterCacheRebuild,
    isOpen = () => !closeStarted
  )
  private lazy val displayResourceEdits = DisplayResourceEditController(
    owner = frame,
    managedProjects = managedProjects,
    currentSnapshot = () => snapshot,
    currentDraft = value => currentDraft(value),
    draftReplacesManagedSession = () => draftReplacesManagedSession,
    cancelPendingAutosave = () => managedAutosave.cancelPendingAndAwait(),
    statusLabel = statusLabel,
    logger = logger,
    captureIsCurrent = Some(() => captureManagedProjectHostCurrent()),
    isOpen = () => !closeStarted
  )
  private lazy val managedRemovalActions = ManagedChangeRemovalController(
    owner = frame,
    managedProjects = managedProjects,
    currentSnapshot = () => snapshot,
    currentDraft = value => currentDraft(value),
    draftReplacesManagedSession = () => draftReplacesManagedSession,
    cancelPendingAutosave = () => managedAutosave.cancelPendingAndAwait(),
    parentLabel = (value, parentId) => buttonLabelForParent(value, parentId),
    onRemoved = (value, result) => onManagedChangesRemoved(value, result),
    statusLabel = statusLabel,
    logger = logger,
    captureIsCurrent = Some(() => captureManagedProjectHostCurrent()),
    beginBusy = Some(message =>
      val operation = mainBusy.begin(message)
      done => done match
        case Some(message) => operation.finish(message)
        case None => operation.finish()),
    isOpen = () => !closeStarted
  )
  private val tree = new JTree(DefaultMutableTreeNode(MenuTreePayload.root)):
    override def createToolTip(): JToolTip =
      IconTooltips.create(this)

    override def getToolTipText(event: MouseEvent): String =
      val tooltip = menuTreeToolTip(event)
      IconTooltips.setIcon(this, tooltip.flatMap(_.icon))
      tooltip.map(_.html).orNull
  private val treeBar: SearchFilterBar = SearchFilterBar(
    placeholder = I18n.text("tree.search.placeholder"),
    initialStatus = I18n.text("tree.status.allMenus"),
    onSearchChanged = () => {
      snapshot match
        case Some(value) => renderTreeWhenReady(value)
        case None if snapshotLoadBusy.isActive => renderProvisionalStartupTree(selectFirst = false)
        case None => renderProvisionalStartupTree(selectFirst = false, busy = false)
      persistUiPreferences(ui => ui.copy(searches = ui.searches.copy(tree = treeBar.searchText)))
    },
    onFiltersRequested = anchor => showTreeFilterPopup(anchor),
    searchTooltip = Some(
      HtmlTooltips.simple(
        I18n.text("tree.search.tooltip.title"),
        I18n.text("tree.search.tooltip.text")
      )
    ),
    filterTooltip = Some(
      HtmlTooltips.simple(
        I18n.text("tree.filters.tooltip.title"),
        I18n.text("tree.filters.tooltip.text")
      )
    )
  )
  private val detailsArea = RichDetailsPane(openDetailFileReference, resolveDetailFileTarget)
  private lazy val diagnosticsPanel =
    DiagnosticsPanel(
      openDetailFileReference,
      resolveDetailFileTarget,
      () => analyzeTargets(),
      row => showPatchSourceContents(row),
      split => detailDividers.alignedPeerDetailsDividerLocation(split),
      initialPreferences = DiagnosticsPanelPreferences(
        selectedTab = config.ui.selectedDiagnosticsTab,
        filters = config.ui.diagnosticsFilters,
        patchSourceSearchText = config.ui.searches.patchSources,
        targetReferenceSearchText = config.ui.searches.targetReferences,
        patchSourceDividerLocation = config.ui.patchSourceDetailsDividerLocation,
        targetReferenceDividerLocation = config.ui.targetReferenceDetailsDividerLocation
      ),
      onPreferencesChanged = persistDiagnosticsPreferences
    )
  private val entryScopes = EntryScopeController(
    EntryScope.fromFilterBySelectedMenu(initialConfig.entryFilters.filterBySelectedMenu),
    initialConfig.ui.entryScopes,
    new EntryScopeHost:
      override def searchText: String = entryBar.searchText
      override def setSearchText(text: String): Unit = entryBar.setSearchText(text)
      override def captureTable(): EntryScopeTableState =
        val rowKeys = entryRowKeys(displayedEntryRows)
        EntryScopeTableState(
          TableViewportPreserver.capture(entryTable, rowKeys),
          TableSelectionPreserver.capture(entryTable, rowKeys)
        )
      override def stageRestoration(state: EntryScopeRuntimeState): Unit =
        entryBrowsing.stageRestoration(state.viewport, state.selection)
        targetAnalysisSession.retainScope(entryScopeParent)
      override def updateScopeSwitch(): Unit = updateEntryScopeSwitch()
      override def persist(filters: EntryFilterPreferences, search: String, scopes: EntryScopePreferences): Unit =
        if !restoringUiPreferences then
          configAutosave.update(current => current.copy(
            entryFilters = filters,
            ui = current.ui.copy(searches = current.ui.searches.copy(entries = search), entryScopes = scopes)
          ))
      override def refreshRows(selectFirst: Boolean): Unit = refreshEntryTableAfterScopeFilterChange(selectFirst)
      override def patchSourceActive: Boolean = activePatchSourceFilter.nonEmpty
      override def entriesTabSelected: Boolean = isMainTabSelected(UiTabIds.Entries)
      override def showPatchSourceDisabled(): Unit = statusLabel.setText(I18n.text("entries.scope.disabled.patchSource")),
    logger
  )
  private val entryBar: SearchFilterBar = SearchFilterBar(
    placeholder = I18n.text("entries.search.placeholder"),
    initialStatus = I18n.text("entries.status.allAssigned"),
    onSearchChanged = () => {
      if !restoringEntryScopeState then
        handleEntrySearchChanged()
        if activePatchSourceFilter.isEmpty then
          rememberCurrentEntryScopeState(captureTable = false)
          persistEntryScopePreferences()
    },
    onFiltersRequested = anchor => showEntryFilterPopup(anchor),
    searchTooltip = Some(
      HtmlTooltips.simple(
        I18n.text("entries.search.tooltip.title"),
        I18n.text("entries.search.tooltip.text")
      )
    ),
    filterTooltip = Some(
      HtmlTooltips.simple(
        I18n.text("entries.filters.tooltip.title"),
        I18n.text("entries.filters.tooltip.text")
      )
    ),
    contentInsets = Insets(8, 0, 6, 8)
  )
  private val exportPreviewPanel =
    ExportPreviewPanel(
      plan => writeExport(plan),
      removal => managedRemovalActions.preview(removal),
      (removal, scopeLabel) => managedRemovalActions.remove(removal, scopeLabel),
      (button, label) => managedRemovalActions.removeCreatedButton(button, label),
      openFileReference = openDetailFileReference,
      resolveFileTarget = resolveDetailFileTarget,
      onShowEntriesRequested = exportReveal.requestEntries,
      onShowButtonsInTreeRequested = exportReveal.requestButtons,
      onTurnEntriesIntoAliases = rows => turnExportRowsIntoAliases(rows),
      openProjectHealth = () => showProjectHealth(),
      detailsDividerAlignment = split => detailDividers.alignedPeerDetailsDividerLocation(split),
      initialFilters = config.ui.exportFilters,
      initialSearchText = config.ui.searches.exportPreview,
      initialDetailsDividerLocation = config.ui.exportDetailsDividerLocation,
      onPreferencesChanged = persistExportPreferences
    )
  private lazy val exportPreviewDisplayController =
    ExportPreviewDisplayController(
      exportPreviewPanel,
      logger,
      _ => refreshExportPreviewLabelsOnly()
    )
  private def filterEntriesBySelectedNode: Boolean = entryScopes.filters.filterBySelectedMenu
  private def showRelatedFloraEntries: Boolean = entryScopes.filters.showRelatedFlora
  private def showOverriddenEntries: Boolean = entryScopes.filters.showOverridden
  private def showBlockedEntries: Boolean = entryScopes.filters.showBlocked
  private def showNotInstalledEntries: Boolean = entryScopes.filters.showNotInstalled
  private def showManagedEntriesOnly: Boolean = entryScopes.filters.showManagedOnly
  private def showNeedsLocationReviewOnly: Boolean = entryScopes.filters.showNeedsLocationReviewOnly
  private var activePatchSourceFilter: Option[PatchSourceContentFilter] = None
  private def entryFilterCounts: EntryFilterCounts = entryBrowsing.filterCounts
  private val entryScopeSwitch =
    EntryScopeSwitch(
      EntryScope.fromFilterBySelectedMenu(filterEntriesBySelectedNode),
      onEntryScopeChanged
    )
  entryBar.setLeadingComponent(entryScopeSwitch)
  private var mainTabs: Option[JTabbedPane] = None
  private lazy val windowPreferences = WindowPreferencesController(
    WindowPreferencesController.frameView(frame), () => config.ui,
    transform => { configAutosave.updateUi(transform); () })
  private def restoringUiPreferences: Boolean = windowPreferences.isRestoring
  private def restoringEntryScopeState: Boolean = entryScopes.restoring
  private var pendingWorkspaceSelectionRestore = true
  private var treeManagedNodeCount = 0
  private lazy val entryFilterPopupRefresh = EntryFilterPopupRefresh(showEntryFilterPopup)
  private val treeSelectionUserIntent = TreeSelectionUserIntent()
  private val mainSplitDefaultDividerLocation = 420
  private val mainSplitMinimumTreeWidth = 320
  private val mainSplitMinimumContentWidth = 620
  private var mainSplit: Option[JSplitPane] = None
  private lazy val detailDividers: MainWindowDetailDividers = MainWindowDetailDividers(
    () => config.ui, () => restoringUiPreferences, persistUiPreferences,
    () => exportPreviewPanel.realignDetailsDivider(), () => diagnosticsPanel.realignPatchSourceDivider()
  )
  private lazy val entryDetailsPanel = EntryDetailsPanel(openDetailFileReference, resolveDetailFileTarget)
  private val entryTableModel = EntryTableModel()
  private val entryTable = EntryTableView(entryTableModel, () => displayedEntryRows)
  private lazy val entryEditing = EntryEditController(
    entryTable = entryTable,
    tree = tree,
    statusLabel = statusLabel,
    displayedRows = () => displayedEntryRows,
    batchMoveCandidates = (anchor, targetParentId) => batchMoveCandidateGroups(anchor, targetParentId),
    prepareTreePopupRows = (parentId, path) => prepareTreePopupRows(parentId, path),
    entryRef = row => entryRef(row),
    currentEntryParent = () => currentEntryParent,
    filterEntriesBySelectedNode = () => filterEntriesBySelectedNode,
    selectedTreeParentId = () => selectedTreeParentId,
    parentIdForTreePath = path => parentIdForTreePath(path),
    buttonForTreePath = path => buttonForTreePath(path),
    canUndo = () => entryDraftState.canUndo || managedProjectUndoHistory.canUndo,
    canRedo = () => entryDraftState.canRedo || managedProjectUndoHistory.canRedo,
    undoDraft = () => undoDraft(),
    redoDraft = () => redoDraft(),
    pasteEntriesTo = (parentId, payload, insertIndex, complete) => pasteEntriesTo(parentId, payload, insertIndex, complete),
    cancelPendingPaste = () => entryPaste.cancel(),
    removeEntries = rows => removeEntryRows(rows),
    canCreateEntryAlias = row => canCreateGeneratedEntryAlias(row),
    createEntryAlias = row => createGeneratedEntryAlias(row),
    canSortCurrentMenuAlphabetically = () => canSortCurrentMenuAlphabetically,
    sortCurrentMenuAlphabetically = () => sortCurrentMenuAlphabetically(),
    canOpenSourceFolder = row => entrySourceLocation(row).flatMap(_.absolutePath).nonEmpty,
    openSourceFolder = row => openEntrySourceFolder(row),
    showContainingMenu = (row, location) => showEntryContainingMenu(row, location),
    editDisplayResources = row => focusEntryDisplayEditor(row),
    selectedTreeButton = () => selectedTreeButton,
    canOpenButtonSourceFolder = button => resolveDetailFileTarget(button.relativePath.toString).nonEmpty,
    openButtonSourceFolder = button => openMenuButtonSourceFolder(button),
    editMenuButton = button => focusMenuButtonDisplayEditor(button),
    createMenuButton = parentId => createGeneratedMenuButton(parentId),
    buttonResourceTarget = button => menuButtonResourceTarget(button),
    buttonLabel = button => snapshot.map(buttonLabel(_, button)).getOrElse(button.definition.displayId),
    canMoveMenuButton = (button, parentId) => canMoveMenuButton(button, parentId),
    moveMenuButton = (button, parentId, position) => moveMenuButton(button, parentId, position),
    previewManagedChangeRemoval = removal => managedRemovalActions.preview(removal),
    removeManagedChanges = (removal, scopeLabel) => managedRemovalActions.remove(removal, scopeLabel),
    removeCreatedMenuButton = (button, label) => managedRemovalActions.removeCreatedButton(button, label),
    markLocationReviewed = rows => markEntryLocationsReviewed(rows),
    markLocationReviewTargets = targets => markEntryLocationTargetsReviewed(targets),
    clearLocationReview = rows => clearEntryLocationReviews(rows),
    onEntryContextMenuRequested = () => pluginManifestValidation.yieldToForegroundWork("entry context menu"),
    isTreePopupHostCurrent = () => !closeStarted && tree.isShowing && frame.isActive
  )
  private val edtLagMonitor = EdtLagMonitor(logger)

  def show(): Unit =
    logger.info(s"Opening main window; firstLaunch=$firstLaunch")
    frame.setDefaultCloseOperation(WindowConstants.DO_NOTHING_ON_CLOSE)
    frame.addWindowListener(new WindowAdapter:
      override def windowClosing(event: WindowEvent): Unit =
        closeMainWindow()

      override def windowClosed(event: WindowEvent): Unit =
        logger.info("Main window closed")
        edtLagMonitor.stop()
        selectedEntryIconExecutor.shutdownNow()
        onClosed()
    )
    configureTableSurfaces()
    frame.setMinimumSize(Dimension(1100, 680))
    frame.add(mainPanel(content(), statusLabel, mainBusyProgress, backgroundActivityIndicator), BorderLayout.CENTER)
    installGlobalEditShortcuts()
    windowPreferences.restoreWindow()
    windowPreferences.installListeners()
    frame.setVisible(true)
    edtLagMonitor.start()
    if firstLaunch then
      if runFirstLaunchWizardOrSettingsFallback() then mainChrome.enableOnboarding()
      else
        logger.info("First-launch setup cancelled; closing application")
        closeMainWindow()
    else
      val issues = AppConfigPathValidator.loadBlockingIssues(config)
      if issues.nonEmpty then
        statusLabel.setText(I18n.text("setup.status.pathsUnavailable"))
        openSettingsDialog(isFirstLaunch = false, pathIssues = issues)
      else loadSnapshotWithStartupHelp()

  private def installGlobalEditShortcuts(): Unit =
    GlobalEditShortcutSupport.installUndoRedo(frame.getRootPane, () => undoDraft(), () => redoDraft())
    GlobalEditShortcutSupport.installSelectAll(frame.getRootPane, () => selectAllActiveMainTable())
    MenuTreeInteractionSupport.installSelectAllRedirect(tree)(() => selectAllActiveMainTable())
    installEntryScopeToggleShortcut()

  private def installEntryScopeToggleShortcut(): Unit =
    val actionName = "toggle-entry-scope"
    frame.getRootPane.getInputMap(JComponent.WHEN_ANCESTOR_OF_FOCUSED_COMPONENT).put(
      KeyStroke.getKeyStroke(KeyEvent.VK_A, UiShortcuts.menuShortcutMask | InputEvent.SHIFT_DOWN_MASK),
      actionName
    )
    frame.getRootPane.getActionMap.put(
      actionName,
      new AbstractAction:
        override def actionPerformed(event: java.awt.event.ActionEvent): Unit =
          toggleEntryScope()
    )

  private def selectAllActiveMainTable(): Unit =
    mainTabs.flatMap { tabs =>
      val index = tabs.getSelectedIndex
      Option.when(index >= 0)(index).flatMap(UiTabIds.tabId(tabs, _))
    }.foreach {
      case UiTabIds.Entries =>
        TableSelectionActions.selectAll(entryTable)
        entryTable.requestFocusInWindow()
      case UiTabIds.Export =>
        exportPreviewPanel.selectAllVisibleRows()
        exportPreviewPanel.requestTableFocus()
      case _ =>
        ()
    }

  private def runFirstLaunchWizardOrSettingsFallback(): Boolean =
    var initializationStarted = false
    val completed =
      FirstLaunchWizardDialog.show(
        frame,
        () => config,
        (owner, nextConfig) => saveSettingsFromUi(owner, nextConfig, reloadAfterSave = false),
        () =>
          initializationStarted = true
          loadSnapshot()
      )
    if completed then
      helpOnboarding.claimShown(HelpTopics.FirstLaunchWizardSequence)
      if !initializationStarted then loadSnapshot()
      true
    else
      logger.info("First-launch wizard cancelled before setup completion; opening standalone Settings fallback")
      val accepted = openSettingsDialog(isFirstLaunch = true)
      if accepted then loadSnapshotWithPostSetupHelp()
      accepted

  private def loadSnapshotWithStartupHelp(): Unit =
    loadSnapshotWithHelp(HelpTopics.StartupSequence)

  private def loadSnapshotWithPostSetupHelp(): Unit =
    loadSnapshotWithHelp(HelpTopics.PostSetupSequence)

  private def loadSnapshotWithHelp(topicIds: Vector[String]): Unit =
    loadSnapshot()
    helpOnboarding.showSequenceIfNeeded(topicIds)
    mainChrome.enableOnboarding()

  private def closeMainWindow(): Unit =
    if closeStarted then return
    closeStarted = true
    managedRestore.retire()
    entryEditing.cancelPendingTreePopup()
    entryPaste.cancel()
    windowPreferences.persistWindow()
    exportWriteController.retire()
    snapshotLoader.retireQueued()
    generatedOutputRefreshWorker.retire()
    projectHealthWorker.retire()
    cachePruneWorker.retire()
    cacheRebuildWorker.retire()
    foregroundEntryAnalysis.cancelWorker()
    foregroundEntryAnalysis.forgetWorker()
    treeFilterSummary.cancelWorker()
    treeFilterSummary.forgetWorker()
    treeModelBuild.cancelWorker()
    treeModelBuild.forgetWorker()
    entryRowsRefresh.cancelWorker()
    entryRowsRefresh.forgetWorker()
    cancelEntryRowSnapshotPrewarm()
    finishBackgroundBusyOperations()
    pluginPrewarm.cancel()
    pluginManifestValidation.cancel()
    managedAutosave.closeAfterExportSettles(() =>
      configAutosave.closeWhenSettled(() => SwingUtilities.invokeLater(() => frame.dispose())))

  private def mainPanel(
      body: JComponent,
      status: JComponent,
      progress: JProgressBar,
      backgroundIndicator: BackgroundActivityIndicator
  ): JComponent =
    val panel = JPanel(BorderLayout())
    panel.setBorder(BorderFactory.createEmptyBorder(10, 10, 10, 10))
    panel.setBackground(UIManager.getColor("Panel.background"))
    panel.add(body, BorderLayout.CENTER)
    status.setBorder(BorderFactory.createEmptyBorder(6, 0, 0, 0))
    progress.setPreferredSize(Dimension(128, 8))
    progress.setIndeterminate(true)
    progress.setVisible(false)
    val statusBar = JPanel(BorderLayout(12, 0))
    statusBar.setOpaque(false)
    statusBar.add(status, BorderLayout.CENTER)
    val progressHolder = JPanel(FlowLayout(FlowLayout.RIGHT, 8, 0))
    progressHolder.setOpaque(false)
    progressHolder.setBorder(BorderFactory.createEmptyBorder(6, 0, 0, 0))
    progressHolder.add(progress)
    progressHolder.add(backgroundIndicator)
    statusBar.add(progressHolder, BorderLayout.EAST)
    val bottom = JPanel(BorderLayout(0, 8))
    bottom.setOpaque(false)
    bottom.add(refreshRequiredBanner, BorderLayout.NORTH)
    bottom.add(statusBar, BorderLayout.SOUTH)
    panel.add(bottom, BorderLayout.SOUTH)
    panel

  private def configureTableSurfaces(): Unit =
    UiTableSupport.configureDarkTable(entryTable)

  private def openSettingsDialog(isFirstLaunch: Boolean, pathIssues: Vector[ConfigPathIssue] = Vector.empty): Boolean =
    SettingsDialog.show(frame, () => config, isFirstLaunch, pathIssues, saveSettingsFromUi, logger)

  private def saveSettingsFromUi(owner: Component, nextConfig: AppConfig, reloadAfterSave: Boolean): Boolean =
    val previousConfig = config
    val generation = snapshotLoadGeneration
    val draftRevision = entryDraftState.revision
    val workspaceCurrent = managedProjects.captureWorkspaceCurrentness()
    val validation = WorkspaceSettingsPreflight.run(owner, nextConfig,
      () => !closeStarted && config == previousConfig && generation == snapshotLoadGeneration &&
        entryDraftState.revision == draftRevision && workspaceCurrent())
    validation match
      case Left(message) =>
        if !closeStarted then JOptionPane.showMessageDialog(owner, message, I18n.text("settings.title"), JOptionPane.ERROR_MESSAGE)
        false
      case Right(issues) if issues.nonEmpty =>
        logger.warning(s"Unavailable settings paths: ${issues.map(_.path).mkString(", ")}")
        JOptionPane.showMessageDialog(owner, SettingsPathIssuePanel.missingPathsMessage(issues), I18n.text("settings.title"), JOptionPane.ERROR_MESSAGE)
        false
      case Right(_) if ManagedWorkspaceChangeSave.pathsChanged(previousConfig, nextConfig) =>
        saveBeforeWorkspaceChange(owner) match
          case Left(message) =>
            if !closeStarted then JOptionPane.showMessageDialog(owner, message, I18n.text("settings.title"), JOptionPane.ERROR_MESSAGE)
            false
          case Right(savedDraft) => saveSettingsAfterDraft(owner, nextConfig, reloadAfterSave, savedDraft)
      case Right(_) => saveSettingsAfterDraft(owner, nextConfig, reloadAfterSave, savedDraft = false)

  private def saveSettingsAfterDraft(owner: Component, nextConfig: AppConfig,
      reloadAfterSave: Boolean, savedDraft: Boolean): Boolean =
    val previousConfig = config
    val workspaceChanged = ManagedWorkspaceChangeSave.pathsChanged(previousConfig, nextConfig)
    val generation = snapshotLoadGeneration
    val result = WorkspaceSettingsSave.run(owner, previousConfig, nextConfig, configAutosave, logger,
      () => !closeStarted && generation == snapshotLoadGeneration && config == previousConfig)((saved, committed) =>
        // Silent metadata under both leases; no logger, UI observer or reload can reenter.
        if committed && workspaceChanged then
          workspaceTransitions.advanceGeneration()
          snapshot = None
          editDraft = None
          managedProjects.clear()
        config = saved
        if committed && savedDraft then draftReplacesManagedSession = false)
    result match
      case Right(saved) =>
        if !closeStarted && saved.uiLanguageTag != previousConfig.uiLanguageTag then
          WorkspaceSettingsSave.observeCommitted(logger) {
            I18n.setLanguageTag(saved.uiLanguageTag)
            refreshLocalizedChrome()
          }
        WorkspaceSettingsSave.observeCommitted(logger)(logger.info(s"Saved settings to ${AppConfigStore.DefaultPath}"))
        if reloadAfterSave && !closeStarted then WorkspaceSettingsSave.observeCommitted(logger) {
          if LocaleDatSnapshotRefresh.canRefreshLocaleOnly(previousConfig, saved) && snapshot.nonEmpty then
            refreshLocaleDatOnly(saved)
          else loadSnapshot()
        }
        true
      case Left(message) =>
        logger.warning(message)
        if !closeStarted then JOptionPane.showMessageDialog(owner, message, I18n.text("settings.title"), JOptionPane.ERROR_MESSAGE)
        false


  private def prepareManagedOutputSwitch(recommendation: ManagedOutputFolderRepairRecommendation): () => Either[String, Unit] =
    val capturedSnapshot = snapshot
    val generation = snapshotLoadGeneration
    val captured = ManagedOutputSwitchIntent.capture(managedProjects, recommendation, () => config,
      () => !closeStarted && generation == snapshotLoadGeneration &&
        capturedSnapshot.zip(snapshot).exists { (before, now) => sameSnapshot(before, now) })
    () => captured.flatMap { intent =>
      intent.run(() => saveBeforeWorkspaceChange(frame),
        plan => ManagedOutputSwitchPreflight.run(frame, plan, () => intent.isCurrent)) { (savedDraft, plan, isCurrent) =>
        val previousConfig = config
        val nextConfig = previousConfig.copy(outputFolder = plan.targetRoot)
        ManagedOutputFolderTransition.run(frame, previousConfig, nextConfig, managedProjects.current,
          plan, configAutosave, logger, isCurrent) { (desired, committed) =>
          // Silent metadata only, under both leases; no logger, reload or modal may reenter here.
          config = desired
          if committed then
            if savedDraft then draftReplacesManagedSession = false
            workspaceTransitions.advanceGeneration()
            snapshot = None
            editDraft = None
            managedProjects.clear()
        }.map { migration =>
          ManagedMigrationFeedback.observeCommitted(logger)(managedAutosave.cancelPending())
          ManagedMigrationFeedback.observeCommitted(logger)(exportWriteController.retire())
          if !closeStarted then ManagedMigrationFeedback.observeCommitted(logger)(loadSnapshot())
          ManagedMigrationFeedback.observeCommitted(logger) {
            migration.foreach(result => logger.info(
              s"Migrated managed output to ${plan.targetRoot}; project=${result.projectFile}; movedOutputs=${result.movedOutputFiles.size}; missingOutputs=${result.missingOutputFiles.size}"))
            logger.info(s"Switched managed output folder to ${plan.targetRoot}")
          }
          ManagedMigrationFeedback.observeCommitted(logger) {
            migration.foreach(result => ManagedMigrationFeedback.reportRetained(result, frame, logger, () => !closeStarted))
          }
        }
      }
    }

  private def saveBeforeWorkspaceChange(owner: Component): Either[String, Boolean] = workspaceReloadAdmission.saveBeforeWorkspaceChange(owner)

  private def resetUiPreferencesToDefaults(owner: Component): Unit =
    val answer = JOptionPane.showConfirmDialog(
      owner,
      I18n.text("resetUi.message"),
      I18n.text("resetUi.title"),
      JOptionPane.OK_CANCEL_OPTION,
      JOptionPane.WARNING_MESSAGE
    )
    if answer != JOptionPane.OK_OPTION then return

    logger.info("Resetting UI preferences to defaults")
    windowPreferencesReset.applyDefaults()

  private lazy val windowPreferencesReset = WindowPreferencesReset(configAutosave, windowPreferences, entryScopes,
    WindowPreferencesReset.View(treeBar, entryBar, exportPreviewPanel, () => diagnosticsPanel,
      () => mainTabs, WindowPreferencesController.frameView(frame), () => mainSplit,
      mainSplitDefaultDividerLocation, detailDividers), new WindowPreferencesReset.Host:
      def clearSourceAndWorkspaceSelection(): Unit =
        activePatchSourceFilter = None
        pendingWorkspaceSelectionRestore = false
      def resetFilters(): Unit =
        treeFilters = TreeFilterPreferences.Default
        applyEntryFilters(EntryFilterPreferences.Default, persist = false)
      def refreshTreeFilters(): Unit = updateTreeFilterUi()
      def refreshSnapshotViews(): Unit = snapshot.foreach { value =>
        ensureTreeFilterSummary(value)
        renderTreeWhenReady(value)
        refreshEntryTable(selectFirst = false)
        ensureEntryAnalysis(value)
      }
      def finishStatus(): Unit =
        statusLabel.setText(I18n.text("resetUi.status.done"))
        statusLabel.setBusy(false))

  private def resetTutorialPages(owner: Component): Unit =
    val answer = JOptionPane.showConfirmDialog(
      owner,
      I18n.text("resetTutorials.message"),
      I18n.text("resetTutorials.title"),
      JOptionPane.OK_CANCEL_OPTION,
      JOptionPane.WARNING_MESSAGE
    )
    if answer != JOptionPane.OK_OPTION then return
    logger.info("Resetting dismissed tutorial pages")
    configAutosave.updateUi(UiPreferences.resetHelpTopics)
    statusLabel.setText(I18n.text("resetTutorials.status.done"))
    statusLabel.setBusy(false)

  private def cacheStatusText(status: ch.jevans.sc4menu.cache.CacheStatus): String =
    I18n.text(
      "maintenance.cacheStatus.summary",
      status.totalRecords,
      status.totalBytes.toDouble / (1024.0 * 1024.0),
      status.directory.recordCount,
      status.exemplar.recordCount,
      status.pluginManifest.recordCount,
      status.pluginMetadataBundle.recordCount,
      status.startupMenuGraph.recordCount,
      status.treeEntrySummary.recordCount
    )

  private def updateBackgroundActivity(key: String, message: String): Unit =
    startupBackgroundCompletion.markStarted(key)
    backgroundActivityIndicator.updateActivity(key, message)

  private def finishBackgroundActivity(key: String, message: Option[String]): Unit =
    val hasCompletionMessage = message.exists(_.trim.nonEmpty)
    if hasCompletionMessage then startupBackgroundCompletion.markStarted(key)
    backgroundActivityIndicator.finishActivity(key, message)
    if hasCompletionMessage then startupBackgroundCompletion.scheduleCheck()

  private def clearBackgroundActivity(key: String): Unit =
    backgroundActivityIndicator.clearActivity(key)

  private def handleBackgroundActivitySnapshotChanged(snapshot: BackgroundActivitySnapshot): Unit =
    startupBackgroundCompletion.activityChanged(snapshot.active.map(_.key).toSet)

  private def publishStartupBackgroundCompletionStatus(): Unit =
    val base = snapshot
      .map(value => managedProjects.loadedStatusText(I18n.text("startup.status.backgroundProcessingComplete"), currentDraft(value)))
      .getOrElse(I18n.text("startup.status.backgroundProcessingComplete"))
    statusLabel.setBusy(false)
    statusLabel.setText(base)

  private def handleCachedPluginManifestValidationFinish(message: Option[String]): Unit =
    finishBackgroundActivity(pluginValidationActivityKey, message)
    pluginManifestValidation.state match
      case CachedPluginManifestValidationState.Changed =>
        setPluginRefreshRequiredState(Some(CachedPluginManifestValidationState.Changed))
        setPluginFileAvailability(
          pluginManifestValidation.validatedScan
            .map(PluginFileAvailability.fromScan)
            .getOrElse(PluginFileAvailability.Empty),
          refreshRows = true
        )
      case CachedPluginManifestValidationState.Failed =>
        setPluginRefreshRequiredState(Some(CachedPluginManifestValidationState.Failed))
        setPluginFileAvailability(PluginFileAvailability.Empty, refreshRows = true)
      case CachedPluginManifestValidationState.NotRequired | CachedPluginManifestValidationState.Verified |
          CachedPluginManifestValidationState.Deferred =>
        setPluginRefreshRequiredState(None)
        setPluginFileAvailability(PluginFileAvailability.Empty, refreshRows = true)
      case CachedPluginManifestValidationState.Pending =>
        ()

  private def setPluginRefreshRequiredState(state: Option[CachedPluginManifestValidationState]): Unit =
    pluginRefreshRequiredState = state
    renderPluginRefreshRequiredBanner()

  private def setPluginFileAvailability(next: PluginFileAvailability, refreshRows: Boolean): Unit =
    if pluginFileAvailability != next then
      pluginFileAvailability = next
      entryRowsProjectionCache.invalidate()
      if refreshRows && snapshot.nonEmpty then
        refreshEntryTable(selectFirst = false)

  private def renderPluginRefreshRequiredBanner(): Unit =
    refreshRequiredBanner.refreshTexts()
    if cacheRebuildRefresh.isRequired then
      refreshRequiredBanner.showWarning(I18n.text("maintenance.rebuildCaches.title"), I18n.text("entries.status.refreshToLoadRebuiltIndexes"))
      return
    pluginRefreshRequiredState match
      case Some(CachedPluginManifestValidationState.Changed) =>
        refreshRequiredBanner.showWarning(
          I18n.text("export.validation.changed.title"),
          I18n.text("cachedPlugins.validation.changed", "")
        )
      case Some(CachedPluginManifestValidationState.Failed) =>
        refreshRequiredBanner.showWarning(
          I18n.text("export.validation.failed.title"),
          I18n.text("export.validation.failed.message")
        )
      case _ =>
        refreshRequiredBanner.hideBanner()

  private def rebuildCachesFromCurrentSettings(owner: Component): Unit =
    if closeStarted then return
    val issues = AppConfigPathValidator.loadBlockingIssues(config)
    if issues.nonEmpty then
      JOptionPane.showMessageDialog(
        frame,
        SettingsPathIssuePanel.missingPathsMessage(issues),
        I18n.text("maintenance.rebuildCaches.title"),
        JOptionPane.ERROR_MESSAGE
      )
      openSettingsDialog(isFirstLaunch = false, pathIssues = issues)
    else startCacheRebuild(owner, config)

  private def cleanOldCaches(owner: Component): Unit =
    cachePruneWorker.start(
      confirm = () => JOptionPane.showConfirmDialog(
        owner,
        I18n.text("maintenance.cleanCaches.confirm"),
        I18n.text("maintenance.cleanCaches.title"),
        JOptionPane.OK_CANCEL_OPTION,
        JOptionPane.WARNING_MESSAGE
      ) == JOptionPane.OK_OPTION,
      message = I18n.text("maintenance.cleanCaches.busy"),
      build = () => CacheMaintenance().pruneObsoleteVersions(),
      showSuccess = result =>
        val message =
          if result.deletedCount == 0 then
            if result.skipped.nonEmpty then I18n.text("maintenance.cleanCaches.noneDeletedWaiting", result.skipped.size)
            else I18n.text("maintenance.cleanCaches.noneFound")
          else I18n.text("maintenance.cleanCaches.deleted", result.deletedCount)
        logger.info(s"Old cache cleanup completed; deleted=${result.deletedCount} skipped=${result.skipped.size}")
        JOptionPane.showMessageDialog(frame, message, I18n.text("maintenance.cleanCaches.title"), JOptionPane.INFORMATION_MESSAGE)
        message,
      showFailure = root =>
        val text = I18n.text("maintenance.cleanCaches.failed", Option(root.getMessage).getOrElse(root.getClass.getSimpleName))
        JOptionPane.showMessageDialog(frame, text, I18n.text("maintenance.cleanCaches.title"), JOptionPane.ERROR_MESSAGE)
        text
    )

  private def canWriteAfterCacheRebuild: Boolean =
    !closeStarted && !cacheRebuildRefresh.isRequired && cacheRebuildWorker.isIdle

  private def startCacheRebuild(owner: Component, rebuildConfig: AppConfig): Unit =
    if closeStarted || snapshotLoadBusy.isActive || snapshotReloadAutosaveFenceInProgress then return
    val context = CacheRebuildContext(snapshot, snapshotLoadGeneration, rebuildConfig)
    def isCurrent: Boolean = !snapshotLoadBusy.isActive && !snapshotReloadAutosaveFenceInProgress &&
      context.matches(CacheRebuildContext(snapshot, snapshotLoadGeneration, config))
    cacheRebuildWorker.startWithProgress(
      confirm = () => JOptionPane.showConfirmDialog(
        owner, I18n.text("maintenance.rebuildCaches.confirm"), I18n.text("maintenance.rebuildCaches.title"),
        JOptionPane.OK_CANCEL_OPTION, JOptionPane.WARNING_MESSAGE
      ) == JOptionPane.OK_OPTION,
      message = I18n.text("maintenance.rebuildCaches.busy"),
      build = progress =>
        logger.info(s"Starting cache rebuild; plugins=${rebuildConfig.pluginsFolder}")
        CacheMaintenance().rebuildPluginCaches(rebuildConfig, message => progress(cacheRebuildProgressText(message))),
      showSuccess = result =>
        val diagnostics =
          if result.diagnostics.nonEmpty then I18n.text("maintenance.rebuildCaches.summary.diagnostics", result.diagnostics.size)
          else ""
        val manifestStatus =
          if result.manifestSaved then I18n.text("maintenance.rebuildCaches.summary.manifestSaved")
          else I18n.text("maintenance.rebuildCaches.summary.manifestNotSaved")
        val derivedStatus =
          I18n.text("maintenance.rebuildCaches.summary.menuPackages", result.menuDefinitionPackageCount) +
            (if result.buttonResourcesSaved then I18n.text("maintenance.rebuildCaches.summary.buttonResourcesSaved") else I18n.text("maintenance.rebuildCaches.summary.buttonResourcesNotSaved")) +
            (if result.startupMenuGraphSaved then I18n.text("maintenance.rebuildCaches.summary.startupGraphSaved") else I18n.text("maintenance.rebuildCaches.summary.startupGraphNotSaved"))
        val summary =
          I18n.text(
            "maintenance.rebuildCaches.finished",
            result.fileCount,
            result.elapsed.toMillis,
            result.directoryStats.parsedFiles,
            result.exemplarStats.parsedPackages
          ) + s"$manifestStatus$derivedStatus$diagnostics"
        logger.info(cacheRebuildLogSummary(result))
        cacheRebuildRefresh.rebuilt()
        renderPluginRefreshRequiredBanner()
        s"$summary. ${I18n.text("entries.status.refreshToLoadRebuiltIndexes")}",
      showFailure = root => I18n.text("maintenance.rebuildCaches.failed", Option(root.getMessage).getOrElse(root.getClass.getSimpleName)),
      isCurrent = () => isCurrent
    )

  private def cacheRebuildLogSummary(result: CacheRebuildResult): String =
    "Cache rebuild completed; " +
      s"files=${result.fileCount} " +
      s"elapsedMs=${result.elapsed.toMillis} " +
      s"directoryFiles=${result.directoryStats.parsedFiles} " +
      s"exemplarPackages=${result.exemplarStats.parsedPackages} " +
      s"manifestSaved=${result.manifestSaved} " +
      s"menuPackages=${result.menuDefinitionPackageCount} " +
      s"buttonResourcesSaved=${result.buttonResourcesSaved} " +
      s"startupGraphSaved=${result.startupMenuGraphSaved} " +
      s"diagnostics=${result.diagnostics.size}"

  private def cacheRebuildProgressText(message: String): String =
    message match
      case "Clearing cache records..." =>
        I18n.text("maintenance.rebuildCaches.progress.clearing")
      case "Scanning plugin files..." =>
        I18n.text("maintenance.rebuildCaches.progress.scanning")
      case CacheRebuildIndexingProgress(fileCount) =>
        I18n.text("maintenance.rebuildCaches.progress.indexing", fileCount)
      case "Building plugin TGI index for bundle cache..." =>
        I18n.text("maintenance.rebuildCaches.progress.buildingTgiIndex")
      case "Saving plugin metadata bundle cache..." =>
        I18n.text("maintenance.rebuildCaches.progress.savingMetadataBundle")
      case "Saving plugin manifest cache..." =>
        I18n.text("maintenance.rebuildCaches.progress.savingManifest")
      case "Deriving startup menu graph cache..." =>
        I18n.text("maintenance.rebuildCaches.progress.derivingStartupGraph")
      case CacheRebuildButtonResourceProgress(packageCount) =>
        I18n.text("maintenance.rebuildCaches.progress.readingButtonResources", packageCount)
      case "Saving submenu button resource cache..." =>
        I18n.text("maintenance.rebuildCaches.progress.savingButtonResources")
      case "Saving startup menu graph cache..." =>
        I18n.text("maintenance.rebuildCaches.progress.savingStartupGraph")
      case other =>
        other

  private val CacheRebuildIndexingProgress =
    """Indexing and caching metadata for (\d+) plugin files\.\.\.""".r

  private val CacheRebuildButtonResourceProgress =
    """Reading submenu button resources for (\d+) menu definition packages\.\.\.""".r

  private def finishBackgroundBusyOperations(): Unit =
    backgroundBusySlots.foreach(_.cancel())

  private def persistUiPreferences(transform: UiPreferences => UiPreferences): Unit =
    windowPreferences.persist(transform)

  private def persistExportPreferences(
      filters: ExportFilterPreferences,
      searchText: String,
      detailsDividerLocation: Option[Int]
  ): Unit =
    persistUiPreferences(ui =>
      ui.copy(
        exportFilters = filters,
        searches = ui.searches.copy(exportPreview = searchText),
        exportDetailsDividerLocation = detailsDividerLocation
      )
    )

  private def persistDiagnosticsPreferences(preferences: DiagnosticsPanelPreferences): Unit =
    persistUiPreferences(ui =>
      ui.copy(
        selectedDiagnosticsTab = preferences.selectedTab,
        diagnosticsFilters = preferences.filters,
        searches = ui.searches.copy(
          patchSources = preferences.patchSourceSearchText,
          targetReferences = preferences.targetReferenceSearchText
        ),
        patchSourceDetailsDividerLocation = preferences.patchSourceDividerLocation,
        targetReferenceDetailsDividerLocation = preferences.targetReferenceDividerLocation
      )
    )

  private def showHelpTopic(topicId: String): Unit =
    HelpDialog.show(frame, topicId)

  private def persistSelectedTreePreference(parentId: Option[String]): Unit =
    parentId.foreach { value =>
      persistUiPreferences(ui => ui.copy(selections = UiSelectionPreferenceCodec.rememberTreeParent(ui.selections, value)))
    }

  private def persistTreeExpansionPreference(): Unit =
    if treeBrowsing.expansionPreferencesSuppressed then return
    val currentParentIds = TreeExpansionSupport.parentIds(tree)
    val expandedParentIds = TreeExpansionSupport.expandedParentIds(tree)
    persistUiPreferences { ui =>
      ui.copy(expandedTreeParentIds = Some(TreeExpansionSupport.mergeVisibleExpansion(
        ui.expandedTreeParentIds,
        currentParentIds,
        expandedParentIds
      )))
    }

  private def persistSelectedEntryPreference(): Unit =
    selectedEntryRows.headOption.foreach { row =>
      persistUiPreferences(ui =>
        ui.copy(selections = UiSelectionPreferenceCodec.rememberEntry(ui.selections, row.parentId, MenuEntryUiKeys.entryRef(row)))
      )
    }

  private def content(): JComponent =
    MenuTreeInteractionSupport.configureTreeRoot(tree)
    tree.setCellRenderer(MenuTreeRenderer(treeIcons.payloadIcon))
    ToolTipManager.sharedInstance().registerComponent(tree)
    MenuTreeInteractionSupport.installSelectionTracking(
      tree,
      treeSelectionUserIntent,
      onSelection = path => updateDetails(path),
      onUnchangedSelection = path => updateDetails(path, renderEntriesForPayload = true),
      onExpansionChanged = () => persistTreeExpansionPreference()
    )

    val tabs = JTabbedPane()
    mainTabs = Some(tabs)
    tabs.setOpaque(true)
    tabs.setBackground(Color.BLACK)
    MainTabPaneSupport.installTrailingMaintenance(tabs, maintenanceButton)
    mainChrome.installTabs(tabs, entriesPanel(), config.ui.selectedMainTab)
    MenuTreeInteractionSupport.install(
      tree,
      tabs,
      entriesTabIndex = 0,
      allowEntriesTabSelection = () => !diagnosticsPanel.isTargetReferencesSelected,
      afterNodeClick = () => focusActiveMainTableAfterTreeInteraction()
    )
    entryEditing.installTreeActions()

    val treeComponent = treePanel()
    treeComponent.setMinimumSize(Dimension(mainSplitMinimumTreeWidth, 0))
    treeComponent.setPreferredSize(Dimension(mainSplitDefaultDividerLocation, 0))
    tabs.setMinimumSize(Dimension(mainSplitMinimumContentWidth, 0))

    val split = JSplitPane(JSplitPane.HORIZONTAL_SPLIT, treeComponent, tabs)
    mainSplit = Some(split)
    UiSplitPaneSupport.installStableHorizontalDivider(
      split,
      minimumLeadingWidth = mainSplitMinimumTreeWidth,
      minimumTrailingWidth = mainSplitMinimumContentWidth,
      defaultDividerLocation = config.ui.mainDividerLocation.getOrElse(mainSplitDefaultDividerLocation)
    )
    split.addPropertyChangeListener(JSplitPane.DIVIDER_LOCATION_PROPERTY, _ =>
      val location = split.getDividerLocation
      if location > 0 then persistUiPreferences(_.copy(mainDividerLocation = Some(location)))
    )
    restoreTopLevelSearchTexts()
    split

  private def restoreTopLevelSearchTexts(): Unit =
    windowPreferences.withRestoration {
      entryScopes.withRestoration {
        treeBar.setSearchText(config.ui.searches.tree)
        entryBar.setSearchText(entryScopes.state(currentEntryScope).searchText)
      }
    }

  private lazy val mainChrome = MainWindowChrome(
    MainWindowChrome.Surfaces(treeBar, entryBar, entryScopeSwitch, entryTableModel, entryTable,
      exportPreviewPanel, () => diagnosticsPanel, maintenanceButton, backgroundActivityIndicator),
    new MainWindowChrome.Host:
      def tabs: Option[JTabbedPane] = mainTabs
      def persistTab(selected: Option[String]): Unit = persistUiPreferences(_.copy(selectedMainTab = selected))
      def showHelp(topic: String): Unit = helpOnboarding.showIfNeeded(topic)
      def refreshDeferredPreview(): Unit = refreshDeferredExportPreviewIfSelected()
      def queueOutputHealth(): Unit = queueOutputHealthExportPreviewRefreshIfNeeded()
      def refreshRebuildBanner(): Unit = renderPluginRefreshRequiredBanner()
      def refreshDraftTitle(): Unit = updateDraftTitle()
      def setWindowTitle(title: String): Unit = frame.setTitle(title))

  private def refreshLocalizedChrome(): Unit = mainChrome.refreshLocalized()

  private def treePanel(): JComponent =
    val panel = JPanel(BorderLayout())
    panel.setBackground(UIManager.getColor("Tree.background"))
    treeBar.setBackground(UIManager.getColor("Tree.background"))
    treeBar.installFindShortcut(panel)
    panel.add(treeBar, BorderLayout.NORTH)
    detailsArea.setBackground(UIManager.getColor("TextArea.background"))
    detailsArea.setForeground(UIManager.getColor("TextArea.foreground"))
    val treeScroll = scrollPane(tree)
    treeScroll.setMinimumSize(Dimension(0, MainWindowDetailDividers.MinimumTreeHeight))
    val detailsScroll = scrollPane(detailsArea)
    detailsScroll.setMinimumSize(Dimension(0, MainWindowDetailDividers.MinimumDetailsHeight))
    detailsScroll.setPreferredSize(Dimension(0, MainWindowDetailDividers.MinimumDetailsHeight))
    val split = JSplitPane(JSplitPane.VERTICAL_SPLIT, treeScroll, detailsScroll)
    UiSplitPaneSupport.installThinDetailDivider(split)
    split.setResizeWeight(0.72)
    detailDividers.registerTree(split)
    panel.add(split, BorderLayout.CENTER)
    updateTreeFilterUi()
    panel

  private def showTreeFilterPopup(anchor: JComponent): Unit =
    val popup = TreeFilterPopup.create(
      () => treeFilters,
      activePatchSourceFilter,
      treeManagedNodeCount,
      updateTreeFilters,
      () => clearPatchSourceContentFilter(),
      popup => FilterPopupSupport.reopen(anchor, popup)(showTreeFilterPopup)
    )
    popup.show(anchor, 0, anchor.getHeight + 4)

  private def entryFilterPreferences: EntryFilterPreferences = entryScopes.filters
  private def currentEntryScope: EntryScope = entryScopes.currentScope
  private def rememberCurrentEntryScopeState(captureTable: Boolean): Unit = entryScopes.remember(captureTable)
  private def persistEntryScopePreferences(): Unit = entryScopes.persist()
  private def updateEntryFilters(next: EntryFilterPreferences): Unit = entryScopes.applyFilters(next, persist = true)
  private def applyEntryFilters(next: EntryFilterPreferences, persist: Boolean): Unit = entryScopes.applyFilters(next, persist)
  private def onEntryScopeChanged(scope: EntryScope): Unit = entryScopes.requestSwitch(scope)
  private def toggleEntryScope(): Unit = entryScopes.toggle()

  private def isMainTabSelected(tabId: String): Boolean =
    mainTabs.exists { tabs =>
      val index = tabs.getSelectedIndex
      index >= 0 && UiTabIds.tabId(tabs, index).contains(tabId)
    }

  private def switchEntryScopeForTreeSelection(userInitiated: Boolean): Unit = entryScopes.switchForTreeSelection(userInitiated)
  private def restoreEntryScopeState(scope: EntryScope): EntryScopeRuntimeState = entryScopes.restore(scope)

  private def updateEntryScopeSwitch(): Unit =
    entryScopeSwitch.setScope(EntryScope.fromFilterBySelectedMenu(filterEntriesBySelectedNode))
    val disabledReason = activePatchSourceFilter.map(_ => I18n.text("entries.scope.disabled.patchSource"))
    entryScopeSwitch.setScopeEnabled(disabledReason.isEmpty, disabledReason)

  private def refreshEntryTableAfterScopeFilterChange(selectFirst: Boolean): Unit =
    snapshot match
      case Some(value) if shouldDeferAllEntryScopeRowsUntilStartupPrewarm(value) =>
        ensureEntryAnalysis(value, renderCached = false)
        if shouldDeferAllEntryScopeRowsUntilStartupPrewarm(value) then deferAllEntryScopeRowsUntilStartupPrewarm()
        else refreshEntryTable(selectFirst = selectFirst)
      case Some(value) =>
        refreshEntryTable(selectFirst = selectFirst)
        ensureEntryAnalysis(value, renderCached = false)
      case None =>
        refreshEntryTable(selectFirst = selectFirst)

  private def shouldDeferAllEntryScopeRowsUntilStartupPrewarm(value: MenuBuilderSnapshot): Boolean =
    ensureEntryRowSearchContext(value)
    val candidateScope = allEntryAnalysisCandidateScope(entryScopeParent, currentDraft(value))
    EntryScopeRefreshPolicy.shouldDeferAllEntryRowsUntilStartupPrewarm(
      scope = entryScopeParent,
      filterBySelectedMenu = activePatchSourceFilter.isEmpty && filterEntriesBySelectedNode,
      patchSourceFilterActive = activePatchSourceFilter.nonEmpty,
      allEntryNamesReady = targetAnalysisSession.cache.hasAllEntryNames,
      allEntrySnapshotReady = allEntrySnapshotReadyForCurrentScope,
      allEntryRowSearchFactsReady = allEntryRowSearchFactsReady,
      candidateScopePresent = candidateScope.nonEmpty,
      startupBackgroundComplete = startupBackgroundCompletion.reported,
      backgroundPrewarmActive = !pluginPrewarm.isIdle
    )

  private def allEntryRowSearchFactsReady: Boolean =
    entryRowSearchIndex.exists(_.factsByKey.nonEmpty)

  private def allEntrySnapshotReadyForCurrentScope: Boolean =
    entryScopeParent.isEmpty &&
      activePatchSourceFilter.isEmpty &&
      !filterEntriesBySelectedNode &&
      !showRelatedFloraEntries &&
      entryRowSearchIndex.exists(_.snapshotRows.nonEmpty)

  private def deferAllEntryScopeRowsUntilStartupPrewarm(): Unit =
    clearEntryRowsForPendingRefresh(I18n.text("entries.status.building"), busy = true)
    reopenPendingEntryFilterPopup()
    pluginPrewarm.maybeStart()

  private def clearPatchSourceContentFilter(): Unit =
    if activePatchSourceFilter.isEmpty then return
    activePatchSourceFilter = None
    val restoreScope = entryScopes.consumeScopeBeforePatchSource(EntryScope.fromFilterBySelectedMenu(config.entryFilters.filterBySelectedMenu))
    restoreEntryScopeState(restoreScope)
    rememberCurrentEntryScopeState(captureTable = false)
    updateTreeFilterUi()
    snapshot.foreach { value =>
      renderTreeWhenReady(value)
      refreshEntryTable(selectFirst = false)
      ensureEntryAnalysis(value)
    }

  private def showPatchSourceContents(row: PatchSourceTableRow): Unit =
    row.contentFilter match
      case None =>
        statusLabel.setText(I18n.text("patchSource.status.noMenuPlacementContents"))
      case Some(filter) =>
        if activePatchSourceFilter.isEmpty then
          entryScopes.rememberBeforePatchSource()
        activePatchSourceFilter = Some(filter)
        applyEntryFilters(EntryFilterPreferences.PatchSourceContents, persist = false)
        if treeBar.searchText.nonEmpty then treeBar.searchField.setText("")
        if entryBar.searchText.nonEmpty then entryBar.searchField.setText("")
        updateTreeFilterUi()
        mainTabs.foreach(_.setSelectedIndex(0))
        snapshot match
          case None =>
            statusLabel.setText(I18n.text("patchSource.status.filterAppliesAfterLoad"))
          case Some(value) =>
            val selectedParent = filter.parentIds.toVector.sorted.headOption
            renderTreeWhenReady(value, selectParentOverride = selectedParent, renderEntriesOnSelection = false)
            refreshEntryTable(selectFirst = true)
            ensureEntryAnalysis(value, statusOverride = Some(I18n.text("patchSource.status.resolvingContents", filter.label)))
            statusLabel.setText(I18n.text("patchSource.status.showingContents", filter.label))

  private def applyBroadButtonReveal(targets: Vector[ExportButtonFocus]): Unit =
    val hadPatchSourceFilter = activePatchSourceFilter.nonEmpty
    if hadPatchSourceFilter then
      activePatchSourceFilter = None
      applyEntryFilters(config.entryFilters, persist = false)
    treeFilters = normalizeTreeFilters(TreeFilterPreferences.Reveal)
    updateTreeFilterUi()
    if treeBar.searchText.nonEmpty then treeBar.setSearchText("")
    snapshot match
      case None =>
        statusLabel.setText(I18n.text("export.status.showButtonAfterLoad", exportButtonFocusLabel(targets)))
      case Some(value) =>
        renderTreeWhenReady(value, selectParentOverride = None, renderEntriesOnSelection = false)
        statusLabel.setText(I18n.text("export.status.showingButtonInTree", exportButtonFocusLabel(targets)))

  private def showEntryContainingMenu(row: EntryTableRow, location: EntryMenuLocation): Unit =
    mainTabs.foreach(_.setSelectedIndex(0))
    restoreThisMenuScopeForContainingMenu()
    if selectContainingMenuInCurrentTree(location) then
      statusLabel.setText(I18n.text("entryEdit.status.showingContainingMenu", location.menuPath))
    else
      val hadPatchSourceFilter = activePatchSourceFilter.nonEmpty
      if hadPatchSourceFilter then
        activePatchSourceFilter = None
        applyEntryFilters(entryFilterPreferences.copy(filterBySelectedMenu = true), persist = false)
      treeFilters = normalizeTreeFilters(TreeFilterPreferences.Reveal)
      updateTreeFilterUi()
      if treeBar.searchText.nonEmpty then treeBar.setSearchText("")
      snapshot match
        case None =>
          treeBrowsing.revealContainingParent(location.parentId)
          statusLabel.setText(I18n.text("entryEdit.status.showContainingMenuAfterLoad", row.displayLabel))
        case Some(value) =>
          renderTreeWhenReady(value, selectParentOverride = Some(location.parentId), renderEntriesOnSelection = true)
          statusLabel.setText(I18n.text("entryEdit.status.showingContainingMenu", location.menuPath))

  private def restoreThisMenuScopeForContainingMenu(): Unit =
    if currentEntryScope == EntryScope.ThisMenu then return
    rememberCurrentEntryScopeState(captureTable = true)
    restoreEntryScopeState(EntryScope.ThisMenu)
    rememberCurrentEntryScopeState(captureTable = false)
    persistEntryScopePreferences()

  private def selectContainingMenuInCurrentTree(location: EntryMenuLocation): Boolean =
    treeParentPathFor(location.parentId) match
      case None =>
        false
      case Some(path) =>
        val alreadySelected = Option(tree.getSelectionPath).contains(path)
        tree.setSelectionPath(path)
        tree.scrollPathToVisible(path)
        if alreadySelected then updateDetails(path, renderEntriesForPayload = true)
        true

  private def showEntryFilterPopup(anchor: JComponent): Unit =
    val popup = EntryFilterPopup.create(
      () => entryFilterPreferences,
      activePatchSourceFilter,
      entryFilterCounts,
      () => if activePatchSourceFilter.nonEmpty then config.entryFilters.filterBySelectedMenu else filterEntriesBySelectedNode,
      updateEntryFilters,
      () => clearPatchSourceContentFilter(),
      (popup, refresh) => entryFilterPopupRefresh.request(anchor, popup) {
        refresh match
          case EntryFilterPopup.Refresh.Rows => refreshEntryTable(selectFirst = false)
          case EntryFilterPopup.Refresh.Scope(selectFirst) => refreshEntryTableAfterScopeFilterChange(selectFirst)
          case EntryFilterPopup.Refresh.ClearSource => clearPatchSourceContentFilter()
      }
    )
    popup.show(anchor, 0, anchor.getHeight + 4)

  private def scrollPane(view: Component): JScrollPane =
    AutoHideScrollPane(view)

  private def captureExportWriteSources(): ExportWriteSources =
    val value = snapshot
    val plugin = value.flatMap(currentPluginAnalysis)
    val flora = value.map { current =>
      plugin.map(_.floraCycleIndex)
        .orElse(targetAnalysisSession.current.filter(_.complete).map(_.floraCycleIndex))
        .orElse(current.loadedMenuMetadata.map(_.floraCycleIndex))
        .getOrElse(FloraCycleIndex.Empty)
    }
    CapturedExportWriteSources.prepare(value, flora, () => value.flatMap(_.loadedCombinedTgiLookup), plugin.map(_.tgiIndex),
      value.flatMap(currentImplicitExportAliasSourceLookup), coreAnalysisCache, exportReservations, logger)

  private def exportFloraCycleIndex: Option[FloraCycleIndex] =
    snapshot.map { value =>
      currentPluginAnalysis(value)
        .map(_.floraCycleIndex)
        .orElse(targetAnalysisSession.current.filter(_.complete).map(_.floraCycleIndex))
        .orElse(value.loadedMenuMetadata.map(_.floraCycleIndex))
        .getOrElse(FloraCycleIndex.Empty)
    }

  private def onExportWritten(completion: ExportWriteCompletion): Unit =
    val output = completion.result.output
    val capturedConfig = config
    val request = PluginManifestCache().prepareSave(capturedConfig.pluginsFolder, capturedConfig.includeDisabledFiles)
    var transferred = false
    try
      val context = CacheRebuildContext(snapshot, snapshotLoadGeneration, capturedConfig)
      val sessionIsCurrent = managedProjects.captureWorkspaceCurrentness()
      def isCurrent: Boolean =
        !closeStarted && context.matches(CacheRebuildContext(snapshot, snapshotLoadGeneration, config)) && sessionIsCurrent()
      generatedOutputRefreshWorker.retire()
      postExportDeltaSnapshot(output, completion.warnings) match
        case Left(reason) =>
          reloadSnapshotAfterExport(output, reason, () => isCurrent)
        case Right(current) =>
          logger.info(s"Refreshing generated DBPF output without full reload: $output")
          transferred = generatedOutputRefreshWorker.start(
            I18n.text("export.status.refreshingGeneratedOutput"),
            build = () => request.run(writer => PostExportGeneratedOutputRefresh.tryApply(current, output, writer)),
            isCurrent = () => isCurrent && !cacheRebuildRefresh.isRequired && cacheRebuildWorker.isIdle,
            onResult = (result, mayPublish) => result match
              case Right(value) =>
                value.manifestSaveMessage.foreach(message =>
                  logger.warning(s"Could not update Plugins manifest after generated output refresh: $message")
                )
                // The export save cleared this flag, so a set flag means newer edits; a full reload saves them first.
                if draftReplacesManagedSession then
                  reloadSnapshotAfterExport(output, "draft changed during refresh", mayPublish)
                else if mayPublish() then
                  applyPostExportGeneratedOutputRefresh(value)
              case Left(reason) =>
                reloadSnapshotAfterExport(output, reason, mayPublish)
                (),
            onFailure = (root, mayPublish) =>
              logger.log(Level.WARNING, "Generated output delta refresh failed", root)
              reloadSnapshotAfterExport(output, Option(root.getMessage).getOrElse(root.getClass.getSimpleName), mayPublish)
              (),
            abandonQueued = () => request.abandonQueued()
          )
    finally if !transferred then request.abandonQueued()

  private def postExportDeltaSnapshot(output: Path, warnings: Vector[String]): Either[String, MenuBuilderSnapshot] =
    if cacheRebuildRefresh.isRequired || !cacheRebuildWorker.isIdle then Left(I18n.text("entries.status.refreshToLoadRebuiltIndexes"))
    else if warnings.nonEmpty then Left("managed project save reported warnings")
    else
      snapshot match
        case None => Left(I18n.text("postExportRefresh.error.noSnapshot"))
        case Some(value) =>
          pluginManifestValidation.state match
            case CachedPluginManifestValidationState.NotRequired | CachedPluginManifestValidationState.Verified |
                CachedPluginManifestValidationState.Deferred =>
              managedProjects.current match
                case None => Left(I18n.text("postExportRefresh.error.noManagedProject"))
                case Some(load) =>
                  val outputFiles = ManagedOutputPath.resolveAll(load.project, config.outputFolder)
                  if outputFiles.size != 1 then
                    Left(I18n.text("postExportRefresh.error.outputFileCount", outputFiles.size))
                  else if !samePath(outputFiles.head, output) then
                    Left(I18n.text("postExportRefresh.error.outputMismatch", output.toString))
                  else Right(value)
            case other =>
              Left(I18n.text("postExportRefresh.error.pluginsValidationState", other.toString))

  private def applyPostExportGeneratedOutputRefresh(result: PostExportGeneratedOutputRefreshResult): Unit =
    val value = result.snapshot
    val loadGeneration = workspaceTransitions.advanceGeneration()
    savedDraftRebuild.refresh {
      val stableRowSearchFallback = entryRowSearchIndex.map(_.stableFactsOnly)
      resetSnapshotDerivedStateForGeneratedOutputDelta()
      snapshot = Some(value)
      refreshEntryDisplayStores(value, stableRowSearchFallback)
      renderSnapshot(value, loadGeneration, startup = false)
      refreshEntryUiPreservingViewport(
        refreshTree = false,
        deferForegroundAllEntryAnalysis = true,
        suppressAllEntryForegroundAnalysis = true
      )
      val message =
        managedProjects.loadedStatusText(I18n.text("export.status.dbpfExportIndexed"), currentDraft(value))
      refreshExportPreviewAfterSnapshotLoad(value, message)
    }

  private def resetSnapshotDerivedStateForGeneratedOutputDelta(): Unit = workspacePresentationReset.generatedDelta()

  private def reloadSnapshotAfterExport(output: Path, reason: String, isCurrent: () => Boolean): Unit =
    if !isCurrent() then return
    logger.info(s"Reloading snapshot after DBPF export: $output; reason=$reason")
    if !isCurrent() then return
    statusLabel.setText(I18n.text("export.status.dbpfWrittenReloading"))
    if isCurrent() then loadSnapshot(forcePluginScan = true)

  private def refreshLocaleDatOnly(nextConfig: AppConfig): Unit =
    generatedOutputRefreshWorker.retire()
    snapshot match
      case None =>
        loadSnapshot()
      case Some(current) =>
        val loadGeneration = workspaceTransitions.advanceGeneration()
        resetLocaleDependentSnapshotState()
        localeDatRefreshWorker.refresh(
          current,
          nextConfig,
          isCurrent = () => loadGeneration == snapshotLoadGeneration,
          applyRefreshedSnapshot = applyLocaleDatRefresh
        )

  private def applyLocaleDatRefresh(refreshed: MenuBuilderSnapshot): Unit =
    snapshot = Some(refreshed)
    refreshEntryDisplayStores(refreshed)
    refreshDiagnosticsOverview(refreshed)
    refreshEntryUiPreservingViewport(refreshTree = true, renderEntriesOnTreeSelection = false)
    refreshExportPreviewAfterSnapshotLoad(refreshed, I18n.text("startup.status.localeResourcesRefreshed"))

  private def resetLocaleDependentSnapshotState(): Unit = workspacePresentationReset.locale()

  private def samePath(left: Path, right: Path): Boolean =
    left.toAbsolutePath.normalize() == right.toAbsolutePath.normalize()

  private def writeExport(plan: MenuExportPlan, cachedSnapshotSafetyConfirmed: Boolean = false): Unit =
    if exportWritePreviewRefresh.isPending then return
    if snapshot.isEmpty then
      statusLabel.setText(I18n.text("status.noMenuSnapshot"))
      return
    if !confirmCachedSnapshotExportSafe(cachedSnapshotSafetyConfirmed) then return
    if snapshot.isEmpty then return // Withdrawn while the confirmation was open.
    val capturedDraft = snapshot.map(currentDraft)
    val capturedDraftReplacesManagedSession = draftReplacesManagedSession
    val capturedProject = capturedDraft.map(draft => managedProjects.previewProject(draft, capturedDraftReplacesManagedSession))
    val capturedResourceEdits = capturedProject.map(project => ManagedDisplayResourceEdits.fromProject(project)).getOrElse(currentResourceEdits)
    val capturedGeneratedButtons = capturedProject.map(project => ManagedGeneratedMenuButtons.fromProject(project)).getOrElse(currentGeneratedButtons)
    val capturedGeneratedAliases = capturedProject.map(project => ManagedGeneratedEntryAliases.fromProject(project)).getOrElse(currentGeneratedAliases)
    val normalizedProjection =
      capturedProject.filter(_.draftOverlay.nonEmpty).flatMap(project =>
        latestManagedOutputProjection.flatMap(_.forWrite(plan, project))
      )
    if capturedProject.exists(_.draftOverlay.nonEmpty) && normalizedProjection.isEmpty then
      logger.info("Deferred DBPF write because the reversible draft projection changed; refreshing Export preview first")
      val capturedSnapshot = snapshot
      val capturedGeneration = snapshotLoadGeneration
      val capturedOutputFolder = config.outputFolder
      val capturedPluginsFolder = config.pluginsFolder
      def currentProject = snapshot.map(value => managedProjects.previewProject(currentDraft(value), draftReplacesManagedSession))
      def isRequestCurrent: Boolean =
        capturedSnapshot.exists(value => snapshot.exists(sameSnapshot(_, value))) &&
          capturedGeneration == snapshotLoadGeneration &&
          capturedOutputFolder == config.outputFolder && capturedPluginsFolder == config.pluginsFolder &&
          capturedDraftReplacesManagedSession == draftReplacesManagedSession &&
          capturedDraft == snapshot.map(currentDraft) &&
          capturedProject.zip(currentProject).exists { (before, now) =>
            before.projectId == now.projectId && PublishedManagedOutputPlanProjection.sameOutputIntent(before, now)
          }
      exportWritePreviewRefresh.request(
        ExportPreviewRefreshScope.PreviewOnly.stageMessage,
        () => refreshExportPreviewInBackground(ExportPreviewRefreshScope.PreviewOnly),
        () => runOnEdtAndWait(isRequestCurrent),
        refreshed => currentProject.exists(project => latestManagedOutputProjection.exists(_.forWrite(refreshed, project).nonEmpty)),
        refreshed => writeExport(refreshed, cachedSnapshotSafetyConfirmed = true)
      ) { (stage, complete) =>
        mainBusy.runStages(Vector(stage), I18n.text("export.status.previewUpdated"), onSuccess = complete)
      }
      return
    val (capturedEntryPlan, capturedButtonPlan) =
      (snapshot, capturedDraft, capturedProject) match
        case (Some(value), Some(draft), Some(_)) =>
          val previewDraft = currentPreviewDraft(value, draft)
          val entryPlan = normalizedProjection.map(_.entryPlan).getOrElse(cachedSnapshotExportPlan(value, previewDraft))
          val buttonPlan = normalizedProjection
            .map(_.buttonPlan)
            .getOrElse(MenuButtonExportPlan.fromDraft(value.topology, previewDraft, generatedLocatedButtons(capturedGeneratedButtons)))
          if entryPlan != plan then
            logger.info(
              s"Recomputed export plan before DBPF write; panelPlanTargets=${plan.targets.size}; " +
                s"panelChanged=${plan.changedTargets.size}; writePlanTargets=${entryPlan.targets.size}; writeChanged=${entryPlan.changedTargets.size}"
            )
          entryPlan -> buttonPlan
        case _ => plan -> MenuButtonExportPlan.Empty
    exportWriteController.write(
      capturedEntryPlan,
      capturedButtonPlan,
      capturedResourceEdits,
      capturedGeneratedButtons.map(_.button),
      capturedGeneratedAliases.map(_.alias),
      afterWrite = prepareManagedProjectAfterExport(
        capturedDraft,
        capturedDraftReplacesManagedSession,
        preserveDraftOverlay = normalizedProjection.exists(_.requiresReversibleProvenance)
      ),
      repairAction = failure => exportAliasRepairActionForFailure(failure, capturedEntryPlan, capturedDraft)
    )

  private def exportAliasRepairActionForFailure(
      failure: MenuExportWriteFailure,
      plan: MenuExportPlan,
      draft: Option[MenuEditDraft]
  ): Option[ExportWriteFailureAction] =
    val intentLabels: MenuExportTargetPlan => Vector[String] =
      draft.map(ExportPreviewIntentResolver.fromDraft(_).labelsFor).getOrElse((_: MenuExportTargetPlan) => Vector.empty)
    val rows =
      ExportPreviewModel
        .fromPlan(
          plan,
          entryLabel = entry => exportEntryLabel(entry),
          parentLabel = parentId => exportParentLabel(parentId),
          intentLabels = intentLabels
        )
        .rows
    ExportWriteFailureRepair.aliasRowsFor(failure, rows).map { repairRows =>
      ExportWriteFailureAction(
        label = I18n.text("exportWrite.failure.action.createAliases"),
        run = () => turnExportRowsIntoAliases(repairRows, continueWriteAfterRefresh = true)
      )
    }

  private def confirmCachedSnapshotExportSafe(alreadyConfirmedUnverifiedSnapshot: Boolean = false): Boolean =
    if !cacheRebuildWorker.isIdle then return false
    if cacheRebuildRefresh.isRequired then
      showExportRefreshRequiredDialog(I18n.text("entries.status.refreshToLoadRebuiltIndexes"), I18n.text("maintenance.rebuildCaches.title"))
      return false
    pluginManifestValidation.state match
      case CachedPluginManifestValidationState.NotRequired | CachedPluginManifestValidationState.Verified =>
        true
      case CachedPluginManifestValidationState.Pending =>
        if alreadyConfirmedUnverifiedSnapshot then return true
        confirmUnverifiedCachedSnapshot("export.validation.pending.confirm", "export.validation.pending.title")
      case CachedPluginManifestValidationState.Deferred =>
        if alreadyConfirmedUnverifiedSnapshot then return true
        confirmUnverifiedCachedSnapshot("export.validation.deferred.confirm", "export.validation.deferred.title")
      case CachedPluginManifestValidationState.Changed =>
        showExportRefreshRequiredDialog(
          I18n.text("export.validation.changed.message"),
          I18n.text("export.validation.changed.title")
        )
        false
      case CachedPluginManifestValidationState.Failed =>
        showExportRefreshRequiredDialog(
          I18n.text("export.validation.failed.message"),
          I18n.text("export.validation.failed.title")
        )
        false

  private def confirmUnverifiedCachedSnapshot(messageKey: String, titleKey: String): Boolean =
    val writeOption = I18n.text("export.validation.pending.action.writeAnyway")
    val cancelOption = I18n.text("export.validation.pending.action.cancel")
    val options =
      if UiDialogSupport.isMacOs then Array[AnyRef](cancelOption, writeOption)
      else Array[AnyRef](writeOption, cancelOption)
    val answer = JOptionPane.showOptionDialog(
      frame,
      I18n.text(messageKey),
      I18n.text(titleKey),
      JOptionPane.DEFAULT_OPTION,
      JOptionPane.WARNING_MESSAGE,
      null,
      options,
      cancelOption
    )
    answer >= 0 && answer < options.length && options(answer) == writeOption

  private def showExportRefreshRequiredDialog(message: String, title: String): Unit =
    val refreshOption = I18n.text("common.refresh")
    val cancelOption = I18n.text("common.cancel")
    val options =
      if UiDialogSupport.isMacOs then Array[AnyRef](cancelOption, refreshOption)
      else Array[AnyRef](refreshOption, cancelOption)
    val answer = JOptionPane.showOptionDialog(
      frame,
      message,
      title,
      JOptionPane.DEFAULT_OPTION,
      JOptionPane.WARNING_MESSAGE,
      null,
      options,
      refreshOption
    )
    if answer >= 0 && answer < options.length && options(answer) == refreshOption then
      refreshIndexesFromDisk()

  private def refreshIndexesFromDisk(): Unit =
    loadSnapshot(forcePluginScan = true)

  private def prepareManagedProjectAfterExport(
      capturedDraft: Option[MenuEditDraft],
      replaceCurrentSession: Boolean,
      preserveDraftOverlay: Boolean = false
  ): Path => Vector[String] =
    val capturedSnapshot = snapshot
    val capturedGeneration = snapshotLoadGeneration
    val capturedOutput = config.outputFolder.toAbsolutePath.normalize()
    val capturedPlugins = config.pluginsFolder.toAbsolutePath.normalize()
    def isWorkspaceCurrent: Boolean =
      capturedGeneration == snapshotLoadGeneration &&
        capturedSnapshot.zip(snapshot).exists { (before, now) => sameSnapshot(before, now) } &&
        capturedOutput == config.outputFolder.toAbsolutePath.normalize() &&
        capturedPlugins == config.pluginsFolder.toAbsolutePath.normalize()
    def isCurrent: Boolean =
      !closeStarted && isWorkspaceCurrent && replaceCurrentSession == draftReplacesManagedSession &&
        capturedDraft.zip(snapshot.map(currentDraft)).exists { (before, now) =>
          (before eq now) || ((before.base eq now.base) && before.operations == now.operations)
        }
    managedExportSave.prepare(capturedDraft, replaceCurrentSession, preserveDraftOverlay, () => isCurrent,
      () => if isWorkspaceCurrent then snapshot.map(currentDraft) else None)

  private def loadSnapshot(forcePluginScan: Boolean = false): Unit = workspaceReloadAdmission.load(forcePluginScan)

  private lazy val workspaceReloadAdmission = WorkspaceReloadAdmission(workspaceTransitions, managedProjects,
    managedAutosave, logger, new WorkspaceReloadAdmission.Host:
      def isOpen: Boolean = !closeStarted
      def snapshot: Option[MenuBuilderSnapshot] = MainWindow.this.snapshot
      def config: AppConfig = MainWindow.this.config
      def editDraft: Option[MenuEditDraft] = MainWindow.this.editDraft
      def replacesSession: Boolean = draftReplacesManagedSession
      def currentDraft(value: MenuBuilderSnapshot): MenuEditDraft = MainWindow.this.currentDraft(value)
      def retireGeneratedOutput(): Unit = generatedOutputRefreshWorker.retire()
      def beginSave(): MainWindowBusyOperation =
        projectHealthWorker.retire()
        maintenanceButton.setEnabled(false)
        mainBusy.begin(I18n.text("draft.status.autosavePending", statusLabel.getText))
      def maintenanceAvailable(): Unit = maintenanceButton.setEnabled(true)
      def reportFailure(message: String): Unit = statusLabel.setText(message)
      def clearReplacement(): Unit = draftReplacesManagedSession = false
      def loadNow(forcePluginScan: Boolean): Unit = loadSnapshotNow(forcePluginScan))

  private def loadSnapshotNow(forcePluginScan: Boolean): Unit = workspaceSnapshotLoad.load(forcePluginScan)

  private lazy val workspaceSnapshotLoad = WorkspaceSnapshotLoadController[LoadedWorkspace](snapshotLoader,
    workspaceTransitions, cacheRebuildRefresh, logger, new WorkspaceSnapshotLoadController.Host[LoadedWorkspace]:
      def isOpen: Boolean = !closeStarted
      def currentConfig: AppConfig = config
      def rejectPaths(issues: Vector[ConfigPathIssue]): Unit =
        statusLabel.setText(I18n.text("status.configuredPathsUnavailable"))
        statusLabel.setBusy(false)
        openSettingsDialog(isFirstLaunch = false, pathIssues = issues)
      def prepareReload(loadConfig: AppConfig, loadGeneration: Long, rebuildReloadToken: Long): SnapshotLoadHost[LoadedWorkspace] =
        prepareFullWorkspaceReload(loadConfig, loadGeneration, rebuildReloadToken)
      def assemble(loadedSnapshot: MenuBuilderSnapshot, managedProject: ManagedProjectLoad): LoadedWorkspace =
        LoadedWorkspace(loadedSnapshot, managedProject, prepareEntryDisplayStores(loadedSnapshot, managedProject)))

  private lazy val workspacePresentationReset = WorkspacePresentationReset(snapshotWorkerReset, targetAnalysisSession,
    treeIcons, new WorkspacePresentationReset.Host:
      def prepareSelection(loadConfig: AppConfig): SnapshotLoadTreeSelection =
        setPluginRefreshRequiredState(None)
        val selection = SnapshotLoadTreeSelection.capture(selectedTreeParentId, currentEntryParent, loadConfig.ui.selections.selectedTreeParentId)
        pendingWorkspaceSelectionRestore = selection.parentId.nonEmpty
        treeBrowsing.prepareReloadSelection(selection.parentId)
        selection
      def invalidateSource(): Unit =
        snapshot = None
        setPluginFileAvailability(PluginFileAvailability.Empty, refreshRows = false)
      def cancelAutosave(): Unit = managedAutosave.cancelPending()
      def clearAnalysisInputs(inputs: WorkspacePresentationReset.AnalysisInputs): Unit =
        if inputs.startup then startupEntryRenderPending = false
        if inputs.summary then treeSummaryCoordinator.clear()
        if inputs.core then coreAnalysisCache = None
        clearPluginAnalysisCache()
        if inputs.resources then entryDisplayResourceCache = EntryDisplayResourceCache()
      def invalidateRowsAndBatch(rows: Boolean): Unit =
        if rows then invalidateEntryRowsCaches()
        invalidateBatchMoveRowsCache()
      def clearEditing(full: Boolean): Unit =
        if full then
          editDraft = None
          entryDraftState.clearHistory()
          managedProjectUndoHistory = ManagedProjectUndoHistory.Empty
          managedProjects.clear()
        exportPreviewDisplayController.clear()
        if full then entryEditing.clearClipboard()
        draftDisplayRows = Map.empty
        if full then activePatchSourceFilter = None
      def clearGlobalIcons(): Unit = clearGlobalEntryIconSources()
      def refreshChrome(): Unit =
        updateDraftTitle()
        clearExportPreview()
        updateProjectHealth(ManagedProjectHealth.Empty, deepEvaluated = false)
      def renderProvisional(selectFirst: Boolean): Unit = renderProvisionalStartupTree(selectFirst),
    new WorkspacePresentationReset.View:
      def beginReload(): MainWindowBusyOperation =
        maintenanceButton.setEnabled(false)
        snapshotLoadBusy.begin(I18n.text("startup.status.loadingIndexes"))
      def clearInspection(): Unit =
        diagnosticsPanel.clearOverview()
        detailsArea.setPlainText("")
        diagnosticsPanel.clearFindings()
        entryDetailsPanel.showEmpty()
        entryBar.setStatus(I18n.text("entries.status.waitingForIndexes"), busy = true)
        entryTableModel.clearRows()
        entryBrowsing.forgetPublishedRows()
      def clearPatchRows(): Unit = diagnosticsPanel.clearPatchRows()
      def clearTargetReferences(): Unit = diagnosticsPanel.clearTargetReferences())

  private lazy val workspaceSnapshotPublication = WorkspaceSnapshotPublication[LoadedWorkspace](
    workspaceTransitions, cacheRebuildRefresh, new WorkspaceSnapshotPublication.Host[LoadedWorkspace]:
      def isOpen: Boolean = !closeStarted
      def installSnapshot(loaded: LoadedWorkspace): Unit = snapshot = Some(loaded.snapshot)
      def installManagedProject(loaded: LoadedWorkspace): Unit = managedProjects.set(loaded.managedProject)
      def installDisplayStores(loaded: LoadedWorkspace): Unit = applyEntryDisplayStores(loaded.entryDisplayStores)
      def reportLoaded(loaded: LoadedWorkspace): Unit = logLoadedWorkspace(loaded)
      def withdrawWorkspace(): Unit = savedDraftRebuild.withdraw()
      def renderLoaded(loaded: LoadedWorkspace, generation: Long): Unit = renderSnapshot(loaded.snapshot, generation)
      def loadedStatus(loaded: LoadedWorkspace): String = managedProjects.loadedStatusText(
        I18n.text("startup.status.loaded", loaded.snapshot.elapsed.toMillis), currentDraft(loaded.snapshot))
      def afterLoaded(loaded: LoadedWorkspace, message: String): Unit =
        refreshExportPreviewAfterSnapshotLoad(loaded.snapshot, message))

  private def logLoadedWorkspace(loaded: LoadedWorkspace): Unit =
    loaded.managedProject.diagnostics.foreach(message => logger.warning(s"Managed project: $message"))
    logger.info(
      s"Loaded snapshot in ${loaded.snapshot.elapsed.toMillis} ms; plugins=${loaded.snapshot.pluginsScan.files.size}; " +
        s"source=${loaded.snapshot.pluginsScan.source}; coreDats=${loaded.snapshot.coreGameScan.files.size}; " +
        s"localeDats=${loaded.snapshot.localeScan.files.size}; diagnostics=${loaded.snapshot.diagnostics.size}; " +
        s"managedProject=${loaded.managedProject.path}; managedChanges=${loaded.managedProject.project.changes.size}; " +
        s"managedDiagnostics=${loaded.managedProject.diagnostics.size}"
    )
    logSlowSnapshotLoad(loaded.snapshot)

  private def prepareFullWorkspaceReload(loadConfig: AppConfig, loadGeneration: Long,
      rebuildReloadToken: Long): SnapshotLoadHost[LoadedWorkspace] =
    val loadBusy = workspacePresentationReset.full(loadConfig)
    workspaceSnapshotPublication.prepare(loadGeneration, rebuildReloadToken, new WorkspaceSnapshotPublication.View:
      def updateProgress(message: String): Unit = snapshotLoadBusy.update(loadBusy, message)
      def finishBusy(message: Option[String]): Unit = snapshotLoadBusy.finish(loadBusy, message)
      def maintenanceAvailable(): Unit = maintenanceButton.setEnabled(true)
      def refreshRebuildBanner(): Unit = renderPluginRefreshRequiredBanner())

  private def displayResourceFiles(value: MenuBuilderSnapshot): Vector[ch.jevans.sc4menu.scan.PluginFile] =
    value.pluginsScan.files ++ value.coreGameScan.files ++ value.localeScan.files

  private def prepareEntryDisplayStores(
      value: MenuBuilderSnapshot,
      managedProject: ManagedProjectLoad
  ): LoadedEntryDisplayStores =
    val files = displayResourceFiles(value)
    val contextFingerprint = EntryRowSearchContextFingerprint.forProject(managedProject.project)
    val rowSearchStore = EntryRowSearchStore(files, contextFingerprint = contextFingerprint)
    LoadedEntryDisplayStores(
      resourceCache = EntryDisplayResourceCache.persistent(files),
      rowSearchStore = rowSearchStore,
      rowSearchContextFingerprint = contextFingerprint,
      rowSearchLoad = rowSearchStore.loadFull()
    )

  private def prepareCurrentEntryDisplayStores(value: MenuBuilderSnapshot): LoadedEntryDisplayStores =
    val files = displayResourceFiles(value)
    val contextFingerprint = currentEntryRowSearchContextFingerprint
    val rowSearchStore = EntryRowSearchStore(files, contextFingerprint = contextFingerprint)
    LoadedEntryDisplayStores(
      resourceCache = EntryDisplayResourceCache.persistent(files),
      rowSearchStore = rowSearchStore,
      rowSearchContextFingerprint = contextFingerprint,
      rowSearchLoad = rowSearchStore.loadFull()
    )

  private def refreshEntryDisplayStores(
      value: MenuBuilderSnapshot,
      stableRowSearchFallback: Option[EntryRowSearchIndex] = None
  ): Unit =
    applyEntryDisplayStores(prepareCurrentEntryDisplayStores(value), stableRowSearchFallback)

  private def applyEntryDisplayStores(
      stores: LoadedEntryDisplayStores,
      stableRowSearchFallback: Option[EntryRowSearchIndex] = None
  ): Unit =
    entryDisplayResourceCache = stores.resourceCache
    entryRowSearchContextFingerprint = stores.rowSearchContextFingerprint
    entryRowSearchStore = stores.rowSearchStore
    entryRowSearchIndex =
      stores.rowSearchLoad.index.orElse {
        stableRowSearchFallback.map { fallback =>
          logger.info("Entry row search cache changed after generated output refresh; preserving in-memory stable search facts")
          fallback.stableFactsOnly
        }
      }
    logEntryRowSearchCacheLoad(stores.rowSearchLoad)

  private def currentEntryRowSearchContextFingerprint: String =
    managedProjects.current
      .map(load => EntryRowSearchContextFingerprint.forProject(load.project))
      .getOrElse(EntryRowSearchContextFingerprint.Empty)

  private def ensureEntryRowSearchContext(value: MenuBuilderSnapshot): Unit =
    val nextFingerprint = currentEntryRowSearchContextFingerprint
    if nextFingerprint != entryRowSearchContextFingerprint then
      cancelEntryRowSnapshotPrewarm()
      val files = displayResourceFiles(value)
      entryRowSearchContextFingerprint = nextFingerprint
      entryRowSearchStore = EntryRowSearchStore(files, contextFingerprint = entryRowSearchContextFingerprint)
      val load = entryRowSearchStore.loadFull()
      entryRowSearchIndex = load.index
      logEntryRowSearchCacheLoad(load)

  private def logEntryRowSearchCacheLoad(load: EntryRowSearchCacheLoad): Unit =
    val detail =
      load.index match
        case Some(index) =>
          s"Entry row search cache ${load.status}; facts=${index.factsByKey.size}; snapshotRows=${index.snapshotRows.size}" +
            load.message.map(message => s"; $message").getOrElse("")
        case None =>
          s"Entry row search cache ${load.status}" + load.message.map(message => s": $message").getOrElse("")
    if load.status == ch.jevans.sc4menu.cache.EntryRowSearchCacheStatus.Corrupt then logger.warning(detail)
    else logger.info(detail)

  private def logSlowSnapshotLoad(value: MenuBuilderSnapshot): Unit =
    if value.elapsed.toMillis >= 5000 then
      logger.warning(
        s"Slow snapshot load; elapsed=${PerformanceTiming.format(value.elapsed)}; " +
          s"topPhases=${PerformanceTiming.formatTopSpans(value.phaseTimings)}"
      )

  private def renderSnapshot(value: MenuBuilderSnapshot, loadGeneration: Long, startup: Boolean = true): Unit =
    workspaceSnapshotRenderer.render(value, loadGeneration, startup)

  private lazy val workspaceSnapshotRenderer: WorkspaceSnapshotRenderer[MenuBuilderSnapshot] =
    WorkspaceSnapshotRenderer(new WorkspaceSnapshotRenderer.Host[MenuBuilderSnapshot]:
      def restoreDraft(value: MenuBuilderSnapshot, startup: Boolean): Unit =
        val draft = rebuildSavedDraft(value, reloadOnFailure = !startup)
        editDraft = Some(draft)
        draftReplacesManagedSession = false
        entryDraftState.clearHistory()
        managedProjectUndoHistory = ManagedProjectUndoHistory.Empty
        entryEditing.clearClipboard()
        draftDisplayRows = Map.empty
      def refreshDraftChrome(): Unit =
        updateDraftTitle()
        clearExportPreview()
      def stageStartup(pending: Boolean): Unit = startupEntryRenderPending = pending
      def selection: WorkspaceSnapshotRenderer.Selection = WorkspaceSnapshotRenderer.Selection(
        entriesTabSelected = isMainTabSelected(UiTabIds.Entries),
        filterBySelectedMenu = activePatchSourceFilter.isEmpty && filterEntriesBySelectedNode,
        pendingTreeParent = treeBrowsing.pendingParent,
        currentEntryParent = currentEntryParent,
        savedEntryParent = config.ui.selections.selectedEntryParentId,
        savedTreeParent = config.ui.selections.selectedTreeParentId)
      def renderEntries(value: MenuBuilderSnapshot, parent: Option[String]): Unit = MainWindow.this.renderEntries(value, parent)
      def renderTree(value: MenuBuilderSnapshot, renderEntriesOnSelection: Boolean): Unit =
        renderTreeWhenReady(value, renderEntriesOnSelection = renderEntriesOnSelection)
      def refreshInspection(value: MenuBuilderSnapshot): Unit =
        refreshDiagnosticsOverview(value)
        renderPatches(value)
        renderIssues(value)
        updateAnalyzeTargetsButton(value)
      def queueMetadata(value: MenuBuilderSnapshot): Unit = pluginPrewarm.queueMetadata(value)
      def validateManifest(value: MenuBuilderSnapshot, generation: Long): Unit = pluginManifestValidation.startIfNeeded(value, generation))

  private def renderProvisionalStartupTree(selectFirst: Boolean, busy: Boolean = true): Unit =
    val query = treeSearchQuery
    val result = ProvisionalStartupTreeModel.build(query)
    tree.setModel(DefaultTreeModel(result.root))
    treeBrowsing.recordCounts(result.visibleCount, result.totalCount)
    treeBar.setActiveFilterCount(treeActiveFilterCount)
    val searchSuffix = Option.when(query.nonEmpty)(I18n.text("tree.status.searchSuffix", treeBar.searchText)).getOrElse("")
    val prefix = if busy then I18n.text("tree.status.loadingMenuData") else I18n.text("tree.status.staticShell")
    treeBar.setStatus(I18n.text("tree.status.countWithPrefix", prefix, result.visibleCount, result.totalCount, searchSuffix), busy = busy)
    treeBrowsing.restoreExpansion()
    if result.visibleCount > 0 && selectFirst then tree.setSelectionRow(0)
    else if result.visibleCount == 0 then tree.clearSelection()

  private def refreshExportPreviewAfterSnapshotLoad(value: MenuBuilderSnapshot, doneMessage: String): Unit =
    exportPreviewRefreshCoordinator.afterSnapshotLoad(value, doneMessage)

  private def refreshDeferredExportPreviewIfSelected(): Unit =
    exportPreviewRefreshCoordinator.refreshDeferredIfSelected()

  private def updateTreeFilters(next: TreeFilterPreferences): Unit =
    val normalized = normalizeTreeFilters(next)
    if normalized == treeFilters then return
    treeFilters = normalized
    configAutosave.update(_.copy(treeFilters = normalized))
    logger.info(
      s"Queued tree filter preference save; hideEmpty=${normalized.hideNodesWithoutEntries}; " +
        s"hideNoInstalled=${normalized.hideNodesWithoutInstalledEntries}; managedOnly=${normalized.showManagedOnly}; " +
        s"canonicalOnly=${normalized.showCanonicalOnly}; " +
        s"showMenusWithInstalledEntries=${normalized.showMenusWithInstalledEntries}"
    )
    updateTreeFilterUi()
    snapshot.foreach { value =>
      ensureTreeFilterSummary(value)
      renderTreeWhenReady(value)
    }

  private def normalizeTreeFilters(filters: TreeFilterPreferences): TreeFilterPreferences =
    if filters.showCanonicalOnly then
      filters.copy(
        hideNodesWithoutEntries = false,
        hideNodesWithoutInstalledEntries = false,
        showManagedOnly = false
      )
    else filters.copy(showMenusWithInstalledEntries = false)

  private def updateTreeFilterUi(): Unit =
    treeBar.setActiveFilterCount(treeActiveFilterCount)
    if snapshot.isEmpty && !treeFilterSummary.hasWorker then
      treeBar.setStatus(I18n.text("tree.status.noMenuData"), busy = false)
      return
    if treeSummaryCoordinator.loading then
      treeBar.setStatus(I18n.text("tree.status.preparingFilters"), busy = true)
    else
      val searchSuffix = Option.when(treeSearchQuery.nonEmpty)(I18n.text("tree.status.searchSuffix", treeBar.searchText)).getOrElse("")
      treeBar.setStatus(I18n.text("tree.status.count", treeBrowsing.visibleCount, treeBrowsing.totalCount, searchSuffix), busy = false)

  private def treeActiveFilterCount: Int =
    FilterBadgeSupport.selected(
      treeFilters.hideNodesWithoutEntries,
      treeFilters.hideNodesWithoutInstalledEntries,
      treeFilters.showManagedOnly,
      treeFilters.showCanonicalOnly,
      treeFilters.showCanonicalOnly && treeFilters.showMenusWithInstalledEntries,
      activePatchSourceFilter.nonEmpty
    )

  private def ensureTreeFilterSummary(value: MenuBuilderSnapshot): Unit = treeSummaryCoordinator.ensure(value)

  private def renderTreeWhenReady(value: MenuBuilderSnapshot, selectParentOverride: Option[String] = None,
      expandParentOverride: Option[String] = None, renderEntriesOnSelection: Boolean = true): Unit =
    treeBrowsing.renderWhenReady(value, selectParentOverride, expandParentOverride, renderEntriesOnSelection)

  private def treeFiltersNeedEntrySummary: Boolean =
    activePatchSourceFilter.isEmpty && MenuTreeFilter.requiresEntrySummary(treeFilters)

  private def hasActiveTreeFilter: Boolean =
    activePatchSourceFilter.nonEmpty || MenuTreeFilter.isFiltering(treeFilters)

  private def buildTreeEntrySummary(
      value: MenuBuilderSnapshot,
      draft: MenuEditDraft,
      progress: String => Unit
  ): TreeEntrySummaryBuild =
    progress(I18n.text("tree.status.filterProgress.coreEntries"))
    val core = coreAnalysis(value)
    progress(I18n.text("tree.status.filterProgress.pluginEntries"))
    val plugin = pluginAnalysis(
      value,
      core,
      message => progress(I18n.text("tree.status.filterProgress.pluginMessage", message)),
      TargetAnalysisBuilder.treeSummaryDisplaySnapshotRequest(draft)
    )
    TargetAnalysisBuilder.buildTreeEntrySummaryWithTimings(value, draft, core, plugin, progress)

  private def canAnalyzeEntries(value: MenuBuilderSnapshot): Boolean =
    value.coreGameScan.files.nonEmpty || value.pluginsScan.files.nonEmpty

  private def entryScopeParent: Option[String] =
    if activePatchSourceFilter.nonEmpty then None
    else if filterEntriesBySelectedNode then currentEntryParent
    else None

  private def requiredEntryAnalysisMode: TargetAnalysisDisplayMode =
    EntryAnalysisDisplayPolicy.modeForEntryRows(entryScopeParent, entryBar.searchText)

  private def cachedEntryAnalysis(scope: Option[String], requiredMode: TargetAnalysisDisplayMode): Option[TargetAnalysisResult] =
    foregroundAnalysisCoordinator.cached(scope, requiredMode)

  private def allEntryAnalysisCandidateScope(
      scope: Option[String],
      draft: MenuEditDraft
  ): Option[AllEntryAnalysisCandidateScope] =
    AllEntryAnalysisCandidatePlanner.plan(
      AllEntryAnalysisCandidatePlanner.Input(
        scope = scope,
        searchText = entryBar.searchText,
        sourcePackageFilter = activePatchSourceFilter,
        showManagedOnly = showManagedEntriesOnly,
        draft = draft,
        rowSearchIndex = entryRowSearchIndex,
        volatileTargets = entryRowSearchVolatileTargets(draft)
      )
    )

  private def entryRowSearchVolatileTargets(draft: MenuEditDraft): Set[TgiKey] =
    val draftTargets =
      (draft.visibleAssignmentsForScope(None) ++ draft.hiddenAssignmentsForScope(None)).iterator.map(_.targetTgi)
    val resourceEditTargets =
      currentResourceEdits.iterator.collect {
        case edit if edit.target.ownerKind == DisplayResourceOwnerKind.Entry => edit.target.targetTgi
      }
    (draftTargets ++ resourceEditTargets).toSet

  private def refreshAllEntryRowsFromCacheIfVisible(): Unit = backgroundAnalysisCoordinator.refreshVisibleRows()

  private def queueAllEntryRowSnapshotPrewarm(value: MenuBuilderSnapshot, analysis: TargetAnalysisResult): Unit =
    entryRowPrewarmCoordinator.queue(value, analysis)

  private lazy val entryRowPrewarmCoordinator = EntryRowSnapshotPrewarmCoordinator[MenuBuilderSnapshot, EntryTableRowsBuilder.Result](
    targetAnalysisSession, entryRowSnapshotPrewarm,
    new EntryRowSnapshotPrewarmCoordinator.Host[MenuBuilderSnapshot, EntryTableRowsBuilder.Result]:
      def closed: Boolean = closeStarted
      def allEntriesRowsVisible: Boolean = allEntriesRowsCurrentlyVisible
      def snapshotMatches(value: MenuBuilderSnapshot): Boolean = snapshot.exists(sameSnapshot(_, value))
      def ensureContext(value: MenuBuilderSnapshot): Unit = ensureEntryRowSearchContext(value)
      def hasCachedRows: Boolean = entryRowSearchIndex.exists(_.snapshotRows.nonEmpty)
      def fingerprint: String = entryRowSearchContextFingerprint
      def capture(value: MenuBuilderSnapshot, analysis: TargetAnalysisResult): EntryRowSnapshotPrewarmCoordinator.Preparation[EntryTableRowsBuilder.Result] =
        val store = entryRowSearchStore
        val draft = currentDraft(value)
        val previewDraft = currentPreviewDraft(value, draft)
        val resourceEdits = currentResourceEdits
        val outputPreparation = captureManagedOutputRows(value, draft, previewDraft, resourceEdits)
        val outputState = outputPreparation.state
        val displayRows = draftDisplayRows
        val locationReviewIndex =
          managedProjects.current
            .map(load => ManagedEntryLocationReviewIndex(load.project.locationReviews))
            .getOrElse(ManagedEntryLocationReviewIndex.Empty)
        val treeScope = currentTreeScope(value, draft, resourceEdits)
        val menuRelationships = entryMenuRelationshipIndex(value, draft, resourceEdits, treeScope)
        val labels = parentLabelResolver(value, resourceEdits)
        EntryRowSnapshotPrewarmCoordinator.Preparation(
          build = isCancelled =>
            val input =
              EntryTableRowsBuilder.Input(
                value = value,
                scope = None,
                draft = draft,
                targetAnalysis = Some(analysis),
                resourceEdits = resourceEdits,
                managedOutputState = outputState,
                draftDisplayRows = displayRows,
                searchText = "",
                filterEntriesBySelectedNode = false,
                showRelatedFloraEntries = false,
                showOverriddenEntries = false,
                showBlockedEntries = false,
                showNotInstalledEntries = false,
                showManagedOnly = false,
                showNeedsLocationReviewOnly = false,
                sourcePackageFilter = None,
                locationReviewIndex = locationReviewIndex,
                menuRelationships = menuRelationships,
                sourceAvailability = pluginFileAvailability,
                parentLabel = labels,
                isCancelled = isCancelled
              )
            EntryTableRowsBuilder.build(input),
          save = result => saveEntryRowSearchIndex(store, result),
          outputCurrent = () => outputPreparation.isCurrent,
          publishOutput = () => outputPreparation.publish())
      def adopt(index: EntryRowSearchIndex): Unit = entryRowSearchIndex = Some(index),
    logger)

  private def allEntriesRowsCurrentlyVisible: Boolean =
    entryScopeParent.isEmpty && activePatchSourceFilter.isEmpty && !filterEntriesBySelectedNode

  private def currentDraft(value: MenuBuilderSnapshot): MenuEditDraft =
    editDraft.getOrElse {
      val draft = MenuEditDraft(value.assignmentIndex)
      editDraft = Some(draft)
      draft
    }

  private def updateAnalyzeTargetsButton(value: MenuBuilderSnapshot): Unit =
    foregroundAnalysisCoordinator.updateButton(value)

  private def entriesPanel(): JComponent =
    EntriesWorkspacePanel(
      entryTable,
      entryBar,
      entryDetailsPanel,
      () => { updateEntryDetails(); persistSelectedEntryPreference() },
      () => entryEditing.installEntryActions(),
      split => detailDividers.registerEntry(split)
    )

  private final case class CurrentTreeScope(
      overlay: GeneratedMenuButtonUiSupport.TreeOverlay,
      buttonStates: Map[TgiKey, MenuTreeButtonState],
      managedParentIds: Set[String],
      canonicalParentIds: Set[String]
  )

  private def currentTreeScope(
      value: MenuBuilderSnapshot,
      draft: MenuEditDraft,
      resourceEdits: Vector[ManagedDisplayResourceEdit]
  ): CurrentTreeScope =
    val generatedButtons = currentGeneratedButtons
    val buttonDraft = MenuButtonDraftIndex.fromDraft(value.topology, draft, generatedLocatedButtons(generatedButtons))
    val overlay =
      GeneratedMenuButtonUiSupport.treeOverlayFromEffectiveChildren(
        buttonDraft.childrenByParentId,
        value.topology.childrenByParentId,
        generatedButtons,
        generatedButtonRelativePath
      )
    val buttonStates =
      MenuTreeButtonStates.withDraftButtonChanges(
        MenuTreeButtonStates.withDisplayEdits(overlay.buttonStates, resourceEdits, latestManagedHealth),
        buttonDraft
      )
    val managedParentIds =
      ManagedTreeFilterScope.parentIds(
        draft,
        generatedButtons,
        overlay.childrenByParentId,
        buttonStates
      )
    val defaultVisibleManagedParentIds =
      ManagedTreeFilterScope.defaultVisibleParentIds(
        draft,
        generatedButtons,
        overlay.childrenByParentId,
        buttonStates
      )
    CurrentTreeScope(
      overlay = overlay,
      buttonStates = buttonStates,
      managedParentIds = managedParentIds,
      canonicalParentIds = CanonicalMenuScope.parentIds(value, defaultVisibleManagedParentIds)
    )

  private def renderTree(value: MenuBuilderSnapshot, selectParentOverride: Option[String] = None,
      expandParentOverride: Option[String] = None, renderEntriesOnSelection: Boolean = true): Unit =
    treeBrowsing.render(value, selectParentOverride, expandParentOverride, renderEntriesOnSelection)

  private def captureTreeModelBuilder(value: MenuBuilderSnapshot): TreeBrowsingController.Builder =
    val draft = currentDraft(value)
    val resourceEdits = currentResourceEdits
    val treeScope = currentTreeScope(value, draft, resourceEdits)
    treeManagedNodeCount = treeScope.managedParentIds.size
    val input = MenuTreeModelBuilder.Input(
      value = value,
      filters = treeFilters,
      entrySummary = treeEntrySummary,
      query = treeSearchQuery,
      buttonLabels = buttonLabels(value, resourceEdits, currentGeneratedButtons),
      buttonChildrenByParentId = treeScope.overlay.childrenByParentId,
      buttonStates = treeScope.buttonStates,
      pinnedParentIds = treeScope.overlay.pinnedParentIds,
      managedParentIds = treeScope.managedParentIds,
      canonicalParentIds = treeScope.canonicalParentIds,
      contentParentIds = activePatchSourceFilter.map(_.parentIds)
    )
    isCancelled => MenuTreeModelBuilder.build(input.copy(isCancelled = isCancelled))

  private def settleStartupEntryRender(): Unit =
    if startupEntryRenderPending then
      startupEntryRenderPending = false
      pluginPrewarm.maybeStart()

  private def treeSearchQuery: SearchTextQuery =
    SearchTextQuery.fromUserInput(treeBar.searchText)

  private def refreshDiagnosticsOverview(): Unit =
    if SwingUtilities.isEventDispatchThread then snapshot.foreach(refreshDiagnosticsOverview)
    else SwingUtilities.invokeLater(() => refreshDiagnosticsOverview())

  private def refreshDiagnosticsOverview(value: MenuBuilderSnapshot): Unit =
    val runtime =
      DiagnosticsOverviewRuntime(
        treeEntrySummary = treeEntrySummary,
        treeEntrySummaryLoading = treeSummaryCoordinator.loading,
        targetAnalysisCache = targetAnalysisSession.cache,
        entryDisplayResourceStats = entryDisplayResourceCache.stats,
        pluginAnalysis = currentPluginAnalysis(value)
      )
    diagnosticsPanel.setOverviewText(
      DiagnosticsOverviewText.render(value, CacheMaintenance().status(), runtime)
    )

  private def renderPatches(value: MenuBuilderSnapshot): Unit =
    val parentLabel = parentLabelResolver(value, currentResourceEdits)
    val rows = PatchSourceRows.build(value, parentLabel, relativePath => patchSourceAbsoluteFile(value, relativePath))
    diagnosticsPanel.setPatchRows(rows)

  private def patchSourceAbsoluteFile(value: MenuBuilderSnapshot, relativePath: Path): Option[Path] =
    value.pluginsScan.files
      .find(file => PatchSourceContentFilter.sameRelativePath(file.relativePath, relativePath))
      .map(_.path.toAbsolutePath.normalize())

  private def renderEntries(value: MenuBuilderSnapshot, parentId: Option[String]): Unit =
    val restoreSavedEntrySelection =
      pendingWorkspaceSelectionRestore &&
        parentId == config.ui.selections.selectedEntryParentId &&
        config.ui.selections.selectedEntryTarget.nonEmpty
    val selectFirstRow = !restoreSavedEntrySelection
    val previousScope = entryScopeParent
    if currentEntryParent != parentId then
      currentEntryParent = parentId
      val nextScope = entryScopeParent
      targetAnalysisSession.retainScope(nextScope)
      if foregroundEntryAnalysis.request.exists(_.parentId != nextScope) then
        foregroundEntryAnalysis.revoke()
    else if previousScope != entryScopeParent then
      targetAnalysisSession.retainScope(entryScopeParent)
    updateAnalyzeTargetsButton(value)
    if parentId.isEmpty && filterEntriesBySelectedNode then
      targetAnalysisSession.select(None)
      diagnosticsPanel.clearTargetReferences(I18n.text("diagnostics.targetReferences.status.selectMenu"))
      entryBar.statusLabel.setBusy(false)
      statusLabel.setBusy(false)
      refreshEntryTable(selectFirst = selectFirstRow)
      return
    val scope = entryScopeParent
    targetAnalysisSession.cache.best(scope, requiredEntryAnalysisMode) match
      case Some(cached) =>
        targetAnalysisSession.select(Some(cached))
        renderTargetAnalysis(cached, selectFirst = selectFirstRow)
      case None =>
        refreshEntryTable(selectFirst = selectFirstRow)
        ensureEntryAnalysis(value)

  private def handleEntrySearchChanged(): Unit =
    refreshEntryTable(selectFirst = false)
    snapshot.foreach(value => ensureEntryAnalysis(value, renderCached = false))

  private def ensureEntryAnalysis(
      value: MenuBuilderSnapshot,
      requiredModeOverride: Option[TargetAnalysisDisplayMode] = None,
      statusOverride: Option[String] = None,
      renderCached: Boolean = true
  ): Unit =
    foregroundAnalysisCoordinator.ensure(value, requiredModeOverride, statusOverride, renderCached)

  private def queueStartupAllEntryPrewarm(value: MenuBuilderSnapshot, requiredMode: TargetAnalysisDisplayMode,
      candidateScope: Option[AllEntryAnalysisCandidateScope]): Unit =
    backgroundAnalysisCoordinator.queueStartup(value, requiredMode, candidateScope)

  private def queueAllEntryDisplayPrewarmAfterForegroundAnalysis(value: MenuBuilderSnapshot, result: TargetAnalysisResult): Unit =
    backgroundAnalysisCoordinator.afterForeground(value, result)

  private def maybeQueueVisibleAllEntryIconPrewarm(value: MenuBuilderSnapshot, reason: String): Boolean =
    backgroundAnalysisCoordinator.queueVisibleIcons(value, reason)

  private lazy val backgroundAnalysisCoordinator = BackgroundEntryAnalysisCoordinator[MenuBuilderSnapshot](targetAnalysisSession,
    new BackgroundEntryAnalysisCoordinator.Host[MenuBuilderSnapshot]:
      def scope: Option[String] = entryScopeParent
      def filterBySelectedNode: Boolean = filterEntriesBySelectedNode
      def allEntriesVisible: Boolean = activePatchSourceFilter.isEmpty && !filterEntriesBySelectedNode && isMainTabSelected(UiTabIds.Entries)
      def requiredMode: TargetAnalysisDisplayMode = requiredEntryAnalysisMode
      def startupComplete: Boolean = startupBackgroundCompletion.reported
      def rowSearchFactsReady: Boolean = allEntryRowSearchFactsReady
      def hasMetadata(value: MenuBuilderSnapshot): Boolean = currentPluginAnalysis(value).nonEmpty
      def globalIconsRequested: Boolean = globalEntryIconSourcesRequested
      def draft(value: MenuBuilderSnapshot): MenuEditDraft = currentDraft(value)
      def candidates(draft: MenuEditDraft): Option[AllEntryAnalysisCandidateScope] = allEntryAnalysisCandidateScope(None, draft)
      def markStarted(): Unit = startupBackgroundCompletion.markStarted(pluginPrewarmActivityKey)
      def queueNames(value: MenuBuilderSnapshot, candidates: Option[AllEntryAnalysisCandidateScope]): Unit = pluginPrewarm.queueAllEntryNames(value, candidates)
      def queueIcons(value: MenuBuilderSnapshot): Unit = pluginPrewarm.queueAllEntryIcons(value)
      def yieldValidation(reason: String): Unit = pluginManifestValidation.yieldToForegroundWork(reason)
      def maybeStart(): Unit = pluginPrewarm.maybeStart()
      def queueRowSnapshot(value: MenuBuilderSnapshot, analysis: TargetAnalysisResult): Unit = queueAllEntryRowSnapshotPrewarm(value, analysis)
      def refreshRows(): Unit = refreshEntryTable(selectFirst = false)
      def requestGlobalIcons(value: MenuBuilderSnapshot): Unit = requestGlobalEntryIconSources(Some(value))
      def refreshGlobalIcons(): Unit = refreshGlobalEntryIconSourcesFromCache()
      def completeExportLabels(analysis: TargetAnalysisResult): Unit =
        exportPreviewPanel.currentPlanForLabelResolution match
          case Some(plan) => exportPreviewDisplayController.complete(ExportPreviewDisplayResolution.fromDisplays(plan, analysis.entryDisplays))
          case None => exportPreviewDisplayController.cancelActive()
      def queueOutputHealth(): Unit = queueOutputHealthExportPreviewRefreshAfterAliasLookup()
      def refreshOverview(value: MenuBuilderSnapshot): Unit = refreshDiagnosticsOverview(value)
      def scheduleCompletionCheck(): Unit = startupBackgroundCompletion.scheduleCheck()
      def status(value: MenuBuilderSnapshot, completion: BackgroundEntryAnalysisCoordinator.Completion,
          analysis: Option[TargetAnalysisResult]): Option[String] =
        val message = completion match
          case BackgroundEntryAnalysisCoordinator.Completion.Metadata => I18n.text("startup.status.loadedMenuDataPreloaded", value.elapsed.toMillis)
          case BackgroundEntryAnalysisCoordinator.Completion.Names => I18n.text("startup.status.loadedNamesPreloaded", value.elapsed.toMillis, analysis.get.elapsed.toMillis)
          case BackgroundEntryAnalysisCoordinator.Completion.Icons => I18n.text("startup.status.loadedIconsPreloaded", value.elapsed.toMillis, analysis.get.elapsed.toMillis)
        Some(managedProjects.loadedStatusText(message, currentDraft(value))),
    logger)

  private def allEntryDescriptionsReady: Boolean =
    cachedEntryAnalysis(None, TargetAnalysisDisplayMode.TextOnly).nonEmpty

  private def allEntryIconsReady: Boolean =
    cachedEntryAnalysis(None, TargetAnalysisDisplayMode.IconsOnly).nonEmpty

  private def allEntryEditorDisplayReady: Boolean =
    allEntryDescriptionsReady && allEntryIconsReady

  private def requestAllEntryDescriptionHydration(message: String): Boolean =
    // Keep All Entries detail selection lightweight. A targeted single-row hydrator can replace this later.
    false

  private def requestAllEntryEditorDisplayHydration(message: String): Boolean =
    if entryScopeParent.nonEmpty || allEntryEditorDisplayReady then false
    else
      val requiredMode =
        if !allEntryDescriptionsReady && !allEntryIconsReady then TargetAnalysisDisplayMode.WithIcons
        else if !allEntryDescriptionsReady then TargetAnalysisDisplayMode.TextOnly
        else TargetAnalysisDisplayMode.IconsOnly
      entryBar.setStatus(message, busy = true)
      snapshot.foreach(value => ensureEntryAnalysis(value, Some(requiredMode), Some(message)))
      true

  private def shouldUsePersistentEntryRowSnapshot(
      scope: Option[String],
      analysisForRows: Option[TargetAnalysisResult]
  ): Boolean =
    scope.isEmpty &&
      activePatchSourceFilter.isEmpty &&
      !filterEntriesBySelectedNode &&
      !showRelatedFloraEntries &&
      analysisForRows.forall(analysis => !analysis.complete || !analysis.entryDisplaysIncludeNames)

  private def refreshEntryTable(selectFirst: Boolean): Unit = entryBrowsing.refresh(selectFirst)

  private def prepareEntryRows(value: MenuBuilderSnapshot, scope: Option[String]): EntryBrowsingController.Prepared =
    val draft = logSlowUiPhase("entry refresh draft prep") {
      currentDraft(value)
    }
    val previewDraft = logSlowUiPhase("entry refresh preview draft prep") {
      currentPreviewDraft(value, draft)
    }
    val resourceEdits = currentResourceEdits
    val outputPreparation = logSlowUiPhase("entry refresh managed output state prep") {
      captureManagedOutputRows(value, draft, previewDraft, resourceEdits)
    }
    val outputState = outputPreparation.state
    val analysisForRows = logSlowUiPhase("entry refresh analysis lookup") {
      targetAnalysisSession.cache.forEntryRows(scope, requiredEntryAnalysisMode, targetAnalysisSession.current)
    }
    val treeScope = logSlowUiPhase("entry refresh tree scope prep") {
      currentTreeScope(value, draft, resourceEdits)
    }
    val menuRelationships = logSlowUiPhase("entry refresh relationship prep") {
      entryMenuRelationshipIndex(value, draft, resourceEdits, treeScope)
    }
    val locationReviewIndex =
      managedProjects.current
        .map(load => ManagedEntryLocationReviewIndex(load.project.locationReviews))
        .getOrElse(ManagedEntryLocationReviewIndex.Empty)
    val input = EntryTableRowsBuilder.Input(
      value = value,
      scope = scope,
      draft = draft,
      targetAnalysis = analysisForRows,
      resourceEdits = resourceEdits,
      managedOutputState = outputState,
      draftDisplayRows = draftDisplayRows,
      searchText = entryBar.searchText,
      filterEntriesBySelectedNode = activePatchSourceFilter.isEmpty && filterEntriesBySelectedNode,
      showRelatedFloraEntries = showRelatedFloraEntries,
      showOverriddenEntries = showOverriddenEntries,
      showBlockedEntries = showBlockedEntries,
      showNotInstalledEntries = showNotInstalledEntries,
      showManagedOnly = showManagedEntriesOnly,
      showNeedsLocationReviewOnly = showNeedsLocationReviewOnly,
      sourcePackageFilter = activePatchSourceFilter,
      locationReviewIndex = locationReviewIndex,
      menuRelationships = menuRelationships,
      sourceAvailability = pluginFileAvailability,
      parentLabel = parentLabelResolver(value, resourceEdits),
      cachedDisplayNames = keys => entryDisplayResourceCache.knownDisplayNames(keys)
    )
    val cacheKeys = EntryRowsCacheKeys.fromInput(input)
    val cached = entryRowsProjectionCache.cached(cacheKeys.projection)
    EntryBrowsingController.Prepared(cached, () => {
      val cachedBaseRows = entryRowsBaseCache.cached(cacheKeys.base)
      val persistentSnapshotIndex =
        Option.when(cachedBaseRows.isEmpty && shouldUsePersistentEntryRowSnapshot(scope, analysisForRows))(entryRowSearchIndex).flatten
      val resourceCacheForSnapshot = entryDisplayResourceCache
      val rowSearchStoreForBuild = entryRowSearchStore
      val shouldPersistRowSearch =
        scope.isEmpty &&
          activePatchSourceFilter.isEmpty &&
          !showRelatedFloraEntries &&
          analysisForRows.exists(_.canPersistFullEntryRows)
      val rowBuildPlan = EntryRowsBuildPlan(input, cachedBaseRows, persistentSnapshotIndex, shouldPersistRowSearch)
      val rowBuildOperations = new EntryRowsBuildOperations:
        override def materializeSnapshot(index: EntryRowSearchIndex): Option[EntryTableRowsBuilder.BaseRows] =
          EntryRowSearchSnapshots.baseRows(index, displayResourceFiles(value), resourceCacheForSnapshot)
        override def saveSearchIndex(result: EntryTableRowsBuilder.Result): Option[EntryRowSearchIndex] =
          saveEntryRowSearchIndex(rowSearchStoreForBuild, result)
      EntryBrowsingController.Miss(
        build = isCancelled => rowBuildPlan.run(rowBuildOperations, isCancelled),
        adopt = completed =>
          outputPreparation.publish()
          completed.savedSearchIndex.foreach(index => entryRowSearchIndex = Some(index))
          if !completed.usedPersistentSnapshot then
            entryRowsBaseCache.store(cacheKeys.base, completed.rows.baseRows)
            entryRowsProjectionCache.store(cacheKeys.projection, completed.rows))
    }, () => outputPreparation.isCurrent && entryScopeParent == scope)

  private def clearEntryRowsForPendingRefresh(message: String, busy: Boolean): Unit = entryBrowsing.clearPendingRows(message, busy)

  private def saveEntryRowSearchIndex(
      store: EntryRowSearchStore,
      result: EntryTableRowsBuilder.Result
  ): Option[EntryRowSearchIndex] =
    val (facts, snapshotRows) = EntryRowSearchSnapshots.factsFor(result)
    store.saveFull(facts, snapshotRows) match
      case Right(()) =>
        store.loadFull().index
      case Left(message) =>
        logger.warning(s"Could not save entry row search cache: $message")
        None

  private def exportEntryFocusMatches(row: EntryTableRow, focus: ExportEntryFocus): Boolean =
    focus.entry.exists(entryRef(row) == _) || row.targetTgi == focus.targetTgi

  private def selectExportEntryFocusInCurrentRows(targets: Vector[ExportEntryFocus]): Boolean =
    if !ExportRevealVisibilitySupport.allTargetsVisible(targets, displayedEntryRows)(exportEntryFocusMatches) then
      false
    else
      val matchingModelRows =
        displayedEntryRows.zipWithIndex.collect {
          case (row, modelRow) if targets.exists(exportEntryFocusMatches(row, _)) => modelRow
        }
      val viewRows =
        matchingModelRows.flatMap { modelRow =>
          val viewRow = entryTable.convertRowIndexToView(modelRow)
          Option.when(viewRow >= 0)(viewRow)
        }
      if viewRows.isEmpty then false
      else
        entryTable.clearSelection()
        viewRows.foreach(viewRow => entryTable.addRowSelectionInterval(viewRow, viewRow))
        viewRows.headOption.foreach { viewRow =>
          entryTable.scrollRectToVisible(entryTable.getCellRect(viewRow, 0, true))
        }
        entryTable.requestFocusInWindow()
        updateEntryDetails()
        true

  private def exportEntryFocusLabel(focuses: Vector[ExportEntryFocus]): String =
    focuses.distinct match
      case Vector(single) => single.label
      case many           => I18n.text("entryEdit.count.entries", many.size)

  private def applyBroadEntryReveal(targets: Vector[ExportEntryFocus]): Unit =
    val hadPatchSourceFilter = activePatchSourceFilter.nonEmpty
    activePatchSourceFilter = None
    applyEntryFilters(EntryFilterPreferences.EntryReveal, persist = false)
    updateTreeFilterUi()
    val hadEntrySearch = entryBar.searchText.nonEmpty
    if hadEntrySearch then entryBar.setSearchText("")
    snapshot match
      case None =>
        statusLabel.setText(I18n.text("export.status.showEntryAfterLoad", exportEntryFocusLabel(targets)))
      case Some(value) =>
        if hadPatchSourceFilter then renderTreeWhenReady(value, renderEntriesOnSelection = false)
        if !hadEntrySearch then refreshEntryTable(selectFirst = false)
        ensureEntryAnalysis(value, statusOverride = Some(I18n.text("export.status.resolvingEntryInEntries", exportEntryFocusLabel(targets))))
        statusLabel.setText(I18n.text("export.status.showingEntryInEntries", exportEntryFocusLabel(targets)))

  private def selectPreferredEntryRevealParentInTree(targets: Vector[ExportEntryFocus]): Boolean =
    ExportRevealVisibilitySupport.commonSelectablePreferredId(targets)(_.preferredParentIds, treeParentPathFor(_).nonEmpty) match
      case None =>
        false
      case Some(parentId) =>
        treeParentPathFor(parentId) match
          case None =>
            false
          case Some(path) =>
            val alreadySelected = Option(tree.getSelectionPath).contains(path)
            tree.setSelectionPath(path)
            tree.scrollPathToVisible(path)
            if alreadySelected then updateDetails(path)
            true

  private def selectExportButtonFocusInCurrentTree(targets: Vector[ExportButtonFocus]): Boolean =
    ExportRevealVisibilitySupport.resolveAllTargets(targets)(treeButtonPathFor) match
      case None =>
        false
      case Some(paths) =>
        val distinctPaths = paths.distinct
        if distinctPaths.isEmpty then false
        else
          treeBrowsing.withoutSelectionEntryRender {
            tree.setSelectionPaths(distinctPaths.toArray)
            tree.scrollPathToVisible(distinctPaths.head)
          }
          true

  private def treeButtonPathFor(focus: ExportButtonFocus): Option[TreePath] =
    tree.getModel.getRoot match
      case root: DefaultMutableTreeNode =>
        findTreeButtonPath(root, focus, requirePreferredParent = true)
          .orElse(findTreeButtonPath(root, focus, requirePreferredParent = false))
      case _ =>
        None

  private def treeParentPathFor(parentId: String): Option[TreePath] =
    tree.getModel.getRoot match
      case root: DefaultMutableTreeNode =>
        findTreeParentPath(root, parentId)
      case _ =>
        None

  private def findTreeParentPath(root: DefaultMutableTreeNode, parentId: String): Option[TreePath] =
    def loop(node: DefaultMutableTreeNode, path: TreePath): Option[TreePath] =
      node.getUserObject match
        case payload: MenuTreePayload if payload.parentId.contains(parentId) =>
          Some(path)
        case _ =>
          val children = node.children()
          var found = Option.empty[TreePath]
          while children.hasMoreElements && found.isEmpty do
            children.nextElement() match
              case child: DefaultMutableTreeNode =>
                found = loop(child, path.pathByAddingChild(child))
              case _ => ()
          found

    loop(root, TreePath(root))

  private def findTreeButtonPath(
      root: DefaultMutableTreeNode,
      focus: ExportButtonFocus,
      requirePreferredParent: Boolean
  ): Option[TreePath] =
    def matches(button: LocatedSubmenuButton): Boolean =
      button.definition.entryTgi == focus.buttonTgi &&
        (!requirePreferredParent ||
          focus.preferredParentIds.isEmpty ||
          button.parentId.exists(focus.preferredParentIds.contains) ||
          focus.buttonId.exists(id => button.id.contains(id)))

    def loop(node: DefaultMutableTreeNode, path: TreePath): Option[TreePath] =
      node.getUserObject match
        case payload: MenuTreePayload if payload.button.exists(matches) =>
          Some(path)
        case _ =>
          val children = node.children()
          var found = Option.empty[TreePath]
          while children.hasMoreElements && found.isEmpty do
            children.nextElement() match
              case child: DefaultMutableTreeNode =>
                found = loop(child, path.pathByAddingChild(child))
              case _ => ()
          found

    loop(root, TreePath(root))

  private def exportButtonFocusLabel(focuses: Vector[ExportButtonFocus]): String =
    focuses.distinct match
      case Vector(single) => single.label
      case many           => I18n.text("buttonEdit.count.buttons", many.size)

  private def reopenPendingEntryFilterPopup(): Unit =
    entryFilterPopupRefresh.rowsReady()

  private def renderIssues(value: MenuBuilderSnapshot): Unit =
    val labelForButton = (button: LocatedSubmenuButton) => buttonLabel(value, button)
    val duplicateLines =
      DiagnosticsFindingsText.duplicateLines(
        value.topology.duplicateButtonIds.toVector,
        labelForButton
      )
    val orphanLines =
      DiagnosticsFindingsText.orphanLines(value.topology.orphanEntries, labelForButton)
    val diagnosticLines =
      value.diagnostics.take(25).map { diagnostic =>
        I18n.text("diagnostics.findings.diagnosticLine", diagnostic.severity, diagnostic.code, diagnostic.path.getOrElse(value.config.pluginsFolder), diagnostic.message)
      }

    val lines =
      Vector(
        I18n.text("diagnostics.findings.title"),
        "",
        I18n.text("diagnostics.findings.duplicateButtonIds", value.topology.duplicateButtonIds.size),
        I18n.text("diagnostics.findings.orphanedEntries", value.topology.orphanEntries.size),
        I18n.text("diagnostics.findings.overriddenAssignments", value.assignmentIndex.overriddenAssignments.size),
        I18n.text("diagnostics.findings.diagnostics", value.diagnostics.size),
        "",
        I18n.text("diagnostics.findings.duplicates")
      ) ++ duplicateLines ++ Vector("", I18n.text("diagnostics.findings.orphans")) ++ orphanLines ++ Vector("", I18n.text("diagnostics.findings.diagnosticsSection")) ++ diagnosticLines
    diagnosticsPanel.setFindingsText(lines.mkString(System.lineSeparator()))

  private def buildTargetAnalysis(
      current: MenuBuilderSnapshot,
      parentId: Option[String],
      draft: MenuEditDraft,
      publishPartial: TargetAnalysisResult => Unit,
      cancelIfRequested: () => Unit,
      entryDisplayOptions: EntryDisplayResolveOptions = EntryDisplayResolveOptions.Full,
      candidateScope: Option[AllEntryAnalysisCandidateScope] = None
  ): TargetAnalysisResult =
    val core = coreAnalysis(current)
    val candidateTargets = candidateScope.map(_.targets)
    val result = TargetAnalysisBuilder.buildTargetAnalysis(
      current,
      parentId,
      draft,
      core,
      (progress, displaySnapshotRequest) =>
        candidateTargets match
          case Some(targets) =>
            targetedPluginAnalysis(current, core, progress, targets, cancelIfRequested)
          case None =>
            pluginAnalysis(current, core, progress, displaySnapshotRequest, cancelIfRequested),
      publishPartial,
      cancelIfRequested,
      entryDisplayResourceCache,
      entryDisplayOptions = entryDisplayOptions,
      candidateTargets = candidateTargets
    )
    logger.info(
      s"Entry analysis complete; parentId=${parentId.getOrElse("all")}; " +
        candidateScope.map(scope => s"candidateTargets=${scope.targets.size}; candidateReason=${scope.reason}; ").getOrElse("") +
        s"installed=${result.resolution.installedCount}; notInstalled=${result.resolution.notInstalledCount}; " +
        s"blockedEntries=${result.vanillaEntries.blockedEntries.size}; " +
        s"suppressedVanilla=${result.suppressedVanillaEntries.size}; diagnostics=${result.diagnostics.size}"
    )
    logSlowEntryAnalysis(parentId, result)
    result

  private def logSlowEntryAnalysis(parentId: Option[String], result: TargetAnalysisResult): Unit =
    if result.elapsed.toMillis >= 5000 then
      logger.warning(
        s"Slow entry analysis; parentId=${parentId.getOrElse("all")}; elapsed=${PerformanceTiming.format(result.elapsed)}; " +
          s"coverage=${result.scopeCoverage.targetCount.map(count => s"candidateTargets=$count").getOrElse("full")}; " +
          s"mode(names=${result.entryDisplaysIncludeNames}, icons=${result.entryDisplaysIncludeIcons}, descriptions=${result.entryDisplaysIncludeDescriptions}); " +
          s"topPhases=${PerformanceTiming.formatTopSpans(result.phaseTimings)}"
      )

  private def buildAllEntryPrewarmAnalysis(
      current: MenuBuilderSnapshot,
      progress: String => Unit,
      cancelIfRequested: () => Unit,
      entryDisplayOptions: EntryDisplayResolveOptions,
      candidateScope: Option[AllEntryAnalysisCandidateScope] = None
  ): TargetAnalysisResult =
    val generation = targetAnalysisSession.generation
    val result = buildTargetAnalysis(
      current,
      parentId = None,
      draft = currentDraft(current),
      publishPartial = partial => progress(partial.message),
      cancelIfRequested = cancelIfRequested,
      entryDisplayOptions = entryDisplayOptions,
      candidateScope = candidateScope
    )
    if generation != targetAnalysisSession.generation then
      throw CancellationException("All-entry prewarm discarded because entry analysis was invalidated")
    result

  private def analyzeTargets(
      requiredModeOverride: Option[TargetAnalysisDisplayMode] = None,
      statusOverride: Option[String] = None,
      candidateScopeOverride: Option[Option[AllEntryAnalysisCandidateScope]] = None
  ): Unit =
    foregroundAnalysisCoordinator.analyze(requiredModeOverride, statusOverride, candidateScopeOverride)

  private def renderTargetAnalysis(
      result: TargetAnalysisResult,
      selectFirst: Boolean = false,
      foregroundPublication: Option[ForegroundEntryAnalysisController.Publication] = None
  ): Unit =
    foregroundAnalysisCoordinator.render(result, selectFirst, foregroundPublication)

  private lazy val foregroundAnalysisCoordinator = ForegroundEntryAnalysisCoordinator[MenuBuilderSnapshot](
    targetAnalysisSession, foregroundEntryAnalysis, entryAnalysisBusy,
    new ForegroundEntryAnalysisCoordinator.Host[MenuBuilderSnapshot]:
      def closed: Boolean = closeStarted
      def snapshot: Option[MenuBuilderSnapshot] = MainWindow.this.snapshot
      def scope: Option[String] = entryScopeParent
      def requiredMode: TargetAnalysisDisplayMode = requiredEntryAnalysisMode
      def hasScope: Boolean = activePatchSourceFilter.nonEmpty || !filterEntriesBySelectedNode || currentEntryParent.nonEmpty
      def canAnalyze(value: MenuBuilderSnapshot): Boolean = canAnalyzeEntries(value)
      def draft(value: MenuBuilderSnapshot): MenuEditDraft = currentDraft(value)
      def candidateScope(scope: Option[String], draft: MenuEditDraft): Option[AllEntryAnalysisCandidateScope] = allEntryAnalysisCandidateScope(scope, draft)
      def startupRenderPending: Boolean = startupEntryRenderPending
      def activeBackgroundPrewarm: Boolean = !pluginPrewarm.isIdle && !startupBackgroundCompletion.reported
      def queueStartup(value: MenuBuilderSnapshot, mode: TargetAnalysisDisplayMode, candidates: Option[AllEntryAnalysisCandidateScope]): Unit =
        queueStartupAllEntryPrewarm(value, mode, candidates)
      def queueVisibleIcons(value: MenuBuilderSnapshot, reason: String): Unit = maybeQueueVisibleAllEntryIconPrewarm(value, reason)
      def cancelPluginPrewarm(): Unit = pluginPrewarm.cancel()
      def begin(scopeLabel: String, status: Option[String]): MainWindowBusyOperation =
        diagnosticsPanel.analyzeTargetsButton.setEnabled(false)
        diagnosticsPanel.setTargetStatus(I18n.text("entries.status.analyzingScope", scopeLabel))
        entryBar.setStatus(status.getOrElse(I18n.text("entries.status.resolving")), busy = true)
        val operation = entryAnalysisBusy.begin(status.getOrElse(I18n.text("entries.status.resolvingScopeFromData", scopeLabel)))
        diagnosticsPanel.clearTargetReferences(I18n.text("entries.status.analyzingScope", scopeLabel))
        operation
      def build(value: MenuBuilderSnapshot, scope: Option[String], draft: MenuEditDraft, publish: TargetAnalysisResult => Unit,
          cancel: () => Unit, options: EntryDisplayResolveOptions, candidates: Option[AllEntryAnalysisCandidateScope]): TargetAnalysisResult =
        buildTargetAnalysis(value, scope, draft, publish, cancel, options, candidates)
      def mayApply(value: MenuBuilderSnapshot, scope: Option[String]): Boolean = EntryAnalysisApplyPolicy.canApply(
        capturedSnapshot = value, activeSnapshot = MainWindow.this.snapshot,
        capturedParentId = scope, activeParentId = entryScopeParent, sameSnapshot = MainWindow.this.sameSnapshot)
      def partialStatus(result: TargetAnalysisResult): Unit =
        diagnosticsPanel.setTargetStatus(I18n.text("entries.status.partialElapsed", result.message, result.elapsed.toMillis))
      def failure(message: String): Unit = diagnosticsPanel.setTargetStatus(message)
      def buttonEnabled(enabled: Boolean): Unit = diagnosticsPanel.analyzeTargetsButton.setEnabled(enabled)
      def maybeStartPluginPrewarm(): Unit = pluginPrewarm.maybeStart(),
    new ForegroundEntryAnalysisCoordinator.View[MenuBuilderSnapshot]:
      def measured(label: String, action: () => Unit): Unit = logSlowUiPhase(label)(action())
      def refreshGlobalIconSources(): Unit = refreshGlobalEntryIconSourcesFromCache()
      def requestGlobalIconSources(): Unit = requestGlobalEntryIconSources()
      def queueAfterForeground(value: MenuBuilderSnapshot, result: TargetAnalysisResult): Unit = queueAllEntryDisplayPrewarmAfterForegroundAnalysis(value, result)
      def refreshRows(selectFirst: Boolean): Unit = refreshEntryTable(selectFirst = selectFirst)
      def targetRows(result: TargetAnalysisResult): () => Unit =
        val parentLabel = snapshot.map(parentLabelResolver(_, currentResourceEdits)).getOrElse(identity[String])
        () => diagnosticsPanel.setTargetRows(TargetReferenceRows.build(result, parentLabel))
      def targetStatus(message: String): Unit = diagnosticsPanel.setTargetStatus(message)
      def targetDetails(details: TargetReferenceStatusDetails): Unit = diagnosticsPanel.setTargetStatus(details)
      def refreshOverview(): Unit = refreshDiagnosticsOverview()
      def entryBusy(busy: Boolean): Unit = entryBar.statusLabel.setBusy(busy)
      def mainStatus(message: String, busy: Boolean): Unit =
        statusLabel.setBusy(busy)
        statusLabel.setText(message),
    logger)

  private def updateDetails(path: TreePath): Unit =
    updateDetails(path, renderEntriesForPayload = treeBrowsing.selectionRendersEntries)

  private def updateDetails(path: TreePath, renderEntriesForPayload: Boolean): Unit =
    if entryEditing.hasDragInProgress then return
    val userInitiatedSelection = treeSelectionUserIntent.consumeSelectionEvent()
    val node = path.getLastPathComponent.asInstanceOf[DefaultMutableTreeNode]
    node.getUserObject match
      case payload: MenuTreePayload =>
        persistSelectedTreePreference(payload.parentId)
        detailsArea.setPlainText(detailsFor(payload))
        val shouldRenderEntries =
          TreeSelectionEntryRenderPolicy.shouldRenderEntries(
            renderEntriesForPayload,
            payload.parentId,
            currentEntryParent,
            dragInProgress = entryEditing.hasDragInProgress
        )
        if shouldRenderEntries then
          switchEntryScopeForTreeSelection(userInitiatedSelection)
          snapshot.foreach(value => renderEntries(value, payload.parentId))
        if TreeSelectionFocusPolicy.shouldTransferFocus(userInitiatedSelection) then
          focusActiveMainTableAfterTreeInteraction()
      case other =>
        detailsArea.setPlainText(String.valueOf(other))

  private def focusActiveMainTableAfterTreeInteraction(): Unit =
    SwingUtilities.invokeLater { () =>
      SwingUtilities.invokeLater { () =>
        mainTabs.flatMap { tabs =>
          val index = tabs.getSelectedIndex
          Option.when(index >= 0)(index).flatMap(UiTabIds.tabId(tabs, _))
        }.foreach {
          case UiTabIds.Entries =>
            entryTable.requestFocusInWindow()
          case UiTabIds.Export =>
            exportPreviewPanel.requestTableFocus()
          case _ =>
            ()
        }
      }
    }

  private def updateSelectedTreeDetails(): Unit =
    Option(tree.getSelectionPath).foreach(path => updateDetails(path, renderEntriesForPayload = false))

  private def detailsFor(payload: MenuTreePayload): String =
    snapshot match
      case None => payload.label
      case Some(value) =>
        payload.button match
          case Some(button) =>
            val text = buttonText(value, button)
            val icon = buttonIcon(value, button)
            val label = buttonLabel(value, button)
            val managedEdit = buttonManagedEdit(value, button)
            MenuButtonDetailsText.render(
              MenuButtonDetailsModel(
                label = label,
                originalLabel = buttonBaseLabel(value, button),
                description = buttonDescription(value, button, text),
                button = button,
                icon = icon,
                managedEdit = managedEdit,
                outputState = payload.buttonState,
                parentLabel = button.parentId.map(buttonLabelForParent(value, _)),
                overrideLines = menuButtonOverrideLines(value, button)
              )
            )
          case None =>
            DetailTextGuidance.menuNode(payload.label, payload.parentId)

  private def menuTreeToolTip(event: MouseEvent): Option[IconTooltips.Content] =
    Option(tree.getPathForLocation(event.getX, event.getY)).flatMap { path =>
      path.getLastPathComponent match
        case node: DefaultMutableTreeNode =>
          node.getUserObject match
            case payload: MenuTreePayload => Some(menuTreeToolTip(payload))
            case other                    => Some(IconTooltips.Content(HtmlTooltips.simple(String.valueOf(other)), None))
        case _ => None
    }

  private def menuTreeToolTip(payload: MenuTreePayload): IconTooltips.Content =
    val stateNote =
      payload.buttonState match
        case Some(MenuTreeButtonState.DisplayEdited) =>
          Some(I18n.text("tree.tooltip.note.displayEdited"))
        case Some(MenuTreeButtonState.ManagedPending) =>
          Some(I18n.text("tree.tooltip.note.managedPending"))
        case Some(MenuTreeButtonState.ManagedSaved) =>
          Some(I18n.text("tree.tooltip.note.managedSaved"))
        case Some(MenuTreeButtonState.ManagedStaleOutput) =>
          Some(I18n.text("tree.tooltip.note.managedStaleOutput"))
        case None =>
          None
    val searchNote =
      payload.searchMatch match
        case TreeSearchMatch.Direct     => Some(I18n.text("tree.tooltip.note.searchDirect"))
        case TreeSearchMatch.Descendant => Some(I18n.text("tree.tooltip.note.searchDescendant"))
        case TreeSearchMatch.None       => None
    val html =
      snapshot match
        case Some(value) =>
          payload.button match
            case Some(button) =>
              val text = buttonText(value, button)
              val description = Option(buttonDescription(value, button, text)).filter(_.trim.nonEmpty)
              HtmlTooltips.rich(
                title = payload.label,
                description = description,
                facts = DetailFacts.menuButtonTooltipFacts(
                  button,
                  button.parentId.map(buttonLabelForParent(value, _)).getOrElse(I18n.text("common.notAssigned"))
                ),
                notes = Vector(
                  stateNote,
                  searchNote,
                  Option.when(description.isEmpty)(I18n.text("tree.tooltip.note.descriptionUnavailable"))
                ).flatten
              )
            case None =>
              HtmlTooltips.rich(
                title = payload.label,
                facts = payload.parentId.map(id => Vector(I18n.text("details.fact.menuId.label") -> id)).getOrElse(Vector.empty),
                notes = Vector(stateNote, searchNote).flatten
              )
        case None =>
          HtmlTooltips.rich(
            title = payload.label,
            facts = payload.parentId.map(id => Vector(I18n.text("details.fact.menuId.label") -> id)).getOrElse(Vector.empty),
            notes = Vector(I18n.text("tree.tooltip.note.menuDataLoading"))
          )
    IconTooltips.Content(html, treeIcons.payloadTooltipIcon(payload, snapshot.nonEmpty))

  private def buttonLabel(value: MenuBuilderSnapshot, button: LocatedSubmenuButton): String =
    buttonLabel(value, button, currentResourceEdits)

  private def buttonLabel(
      value: MenuBuilderSnapshot,
      button: LocatedSubmenuButton,
      resourceEdits: Vector[ManagedDisplayResourceEdit]
  ): String =
    buttonLabel(value, button, resourceEdits, currentGeneratedButtons)

  private def buttonLabel(
      value: MenuBuilderSnapshot,
      button: LocatedSubmenuButton,
      resourceEdits: Vector[ManagedDisplayResourceEdit],
      generatedButtons: Vector[ManagedGeneratedMenuButton]
  ): String =
    val base = buttonBaseLabel(value, button, generatedButtons)
    buttonManagedEdit(value, button, resourceEdits, generatedButtons)
      .flatMap(DisplayResourceEditorSupport.textEdit(_, DisplayTextField.Name))
      .getOrElse(base)

  private def buttonBaseLabel(value: MenuBuilderSnapshot, button: LocatedSubmenuButton): String =
    buttonBaseLabel(value, button, currentGeneratedButtons)

  private def buttonBaseLabel(
      value: MenuBuilderSnapshot,
      button: LocatedSubmenuButton,
      generatedButtons: Vector[ManagedGeneratedMenuButton]
  ): String =
    generatedButtons
      .find(_.button.entryTgi == button.definition.entryTgi)
      .map(_.button.spec.name)
      .getOrElse {
        val text = buttonText(value, button)
        text.name.getOrElse(button.definition.displayId)
      }

  private def buttonDescription(
      value: MenuBuilderSnapshot,
      button: LocatedSubmenuButton,
      text: ResolvedButtonText = ResolvedButtonText(None, None)
  ): String =
    val baseText =
      generatedButtonFor(button)
        .map(generated => ResolvedButtonText(Some(generated.button.spec.name), Some(generated.button.spec.description)))
        .getOrElse {
          if text.name.nonEmpty || text.description.nonEmpty then text
          else buttonText(value, button)
        }
    buttonManagedEdit(value, button)
      .flatMap(DisplayResourceEditorSupport.textEdit(_, DisplayTextField.Description))
      .getOrElse(baseText.description.getOrElse(""))

  private def buttonManagedEdit(value: MenuBuilderSnapshot, button: LocatedSubmenuButton): Option[ManagedDisplayResourceEdit] =
    buttonManagedEdit(value, button, currentResourceEdits)

  private def buttonManagedEdit(
      value: MenuBuilderSnapshot,
      button: LocatedSubmenuButton,
      resourceEdits: Vector[ManagedDisplayResourceEdit]
  ): Option[ManagedDisplayResourceEdit] =
    buttonManagedEdit(value, button, resourceEdits, currentGeneratedButtons)

  private def buttonManagedEdit(
      value: MenuBuilderSnapshot,
      button: LocatedSubmenuButton,
      resourceEdits: Vector[ManagedDisplayResourceEdit],
      generatedButtons: Vector[ManagedGeneratedMenuButton]
  ): Option[ManagedDisplayResourceEdit] =
    ButtonResourceEditSupport.currentEditFor(button, buttonBaseLabel(value, button, generatedButtons), resourceEdits)

  private def generatedButtonFor(button: LocatedSubmenuButton): Option[ManagedGeneratedMenuButton] =
    currentGeneratedButtons.find(_.button.entryTgi == button.definition.entryTgi)

  private def buttonLabels(
      value: MenuBuilderSnapshot,
      resourceEdits: Vector[ManagedDisplayResourceEdit]
  ): Map[TgiKey, String] =
    buttonLabels(value, resourceEdits, currentGeneratedButtons)

  private def buttonLabels(
      value: MenuBuilderSnapshot,
      resourceEdits: Vector[ManagedDisplayResourceEdit],
      generatedButtons: Vector[ManagedGeneratedMenuButton]
  ): Map[TgiKey, String] =
    MenuButtonLabelSupport.labelsForTree(
      value.topology.buttons,
      value.topology.orphanEntries.map(_.button),
      generatedButtons,
      generatedButtonRelativePath
    )(button => buttonLabel(value, button, resourceEdits, generatedButtons))

  private def generatedButtonRelativePath: Path =
    GeneratedMenuButtonUiSupport.outputRelativePath(config.pluginsFolder, config.outputFolder)

  private def parentLabelResolver(
      value: MenuBuilderSnapshot,
      resourceEdits: Vector[ManagedDisplayResourceEdit]
  ): String => String =
    parentLabelResolver(value, resourceEdits, currentGeneratedButtons, generatedButtonRelativePath)

  private def parentLabelResolver(
      value: MenuBuilderSnapshot,
      resourceEdits: Vector[ManagedDisplayResourceEdit],
      generatedButtons: Vector[ManagedGeneratedMenuButton],
      generatedRelativePath: Path
  ): String => String =
    val labels = buttonLabels(value, resourceEdits, generatedButtons)
    val generatedLocated = GeneratedMenuButtonUiSupport.locatedButtons(generatedButtons, generatedRelativePath)
    val labelsByParent =
      (value.topology.buttons ++ value.topology.orphanEntries.map(_.button) ++ generatedLocated)
        .distinct
        .flatMap(button =>
          button.id.map(id => id -> s"${labels.getOrElse(button.definition.entryTgi, button.definition.displayId)} ($id)")
        )
        .toMap
    parentId => TopLevelMenuIds.LabelByHex.getOrElse(parentId, labelsByParent.getOrElse(parentId, parentId))

  private def menuPathLabelIndex(
      value: MenuBuilderSnapshot,
      resourceEdits: Vector[ManagedDisplayResourceEdit],
      childrenByParentId: Map[String, Vector[LocatedSubmenuButton]]
  ): MenuPathLabelIndex =
    val generatedButtons = currentGeneratedButtons
    val generatedRelativePath = generatedButtonRelativePath
    val generatedLocated = GeneratedMenuButtonUiSupport.locatedButtons(generatedButtons, generatedRelativePath)
    val labels = buttonLabels(value, resourceEdits, generatedButtons)
    val buttons =
      (value.topology.buttons ++
        value.topology.orphanEntries.map(_.button) ++
        generatedLocated ++
        childrenByParentId.valuesIterator.flatten).distinct
    MenuPathLabelIndex.build(
      buttons = buttons,
      childrenByParentId = childrenByParentId,
      buttonLabel = button => labels.getOrElse(button.definition.entryTgi, button.definition.displayId),
      fallbackLabel = parentLabelResolver(value, resourceEdits, generatedButtons, generatedRelativePath)
    )

  private def entryMenuRelationshipIndex(
      value: MenuBuilderSnapshot,
      draft: MenuEditDraft,
      resourceEdits: Vector[ManagedDisplayResourceEdit],
      treeScope: CurrentTreeScope
  ): EntryMenuRelationshipIndex =
    EntryMenuRelationshipIndex.build(
      draft = draft,
      implicitEntries = availableImplicitExportEntries(value),
      generatedAliases = currentGeneratedAliases,
      menuPaths = menuPathLabelIndex(value, resourceEdits, treeScope.overlay.childrenByParentId)
    )

  private def availableImplicitExportEntries(value: MenuBuilderSnapshot): Option[VanillaMenuEntryIndex] =
    currentImplicitExportEntries(value)
      .orElse(targetAnalysisSession.cache.visible(None).filter(_.complete).map(_.vanillaEntries))

  private def buttonLabelForParent(value: MenuBuilderSnapshot, parentId: String): String =
    parentLabelResolver(value, currentResourceEdits)(parentId)

  private def sourcePathForParent(value: MenuBuilderSnapshot, parentId: String): Option[Path] =
    val generatedLocated = GeneratedMenuButtonUiSupport.locatedButtons(currentGeneratedButtons, generatedButtonRelativePath)
    (value.topology.buttons ++ value.topology.orphanEntries.map(_.button) ++ generatedLocated)
      .find(_.id.exists(_.equalsIgnoreCase(parentId)))
      .map(_.relativePath)

  private def entryRef(
      itemKind: PatchedItemKind,
      targetTgi: ch.jevans.sc4menu.model.TgiKey,
      buttonClass: Option[Int] = None
  ): MenuEntryRef =
    MenuEntryUiKeys.entryRef(itemKind, targetTgi, buttonClass)

  private def entryRef(row: EntryTableRow): MenuEntryRef =
    MenuEntryUiKeys.entryRef(row)

  private def entryRowKeys(rows: Vector[EntryTableRow]): Vector[(String, MenuEntryRef)] =
    MenuEntryUiKeys.rowKeys(rows)

  private def activeEntryDragSelectionState(): Option[TableSelectionState[(String, MenuEntryRef)]] =
    EntryTableDragSelectionSupport.activeDragRows(entryTable)
      .flatMap(viewRows => TableSelectionPreserver.captureViewRows(entryTable, entryRowKeys(displayedEntryRows), viewRows))

  private def draftAssignmentToMenuAssignment(assignment: ch.jevans.sc4menu.menu.DraftMenuAssignment): MenuEntryAssignment =
    MenuEntryUiKeys.draftAssignmentToMenuAssignment(assignment)

  private def entryPasteVerb(mode: EntryTransferMode): String =
    mode match
      case EntryTransferMode.Copy => I18n.text("entryEdit.draftVerb.copied")
      case EntryTransferMode.Move => I18n.text("entryEdit.draftVerb.moved")

  private def removeEntryRows(rows: Vector[EntryTableRow]): Unit =
    if rows.isEmpty then return
    applyDraftChange(I18n.text("entryEdit.draft.removeEntries", rows.size), rows) { draft =>
      rows.foldLeft(draft) { (next, row) =>
        next.remove(row.parentId, entryRef(row))
      }
    }

  private def canSortCurrentMenuAlphabetically: Boolean =
    filterEntriesBySelectedNode &&
      currentEntryParent.exists(EntryEditTargetRules.acceptsEntries) &&
      sortableCurrentMenuRows.size >= 2

  private def sortableCurrentMenuRows: Vector[EntryTableRow] =
    currentEntryParent.toVector.flatMap { parentId =>
      menuScopeEntryRows.filter(row => row.parentId == parentId && row.menuEditable)
    }

  private def sortCurrentMenuAlphabetically(): Unit =
    if !filterEntriesBySelectedNode then
      statusLabel.setText(I18n.text("entryEdit.status.enableSelectedNodeFilterBeforeSorting"))
      return
    val parentId =
      currentEntryParent match
        case Some(value) => value
        case None =>
          statusLabel.setText(I18n.text("entryEdit.status.selectMenuBeforeSorting"))
          return
    EntryEditTargetRules.canAcceptEntries(parentId) match
      case Left(message) =>
        statusLabel.setText(message)
        return
      case Right(()) =>
        ()
    val rows = sortableCurrentMenuRows
    if rows.size < 2 then
      statusLabel.setText(I18n.text("entryEdit.status.notEnoughEntriesToSort"))
      return
    val sortedRows = distinctEntryRows(EntryAlphabeticalSort.sortedRows(rows, I18n.language.locale))
    val currentRows = distinctEntryRows(rows)
    if sortedRows.map(entryRef) == currentRows.map(entryRef) then
      statusLabel.setText(I18n.text("draft.status.noChange"))
      return
    val menuLabel = rows.headOption.map(_.menuLabel).getOrElse(parentId)
    val answer = JOptionPane.showConfirmDialog(
      frame,
      I18n.text("entryEdit.sortAlphabetically.confirm", sortedRows.size, menuLabel),
      I18n.text("entryEdit.sortAlphabetically.confirm.title"),
      JOptionPane.OK_CANCEL_OPTION,
      JOptionPane.WARNING_MESSAGE
    )
    if answer != JOptionPane.OK_OPTION then return
    val persistentRows = distinctEntryRows(rows.sortBy(_.menuSortKey))
    val orderPlan = menuOrderPlan(sortedRows, persistentRows)
    if orderPlan.changedEntries.isEmpty then
      statusLabel.setText(I18n.text("draft.status.noChange"))
      return
    applyDraftChange(
      I18n.text("entryEdit.draft.sortAlphabetically", sortedRows.size),
      rows,
      invalidateAnalysis = false
    ) { draft =>
      draft.reorder(parentId, orderPlan.entries, orderPlan.changedEntries, orderPlan.orderValues)
    }

  private def markEntryLocationsReviewed(rows: Vector[EntryTableRow]): Unit =
    val reviewTargets =
      locationReviewTargets(rows, EntryLocationReviewState.NeedsReview)
    markEntryLocationTargetsReviewed(reviewTargets)

  private def markEntryLocationTargetsReviewed(reviewTargets: Vector[(String, MenuEntryRef)]): Unit =
    saveEntryLocationReviewState(
      reviewTargets.distinct,
      busyMessage = I18n.text("locationReview.status.marking"),
      emptyMessage = I18n.text("locationReview.status.noneNeedReview"),
      successMessage = count => I18n.text("locationReview.status.marked", count),
      intent = ch.jevans.sc4menu.managed.ManagedLocationReviewIntent.Mark
    )

  private def clearEntryLocationReviews(rows: Vector[EntryTableRow]): Unit =
    val reviewTargets =
      locationReviewTargets(rows, EntryLocationReviewState.Reviewed)
    saveEntryLocationReviewState(
      reviewTargets,
      busyMessage = I18n.text("locationReview.status.clearing"),
      emptyMessage = I18n.text("locationReview.status.noneReviewed"),
      successMessage = count => I18n.text("locationReview.status.cleared", count),
      intent = ch.jevans.sc4menu.managed.ManagedLocationReviewIntent.Clear
    )

  private def locationReviewTargets(
      rows: Vector[EntryTableRow],
      state: EntryLocationReviewState
  ): Vector[(String, MenuEntryRef)] =
    rows
      .filter(_.locationReviewState == state)
      .flatMap(EntryLocationReviewTargets.targets)
      .distinct

  private def saveEntryLocationReviewState(
      parentEntries: Vector[(String, MenuEntryRef)],
      busyMessage: String,
      emptyMessage: String,
      successMessage: Int => String,
      intent: ch.jevans.sc4menu.managed.ManagedLocationReviewIntent
  ): Unit =
    if parentEntries.isEmpty then
      statusLabel.setText(emptyMessage)
      return
    if snapshot.isEmpty then
      statusLabel.setText(I18n.text("status.noMenuSnapshot"))
      return
    entryLocationReviewCommands.save(EntryLocationReviewCommands.Input(
      snapshot.get, intent, parentEntries, busyMessage, successMessage, captureManagedProjectHostCurrent()))

  private lazy val entryLocationReviewCommands = EntryLocationReviewCommands[MenuBuilderSnapshot](managedProjects,
    () => managedAutosave.cancelPendingAndAwait(), entryDraftState,
    new EntryLocationReviewCommands.View[MenuBuilderSnapshot]:
      def isOpen: Boolean = !closeStarted
      def currentSnapshot: Option[MenuBuilderSnapshot] = snapshot
      def begin(message: String): Option[String] => Unit =
        val operation = mainBusy.begin(message)
        done => done match
          case Some(message) => operation.finish(message)
          case None => operation.finish()
      def applyLoad(value: MenuBuilderSnapshot, load: ManagedProjectLoad,
          originalCurrent: () => Boolean): Option[() => Boolean] = applyEntryLocationReviewLoad(value, load, originalCurrent)
      def recordHistory(previous: Option[ManagedMenuProject]): Unit = managedProjectUndoHistory = managedProjectUndoHistory.record(previous)
      def refreshRows(): Unit = refreshEntryTable(selectFirst = false)
      def showFailure(message: String, title: String): Unit =
        JOptionPane.showMessageDialog(frame, message, title, JOptionPane.WARNING_MESSAGE),
    logger)

  private def applyEntryLocationReviewLoad(value: MenuBuilderSnapshot, load: ManagedProjectLoad,
      originalCurrent: () => Boolean): Option[() => Boolean] =
    if !originalCurrent() || !managedProjects.isCurrentLoad(load) then None
    else
      managedProjects.set(load)
      val hostCurrent = captureManagedProjectHostCurrent()
      val workspaceCurrent = managedProjects.captureWorkspaceCurrentness()
      val current = () => hostCurrent() && workspaceCurrent() && managedProjects.isCurrentLoad(load)
      if current() then cancelEntryRowSnapshotPrewarm()
      if current() then entryRowsProjectionCache.invalidate()
      if current() then
        val nextFingerprint = EntryRowSearchContextFingerprint.forProject(load.project)
        if nextFingerprint != entryRowSearchContextFingerprint then
          val stableFacts = entryRowSearchIndex.map(_.stableFactsOnly)
          entryRowSearchContextFingerprint = nextFingerprint
          entryRowSearchStore = EntryRowSearchStore(displayResourceFiles(value), contextFingerprint = nextFingerprint)
          entryRowSearchIndex = stableFacts
          logger.info("Entry row search context changed while applying location review state; preserved stable facts and dropped exact row snapshots")
      Some(current)

  private def onManagedChangesRemoved(value: MenuBuilderSnapshot, result: ManagedChangeRemovalResult): Unit =
    onManagedChangesRemoved(value, result, None)

  private def onManagedChangesRemoved(
      value: MenuBuilderSnapshot,
      result: ManagedChangeRemovalResult,
      doneMessageOverride: Option[String]
  ): Unit =
    managedProjectUndoHistory = managedProjectUndoHistory.record(result.previousProject)
    val nextDraft = rebuildSavedDraft(value)
    editDraft = Some(nextDraft)
    draftReplacesManagedSession = false
    entryDraftState.clearHistory()
    retainDraftDisplayRows(nextDraft)
    val affected = result.affectedChanges
    val doneMessage =
      doneMessageOverride.getOrElse {
        if affected == 1 then I18n.text("managedChange.status.removed")
        else I18n.text("managedChange.status.updated", affected)
      }
    val refreshRequest =
      MainWindowRefreshRequest.managedChangesRemoved(
        doneMessage,
        result,
        treeFiltersActive = hasActiveTreeFilter
      )
    if refreshRequest.updateAnalyzeTargets then
      refreshRequest.analysisInvalidation match
        case Some(invalidation) =>
          if refreshRequest.refreshTree then treeSummaryCoordinator.clear()
          invalidateEntryAnalysis(invalidation, I18n.text("managedChange.status.analysisRefreshNeeded"))
        case None =>
          treeSummaryCoordinator.clear()
          invalidateEntryAnalysis(I18n.text("managedChange.status.analysisRefreshNeeded"))
    runMainWindowRefresh(value, refreshRequest)

  private lazy val entryPaste = EntryPasteController[EntryPasteContext, EntryPastePlan.Result](
    () => captureEntryPasteContext(), _.matches(_),
    () => if !closeStarted then statusLabel.setText(I18n.text("entryEdit.status.pasteStale")),
    error =>
      logger.log(Level.WARNING, "Entry paste preparation failed", error)
      if !closeStarted then statusLabel.setText(I18n.text("entryEdit.status.pasteFailed")),
    ownedSuccessor = (before, after, result) => before.isOwnedSuccessor(after, result.draft)
  )

  private def captureEntryPasteContext(): Option[EntryPasteContext] =
    if closeStarted then None
    else snapshot.map { value =>
      val draft = currentDraft(value)
      EntryPasteContext(value, entryDraftState.revision, draft, draftReplacesManagedSession,
        managedProjects.editIdentity, config.outputFolder, config.pluginsFolder)
    }

  private def pasteEntriesTo(parentId: String, payload: EntryTransferPayload, insertIndex: Option[Int],
      complete: Boolean => Unit): Boolean =
    EntryEditTargetRules.canAcceptEntries(parentId) match
      case Left(message) =>
        statusLabel.setText(message)
        return false
      case Right(()) => ()
    if payload.entries.isEmpty then return false
    val context = captureEntryPasteContext().orNull
    if context == null then return false
    val placement = insertIndex.filter(_ => filterEntriesBySelectedNode && currentEntryParent.contains(parentId))
      .map(index => index -> displayedEntryRows)
    var outputPreparation = Option.empty[ManagedOutputRowsPreparation]
    entryPaste.request(context,
      expected =>
        val preview = managedProjects.capturePreviewDraft(expected.snapshot.assignmentIndex, expected.draft, expected.replacesSession)
        val output = captureManagedOutputRows(expected.snapshot, expected.draft, preview(), currentResourceEdits, forPaste = true)
        outputPreparation = Some(output)
        val input = EntryPastePlan.Input(expected.snapshot, expected.draft, output.state,
          exportFloraCycleIndex.getOrElse(FloraCycleIndex.Empty), parentId, payload, insertIndex, placement)
        statusLabel.setText(I18n.text("entryEdit.status.pastePreparing"))
        () => EntryPastePlan.build(input),
      (expected, result) =>
        outputPreparation.foreach(_.publish())
        if !captureEntryPasteContext().exists(expected.matches) then
          if !closeStarted then statusLabel.setText(I18n.text("entryEdit.status.pasteStale"))
          false
        else if result.entries.isEmpty || result.draft == expected.draft then
          statusLabel.setText(I18n.text("draft.status.noChange"))
          false
        else
          applyDraftChange(I18n.text("entryEdit.draft.pasteEntries", entryPasteVerb(payload.mode), result.entries.size),
            result.entries.flatMap(_.row), invalidateAnalysis = result.changesMembership,
            autoReviewedLocations = result.entries.map(entry => parentId -> entry.entry).distinct)(_ => result.draft)
          true,
      complete,
      mayRebase = placement.isEmpty,
      isResultCurrent = () => outputPreparation.exists(_.isCurrent)
    )

  private def canMoveMenuButton(button: LocatedSubmenuButton, targetParentId: String): Either[String, Unit] =
    EntryEditTargetRules.canAcceptMenuButtons(targetParentId).flatMap { _ =>
      snapshot match
        case None =>
          Left(I18n.text("status.noMenuSnapshot"))
        case Some(value) =>
          MenuButtonDraftIndex.fromDraft(value.topology, currentDraft(value), currentGeneratedLocatedButtons).canMove(button, targetParentId)
    }

  private def moveMenuButton(
      button: LocatedSubmenuButton,
      targetParentId: String,
      position: MenuButtonDropPosition
  ): Unit =
    val value = snapshot.orNull
    if value == null then
      statusLabel.setText(I18n.text("status.noMenuSnapshot"))
      return
    canMoveMenuButton(button, targetParentId) match
      case Left(message) =>
        statusLabel.setText(message)
      case Right(()) =>
        val sourceParentId = button.parentId.getOrElse("")
        val buttonRef = MenuButtonRef.from(button)
        val movedBetweenParents = !button.parentId.contains(targetParentId)
        val actionLabel =
          if movedBetweenParents then I18n.text("buttonEdit.draft.moveButton")
          else I18n.text("buttonEdit.draft.reorderButton")
        applyDraftChange(actionLabel, Vector.empty, invalidateAnalysis = false) { draft =>
          val movedDraft =
            if movedBetweenParents then draft.moveButton(sourceParentId, targetParentId, buttonRef)
            else draft
          position match
            case MenuButtonDropPosition.OntoParent =>
              movedDraft
            case MenuButtonDropPosition.Before(before) =>
              reorderMenuButtonsForDrop(value.topology, movedDraft, currentGeneratedLocatedButtons, targetParentId, buttonRef, Some(before))
            case MenuButtonDropPosition.EndOfParent =>
              reorderMenuButtonsForDrop(value.topology, movedDraft, currentGeneratedLocatedButtons, targetParentId, buttonRef, None)
        }

  private def reorderMenuButtonsForDrop(
      topology: ch.jevans.sc4menu.menu.MenuTopology,
      draft: MenuEditDraft,
      extraButtons: Vector[LocatedSubmenuButton],
      parentId: String,
      movedButton: MenuButtonRef,
      insertBefore: Option[MenuButtonRef]
  ): MenuEditDraft =
    val index = MenuButtonDraftIndex.fromDraft(topology, draft, extraButtons)
    val siblings = index.childrenOf(parentId)
    val siblingRefs = siblings.map(MenuButtonRef.from)
    val remaining = siblingRefs.filterNot(_ == movedButton)
    val insertion =
      insertBefore.flatMap(before => remaining.indexOf(before) match
        case -1    => None
        case index => Some(index)
      ).getOrElse(remaining.size)
    val desiredRefs =
      remaining.take(insertion) ++ Vector(movedButton) ++ remaining.drop(insertion)
    val rowsByButton =
      siblings
        .map(button => MenuButtonRef.from(button) -> button)
        .toMap
    val desiredRows =
      desiredRefs.flatMap(ref => rowsByButton.get(ref).map(menuButtonOrderRow))
    val persistentRows =
      siblings.map(menuButtonOrderRow)
    val plan = MenuButtonOrderPlanner.plan(desiredRows, persistentRows)
    if plan.changedButtons.isEmpty then draft
    else draft.reorderButtons(parentId, plan.buttons, plan.changedButtons, plan.orderValues)

  private def menuButtonOrderRow(button: LocatedSubmenuButton): MenuButtonOrderPlanner.Row =
    MenuButtonOrderPlanner.Row(MenuButtonRef.from(button), button.definition.itemOrderValue)

  private def distinctEntryRows(rows: Vector[EntryTableRow]): Vector[EntryTableRow] =
    val byEntry = scala.collection.mutable.LinkedHashMap.empty[MenuEntryRef, EntryTableRow]
    rows.foreach { row =>
      byEntry.getOrElseUpdate(entryRef(row), row)
    }
    byEntry.valuesIterator.toVector

  private def menuOrderPlan(orderedRows: Vector[EntryTableRow], persistentRows: Vector[EntryTableRow]): MenuOrderPlan =
    MenuOrderPlanner.plan(
      orderedRows.map(menuOrderRow),
      persistentRows.map(menuOrderRow)
    )

  private def menuOrderRow(row: EntryTableRow): MenuOrderPlanner.Row =
    MenuOrderPlanner.Row(entryRef(row), row.itemKind, row.itemOrder)

  private lazy val draftChanges = DraftChangeController[MenuBuilderSnapshot](entryDraftState,
    new DraftChangeController.Host[MenuBuilderSnapshot]:
      def snapshot: Option[MenuBuilderSnapshot] = MainWindow.this.snapshot
      def currentDraft(value: MenuBuilderSnapshot): MenuEditDraft = MainWindow.this.currentDraft(value)
      def showNoChange(): Unit = statusLabel.setText(I18n.text("draft.status.noChange"))
      def clearManagedHistory(): Unit = managedProjectUndoHistory = ManagedProjectUndoHistory.Empty
      def invalidateAnalysis(invalidation: DraftAnalysisInvalidation, message: String): Unit = invalidateEntryAnalysis(invalidation, message)
      def rememberDisplayRows(rows: Vector[EntryTableRow]): Unit = draftDisplayRows = draftDisplayRows ++ rows.map(row => entryRef(row) -> row)
      def updateSummary(operations: Vector[MenuEditOperation], rows: Vector[EntryTableRow]): Unit = updateTreeEntrySummaryForDraftChange(operations, rows)
      def schedule(draft: MenuEditDraft, reviews: Vector[(String, MenuEntryRef)]): Unit = managedAutosave.schedule(draft, reviews)
      def treeFiltersActive: Boolean = hasActiveTreeFilter
      def refresh(value: MenuBuilderSnapshot, request: MainWindowRefreshRequest): Unit = runMainWindowRefresh(value, request)
      def clearSummary(): Unit = treeSummaryCoordinator.clear()
      def resetAnalysis(message: String): Unit = invalidateEntryAnalysis(message)
      def undoManaged(): Unit = undoManagedProjectChange()
      def redoManaged(): Unit = redoManagedProjectChange())

  private def applyDraftChange(label: String, rowsForDisplay: Vector[EntryTableRow], invalidateAnalysis: Boolean = true,
      autoReviewedLocations: Vector[(String, MenuEntryRef)] = Vector.empty)(change: MenuEditDraft => MenuEditDraft): Unit =
    draftChanges.applyChange(label, rowsForDisplay, invalidateAnalysis, autoReviewedLocations)(change)

  private def undoDraft(): Unit = draftChanges.undo()
  private def redoDraft(): Unit = draftChanges.redo()

  private def undoManagedProjectChange(): Unit =
    managedProjectUndoHistory.undo(managedProjects.current.map(_.project)) match
      case None =>
        statusLabel.setText(I18n.text("draft.status.nothingToUndo"))
      case Some((project, nextHistory)) =>
        restoreManagedProjectState(project, nextHistory, I18n.text("managedChange.status.restoring"), I18n.text("managedChange.status.restored"))

  private def redoManagedProjectChange(): Unit =
    managedProjectUndoHistory.redo(managedProjects.current.map(_.project)) match
      case None =>
        statusLabel.setText(I18n.text("draft.status.nothingToRedo"))
      case Some((project, nextHistory)) =>
        restoreManagedProjectState(project, nextHistory, I18n.text("managedChange.status.restoring"), I18n.text("managedChange.status.redidRemoval"))

  private def captureManagedProjectHostCurrent(): () => Boolean =
    val capturedSnapshot = snapshot
    val generation = snapshotLoadGeneration
    val draftRevision = entryDraftState.revision
    val outputRoot = config.outputFolder.toAbsolutePath.normalize()
    val pluginsRoot = config.pluginsFolder.toAbsolutePath.normalize()
    () => !closeStarted && generation == snapshotLoadGeneration && entryDraftState.revision == draftRevision &&
      capturedSnapshot.zip(snapshot).exists((before, now) => before eq now) &&
      outputRoot == config.outputFolder.toAbsolutePath.normalize() && pluginsRoot == config.pluginsFolder.toAbsolutePath.normalize()

  private def restoreManagedProjectState(
      project: ManagedMenuProject,
      nextHistory: ManagedProjectUndoHistory,
      busyMessage: String,
      doneMessage: String
  ): Unit =
    snapshot match
      case None =>
        statusLabel.setText(I18n.text("status.noMenuSnapshot"))
      case Some(value) =>
        managedRestore.start(project, busyMessage,
          isHostCurrent = captureManagedProjectHostCurrent(),
          onAccepted = (_, _) =>
            managedProjectUndoHistory = nextHistory
            val nextDraft = rebuildSavedDraft(value)
            editDraft = Some(nextDraft)
            draftReplacesManagedSession = false
            entryDraftState.clearHistory()
            retainDraftDisplayRows(nextDraft)
            treeSummaryCoordinator.clear()
            invalidateEntryAnalysis(I18n.text("managedChange.status.analysisRefreshNeeded"))
            managedRestoreBusy.finishCurrent(Some(doneMessage))
            runMainWindowRefresh(value, MainWindowRefreshRequest.managedChangesRemoved(doneMessage)),
          onFailure = (failure, current) =>
            failure.log(logger)
            if current() then
              val message = failure.userMessage(I18n.text("managedChange.error.couldNotSave", _))
              managedRestoreBusy.finishCurrent(Some(failure match
                case ManagedProjectRestoreFailure.NotSaved(_) => I18n.text("managedChange.status.notSaved")
                case ManagedProjectRestoreFailure.AfterSave(_) => message))
              if current() then JOptionPane.showMessageDialog(frame, message,
                I18n.text("managedChange.confirm.title"), JOptionPane.WARNING_MESSAGE))

  private lazy val mainWindowRefresh = MainWindowRefreshController[MenuBuilderSnapshot](
    new MainWindowRefreshController.Host[MenuBuilderSnapshot]:
      def snapshot: Option[MenuBuilderSnapshot] = MainWindow.this.snapshot
      def updateDraftTitle(): Unit = MainWindow.this.updateDraftTitle()
      def clearTreeIcons(): Unit = treeIcons.clear()
      def refreshEntries(request: MainWindowRefreshRequest): Unit = refreshEntryUiPreservingViewport(
        selectTreeParentId = request.selectTreeParentId, expandTreeParentId = request.expandTreeParentId,
        refreshTree = request.refreshTree, renderEntriesOnTreeSelection = request.renderEntriesOnTreeSelection,
        deferForegroundAllEntryAnalysis = request.analysisInvalidation.contains(DraftAnalysisInvalidation.Full))
      def refreshTree(request: MainWindowRefreshRequest): Unit = refreshMenuTreeAfterButtonEdit(
        selectParentId = request.selectTreeParentId, expandParentId = request.expandTreeParentId,
        renderEntriesOnSelection = request.renderEntriesOnTreeSelection)
      def updateAnalysisControls(value: MenuBuilderSnapshot): Unit = updateAnalyzeTargetsButton(value)
      def refreshEntryDetails(): Unit = updateEntryDetails()
      def refreshSelectedTreeDetails(): Unit = updateSelectedTreeDetails()
      def refreshExport(scope: ExportPreviewRefreshScope): Option[MenuExportPlan] = refreshExportPreviewInBackground(scope)
      def finishWithoutSnapshot(message: String): Unit =
        statusLabel.setText(message)
        statusLabel.setBusy(false),
    new MainWindowRefreshController.StageRunner:
      def runStages(stages: Vector[MainWindowBusyStage], doneMessage: String,
          failurePrefix: String, onSuccess: () => Unit): Unit =
        mainBusy.runStages(stages, doneMessage, failurePrefix, onSuccess))

  private def runCurrentSnapshotRefresh(request: MainWindowRefreshRequest): Unit = mainWindowRefresh.refreshCurrent(request)

  private def runMainWindowRefresh(value: MenuBuilderSnapshot, request: MainWindowRefreshRequest,
      onPublishedExportPlan: Option[MenuExportPlan => Unit] = None): Unit =
    mainWindowRefresh.refresh(value, request, onPublishedExportPlan)

  private lazy val entryAnalysisInvalidation = EntryAnalysisInvalidationController(targetAnalysisSession,
    new EntryAnalysisInvalidationController.Effects:
      def revokeForeground(): Unit = foregroundEntryAnalysis.revoke()
      def revokeForegroundScopes(scopes: Set[Option[String]]): Unit = foregroundEntryAnalysis.revokeScopes(scopes)
      def invalidateRows(): Unit = invalidateEntryRowsCaches()
      def invalidateBatch(): Unit = invalidateBatchMoveRowsCache()
      def clearDiagnostics(message: String): Unit = diagnosticsPanel.clearTargetReferences(message))

  private def invalidateEntryAnalysis(message: String): Unit = entryAnalysisInvalidation.reset(message)

  private def invalidateEntryRowsCaches(): Unit =
    cancelEntryRowSnapshotPrewarm()
    entryRowsBaseCache.invalidate()
    entryRowsProjectionCache.invalidate()

  private def cancelEntryRowSnapshotPrewarm(): Unit =
    entryRowSnapshotPrewarm.cancel()

  private def invalidateBatchMoveRowsCache(): Unit =
    batchMoveProjection.cancel()
    batchMoveSourceCache.invalidate()

  private def invalidateEntryAnalysis(invalidation: DraftAnalysisInvalidation, message: String): Unit =
    entryAnalysisInvalidation.invalidate(invalidation, message)

  private def updateTreeEntrySummaryForDraftChange(operations: Vector[MenuEditOperation], rowsForDisplay: Vector[EntryTableRow]): Unit =
    treeSummaryCoordinator.updateDraft(operations, rowsForDisplay)

  private def retainDraftDisplayRows(draft: MenuEditDraft): Unit =
    val retainedEntries =
      (draft.visibleAssignments.map(_.entry) ++ draft.hiddenAssignmentsForScope(None).map(_.entry)).toSet
    draftDisplayRows = draftDisplayRows.filter { case (entry, _) => retainedEntries.contains(entry) }

  private def refreshEntryUiPreservingViewport(
      selectTreeParentId: Option[String] = None,
      expandTreeParentId: Option[String] = None,
      refreshTree: Boolean = true,
      renderEntriesOnTreeSelection: Boolean = true,
      deferForegroundAllEntryAnalysis: Boolean = false,
      suppressAllEntryForegroundAnalysis: Boolean = false
  ): Unit =
    entryBrowsing.preserveCurrentRestoration()
    refreshEntryTable(selectFirst = false)
    snapshot.foreach { current =>
      if refreshTree then
        updateTreeFilterUi()
        ensureTreeFilterSummary(current)
        renderTreeWhenReady(
          current,
          selectParentOverride = selectTreeParentId,
          expandParentOverride = expandTreeParentId,
          renderEntriesOnSelection = renderEntriesOnTreeSelection
        )
      if shouldDeferForegroundAllEntryAnalysis(deferForegroundAllEntryAnalysis) then
        logger.info("Deferred foreground all-entry analysis; preserved row display fallback is available")
      else if EntryAnalysisForegroundPolicy.shouldSuppressPostExportForegroundAnalysis(suppressAllEntryForegroundAnalysis, entryScopeParent) then
        logger.info("Suppressed foreground all-entry analysis during generated-output refresh")
      else ensureEntryAnalysis(current, renderCached = false)
    }

  private def shouldDeferForegroundAllEntryAnalysis(allowed: Boolean): Boolean =
    EntryAnalysisForegroundPolicy.shouldDeferAllEntryAnalysis(
      allowed = allowed,
      scope = entryScopeParent,
      requiredMode = requiredEntryAnalysisMode,
      cache = targetAnalysisSession.cache
    )

  private def updateDraftUi(): Unit =
    updateDraftTitle()
    refreshExportPreview()

  private def updateDraftTitle(): Unit =
    val draftHasPendingExportWork =
      snapshot.exists(value =>
        managedProjects.hasPendingDraftWork(
          currentDraft(value),
          Some(value.topology),
          currentGeneratedLocatedButtons,
          Some(availableDraftExportBaseState(value))
        )
      )
    val dirty =
      ExportModifiedMarkerPolicy.showModifiedMarker(
        draftDirty = editDraft.exists(_.isDirty),
        draftReplacesManagedSession = draftReplacesManagedSession,
        exportPreviewHasPendingWork = exportPreviewHasPendingWork,
        draftHasPendingExportWork = draftHasPendingExportWork
      )
    mainChrome.showModified(dirty)

  private def currentProjectHealthIntent(value: MenuBuilderSnapshot): ProjectHealthIntent =
    ProjectHealthIntent(value, snapshotLoadGeneration, currentDraft(value).operations, draftReplacesManagedSession,
      managedProjects.current, config.outputFolder, config.pluginsFolder, generatedButtonRelativePath)

  private def isProjectHealthIntentCurrent(intent: ProjectHealthIntent): Boolean =
    !closeStarted && snapshot.exists(value => intent.matches(currentProjectHealthIntent(value)))

  private def latestManagedHealthIsCurrent: Boolean =
    projectHealthState.isCurrent(isProjectHealthIntentCurrent)

  private def updateProjectHealth(
      health: ManagedProjectHealth,
      deepEvaluated: Boolean,
      intent: Option[ProjectHealthIntent] = None
  ): Unit =
    projectHealthState.update(health, deepEvaluated, intent)

  private def showProjectHealth(sourceHealth: Option[ManagedProjectHealth] = None): Unit =
    if closeStarted || snapshotReloadAutosaveFenceInProgress || snapshotLoadBusy.isActive || !projectHealthWorker.isIdle then return
    val deepCurrent = projectHealthState.deepIsCurrent(isProjectHealthIntentCurrent)
    val health = if deepCurrent then latestManagedHealth else sourceHealth.getOrElse(latestManagedHealth)
    if deepCurrent || snapshot.isEmpty then managedHealthActions.show(health)
    else
      exportPreviewRefreshCoordinator.capture(ExportPreviewRefreshScope.DeepHealth) match
        case None => managedHealthActions.show(health)
        case Some(input) =>
          val loadGeneration = snapshotLoadGeneration
          def isCurrent: Boolean =
            input.healthIntent.exists(isProjectHealthIntentCurrent) && exportPreviewRefreshCoordinator.isCurrent(input)
          projectHealthWorker.start(
            build = () => exportPreviewRefreshCoordinator.build(input),
            isCurrent = () => isCurrent,
            canRestore = () => loadGeneration == snapshotLoadGeneration && !snapshotReloadAutosaveFenceInProgress && !snapshotLoadBusy.isActive,
            onAcquire = () => maintenanceButton.setEnabled(false),
            onPublish = (result, mayPublish) =>
              exportPreviewRefreshCoordinator.publishHealth(input, result)(managedHealthActions.show, mayPublish),
            onFailure = root =>
              val message = I18n.text("health.status.checkFailed", Option(root.getMessage).getOrElse(root.getClass.getSimpleName))
              JOptionPane.showMessageDialog(frame, message, I18n.text("health.details.title"), JOptionPane.ERROR_MESSAGE),
            onRestore = () => maintenanceButton.setEnabled(true)
          )

  private def rebuildManagedOutputFromLatestHealth(): Unit =
    if !latestManagedHealthIsCurrent || !latestManagedHealth.canRebuildOutput then showProjectHealth()
    else managedHealthActions.rebuildOutput(latestManagedHealth)

  private def refreshExportPreview(): Unit = exportPreviewRefreshCoordinator.refreshInline()

  private def refreshExportPreviewInBackground(
      scope: ExportPreviewRefreshScope = ExportPreviewRefreshScope.DeepHealth
  ): Option[MenuExportPlan] = exportPreviewRefreshCoordinator.refreshInBackground(scope)

  private def captureExportPreviewRefreshInput(
      value: MenuBuilderSnapshot,
      generation: Long,
      scope: ExportPreviewRefreshScope
  ): ExportPreviewRefreshInput =
    val draft = currentDraft(value)
    val managedLoad = managedProjects.current
    val (previewDraft, previewManagedChangeCount) = currentPreviewDraftAndChangeCount(value, draft, managedLoad)
    val previewManagedLoad =
      if draftReplacesManagedSession then
        val previewProject = managedProjects.previewProject(draft, replaceCurrentSession = true)
        Some(
          managedLoad
            .map(_.copy(project = previewProject))
            .getOrElse(
              ManagedProjectLoad(
                previewProject,
                ManagedProjectStore.defaultPath(config.outputFolder),
                existed = false,
                diagnostics = Vector.empty
              )
            )
        )
      else managedLoad
    val generatedButtons = previewManagedLoad.map(load => ManagedGeneratedMenuButtons.fromProject(load.project)).getOrElse(Vector.empty)
    val generatedAliases =
      previewManagedLoad.map(load => ManagedGeneratedEntryAliases.fromProject(load.project)).getOrElse(Vector.empty)
    val analysisLabels =
      (targetAnalysisSession.cache.visible(None).toVector ++ targetAnalysisSession.current.toVector)
        .flatMap(_.entryDisplays.displaysByKey.iterator.collect { case (key, display) if display.name.nonEmpty => key -> display.name.get })
        .toMap
    ExportPreviewRefreshInput(
      generation = generation,
      value = value,
      previewDraft = previewDraft,
      managedLoad = previewManagedLoad,
      outputFolder = config.outputFolder,
      pluginsFolder = config.pluginsFolder,
      generatedButtonRelativePath = generatedButtonRelativePath,
      floraCycleIndex = exportFloraCycleIndex,
      resourceEdits = previewManagedLoad.map(load => ManagedDisplayResourceEdits.fromProject(load.project)).getOrElse(Vector.empty),
      generatedButtons = generatedButtons,
      generatedAliases = generatedAliases,
      draftEntryLabels = draftDisplayRows.view.mapValues(_.entryLabel).toMap,
      generatedAliasLabels = generatedAliases.map(alias => alias.alias.entryRef -> alias.label).toMap,
      resolvedExportLabels = exportPreviewDisplayController.labelsSnapshot,
      targetAnalysisLabels = analysisLabels,
      managedChangeCount = previewManagedChangeCount,
      scope = scope,
      healthIntent = Some(currentProjectHealthIntent(value))
    )

  private lazy val exportPreviewSources: ExportPreviewPlanningSources = new ExportPreviewPlanningSources:
    override def entryPlan(input: ExportPreviewRefreshInput, phaseSink: PerformanceSpan => Unit): MenuExportPlan =
      cachedSnapshotExportPlan(input.value, input.previewDraft, loadImplicitBaseIfMissing = true, phaseSink = phaseSink)
    override def buttonPlan(input: ExportPreviewRefreshInput): MenuButtonExportPlan =
      cachedButtonExportPlan(input.value, input.previewDraft, input.generatedButtons)
    override def implicitEntries(value: MenuBuilderSnapshot): Option[VanillaMenuEntryIndex] =
      currentImplicitExportEntries(value)
    override def implicitFloraCycleIndex(value: MenuBuilderSnapshot): Option[FloraCycleIndex] =
      currentImplicitExportFloraCycleIndex(value)
    override def unmanagedBase(input: ExportPreviewRefreshInput): Option[MenuAssignmentIndex] =
      unmanagedAssignmentIndex(input.value, input.managedLoad, input.outputFolder, input.pluginsFolder)
    override def pluginAnalysis(value: MenuBuilderSnapshot): ExportPreviewPluginHealth =
      val analysis = MainWindow.this.pluginAnalysis(value, coreAnalysis(value), _ => ())
      ExportPreviewPluginHealth(analysis.tgiIndex, analysis.floraCycleIndex)
    override def aliasHealthContext(value: MenuBuilderSnapshot, sourceTgis: Set[TgiKey]): GeneratedAliasHealthContext =
      generatedAliasHealthContext(value, sourceTgis)
    override def parentLabels(input: ExportPreviewRefreshInput): String => String =
      parentLabelResolver(input.value, input.resourceEdits, input.generatedButtons, input.generatedButtonRelativePath)
    override def buttonLabel(input: ExportPreviewRefreshInput, target: MenuButtonExportTargetPlan): String =
      exportButtonLabel(input.value, target, input.resourceEdits, input.generatedButtons)

  private lazy val exportPreviewPlanner = ExportPreviewPlanner(exportPreviewSources, logger)

  private lazy val exportPreviewRefreshHost: ExportPreviewRefreshHost = new ExportPreviewRefreshHost:
    override def currentSnapshot: Option[MenuBuilderSnapshot] = snapshot
    override def capture(value: MenuBuilderSnapshot, generation: Long, scope: ExportPreviewRefreshScope): ExportPreviewRefreshInput =
      captureExportPreviewRefreshInput(value, generation, scope)
    override def publish(input: ExportPreviewRefreshInput, result: ExportPreviewRefreshResult): Unit =
      publishExportPreview(input, result)
    override def clear(): Unit = clearExportPreviewView()
    override def healthRefreshState: ExportPreviewHealthRefreshState =
      ExportPreviewHealthRefreshState(
        latestManagedHealth.resourceOutputEvaluated, managedProjects.current.nonEmpty,
        isMainTabSelected(UiTabIds.Export), latestManagedHealth.expectedOutputFiles
      )
    override def schedule(stage: MainWindowBusyStage, doneMessage: String): Unit =
      mainBusy.runStages(Vector(stage), doneMessage, failurePrefix = I18n.text("export.status.initialPreviewRefreshFailed"))
    override def showIdleStatus(message: String): Unit =
      statusLabel.setText(message)
      statusLabel.setBusy(false)

  private lazy val exportPreviewRefreshCoordinator =
    ExportPreviewRefreshCoordinator(exportPreviewRefreshHost, exportPreviewPlanner.build, logger)

  private def publishExportPreview(input: ExportPreviewRefreshInput, result: ExportPreviewRefreshResult): Unit =
    val previousButtonDisplayEditState =
      MenuTreeButtonStates.activeDisplayEditedButtonTgis(result.resourceEdits, latestManagedHealth)
    val nextButtonDisplayEditState =
      MenuTreeButtonStates.activeDisplayEditedButtonTgis(result.resourceEdits, result.health)
    exportPreviewPanel.setPreview(
      result.preview,
      result.plan,
      managedChangeCount = result.managedChangeCount,
      managedHealth = result.health
    )
    latestManagedOutputProjection = for
      projection <- result.managedOutputProjection
      project <- input.managedLoad.map(_.project)
    yield PublishedManagedOutputPlanProjection(result.plan, project, projection)
    val resolvingPreviewNames = ensureExportPreviewDisplayResolution(input.value, result.plan)
    exportPreviewHasPendingWork = exportPreviewPanel.hasPendingWork
    updateDraftTitle()
    updateProjectHealth(result.health, deepEvaluated = input.scope.deepHealth, intent = input.healthIntent)
    if previousButtonDisplayEditState != nextButtonDisplayEditState then
      renderTree(input.value, renderEntriesOnSelection = false)
    if resolvingPreviewNames then
      exportPreviewPanel.setStatus(I18n.text("export.status.resolvingPreviewNames"), busy = true)

  private def queueOutputHealthExportPreviewRefreshAfterAliasLookup(): Unit =
    exportPreviewRefreshCoordinator.afterAliasLookup()

  private def queueOutputHealthExportPreviewRefreshIfNeeded(): Unit =
    exportPreviewRefreshCoordinator.queueOutputHealthIfNeeded()

  private def refreshExportPreviewLabelsOnly(): Unit =
    if SwingUtilities.isEventDispatchThread then
      exportPreviewPanel.refreshEntryLabels(entry => exportEntryLabel(entry))
    else
      SwingUtilities.invokeLater(() => exportPreviewPanel.refreshEntryLabels(entry => exportEntryLabel(entry)))

  private def clearExportPreview(): Unit = exportPreviewRefreshCoordinator.clear()

  private def clearExportPreviewView(): Unit =
    exportPreviewDisplayController.clear()
    exportPreviewPanel.clear()
    latestManagedOutputProjection = None
    exportPreviewHasPendingWork = false
    updateDraftTitle()
    updateProjectHealth(ManagedProjectHealth.Empty, deepEvaluated = false)

  private def runOnEdtAndWait[A](body: => A): A = SwingDispatch.onEdtAndWait(body)

  private def currentPreviewPlan(value: MenuBuilderSnapshot, draft: MenuEditDraft): MenuExportPlan =
    cachedSnapshotExportPlan(value, currentPreviewDraft(value, draft))

  private def cachedSnapshotExportPlan(
      value: MenuBuilderSnapshot,
      draft: MenuEditDraft,
      loadImplicitBaseIfMissing: Boolean = false,
      progress: String => Unit = _ => (),
      phaseSink: PerformanceSpan => Unit = _ => ()
  ): MenuExportPlan =
    def timePlanPhase[A](label: String)(body: => A)(
        details: A => Vector[(String, String)] = (_: A) => Vector.empty[(String, String)]
    ): A =
      val started = System.nanoTime()
      val result = body
      phaseSink(PerformanceSpan(label, Duration.fromNanos(System.nanoTime() - started), details(result)))
      result

    val operations =
      timePlanPhase("entry export plan: operation scope") {
        MenuExportDraftScope.entryOperations(draft)
      }(entryOperationCountDetails)
    val baseState = snapshotExportBaseState(value, draft, loadImplicitBaseIfMissing, progress, phaseSink)
    timePlanPhase("entry export plan: cache lookup") {
      exportPlanCacheLock.synchronized {
        cachedEntryExportPlan.collect {
          case cached if sameSnapshot(cached.snapshot, value) && cached.operations == operations && cached.baseState == baseState => cached.plan
        }
      }
    }(plan => Vector("hit" -> plan.nonEmpty.toString)) match
      case Some(plan) =>
        plan
      case None =>
        val plan =
          timePlanPhase("entry export plan: from draft") {
            MenuExportPlan.fromDraft(draft, baseState)
          }(plan =>
            Vector(
              "targets" -> plan.targets.size.toString,
              "changed" -> plan.changedTargets.size.toString,
              "issues" -> plan.issues.size.toString
            )
          )
        timePlanPhase("entry export plan: cache store") {
          exportPlanCacheLock.synchronized {
            cachedEntryExportPlan = Some(CachedEntryExportPlan(value, operations, baseState, plan))
          }
        }()
        plan

  private def cachedButtonExportPlan(
      value: MenuBuilderSnapshot,
      draft: MenuEditDraft,
      generatedButtons: Vector[ManagedGeneratedMenuButton]
  ): MenuButtonExportPlan =
    val operations = MenuExportDraftScope.buttonOperations(draft)
    val extraButtons = generatedLocatedButtons(generatedButtons)
    val generatedFingerprint = generatedButtonPlanFingerprint(extraButtons)
    exportPlanCacheLock.synchronized {
      cachedButtonExportPlanValue.collect {
        case cached
            if sameSnapshot(cached.snapshot, value) &&
              cached.operations == operations &&
              cached.generatedButtons == generatedFingerprint =>
          cached.plan
      }
    } match
      case Some(plan) =>
        plan
      case None =>
        val plan = MenuButtonExportPlan.fromDraft(value.topology, draft, extraButtons)
        exportPlanCacheLock.synchronized {
          cachedButtonExportPlanValue = Some(CachedButtonExportPlan(value, operations, generatedFingerprint, plan))
        }
        plan

  private def snapshotExportBaseState(
      value: MenuBuilderSnapshot,
      draft: MenuEditDraft,
      loadImplicitBaseIfMissing: Boolean = false,
      progress: String => Unit = _ => (),
      phaseSink: PerformanceSpan => Unit = _ => ()
  ): MenuExportBaseState =
    def timePlanPhase[A](label: String)(body: => A)(
        details: A => Vector[(String, String)] = (_: A) => Vector.empty[(String, String)]
    ): A =
      val started = System.nanoTime()
      val result = body
      phaseSink(PerformanceSpan(label, Duration.fromNanos(System.nanoTime() - started), details(result)))
      result

    val explicitBase =
      timePlanPhase("entry export plan: explicit base") {
        if (draft.base.asInstanceOf[AnyRef] eq value.assignmentIndex.asInstanceOf[AnyRef]) then
          value.menuExportBaseState
        else
          MenuExportBaseState.fromIndex(draft.base)
      }(base => Vector("targets" -> base.targets.size.toString, "orders" -> base.itemOrders.size.toString))
    val implicitEntries =
      timePlanPhase("entry export plan: implicit entries") {
        implicitExportEntries(value, loadImplicitBaseIfMissing, progress)
      }(entries => Vector("available" -> entries.nonEmpty.toString, "entries" -> entries.map(_.entries.size).getOrElse(0).toString))
    implicitEntries match
      case Some(entries) =>
        timePlanPhase("entry export plan: implicit base merge") {
          explicitBase.withImplicitEntries(entries)
        }(base => Vector("targets" -> base.targets.size.toString, "orders" -> base.itemOrders.size.toString))
      case None =>
        explicitBase

  private def entryOperationCountDetails(operations: Vector[MenuEditOperation]): Vector[(String, String)] =
    val counts = scala.collection.mutable.LinkedHashMap(
      "add" -> 0,
      "copySource" -> 0,
      "copyTo" -> 0,
      "move" -> 0,
      "remove" -> 0,
      "reorder" -> 0
    )
    operations.foreach {
      case MenuEditOperation.Add(_, _) =>
        counts.update("add", counts("add") + 1)
      case MenuEditOperation.CopySource(_, _) =>
        counts.update("copySource", counts("copySource") + 1)
      case MenuEditOperation.CopyTo(_, _) =>
        counts.update("copyTo", counts("copyTo") + 1)
      case MenuEditOperation.Move(_, _, _) =>
        counts.update("move", counts("move") + 1)
      case MenuEditOperation.Remove(_, _) =>
        counts.update("remove", counts("remove") + 1)
      case MenuEditOperation.Reorder(_, _, _, _, _) =>
        counts.update("reorder", counts("reorder") + 1)
      case MenuEditOperation.MoveButton(_, _, _) =>
        ()
      case MenuEditOperation.ReorderButtons(_, _, _, _) =>
        ()
    }
    ("operations" -> operations.size.toString) +: counts.toVector.map { case (key, value) => key -> value.toString }

  private def availableDraftExportBaseState(value: MenuBuilderSnapshot): MenuExportBaseState =
    currentImplicitExportEntries(value)
      .map(value.menuExportBaseState.withImplicitEntries)
      .getOrElse(value.menuExportBaseState)

  private lazy val savedDraftRebuild = SavedDraftRebuild(entryDraftState, workspaceTransitions,
    withdrawWorkspace = () =>
      snapshot = None
      clearExportPreview(),
    reload = forcePluginScan =>
      generatedOutputRefreshWorker.retire()
      loadSnapshotNow(forcePluginScan),
    isOpen = () => !closeStarted, logger)

  private def rebuildSavedDraft(value: MenuBuilderSnapshot, reloadOnFailure: Boolean = true): MenuEditDraft =
    savedDraftRebuild.run(reloadOnFailure)(restoredManagedInitialDraft(value))

  private def restoredManagedInitialDraft(value: MenuBuilderSnapshot): MenuEditDraft =
    val implicitEntries = currentImplicitExportEntries(value)
    val baseState = implicitEntries.map(value.menuExportBaseState.withImplicitEntries).getOrElse(value.menuExportBaseState)
    val started = System.nanoTime()
    val draft =
      managedProjects.initialDraft(
        value.assignmentIndex,
        Some(value.topology),
        currentGeneratedLocatedButtons,
        Some(baseState)
      )
    val elapsed = Duration.fromNanos(System.nanoTime() - started)
    if elapsed.toMillis >= 1000 then
      logger.warning(
        s"Restored managed draft in ${PerformanceTiming.format(elapsed)}; " +
          s"changes=${managedProjects.current.map(_.project.changes.size).getOrElse(0)}; " +
          s"draftOperations=${draft.operations.size}; implicitExportBase=${implicitEntries.nonEmpty}"
      )
    draft

  private def currentButtonPreviewPlan(value: MenuBuilderSnapshot, draft: MenuEditDraft): MenuButtonExportPlan =
    MenuButtonExportPlan.fromDraft(value.topology, currentPreviewDraft(value, draft), currentGeneratedLocatedButtons)

  private def currentResourceEdits: Vector[ManagedDisplayResourceEdit] =
    managedProjects.current.map(load => ManagedDisplayResourceEdits.fromProject(load.project)).getOrElse(Vector.empty)

  private def currentGeneratedButtons: Vector[ManagedGeneratedMenuButton] =
    managedProjects.current.map(load => ManagedGeneratedMenuButtons.fromProject(load.project)).getOrElse(Vector.empty)

  private def generatedLocatedButtons(buttons: Vector[ManagedGeneratedMenuButton]): Vector[LocatedSubmenuButton] =
    GeneratedMenuButtonUiSupport.locatedButtons(buttons, generatedButtonRelativePath)

  private def currentGeneratedLocatedButtons: Vector[LocatedSubmenuButton] =
    generatedLocatedButtons(currentGeneratedButtons)

  private def generatedButtonPlanFingerprint(buttons: Vector[LocatedSubmenuButton]): Vector[(MenuButtonRef, Option[String], Option[Int], String)] =
    buttons
      .map(button =>
        (
          MenuButtonRef.from(button),
          button.parentId,
          button.definition.itemOrderValue,
          button.relativePath.normalize().toString
        )
      )
      .sortBy { case (ref, parentId, order, path) => (ref.entryTgi.display, parentId.getOrElse(""), order.getOrElse(Int.MinValue), path) }

  private def currentGeneratedAliases: Vector[ManagedGeneratedEntryAlias] =
    managedProjects.current.map(load => ManagedGeneratedEntryAliases.fromProject(load.project)).getOrElse(Vector.empty)

  private def generatedAliasHealthContext(
      value: MenuBuilderSnapshot,
      sourceTgis: Set[TgiKey]
  ): GeneratedAliasHealthContext =
    val currentPlugin = currentPluginAnalysis(value)
    val implicitLookup = currentImplicitExportAliasSourceLookup(value)
    val implicitFlora = currentImplicitExportFloraCycleIndex(value)
    var graphFlora: Option[FloraCycleIndex] = None
    val lookup = GeneratedAliasHealthLookup.select(
      sourceTgis = sourceTgis,
      loadedMetadata = value.loadedCombinedTgiLookup,
      currentPluginAnalysis = currentPlugin.map(_.tgiIndex),
      implicitExportBaseline = implicitLookup,
      loadPluginGraph = () =>
        val analysis =
          loadImplicitExportPluginAnalysisFromGraphCache(
            value,
            coreAnalysis(value),
            message => logger.fine(s"Generated alias source lookup: $message")
          )
        graphFlora = analysis.map(_.floraCycleIndex)
        analysis.map(_.tgiIndex)
    )
    GeneratedAliasHealthContext(
      lookup,
      value.loadedMenuMetadata
        .map(_.floraCycleIndex)
        .orElse(currentPlugin.map(_.floraCycleIndex))
        .orElse(implicitFlora)
        .orElse(graphFlora)
    )

  private def currentIconSources: Vector[IconBuilderSource] =
    requestGlobalEntryIconSources(message = Some(I18n.text("iconSource.status.preloadingEntryIcons")))
    snapshot
      .map { value =>
        val childrenByParentId = currentTreeButtonChildren(value)
        IconBuilderSource.unique(
          IconBuilderSourceCatalog.allSources(
            rows = menuScopeEntryRows ++ displayedEntryRows ++ draftDisplayRows.values,
            analyses = targetAnalysisSession.cache.valuesIterator.toVector,
            coreMenuIcons = value.coreMenuIcons,
            buttons = (value.topology.buttons ++ childrenByParentId.valuesIterator.flatten).distinct,
            childrenByParentId = childrenByParentId,
            buttonLabel = button => buttonLabel(value, button),
            buttonIcon = button => buttonImageSnapshot(value, button),
            canonicalSourceButtonIds = value.canonicalTree.map(_.knownButtonIds).getOrElse(Set.empty)
          ) ++ globalEntryIconSources
        )
      }
      .getOrElse(
        IconBuilderSource.unique(
          IconBuilderSource.fromRows(menuScopeEntryRows ++ displayedEntryRows ++ draftDisplayRows.values) ++
            globalEntryIconSources
        )
      )

  private def iconSourceContextWithVisibleEntryResults(context: IconBuilderSourceContext): IconBuilderSourceContext =
    val visibleEntryOwners = visibleThisMenuIconOwners ++ visibleAllEntriesIconOwners
    if visibleEntryOwners.isEmpty then context
    else
      context.copy(
        selectedEntryOwners = visibleEntryOwners,
        defaultFilters = context.defaultFilters + IconBuilderSourceFilter.SelectedEntries
      )

  private def clearGlobalEntryIconSources(): Unit =
    globalIconReadiness.clear()
    visibleThisMenuIconOwners = Set.empty
    visibleAllEntriesIconOwners = Set.empty

  private def requestGlobalEntryIconSources(
      valueOverride: Option[MenuBuilderSnapshot] = None,
      message: Option[String] = None
  ): Unit =
    globalIconReadiness.request(valueOverride, message)

  private def refreshGlobalEntryIconSourcesFromCache(): Boolean = globalIconReadiness.refresh()

  private def currentButtonOverlayAssets: Vector[ButtonOverlayAsset] =
    val source = config.buttonOverlayLookupFolder
    buttonOverlayAssetCache match
      case Some((cachedConfig, assets)) if cachedConfig == source =>
        assets
      case _ =>
        val result = ButtonOverlayAssetCatalog.scan(source)
        result.diagnostics.foreach(message => logger.fine(s"Button overlay asset catalog: $message"))
        buttonOverlayAssetCache = Some(source -> result.assets)
        result.assets

  private def rememberMenuButtonOverlay(label: Option[String]): Unit =
    if config.iconBuilder.menuButtonOverlayLabel != label then
      configAutosave.update(_.copy(iconBuilder = IconBuilderPreferences(menuButtonOverlayLabel = label)))
      logger.fine(s"Queued menu-button icon overlay preference save: ${label.getOrElse("none")}")

  private def currentTreeButtonChildren(value: MenuBuilderSnapshot): Map[String, Vector[LocatedSubmenuButton]] =
    MenuButtonDraftIndex
      .fromDraft(value.topology, currentDraft(value), currentGeneratedLocatedButtons)
      .childrenByParentId

  private def saveEntryEditorChanges(
      row: EntryTableRow,
      request: DisplayResourceEditorApplyRequest,
      onComplete: Boolean => Unit
  ): Unit =
    val orderSaved = request.itemOrder.exists(stageEntryItemOrder(row, _))
    request.displayRequest match
      case Some(displayRequest) =>
        displayResourceEdits.save(
          displayRequest,
          onComplete,
          refreshAfterSave = () =>
            managedProjectUndoHistory = ManagedProjectUndoHistory.Empty
            val message =
              if orderSaved then I18n.text("displayEditor.status.entryChangesSaved")
              else I18n.text("displayEditor.status.entrySaved")
            runCurrentSnapshotRefresh(MainWindowRefreshRequest.entryDisplayChanged(message))
        )
      case None =>
        onComplete(orderSaved)

  private def saveButtonEditorChanges(
      button: LocatedSubmenuButton,
      request: DisplayResourceEditorApplyRequest,
      onComplete: Boolean => Unit
  ): Unit =
    val generatedOrderUpdate =
      request.itemOrder.flatMap(order =>
        generatedButtonFor(button).map(generated => generated.button.copy(spec = generated.button.spec.copy(itemOrder = order)))
      )

    def saveDisplayOrFinish(orderSaved: Boolean): Unit =
      request.displayRequest match
        case Some(displayRequest) =>
          displayResourceEdits.save(
            displayRequest,
            onComplete,
            refreshAfterSave = () =>
              managedProjectUndoHistory = ManagedProjectUndoHistory.Empty
              val message =
                if orderSaved then I18n.text("displayEditor.status.buttonChangesSaved")
                else I18n.text("displayEditor.status.buttonSaved")
              runCurrentSnapshotRefresh(
                MainWindowRefreshRequest.menuButtonDisplayChanged(message, displayRequest.edits)
              )
          )
        case None =>
          onComplete(orderSaved)

    generatedOrderUpdate match
      case Some(updatedButton) =>
        saveGeneratedMenuButtonOrder(updatedButton, success => if success then saveDisplayOrFinish(orderSaved = true) else onComplete(false))
      case None =>
        val orderSaved = request.itemOrder.exists(stageButtonItemOrder(button, _))
        saveDisplayOrFinish(orderSaved)

  private def stageEntryItemOrder(row: EntryTableRow, itemOrder: Int): Boolean =
    snapshot match
      case None =>
        statusLabel.setText(I18n.text("status.noMenuSnapshot"))
        false
      case Some(_) =>
        val parentId = row.parentId
        val selectedRef = entryRef(row)
        val rowsForParent =
          distinctEntryRows(
            (menuScopeEntryRows ++ displayedEntryRows ++ draftDisplayRows.values.toVector)
              .filter(candidate => candidate.parentId == parentId)
          )
        val orderedRows =
          if rowsForParent.exists(candidate => ManagedMenuOperation.sameEntry(entryRef(candidate), selectedRef)) then rowsForParent
          else rowsForParent :+ row
        val orderValues =
          orderedRows.map { candidate =>
            if ManagedMenuOperation.sameEntry(entryRef(candidate), selectedRef) then itemOrder
            else effectiveEntryItemOrder(candidate)
          }
        val displayRow =
          row.copy(manualDraftOrderHint = Some(itemOrder), manualDraftOrderChanged = true)
        applyDraftChange(
          I18n.text("entryEdit.draft.editItemOrder"),
          Vector(displayRow),
          invalidateAnalysis = false
        ) { draft =>
          draft.reorder(parentId, orderedRows.map(entryRef), Set(selectedRef), orderValues)
        }
        true

  private def stageButtonItemOrder(button: LocatedSubmenuButton, itemOrder: Int): Boolean =
    snapshot match
      case None =>
        statusLabel.setText(I18n.text("status.noMenuSnapshot"))
        false
      case Some(value) =>
        val parentId =
          button.parentId match
            case Some(value) => value
            case None =>
              statusLabel.setText(I18n.text("buttonEdit.status.orderRequiresParent"))
              return false
        val selectedRef = MenuButtonRef.from(button)
        val children =
          currentTreeButtonChildren(value)
            .getOrElse(parentId, Vector.empty)
        val orderedButtons =
          if children.exists(candidate => MenuButtonRef.from(candidate) == selectedRef) then children
          else children :+ button
        val orderValues =
          orderedButtons.map { candidate =>
            if MenuButtonRef.from(candidate) == selectedRef then itemOrder
            else ButtonResourceEditSupport.effectiveItemOrder(candidate)
          }
        applyDraftChange(
          I18n.text("buttonEdit.draft.editItemOrder"),
          Vector.empty,
          invalidateAnalysis = false
        ) { draft =>
          draft.reorderButtons(parentId, orderedButtons.map(MenuButtonRef.from), Set(selectedRef), orderValues)
        }
        true

  private def effectiveEntryItemOrder(row: EntryTableRow): Int =
    row.draftOrderHint
      .orElse(row.itemOrder)
      .getOrElse(MenuDisplayOrdering.itemOrderDisplayDefault(row.itemKind).toInt)

  private def focusEntryDisplayEditor(row: EntryTableRow): Unit =
    if requestAllEntryEditorDisplayHydration(I18n.text("displayEditor.status.loadingEntryDisplay")) then
      entryBrowsing.deferEditor(row.parentId -> MenuEntryUiKeys.entryRef(row))
      statusLabel.setText(I18n.text("displayEditor.status.loadingBeforeEditor"))
      return
    val editorRow = rowWithFreshDisplay(row)
    entryTable.requestFocusInWindow()
    val modelIndex = displayedEntryRows.indexWhere(candidate => candidate.targetTgi == row.targetTgi && candidate.parentId == row.parentId)
    if modelIndex >= 0 then
      val viewIndex = entryTable.convertRowIndexToView(modelIndex)
      if viewIndex >= 0 then
        entryTable.setRowSelectionInterval(viewIndex, viewIndex)
        entryTable.scrollRectToVisible(entryTable.getCellRect(viewIndex, 0, true))
    updateEntryDetails()
    if EntryResourceEditSupport.canEdit(editorRow) then
      helpOnboarding.showIfNeeded(HelpTopicIds.DisplayResources)
      DisplayResourceEditorDialog(
        owner = frame,
        subject = EntryResourceEditSupport.subjectFor(editorRow).copy(details = entryDetailsText(editorRow)),
        managedEdit = EntryResourceEditSupport.currentEditFor(editorRow, currentResourceEdits),
        iconSources = () => currentIconSources,
        iconSourceContext = iconSourceContextWithVisibleEntryResults(
          IconBuilderSourceContext(
            menuId = Some(editorRow.parentId),
            sourcePath = editorRow.sourcePath,
            currentOwnerTgi = Some(editorRow.targetTgi)
          )
        ),
        buttonOverlayAssets = () => currentButtonOverlayAssets,
        menuButtonOverlayLabel = config.iconBuilder.menuButtonOverlayLabel,
        onMenuButtonOverlayAccepted = rememberMenuButtonOverlay,
        onApply = (request, complete) => saveEntryEditorChanges(editorRow, request, complete),
        onClear = _ => clearEntryDisplayResourceEdit(editorRow),
        onStatus = message => statusLabel.setText(message),
        openFileReference = openDetailFileReference,
        resolveFileTarget = resolveDetailFileTarget
      ).showDialog()
    else
      statusLabel.setText(EntryResourceEditSupport.editBlockReason(editorRow).getOrElse(I18n.text("displayEditor.status.selectedEntryCannotBeEdited")))

  private def rowWithFreshDisplay(row: EntryTableRow): EntryTableRow =
    val key = EntryDisplayKey(row.itemKind, row.targetTgi)
    val scopes = Vector(entryScopeParent, Some(row.parentId), None).distinct
    scopes.iterator
      .flatMap(scope => targetAnalysisSession.cache.visible(scope).flatMap(_.entryDisplays.displaysByKey.get(key)))
      .nextOption()
      .map(row.withDisplay)
      .getOrElse(row)

  private def focusMenuButtonDisplayEditor(button: LocatedSubmenuButton): Unit =
    snapshot match
      case None =>
        statusLabel.setText(I18n.text("status.noMenuSnapshot"))
      case Some(value) =>
        if ButtonResourceEditSupport.canEdit(button) then
          val label = buttonBaseLabel(value, button)
          val subject =
            ButtonResourceEditSupport.subjectFor(
              button,
              label,
              buttonText(value, button),
              buttonIcon(value, button),
              detailsFor(MenuTreePayload.button(buttonLabel(value, button), button))
            ).copy(title = buttonLabel(value, button))
          helpOnboarding.showIfNeeded(HelpTopicIds.DisplayResources)
          DisplayResourceEditorDialog(
            owner = frame,
            subject = subject,
            managedEdit = ButtonResourceEditSupport.currentEditFor(button, label, currentResourceEdits),
            iconSources = () => currentIconSources,
            iconSourceContext = iconSourceContextWithVisibleEntryResults(IconBuilderSourceContext.forMenuButton(button)),
            buttonOverlayAssets = () => currentButtonOverlayAssets,
            menuButtonOverlayLabel = config.iconBuilder.menuButtonOverlayLabel,
            onMenuButtonOverlayAccepted = rememberMenuButtonOverlay,
            onApply = (request, complete) => saveButtonEditorChanges(button, request, complete),
            onClear = _ => clearButtonDisplayResourceEdit(button),
            onStatus = message => statusLabel.setText(message),
            openFileReference = openDetailFileReference,
            resolveFileTarget = resolveDetailFileTarget
          ).showDialog()
        else
          statusLabel.setText(ButtonResourceEditSupport.editBlockReason(button).getOrElse(I18n.text("displayEditor.status.selectedButtonCannotBeEdited")))

  private def createGeneratedMenuButton(parentId: String): Unit =
    EntryEditTargetRules.canAcceptMenuButtons(parentId) match
      case Left(message) =>
        statusLabel.setText(message)
        return
      case Right(()) =>
        ()
    snapshot match
      case None =>
        statusLabel.setText(I18n.text("status.noMenuSnapshot"))
      case Some(value) =>
        Hex.parseU32(parentId) match
          case Left(reason) =>
            statusLabel.setText(I18n.text("generatedButton.status.invalidParentButtonId", reason))
          case Right(parentIdValue) =>
            helpOnboarding.showIfNeeded(HelpTopicIds.Buttons)
            val selectParentAfterCreate =
              GeneratedMenuButtonPostCreateSelection.selectParentAfterCreate(
                parentId,
                selectedTreeParentId,
                currentEntryParent
              )
            val dialog = GeneratedMenuButtonCreateDialog(
              owner = frame,
              parentId = parentIdValue,
              parentLabel = buttonLabelForParent(value, parentId),
              defaultItemOrder = defaultGeneratedButtonItemOrder(parentId),
              iconSources = () => currentIconSources,
              iconSourceContext = iconSourceContextWithVisibleEntryResults(
                IconBuilderSourceContext(
                  menuId = Some(parentId),
                  sourcePath = sourcePathForParent(value, parentId),
                  defaultFilters = Set(IconBuilderSourceFilter.EntriesInMenu)
                )
              ),
              buttonOverlayAssets = () => currentButtonOverlayAssets,
              menuButtonOverlayLabel = config.iconBuilder.menuButtonOverlayLabel,
              onMenuButtonOverlayAccepted = rememberMenuButtonOverlay,
              onStatus = message => statusLabel.setText(message)
            )
            dialog.showDialog().foreach { spec =>
              val button = GeneratedMenuButton.allocate(spec, GeneratedMenuButtonUiSupport.reservations(value, currentGeneratedButtons))
              saveGeneratedMenuButton(
                button,
                selectTreeParentId = selectParentAfterCreate
              )
            }

  private lazy val generatedMenuButtonCommands = GeneratedMenuButtonCommands[MenuBuilderSnapshot](managedProjects,
    () => managedAutosave.cancelPendingAndAwait(),
    new GeneratedMenuButtonCommands.View[MenuBuilderSnapshot]:
      def beginCreate(message: String): Option[String] => Unit =
        val operation = mainBusy.begin(message)
        done => done match
          case Some(message) => operation.finish(message)
          case None => operation.finish()
      def acceptSaved(load: ManagedProjectLoad, originalCurrent: () => Boolean): Option[() => Boolean] =
        if !originalCurrent() || !managedProjects.isCurrentLoad(load) then None
        else
          managedProjectUndoHistory = ManagedProjectUndoHistory.Empty
          draftReplacesManagedSession = false
          Some(captureManagedProjectHostCurrent())
      def refresh(value: MenuBuilderSnapshot, request: MainWindowRefreshRequest): Unit = runMainWindowRefresh(value, request)
      def showFailure(message: String, title: String): Unit =
        JOptionPane.showMessageDialog(frame, message, title, JOptionPane.WARNING_MESSAGE),
    logger)

  private def saveGeneratedMenuButton(button: GeneratedMenuButton, selectTreeParentId: Option[String]): Unit =
    snapshot match
      case None => statusLabel.setText(I18n.text("status.noMenuSnapshot"))
      case Some(value) => generatedMenuButtonCommands.create(GeneratedMenuButtonCommands.Input(
        value, button, currentDraft(value), draftReplacesManagedSession, selectTreeParentId, captureManagedProjectHostCurrent()))

  private def saveGeneratedMenuButtonOrder(button: GeneratedMenuButton, onComplete: Boolean => Unit): Unit =
    snapshot match
      case None =>
        statusLabel.setText(I18n.text("status.noMenuSnapshot"))
        onComplete(false)
      case Some(value) => generatedMenuButtonCommands.saveOrder(GeneratedMenuButtonCommands.Input(
        value, button, currentDraft(value), draftReplacesManagedSession, Some(button.buttonIdHex), captureManagedProjectHostCurrent()), onComplete)

  private def defaultGeneratedButtonItemOrder(parentId: String): Int =
    GeneratedMenuButton.defaultItemOrderForManagedSiblings(
      currentGeneratedButtons
        .map(_.button)
        .filter(button => Hex.u32(button.spec.parentId) == parentId)
    )

  private def refreshMenuTreeAfterButtonEdit(
      selectParentId: Option[String] = None,
      expandParentId: Option[String] = None,
      renderEntriesOnSelection: Boolean = true
  ): Unit =
    snapshot.foreach(value =>
      renderTree(
        value,
        selectParentOverride = selectParentId,
        expandParentOverride = expandParentId,
        renderEntriesOnSelection = renderEntriesOnSelection
      )
    )

  private def menuButtonResourceTarget(button: LocatedSubmenuButton): DisplayResourceTarget =
    val label = snapshot.map(buttonBaseLabel(_, button)).getOrElse(button.definition.displayId)
    ButtonResourceEditSupport.targetFor(button, label)

  private def clearButtonDisplayResourceEdit(button: LocatedSubmenuButton): Unit =
    displayResourceEdits.clear(
      target = menuButtonResourceTarget(button),
      successMessage = I18n.text("displayEditor.status.buttonEditCleared"),
      emptyMessage = I18n.text("displayEditor.status.noManagedDisplayEdit"),
      onCleared = (value, result, message) => onManagedChangesRemoved(value, result, Some(message))
    )

  private def clearEntryDisplayResourceEdit(row: EntryTableRow): Unit =
    displayResourceEdits.clear(
      target = EntryResourceEditSupport.targetFor(row),
      successMessage = I18n.text("displayEditor.status.entryEditCleared"),
      emptyMessage = I18n.text("displayEditor.status.noManagedDisplayEdit"),
      onCleared = (value, result, message) => onManagedChangesRemoved(value, result, Some(message))
    )

  private def canCreateGeneratedEntryAlias(row: EntryTableRow): Boolean =
    snapshot.nonEmpty &&
      currentEntryParent.exists(EntryEditTargetRules.acceptsEntries) &&
      row.itemKind != PatchedItemKind.Unknown &&
      sourceExemplarFileForAlias(row).exists(Files.isRegularFile(_))

  private def createGeneratedEntryAlias(row: EntryTableRow): Unit =
    (snapshot, currentEntryParent) match
      case (None, _) =>
        statusLabel.setText(I18n.text("status.noMenuSnapshot"))
      case (_, None) =>
        statusLabel.setText(I18n.text("entryEdit.status.aliasRequiresMenu"))
      case (Some(_), Some(parentId)) =>
        EntryEditTargetRules.canAcceptEntries(parentId) match
          case Left(message) =>
            statusLabel.setText(message)
          case Right(()) if row.itemKind == PatchedItemKind.Unknown =>
            statusLabel.setText(I18n.text("entryEdit.status.aliasUnsupportedKind"))
          case Right(()) =>
            sourceExemplarFileForAlias(row) match
              case None =>
                statusLabel.setText(I18n.text("entryEdit.status.aliasSourceUnavailable"))
              case Some(sourceFile) if !Files.isRegularFile(sourceFile) =>
                statusLabel.setText(I18n.text("entryEdit.status.aliasSourceUnavailable"))
              case Some(sourceFile) =>
                Hex.parseU32(parentId) match
                  case Left(reason) =>
                    statusLabel.setText(I18n.text("entryEdit.status.aliasInvalidParent", reason))
                  case Right(parentIdValue) =>
                    saveGeneratedEntryAlias(row, sourceFile, parentId, parentIdValue)

  private def sourceExemplarFileForAlias(row: EntryTableRow): Option[Path] =
    val resolvedVanillaSource =
      for
        value <- snapshot
        vanilla <- row.vanillaEntry
        path <- EntrySourceLocation.fromPath(vanilla.sourceFile, value).absolutePath
      yield path
    entrySourceLocation(row)
      .flatMap(_.absolutePath)
      .orElse(resolvedVanillaSource)
      .orElse(row.exemplarSourcePath.filter(_.isAbsolute))
      .orElse(row.vanillaEntry.map(_.sourceFile).filter(_.isAbsolute))
      .orElse(row.sourcePath.filter(_.isAbsolute))
      .filterNot(MenuEntryUiKeys.isDraftPatchFile)
      .map(_.toAbsolutePath.normalize())

  private def turnExportRowsIntoAliases(
      rows: Vector[ExportPreviewRow],
      continueWriteAfterRefresh: Boolean = false
  ): Unit =
    val convertibleRows = rows.filter(ExportWriteFailureRepair.canTurnIntoAlias).distinctBy(_.target.key)
    if convertibleRows.isEmpty then
      statusLabel.setText(I18n.text("export.alias.status.noneConvertible"))
      return
    snapshot match
      case None =>
        statusLabel.setText(I18n.text("status.noMenuSnapshot"))
      case Some(value) =>
        val capturedDraft = currentDraft(value)
        val replaceCurrentSession = draftReplacesManagedSession
        val aliasSourceRows = (displayedEntryRows ++ menuScopeEntryRows ++ draftDisplayRows.values).toVector
        val generatedButtons = currentGeneratedButtons.map(_.button)
        val generatedAliases = currentGeneratedAliases
        exportAliasConversionCommands.convert(ExportAliasConversionCommands.Input(
          value, capturedDraft, replaceCurrentSession,
          () => buildExportAliasConversion(value, convertibleRows, aliasSourceRows, generatedButtons, generatedAliases),
          continueWriteAfterRefresh, captureManagedProjectHostCurrent()))

  private lazy val exportAliasConversionCommands = ExportAliasConversionCommands[MenuBuilderSnapshot, EntryTableRow](managedProjects,
    () => managedAutosave.cancelPendingAndAwait(),
    new ExportAliasConversionCommands.View[MenuBuilderSnapshot, EntryTableRow]:
      def begin(message: String): Option[String] => Unit =
        val operation = mainBusy.begin(message)
        done => done match
          case Some(message) => operation.finish(message)
          case None => operation.finish()
      def accept(value: MenuBuilderSnapshot, completed: ExportAliasConversionCommands.Completed[EntryTableRow],
          originalCurrent: () => Boolean, sessionCurrent: () => Boolean): Option[() => Boolean] =
        if !originalCurrent() then None
        else
          completed.prepared.fallbackRows.foreach { case (entry, row) =>
            draftDisplayRows = draftDisplayRows + (entry -> row)
          }
          managedProjectUndoHistory = managedProjectUndoHistory.record(completed.result.previousProject)
          draftReplacesManagedSession = false
          entryDraftState.clearHistory()
          val hostCurrent = captureManagedProjectHostCurrent()
          val current = () => hostCurrent() && sessionCurrent()
          if !current() then None
          else
            val nextDraft = rebuildSavedDraft(value)
            if !current() then None
            else
              editDraft = Some(nextDraft)
              val nextHostCurrent = captureManagedProjectHostCurrent()
              val nextCurrent = () => nextHostCurrent() && sessionCurrent()
              if nextCurrent() then retainDraftDisplayRows(nextDraft)
              Some(nextCurrent)
      def isOpen: Boolean = !closeStarted
      def treeFiltersActive: Boolean = hasActiveTreeFilter
      def refresh(value: MenuBuilderSnapshot, request: MainWindowRefreshRequest,
          onPublishedPlan: Option[MenuExportPlan => Unit]): Unit =
        runMainWindowRefresh(value, request, onPublishedExportPlan = onPublishedPlan)
      def write(plan: MenuExportPlan): Unit = writeExport(plan, cachedSnapshotSafetyConfirmed = true)
      def showFailure(message: String, title: String): Unit =
        JOptionPane.showMessageDialog(frame, message, title, JOptionPane.WARNING_MESSAGE),
    logger)

  private def buildExportAliasConversion(
      value: MenuBuilderSnapshot,
      rows: Vector[ExportPreviewRow],
      availableRows: Vector[EntryTableRow],
      generatedButtons: Vector[GeneratedMenuButton],
      generatedAliases: Vector[ManagedGeneratedEntryAlias]
  ): Either[String, ExportAliasConversionCommands.Prepared[EntryTableRow]] =
    val candidates = rows.flatMap(row => GeneratedEntryAliasConversionSupport.aliasParentIds(row).map(parentId => row -> parentId))
    val sourceRows =
      candidates
        .flatMap((row, _) => sourceRowForAlias(row.target.key.entry, availableRows).map(row.target.key.entry -> _))
        .toMap
    val sourceFiles =
      candidates
        .map { (row, _) =>
          val entry = row.target.key.entry
          entry -> sourceFileForAlias(value, entry, sourceRows.get(entry))
        }
        .toMap
    val missingSource = sourceFiles.collectFirst:
      case (entry, None) => entry
    missingSource match
      case Some(entry) =>
        Left(I18n.text("export.alias.status.sourceUnavailable", exportEntryLabel(entry)))
      case None =>
        val parsedCandidates =
          candidates.map: (row, parentId) =>
            Hex.parseU32(parentId) match
              case Left(reason) =>
                Left(I18n.text("entryEdit.status.aliasInvalidParent", reason))
              case Right(parentValue) =>
                Right((row, parentId, parentValue, sourceFiles(row.target.key.entry).get))
        parsedCandidates.collectFirst { case Left(message) => message } match
          case Some(message) =>
            Left(message)
          case None =>
            var reservations =
              GeneratedEntryAliasUiSupport.reservations(value, generatedButtons, generatedAliases)
            val aliasesAndFallbacks =
              parsedCandidates.collect:
                case Right((row, parentId, parentValue, sourceFile)) =>
                  val sourceEntryOrdinal =
                    sourceRows.get(row.target.key.entry).flatMap(sourceRow => sourceEntryOrdinalForAlias(value, sourceRow, sourceFile))
                  val alias = GeneratedEntryAlias.allocate(
                    GeneratedEntryAliasSpec(
                      sourceEntry = row.target.key.entry,
                      sourceFile = sourceFile,
                      targetParentId = parentValue,
                      itemOrder = row.target.orderHints.find(_.parentId == parentId).map(_.order).orElse(row.target.desiredItemOrder).orElse(row.target.baseItemOrder),
                      labelHint = row.entryLabel,
                      seed = Some(
                        Vector(
                          row.target.key.entry.targetTgi.display,
                          sourceFile.toString,
                          sourceEntryOrdinal.map(_.toString).getOrElse(""),
                          parentId,
                          row.entryLabel
                        ).mkString("|")
                      ),
                      sourceEntryOrdinal = sourceEntryOrdinal
                    ),
                    reservations
                  )
                  reservations = GeneratedEntryAliasReservations(reservations.tgis + alias.entryTgi)
                  val fallback = sourceRows.get(row.target.key.entry).map(sourceRow => alias.entryRef -> generatedAliasFallbackRow(sourceRow, alias, parentId))
                  alias -> fallback
            Right(
              ExportAliasConversionCommands.Prepared(
                copyRemovals = GeneratedEntryAliasConversionSupport.copyRemovalScopes(rows),
                aliases = aliasesAndFallbacks.map(_._1),
                fallbackRows = aliasesAndFallbacks.flatMap(_._2)
              )
            )

  private def sourceRowForAlias(entry: MenuEntryRef, availableRows: Vector[EntryTableRow]): Option[EntryTableRow] =
    availableRows.find(row => ManagedMenuOperation.sameEntry(entryRef(row), entry))

  private def sourceFileForAlias(value: MenuBuilderSnapshot, entry: MenuEntryRef, sourceRow: Option[EntryTableRow]): Option[Path] =
    lazy val core = coreAnalysis(value)
    val result =
      GeneratedEntryAliasSourceLookup.sourceFile(
        targetTgi = entry.targetTgi,
        sourceRowPath = sourceRow.flatMap(sourceExemplarFileForAlias),
        metadataLookup = value.loadedMenuMetadata.map(_.pluginTgiIndex),
        currentLookup = currentPluginAnalysis(value).map(_.tgiIndex),
        coreLookup = () => Some(core.tgiIndex),
        loadPluginLookup = () =>
          Some(pluginAnalysis(value, core, message => logger.fine(s"Alias source lookup: $message")).tgiIndex)
      )
    if result.path.isEmpty then
      logger.warning(s"Alias source unavailable for ${entry.targetTgi.display}; ${result.summary}")
    result.path

  private def saveGeneratedEntryAlias(
      row: EntryTableRow,
      sourceFile: Path,
      parentId: String,
      parentIdValue: Int
  ): Unit =
    snapshot match
      case None =>
        statusLabel.setText(I18n.text("status.noMenuSnapshot"))
      case Some(value) =>
        val sourceEntryOrdinal = sourceEntryOrdinalForAlias(value, row, sourceFile)
        val spec = GeneratedEntryAliasSpec(
          sourceEntry = entryRef(row),
          sourceFile = sourceFile,
          targetParentId = parentIdValue,
          itemOrder = row.draftOrderHint.orElse(row.itemOrder),
          labelHint = row.displayLabel,
          seed = Some(
            Vector(
              row.targetTgi.display,
              sourceFile.toString,
              sourceEntryOrdinal.map(_.toString).getOrElse(""),
              parentId,
              row.displayLabel
            ).mkString("|")
          ),
          sourceEntryOrdinal = sourceEntryOrdinal
        )
        val alias = GeneratedEntryAlias.allocate(
          spec,
          GeneratedEntryAliasUiSupport.reservations(value, currentGeneratedButtons.map(_.button), currentGeneratedAliases)
        )
        val capturedDraft = currentDraft(value)
        val replaceCurrentSession = draftReplacesManagedSession
        val fallbackRow = generatedAliasFallbackRow(row, alias, parentId)
        generatedEntryAliasCommands.save(GeneratedEntryAliasCommands.Input(
          value, alias, capturedDraft, replaceCurrentSession, fallbackRow, captureManagedProjectHostCurrent()))

  private lazy val generatedEntryAliasCommands = GeneratedEntryAliasCommands[MenuBuilderSnapshot, EntryTableRow](managedProjects,
    () => managedAutosave.cancelPendingAndAwait(),
    new GeneratedEntryAliasCommands.View[MenuBuilderSnapshot, EntryTableRow]:
      def begin(message: String): Option[String] => Unit =
        val operation = mainBusy.begin(message)
        done => done match
          case Some(message) => operation.finish(message)
          case None => operation.finish()
      def acceptSaved(alias: GeneratedEntryAlias, load: ManagedProjectLoad, fallback: EntryTableRow,
          originalCurrent: () => Boolean): Option[() => Boolean] =
        if !originalCurrent() || !managedProjects.isCurrentLoad(load) then None
        else
          managedProjectUndoHistory = ManagedProjectUndoHistory.Empty
          draftReplacesManagedSession = false
          draftDisplayRows = draftDisplayRows + (alias.entryRef -> fallback)
          Some(captureManagedProjectHostCurrent())
      def treeFiltersActive: Boolean = hasActiveTreeFilter
      def refresh(value: MenuBuilderSnapshot, request: MainWindowRefreshRequest): Unit = runMainWindowRefresh(value, request)
      def showFailure(message: String, title: String): Unit =
        JOptionPane.showMessageDialog(frame, message, title, JOptionPane.WARNING_MESSAGE),
    logger)

  private def sourceEntryOrdinalForAlias(value: MenuBuilderSnapshot, row: EntryTableRow, sourceFile: Path): Option[Int] =
    row.vanillaEntry.flatMap { entry =>
      EntrySourceLocation
        .fromPath(entry.sourceFile, value)
        .absolutePath
        .filter(path => samePath(path, sourceFile))
        .map(_ => entry.entryOrdinal)
    }

  private def generatedAliasFallbackRow(row: EntryTableRow, alias: GeneratedEntryAlias, parentId: String): EntryTableRow =
    val draftAssignment = ch.jevans.sc4menu.menu.DraftMenuAssignment(
      parentId = parentId,
      entry = alias.entryRef,
      state = ch.jevans.sc4menu.menu.DraftAssignmentState.Added,
      sourcePatchFile = Some(MenuEntryUiKeys.DraftPatchFile),
      orderHint = row.draftOrderHint.orElse(row.itemOrder),
      orderChanged = row.draftOrderHint.orElse(row.itemOrder).nonEmpty
    )
    row.copy(
      parentId = parentId,
      menuLabel = exportParentLabel(parentId),
      targetTgi = alias.entryTgi,
      displayBinding = None,
      sourceLabel = I18n.text("entryEdit.source.generatedAlias"),
      patchAssignment = None,
      vanillaEntry = None,
      draftAssignment = Some(draftAssignment),
      manualDraftOrderHint = None,
      manualDraftOrderChanged = false,
      draftSourcePlaceholder = false,
      relatedFloraTargets = Vector.empty,
      relatedFloraHiddenRows = 0,
      managedOutputState = None
    )

  private def currentPreviewDraft(value: MenuBuilderSnapshot, draft: MenuEditDraft): MenuEditDraft =
    currentPreviewDraftAndChangeCount(value, draft, managedProjects.current)._1

  private def currentPreviewDraftAndChangeCount(
      value: MenuBuilderSnapshot,
      draft: MenuEditDraft,
      managedLoad: Option[ManagedProjectLoad]
  ): (MenuEditDraft, Int) =
    exportPreviewRefreshCache.previewDraft(value, draft, managedLoad, draftReplacesManagedSession) {
      managedProjects.previewDraft(value.assignmentIndex, draft, replaceCurrentSession = draftReplacesManagedSession) ->
        managedProjects.previewChangeCount(draft, replaceCurrentSession = draftReplacesManagedSession)
    }

  private def captureManagedOutputRows(
      value: MenuBuilderSnapshot,
      draft: MenuEditDraft,
      previewDraft: => MenuEditDraft,
      resources: Vector[ManagedDisplayResourceEdit],
      forPaste: Boolean = false
  ): ManagedOutputRowsPreparation =
    lazy val preview = previewDraft
    val load = managedProjects.current
    val outputFolder = config.outputFolder
    val pluginsFolder = config.pluginsFolder
    val generation = targetAnalysisSession.generation
    val outputFiles = load.toVector.flatMap(current => ManagedOutputPath.resolveAll(current.project, outputFolder))
    val hasOutput = outputFiles.nonEmpty
    def flora = if hasOutput then exportFloraCycleIndex else None
    def implicitSources = CapturedManagedOutputUiState.ImplicitSources(currentImplicitExportEntries(value),
      coreAnalysisCache, currentPluginAnalysis(value), targetAnalysisSession.cache.visible(None).filter(_.complete).map(_.vanillaEntries))
    val sources = if hasOutput then implicitSources else CapturedManagedOutputUiState.emptyPreparation.implicitSources
    val capturedFlora = flora
    val cachedPlan = if !hasOutput then None else exportPlanCacheLock.synchronized {
      cachedEntryExportPlan.filter(cached => sameSnapshot(cached.snapshot, value))
        .map(cached => CapturedManagedOutputUiState.ResolvedPlan(cached.baseState, cached.operations, cached.plan))
    }
    val prepared = if outputFiles.isEmpty then CapturedManagedOutputUiState.emptyPreparation else
      CapturedManagedOutputUiState.prepare(ManagedOutputPath.matcher(outputFiles, pluginsFolder),
        if forPaste then 0 else managedOutputUiStateSignature(outputFiles, preview), preview,
        () => if preview.base.asInstanceOf[AnyRef] eq value.assignmentIndex.asInstanceOf[AnyRef] then value.menuExportBaseState
          else MenuExportBaseState.fromIndex(preview.base),
        sources, capturedFlora, cachedPlan)
    val captured = ManagedOutputRowsContext(value, generation, draft, resources, load, outputFolder, pluginsFolder,
      draftReplacesManagedSession, capturedFlora, sources)
    new ManagedOutputRowsPreparation(prepared,
      () => if forPaste && !hasOutput then !closeStarted else !closeStarted && snapshot.exists(sameSnapshot(_, value)) && captured.matches(
        ManagedOutputRowsContext(value, targetAnalysisSession.generation, currentDraft(value), currentResourceEdits,
          managedProjects.current, config.outputFolder, config.pluginsFolder, draftReplacesManagedSession,
          flora, if hasOutput then implicitSources else sources)),
      resolved =>
        exportPlanCacheLock.synchronized {
          cachedEntryExportPlan = Some(CachedEntryExportPlan(value, resolved.operations, resolved.base, resolved.plan))
        }
        if sources.cached.isEmpty && sources.core.nonEmpty && sources.plugin.nonEmpty then
          sources.resolvedEntries.foreach { entries =>
            val plugin = sources.plugin.get
            implicitExportEntriesCache = Some(CachedImplicitExportEntries(value, entries, plugin.tgiIndex, plugin.floraCycleIndex))
          }
    )

  private def managedOutputUiState(value: MenuBuilderSnapshot, previewDraft: MenuEditDraft): ManagedOutputUiState =
    managedProjects.current match
      case None =>
        ManagedOutputUiState.Empty
      case Some(load) =>
        val outputFiles = ManagedOutputPath.resolveAll(load.project, config.outputFolder)
        if outputFiles.isEmpty then ManagedOutputUiState.Empty
        else
          ManagedOutputUiState.deferred(
            outputMatcher = ManagedOutputPath.matcher(outputFiles, config.pluginsFolder),
            signature = managedOutputUiStateSignature(outputFiles, previewDraft)
          ) {
            MenuExportGeneratedTargetKey.forManagedOutputPlan(
              cachedSnapshotExportPlan(value, previewDraft),
              exportFloraCycleIndex
            )
          }

  private def managedOutputUiStateSignature(outputFiles: Vector[Path], previewDraft: MenuEditDraft): Int =
    31 * outputFiles.map(path => path.toAbsolutePath.normalize().toString).## +
      MenuExportDraftScope.entryOperations(previewDraft).##

  private def unmanagedAssignmentIndex(value: MenuBuilderSnapshot): Option[MenuAssignmentIndex] =
    unmanagedAssignmentIndex(value, managedProjects.current)

  private def unmanagedAssignmentIndex(
      value: MenuBuilderSnapshot,
      managedLoad: Option[ManagedProjectLoad],
      outputFolder: Path = config.outputFolder,
      pluginsFolder: Path = config.pluginsFolder
  ): Option[MenuAssignmentIndex] =
    exportPreviewRefreshCache.unmanagedAssignmentIndex(value, managedLoad.map(_.project), outputFolder, pluginsFolder) {
      ManagedOutputBaseline.unmanagedAssignmentIndex(
        value.submenuFacts,
        managedLoad.map(_.project),
        outputFolder,
        pluginsFolder
      )
    }

  private def exportEntryLabel(entry: MenuEntryRef): String =
    draftDisplayRows
      .get(entry)
      .map(_.entryLabel)
      .orElse(currentGeneratedAliases.find(_.alias.entryRef == entry).map(_.label))
      .orElse(exportPreviewDisplayController.labelFor(entry))
      .orElse(cachedEntryName(entry))
      .getOrElse(entry.targetTgi.display)

  private def cachedEntryName(entry: MenuEntryRef): Option[String] =
    val key = EntryDisplayKey(entry.itemKind, entry.targetTgi)
    (targetAnalysisSession.cache.visible(None).toVector ++ targetAnalysisSession.current.toVector).iterator
      .flatMap(_.entryDisplays.displaysByKey.get(key).flatMap(_.name))
      .nextOption()

  private def exportParentLabel(parentId: String): String =
    snapshot
      .map(value => parentLabelResolver(value, currentResourceEdits)(parentId))
      .getOrElse(parentId)

  private def exportButtonLabel(value: MenuBuilderSnapshot, target: MenuButtonExportTargetPlan): String =
    exportButtonLabel(value, target, currentResourceEdits, currentGeneratedButtons)

  private def exportButtonLabel(
      value: MenuBuilderSnapshot,
      target: MenuButtonExportTargetPlan,
      resourceEdits: Vector[ManagedDisplayResourceEdit],
      generatedButtons: Vector[ManagedGeneratedMenuButton]
  ): String =
    value.topology.buttons
      .find(button => button.definition.entryTgi == target.targetTgi)
      .map(button => buttonLabel(value, button, resourceEdits, generatedButtons))
      .getOrElse(target.buttonId.getOrElse(target.targetTgi.display))

  private def managedChangeCount: Int =
    managedProjects.current.map(_.project.changes.count(_.enabled)).getOrElse(0)

  private def ensureExportPreviewDisplayResolution(
      value: MenuBuilderSnapshot,
      plan: MenuExportPlan
  ): Boolean =
    val keys =
      plan.targets
        .map(target => EntryDisplayKey(target.key.itemKind, target.key.target.exemplarTgi))
        .distinct
    val priorityEntries = exportPreviewPanel.visibleEntriesForLabelResolution
    val priorityKeys = priorityEntries.map(entry => EntryDisplayKey(entry.itemKind, entry.targetTgi)).distinct
    val priorityKeySet = priorityKeys.toSet
    if exportPreviewDisplayController.needsResolution(plan) then
      pluginManifestValidation.yieldToForegroundWork("export preview label resolution")
    exportPreviewDisplayController.ensure(plan) { (publish, publishPartial, isCancelled) =>
      def cancelIfRequested(): Unit =
        if isCancelled() then throw CancellationException("Export preview display resolution cancelled")

      def resolveNames(requestedKeys: Vector[EntryDisplayKey], plugin: PluginVanillaAnalysis): EntryDisplayResolutionBuild =
        EntryDisplayResolver.resolveKeysWithTimings(
          requestedKeys,
          plugin.tgiIndex,
          plugin.lotBindingIndex,
          entryDisplayResourceCache,
          Map.empty,
          EntryDisplayResolveOptions.NamesOnly,
          cancelIfRequested
        )

      publish(I18n.text("export.status.resolvingPreviewNamesFromIndexes"))
      val core = coreAnalysis(value)
      cancelIfRequested()
      currentPluginAnalysis(value)
        .orElse(
          loadImplicitExportPluginAnalysisFromGraphCache(
            value,
            core,
            message => publish(I18n.text("export.status.resolvingPreviewNamesWithMessage", message))
          )
        )
        .map { plugin =>
          cancelIfRequested()
          if priorityKeys.nonEmpty then
            val priority = resolveNames(priorityKeys, plugin)
            logger.info(
              s"Resolved priority export preview labels; keys=${priorityKeys.size}; " +
                s"topPhases=${PerformanceTiming.formatTopSpans(priority.phaseTimings)}"
            )
            publishPartial(ExportPreviewDisplayResolution.fromDisplays(plan, priority.resolution))
          cancelIfRequested()
          val remainingKeys = keys.filterNot(priorityKeySet)
          val remaining = resolveNames(remainingKeys, plugin)
          logger.info(
            s"Resolved remaining export preview labels; keys=${remainingKeys.size}; " +
              s"topPhases=${PerformanceTiming.formatTopSpans(remaining.phaseTimings)}"
          )
          ExportPreviewDisplayResolution.fromDisplays(plan, remaining.resolution)
        }
        .getOrElse {
          logger.fine("Skipped export preview display resolution because plugin graph data is not available")
          ExportPreviewDisplayResolution.withSignature(plan)
        }
    }

  private def selectedTreeParentId: Option[String] =
    snapshot.flatMap(_ => Option(tree.getSelectionPath).flatMap(parentIdForTreePath))

  private def selectedTreeButton: Option[LocatedSubmenuButton] =
    Option(tree.getSelectionPath).flatMap(buttonForTreePath)

  private def buttonForTreePath(path: TreePath): Option[LocatedSubmenuButton] =
    payloadForTreePath(path).flatMap(_.button)

  private def parentIdForTreePath(path: TreePath): Option[String] =
    payloadForTreePath(path).flatMap(_.parentId)

  private def menuReviewTargetsForParent(
      parentId: String,
      draft: MenuEditDraft,
      implicitEntries: VanillaMenuEntryIndex,
      suppressedImplicitTargets: Set[MenuRelationshipSemantics.TargetKey]
  ): Vector[MenuEntryRef] =
    val explicitTargets =
      draft
        .visibleAssignmentsForParent(parentId)
        .map(assignment => MenuRelationshipSemantics.displayEntryRef(assignment.entry))
    val implicitTargets =
      implicitEntries
        .entriesForParent(parentId)
        .iterator
        .map(entry => MenuRelationshipSemantics.displayEntryRef(MenuEntryUiKeys.entryRef(entry.itemKind, entry.targetTgi)))
        .filterNot(entry => suppressedImplicitTargets.contains(MenuRelationshipSemantics.targetKey(entry)))
        .toVector
    (explicitTargets ++ implicitTargets).distinct

  private def payloadForTreePath(path: TreePath): Option[MenuTreePayload] =
    path.getLastPathComponent match
      case node: DefaultMutableTreeNode =>
        node.getUserObject match
          case payload: MenuTreePayload => Some(payload)
          case _                        => None
      case _ => None

  private def prepareTreePopupRows(parentId: Option[String], path: Option[TreePath]): MenuScopeRowsPreparation =
    snapshot.map { value =>
      val draft = currentDraft(value)
      val resources = currentResourceEdits
      val project = managedProjects.current
      val health = latestManagedHealth
      val replacesSession = draftReplacesManagedSession
      val flora = exportFloraCycleIndex
      val generation = targetAnalysisSession.generation
      val sources = CapturedManagedOutputUiState.ImplicitSources(currentImplicitExportEntries(value),
        coreAnalysisCache, currentPluginAnalysis(value), targetAnalysisSession.cache.visible(None).filter(_.complete).map(_.vanillaEntries))
      var expectedImplicit = sources.cached
      var expectedRowsRevision = entryRowsBaseCache.revision
      val capturedRows = menuScopeEntryRows
      val capturedParent = currentEntryParent
      val reviewParents: () => Vector[String] = path match
        case Some(target) => parentIdForTreePath(target) match
          case Some(root) =>
            val children = currentTreeScope(value, draft, resources).overlay.childrenByParentId
            () => EntrySubtreeReviewSupport.subtreeParentIds(root, parent => children.getOrElse(parent, Vector.empty).flatMap(_.id))
          case None =>
            val captured = EntrySubtreeReviewSupport.subtreeParentIds(target)
            () => captured
        case None => () => Vector.empty
      val reviews = project.map(load => ManagedEntryLocationReviewIndex(load.project.locationReviews))
        .getOrElse(ManagedEntryLocationReviewIndex.Empty)
      val suppressed = MenuRelationshipSemantics.explicitRelationshipTargets(draft)
      val rows = parentId.map { parent =>
        val cached = menuScopeEntryRows.filter(_.parentId == parent)
        if cached.nonEmpty || currentEntryParent.contains(parent) then MenuScopeRowsPreparation.ready(cached)
        else captureMenuScopeRows(value, parent, sources)
      }.getOrElse(MenuScopeRowsPreparation.ready(Vector.empty))
      def sameReference[A <: AnyRef](left: Option[A], right: Option[A]): Boolean = (left, right) match
        case (Some(l), Some(r)) => l eq r
        case (None, None) => true
        case _ => false
      def current: Boolean = !closeStarted && snapshot.exists(sameSnapshot(_, value)) &&
        targetAnalysisSession.generation == generation && currentDraft(value) == draft && currentResourceEdits == resources &&
        (menuScopeEntryRows eq capturedRows) && currentEntryParent == capturedParent && entryRowsBaseCache.revision == expectedRowsRevision &&
        sameReference(managedProjects.current, project) && (latestManagedHealth eq health) && draftReplacesManagedSession == replacesSession &&
        sameReference(exportFloraCycleIndex, flora) && sameReference(currentImplicitExportEntries(value), expectedImplicit) &&
        sameReference(coreAnalysisCache, sources.core) && sameReference(currentPluginAnalysis(value), sources.plugin) &&
        sameReference(targetAnalysisSession.cache.visible(None).filter(_.complete).map(_.vanillaEntries), sources.allEntryBaseline) && rows.isCurrent()
      MenuScopeRowsPreparation(None, cancelled => {
        val result = rows.ready.getOrElse(rows.build(cancelled))
        if cancelled() then throw CancellationException("Tree popup preparation cancelled")
        val parentIds = reviewParents()
        val implicitEntries = if parentIds.isEmpty then VanillaMenuEntryIndex.Empty
          else sources.entries.getOrElse(VanillaMenuEntryIndex.Empty)
        result.copy(reviewTargets = EntrySubtreeReviewSupport.unreviewedTargets(parentIds,
          parent => menuReviewTargetsForParent(parent, draft, implicitEntries, suppressed),
          (parent, entry) => reviews.isReviewed(parent, entry)))
      }, () => current, result => {
        rows.publish(result)
        expectedRowsRevision = entryRowsBaseCache.revision
        if sources.cached.isEmpty && sources.core.nonEmpty && sources.plugin.nonEmpty then
          sources.resolvedEntries.foreach { entries =>
            val plugin = sources.plugin.get
            implicitExportEntriesCache = Some(CachedImplicitExportEntries(value, entries, plugin.tgiIndex, plugin.floraCycleIndex))
            expectedImplicit = Some(entries)
          }
      })
    }.getOrElse(MenuScopeRowsPreparation.ready(Vector.empty))

  private def captureMenuScopeRows(
      value: MenuBuilderSnapshot,
      parentId: String,
      implicitSources: CapturedManagedOutputUiState.ImplicitSources
  ): MenuScopeRowsPreparation =
    val generation = targetAnalysisSession.generation
    val managedLoad = managedProjects.current
    val relatedFlora = showRelatedFloraEntries
    val displayRows = draftDisplayRows
    val availability = pluginFileAvailability
    val displayCache = entryDisplayResourceCache
    val outputFolder = config.outputFolder
    val pluginsFolder = config.pluginsFolder
    val draft = currentDraft(value)
    val previewDraft = currentPreviewDraft(value, draft)
    val resourceEdits = currentResourceEdits
    val capturedCore = coreAnalysisCache
    val capturedPlugin = currentPluginAnalysis(value)
    val capturedAllEntries = targetAnalysisSession.cache.visible(None).filter(_.complete).map(_.vanillaEntries)
    val capturedFlora = exportFloraCycleIndex
    val outputFiles = managedLoad.toVector.flatMap(load => ManagedOutputPath.resolveAll(load.project, outputFolder))
    var resolvedPlan: Option[CachedEntryExportPlan] = None
    val outputState = if outputFiles.isEmpty then ManagedOutputUiState.Empty else
      CapturedManagedOutputUiState.deferred(
        ManagedOutputPath.matcher(outputFiles, pluginsFolder), managedOutputUiStateSignature(outputFiles, previewDraft), previewDraft,
        () => if previewDraft.base.asInstanceOf[AnyRef] eq value.assignmentIndex.asInstanceOf[AnyRef] then value.menuExportBaseState
          else MenuExportBaseState.fromIndex(previewDraft.base),
        implicitSources, capturedFlora,
        (base, operations) => exportPlanCacheLock.synchronized {
          cachedEntryExportPlan.collect {
            case cached if sameSnapshot(cached.snapshot, value) && cached.operations == operations && cached.baseState == base => cached.plan
          }
        },
        (base, operations, plan) => resolvedPlan = Some(CachedEntryExportPlan(value, operations, base, plan))
      )
    val analysisForRows =
      targetAnalysisSession.cache.forEntryRows(Some(parentId), requiredEntryAnalysisMode, targetAnalysisSession.current.filter(_.parentId.contains(parentId)))
    val treeScope = currentTreeScope(value, draft, resourceEdits)
    val menuRelationships = entryMenuRelationshipIndex(value, draft, resourceEdits, treeScope)
    val locationReviewIndex =
      managedProjects.current
        .map(load => ManagedEntryLocationReviewIndex(load.project.locationReviews))
        .getOrElse(ManagedEntryLocationReviewIndex.Empty)
    def sameReference[A <: AnyRef](left: Option[A], right: Option[A]): Boolean = (left, right) match
      case (Some(l), Some(r)) => l eq r
      case (None, None) => true
      case _ => false
    val baseCacheInput =
      EntryRowsBaseCache.Input(
        snapshotValue = value,
        scope = Some(parentId),
        draft = draft,
        targetAnalysis = analysisForRows,
        resourceEdits = resourceEdits,
        managedOutputState = outputState,
        draftDisplayRows = displayRows,
        showRelatedFloraEntries = relatedFlora
      )
    val input =
      EntryTableRowsBuilder.Input(
        value = value,
        scope = Some(parentId),
        draft = draft,
        targetAnalysis = analysisForRows,
        resourceEdits = resourceEdits,
        managedOutputState = outputState,
        draftDisplayRows = displayRows,
        searchText = "",
        filterEntriesBySelectedNode = true,
        showRelatedFloraEntries = relatedFlora,
        showOverriddenEntries = false,
        showBlockedEntries = false,
        showNotInstalledEntries = false,
        showManagedOnly = false,
        showNeedsLocationReviewOnly = false,
        locationReviewIndex = locationReviewIndex,
        menuRelationships = menuRelationships,
        sourceAvailability = availability,
        parentLabel = parentLabelResolver(value, resourceEdits),
        cachedDisplayNames = keys => displayCache.knownDisplayNames(keys)
      )
    MenuScopeRowsPreparation.captured(input, entryRowsBaseCache.cached(baseCacheInput),
      isCurrent = () =>
        val currentAnalysis = targetAnalysisSession.cache.forEntryRows(Some(parentId), requiredEntryAnalysisMode,
          targetAnalysisSession.current.filter(_.parentId.contains(parentId)))
        val sameAnalysis = analysisForRows match
          case Some(captured) => currentAnalysis.exists(_ eq captured)
          case None => currentAnalysis.isEmpty
        val sameProject = managedLoad match
          case Some(captured) => managedProjects.current.exists(_ eq captured)
          case None => managedProjects.current.isEmpty
        !closeStarted && snapshot.exists(sameSnapshot(_, value)) && targetAnalysisSession.generation == generation &&
          sameAnalysis && sameProject && currentDraft(value) == draft && currentResourceEdits == resourceEdits &&
          draftDisplayRows == displayRows && showRelatedFloraEntries == relatedFlora &&
          (pluginFileAvailability eq availability) && (entryDisplayResourceCache eq displayCache) &&
          config.outputFolder == outputFolder && config.pluginsFolder == pluginsFolder &&
          sameReference(coreAnalysisCache, capturedCore) && sameReference(currentPluginAnalysis(value), capturedPlugin) &&
          sameReference(targetAnalysisSession.cache.visible(None).filter(_.complete).map(_.vanillaEntries), capturedAllEntries),
      publish = result => {
        result.builtBaseRows.foreach(entryRowsBaseCache.store(baseCacheInput, _))
        resolvedPlan.foreach(plan => exportPlanCacheLock.synchronized { cachedEntryExportPlan = Some(plan) })
      }
    )

  private def selectedEntryRows: Vector[EntryTableRow] =
    entryEditing.selectedRows

  private def rememberVisibleEntryIconOwners(): Unit =
    val owners = displayedEntryRows.map(_.targetTgi).toSet
    currentEntryScope match
      case EntryScope.ThisMenu   => visibleThisMenuIconOwners = owners
      case EntryScope.AllEntries => visibleAllEntriesIconOwners = owners

  private def batchMoveCandidateGroups(anchor: EntryTableRow, targetParentId: String): Vector[EntryBatchMoveCandidateGroup] =
    val anchorCandidate = EntryBatchMoveSupport.fromRow(anchor, entryRef)
    EntryBatchMoveSupport.candidateGroups(anchorCandidate, batchMoveCandidates(), targetParentId)

  private def batchMoveCandidates(): Vector[EntryBatchMoveCandidate] =
    val allScopeRows =
      for
        value <- snapshot
        allAnalysis <- targetAnalysisSession.cache.visible(None)
      yield
        val draft = currentDraft(value)
        val previewDraft = currentPreviewDraft(value, draft)
        val resourceEdits = currentResourceEdits
        val analysis = Some(allAnalysis)
        val outputState = managedOutputUiState(value, previewDraft)
        val baseCacheInput =
          EntryRowsBaseCache.Input(
            snapshotValue = value,
            scope = None,
            draft = draft,
            targetAnalysis = analysis,
            resourceEdits = resourceEdits,
            managedOutputState = outputState,
            draftDisplayRows = draftDisplayRows,
            showRelatedFloraEntries = showRelatedFloraEntries
          )
        entryRowsBaseCache.cached(baseCacheInput).map(_.menuScopeRows.map(EntryBatchMoveSupport.fromRow(_, entryRef)))
    val candidates =
      allScopeRows.flatten.orElse {
        snapshot.flatMap { value =>
          currentPluginAnalysis(value).flatMap { plugin =>
            val input =
              EntryBatchMoveSourceProjectionCache.Input(
                draft = currentDraft(value),
                pluginAnalysis = plugin,
                coreAnalysis = coreAnalysisCache
              )
            batchMoveSourceCache.cached(input).orElse {
              queueBatchMoveSourceProjection(input)
              None
            }
          }
        }
      }
    candidates
      .map(rows =>
        (rows ++ draftDisplayRows.values.map(EntryBatchMoveSupport.fromRow(_, entryRef)))
          .distinctBy(candidate => candidate.parentId -> candidate.entry)
      )
      .getOrElse(Vector.empty)

  private def queueBatchMoveSourceProjection(input: EntryBatchMoveSourceProjectionCache.Input): Unit =
    if batchMoveSourceCache.cached(input).nonEmpty then return
    if batchMoveProjection.isRunning then return
    batchMoveProjection.start(
      build = () => EntryBatchMoveSourceProjection.build(input.draft, input.pluginAnalysis, input.coreAnalysis),
      onStarted = () => {
        statusLabel.setBusy(true)
        statusLabel.setText(I18n.text("entryEdit.batchMove.status.preparing"))
      },
      onPublish = candidates => batchMoveSourceCache.store(input, candidates),
      onFinished = message => {
        statusLabel.setBusy(false)
        statusLabel.setText(message)
      }
    )

  private def updateEntryDetails(): Unit =
    val selectedRows = selectedEntryRows
    if selectedRows.isEmpty then
      entryDetailsPanel.showEmpty()
    else if selectedRows.size > 1 then
      val menuCount = selectedRows.map(_.parentId).distinct.size
      val sourceCount = selectedRows.groupBy(_.sourceLabelForDisplay).view.mapValues(_.size).toVector.sortBy(_._1)
      entryDetailsPanel.showMultiple(
        (Vector(
          I18n.text("entries.details.multi.entriesSelected", selectedRows.size),
          "",
          I18n.text("entries.details.multi.menusRepresented", menuCount),
          I18n.text("entries.details.multi.floraGroups", selectedRows.count(_.relatedFloraTargets.nonEmpty)),
          "",
          I18n.text("details.section.sources")
        ) ++ sourceCount.map { case (source, count) => I18n.text("details.bullet.countByLabel", source, count) }).mkString(System.lineSeparator())
      )
    else
      val selected = selectedRows.head
      entryDetailsPanel.showEntry(
        selected,
        EntryResourceEditSupport.currentEditFor(selected, currentResourceEdits),
        entryDetailsText(selected)
      )
      requestAllEntryDescriptionHydration(I18n.text("entries.status.loadingDescriptionsForDetails"))

  private def entrySourceLocation(row: EntryTableRow): Option[EntrySourceLocation] =
    snapshot.flatMap(EntrySourceLocation.fromRow(row, _))

  private def openEntrySourceFolder(row: EntryTableRow): Unit =
    entrySourceLocation(row).flatMap(_.absolutePath) match
      case Some(path) =>
        openContainingFolder(path, I18n.text("entryEdit.action.openSourceFolder.title"))
      case None =>
        statusLabel.setText(I18n.text("entryEdit.status.sourceFolderUnavailable.entry"))

  private def openMenuButtonSourceFolder(button: LocatedSubmenuButton): Unit =
    resolveDetailFileTarget(button.relativePath.toString) match
      case Some(path) =>
        openContainingFolder(path, I18n.text("entryEdit.action.openButtonSourceFolder.title"))
      case None =>
        statusLabel.setText(I18n.text("entryEdit.status.sourceFolderUnavailable.button"))

  private def openDetailFileReference(path: Path): Unit =
    openContainingFolder(path, I18n.text("details.action.openFileLocation"))

  private def openContainingFolder(path: Path, title: String): Unit =
    SystemFileManager.openContainingFolder(path) match
      case Right(()) =>
        statusLabel.setText(I18n.text("details.status.openedFolder"))
      case Left(message) =>
        statusLabel.setText(I18n.text("details.status.couldNotOpenFolder", message))
        JOptionPane.showMessageDialog(frame, message, title, JOptionPane.WARNING_MESSAGE)

  private def resolveDetailFileTarget(value: String): Option[Path] =
    val trimmed = value.trim
    try
      val path = Path.of(trimmed).normalize()
      if path.isAbsolute then Some(path)
      else
        snapshot
          .map(EntrySourceLocation.fromPath(path, _))
          .flatMap(_.absolutePath)
          .orElse(Some(config.pluginsFolder.resolve(path).normalize()))
    catch
      case _: InvalidPathException => None

  private def entryDetailsText(selected: EntryTableRow): String =
    val sourceLocationLines =
      entrySourceLocation(selected)
        .map(_.detailLines)
        .getOrElse(Vector(I18n.text("details.fact.sourceFile", I18n.text("common.notResolved"))))
    EntryDetailsText.render(selected, sourceLocationLines, entryOverrideLines(selected))

  private def entryOverrideLines(selected: EntryTableRow): Vector[String] =
    snapshot.toVector.flatMap { value =>
      val lookup =
        currentPluginAnalysis(value)
          .map(_.tgiIndex)
          .orElse(value.loadedMenuMetadata.map(_.pluginTgiIndex))
      lookup.toVector.flatMap { tgiLookup =>
        TgiOverrideDetails
          .fromLookup(
            tgiLookup,
            selected.targetTgi,
            selected.exemplarSourcePath.orElse(selected.sourcePath).orElse(selected.vanillaEntry.map(_.sourceFile)),
            selected.sourceLoadOrder
          )
          .detailLines
      }
    }

  private def menuButtonOverrideLines(value: MenuBuilderSnapshot, button: LocatedSubmenuButton): Vector[String] =
    TgiOverrideDetails
      .fromLookup(
        value.submenuTgiIndex,
        button.definition.entryTgi,
        Some(button.relativePath),
        currentLoadOrder = None
      )
      .detailLines

  private def buttonText(value: MenuBuilderSnapshot, button: LocatedSubmenuButton): ResolvedButtonText =
    value.buttonTexts.textFor(button)

  private def buttonIcon(value: MenuBuilderSnapshot, button: LocatedSubmenuButton): ResolvedButtonIcon =
    generatedButtonFor(button)
      .map { generated =>
        ResolvedButtonIcon(
          iconInstanceId = Some(generated.button.id),
          resource = Some(
            GeneratedMenuButtonUiSupport.iconSnapshot(generated.button)
          )
        )
      }
      .getOrElse(
        value.buttonIcons.iconFor(button)
      )

  private def buttonImageSnapshot(value: MenuBuilderSnapshot, button: LocatedSubmenuButton): Option[ImageResourceSnapshot] =
    ButtonResourceEditSupport.displayIconSnapshot(
      button,
      buttonBaseLabel(value, button),
      buttonText(value, button),
      buttonIcon(value, button),
      buttonManagedEdit(value, button)
    )

  private def sameSnapshot(left: MenuBuilderSnapshot, right: MenuBuilderSnapshot): Boolean =
    left.asInstanceOf[AnyRef] eq right.asInstanceOf[AnyRef]

  private def logSlowUiPhase[A](label: String, thresholdMillis: Long = 250L)(body: => A): A =
    val started = System.nanoTime()
    try body
    finally
      val elapsedMillis = Duration.fromNanos(System.nanoTime() - started).toMillis
      if elapsedMillis >= thresholdMillis then logger.warning(s"Slow UI phase: $label took $elapsedMillis ms")

  private def clearPluginAnalysisCache(): Unit =
    pluginAnalysisCache = None
    implicitExportEntriesCache = None

  private def currentPluginAnalysis(value: MenuBuilderSnapshot): Option[PluginVanillaAnalysis] =
    pluginAnalysisCache.collect {
      case CachedPluginAnalysis(cachedSnapshot, analysis) if sameSnapshot(cachedSnapshot, value) => analysis
    }

  private def currentPluginAnalysis(value: MenuBuilderSnapshot, displaySnapshotRequest: DisplaySnapshotRequest): Option[PluginVanillaAnalysis] =
    pluginAnalysisCache.collect {
      case CachedPluginAnalysis(cachedSnapshot, analysis)
          if sameSnapshot(cachedSnapshot, value) && analysis.displaySnapshotCoverage.satisfies(displaySnapshotRequest) =>
        analysis
    }

  private def currentImplicitExportEntries(value: MenuBuilderSnapshot): Option[VanillaMenuEntryIndex] =
    implicitExportEntriesCache.collect {
      case cached if sameSnapshot(cached.snapshot, value) => cached.entries
    }

  private def currentImplicitExportAliasSourceLookup(value: MenuBuilderSnapshot): Option[TgiLookup] =
    implicitExportEntriesCache.collect {
      case cached if sameSnapshot(cached.snapshot, value) => cached.aliasSourceLookup
    }

  private def currentImplicitExportFloraCycleIndex(value: MenuBuilderSnapshot): Option[FloraCycleIndex] =
    implicitExportEntriesCache.collect {
      case cached if sameSnapshot(cached.snapshot, value) => cached.floraCycleIndex
    }

  private def cacheImplicitExportEntries(
      value: MenuBuilderSnapshot,
      core: CoreAnalysisCache,
      plugin: PluginVanillaAnalysis
  ): VanillaMenuEntryIndex =
    val entries = TargetAnalysisBuilder.combinedActiveVanillaEntries(core, plugin)
    implicitExportEntriesCache =
      Some(CachedImplicitExportEntries(value, entries, plugin.tgiIndex, plugin.floraCycleIndex))
    entries

  private def implicitExportEntries(
      value: MenuBuilderSnapshot,
      loadIfMissing: Boolean,
      progress: String => Unit = _ => ()
  ): Option[VanillaMenuEntryIndex] =
    ImplicitExportBaselineSupport.resolve(
      cachedEntries = currentImplicitExportEntries(value),
      currentCore = coreAnalysisCache,
      currentPlugin = currentPluginAnalysis(value),
      completeAllEntryBaseline = targetAnalysisSession.cache.visible(None).filter(_.complete).map(_.vanillaEntries),
      loadIfMissing = loadIfMissing,
      loadCore = () => coreAnalysis(value),
      loadPluginBaseline = core => loadImplicitExportPluginAnalysisFromGraphCache(value, core, progress),
      cacheEntries = (core, plugin) => cacheImplicitExportEntries(value, core, plugin)
    )

  private def loadImplicitExportPluginAnalysisFromGraphCache(
      value: MenuBuilderSnapshot,
      core: CoreAnalysisCache,
      progress: String => Unit
  ): Option[PluginVanillaAnalysis] =
    implicitExportEntriesLock.synchronized {
      progress(I18n.text("targetAnalysis.progress.checkingPluginGraphCache"))
      val started = System.nanoTime()
      val analysis =
        ImplicitExportBaselineSupport.loadPluginAnalysisFromGraphCache(
          value,
          core,
          PluginVanillaGraphCache()
        )
      analysis match
        case Some(result) =>
          logger.fine(
            s"Loaded implicit export baseline from plugin graph cache in ${Duration.fromNanos(System.nanoTime() - started).toMillis} ms; " +
              s"entries=${result.vanillaEntries.size}; displaySnapshotCoverage=${result.displaySnapshotCoverage.label}"
          )
          Some(result)
        case None =>
          logger.fine(
            s"Implicit export baseline graph cache unavailable after ${Duration.fromNanos(System.nanoTime() - started).toMillis} ms"
          )
          None
    }

  private def coreAnalysis(value: MenuBuilderSnapshot): CoreAnalysisCache =
    coreAnalysisCache.getOrElse {
      coreAnalysisLock.synchronized {
        coreAnalysisCache.getOrElse {
          val started = System.nanoTime()
          logger.info(
            s"Building core analysis cache from startup core index; " +
              s"corePackages=${value.coreMenuIconIndex.packages.size}; localeFiles=${value.localeScan.files.size}"
          )
          val cache = TargetAnalysisBuilder.buildCoreAnalysis(value)
          coreAnalysisCache = Some(cache)
          logger.info(
            s"Built core analysis cache in ${Duration.fromNanos(System.nanoTime() - started).toMillis} ms; " +
              s"packages=${cache.index.packages.size}; entries=${cache.vanillaEntries.entries.size}; " +
              s"diagnostics=${cache.index.diagnostics.size + cache.vanillaEntries.diagnostics.size + cache.coreSnapshots.diagnostics.size}"
          )
          cache
        }
      }
    }

  private def pluginAnalysis(
      value: MenuBuilderSnapshot,
      core: CoreAnalysisCache,
      progress: String => Unit,
      displaySnapshotRequest: DisplaySnapshotRequest = DisplaySnapshotRequest.None,
      cancelIfRequested: () => Unit = () => ()
  ): PluginVanillaAnalysis =
    cancelIfRequested()
    val waitStarted = System.nanoTime()
    pluginAnalysisLock.synchronized {
      val waited = Duration.fromNanos(System.nanoTime() - waitStarted)
      if waited.toMillis >= 500 then
        logger.info(
          s"Waited ${waited.toMillis} ms for plugin analysis lock; displaySnapshotRequest=${displaySnapshotRequest.label}"
        )
      cancelIfRequested()
      currentPluginAnalysis(value, displaySnapshotRequest) match
        case Some(cache) =>
          progress(s"Using in-memory plugin analysis cache with ${cache.vanillaEntries.size} entries...")
          cache
        case None =>
          val analysis = TargetAnalysisBuilder.buildPluginAnalysis(value, core, displaySnapshotRequest, progress, cancelIfRequested)
          pluginAnalysisCache = Some(CachedPluginAnalysis(value, analysis))
          logger.info(
            s"Built plugin vanilla analysis in ${analysis.elapsed.toMillis} ms; " +
              s"packages=${analysis.pluginIndex.packages.size}; entries=${analysis.vanillaEntries.entries.size}; " +
              s"directoryHits=${analysis.directoryStats.cacheHits}; directoryMisses=${analysis.directoryStats.cacheMisses}; " +
              s"exemplarHits=${analysis.exemplarStats.cacheHits}; exemplarMisses=${analysis.exemplarStats.cacheMisses}; " +
              s"diagnostics=${analysis.diagnostics.size}"
          )
          analysis
    }

  private def targetedPluginAnalysis(
      value: MenuBuilderSnapshot,
      core: CoreAnalysisCache,
      progress: String => Unit,
      targetTgis: Set[TgiKey],
      cancelIfRequested: () => Unit
  ): PluginVanillaAnalysis =
    val request = DisplaySnapshotRequest.targeted(targetTgis)
    currentPluginAnalysis(value, request) match
      case Some(cache) =>
        progress(s"Using in-memory plugin analysis cache with ${cache.vanillaEntries.size} entries...")
        cache
      case None =>
        cancelIfRequested()
        val started = System.nanoTime()
        progress(s"Resolving ${targetTgis.size} filtered entries from startup plugin metadata...")
        val metadata = value.loadMenuMetadata(progress, cancelIfRequested)
        val analysis =
          PluginVanillaAnalysis.fromMetadataTargets(
            metadata = metadata,
            corePackages = core.index.packages,
            coreSnapshots = core.coreSnapshots,
            targetTgis = targetTgis,
            progress = progress,
            cancelIfRequested = cancelIfRequested
          )
        logger.info(
          s"Built targeted plugin vanilla analysis in ${Duration.fromNanos(System.nanoTime() - started).toMillis} ms; " +
            s"targets=${targetTgis.size}; entries=${analysis.vanillaEntries.size}; " +
            s"displaySnapshots=${analysis.displaySnapshotsByTgi.size}; diagnostics=${analysis.diagnostics.size}"
        )
        analysis


private final case class LoadedEntryDisplayStores(
    resourceCache: EntryDisplayResourceCache,
    rowSearchStore: EntryRowSearchStore,
    rowSearchContextFingerprint: String,
    rowSearchLoad: EntryRowSearchCacheLoad
)

private final case class LoadedWorkspace(
    snapshot: MenuBuilderSnapshot,
    managedProject: ManagedProjectLoad,
    entryDisplayStores: LoadedEntryDisplayStores
)
