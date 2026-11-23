package ch.jevans.sc4menu.architecture

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

class SwingWorkerExecutionAuditSuite extends munit.FunSuite:
  test("export delta routes through captured owner and guarded fallback") {
    val main = Files.readString(Path.of(System.getProperty("user.dir")).resolve("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"))
    val delta = main.substring(main.indexOf("private def onExportWritten("), main.indexOf("private def postExportDeltaSnapshot"))
    assert(delta.contains("generatedOutputRefreshWorker.start("))
    assert(delta.contains("CacheRebuildContext(snapshot, snapshotLoadGeneration, capturedConfig)"))
    assert(delta.indexOf("prepareSave(") < delta.indexOf("val context ="))
    assert(delta.contains("request.run(writer =>"))
    assert(delta.contains("finally if !transferred then request.abandonQueued()"))
    assert(delta.contains("abandonQueued = () => request.abandonQueued()"))
    assert(delta.contains("managedProjects.captureWorkspaceCurrentness()"))
    assert(delta.contains("if mayPublish() then"))
    assert(delta.contains("PostExportGeneratedOutputRefresh.tryApply(current, output, writer)"))
    assert(!delta.contains("new SwingWorker"))
    val fallback = main.substring(main.indexOf("private def reloadSnapshotAfterExport"), main.indexOf("private def refreshLocaleDatOnly"))
    assert(fallback.contains("if isCurrent() then loadSnapshot(forcePluginScan = true)"))
    for start <- Vector("private def closeMainWindow", "private def refreshLocaleDatOnly") do
      val offset = main.indexOf(start)
      assert(offset >= 0, start)
      val end = main.indexOf("\n  private ", offset + start.length)
      assert(end > offset, start)
      val section = main.substring(offset, end)
      assert(section.contains("generatedOutputRefreshWorker.retire()"), start)
  }

  test("workspace changes save original intent before config and migration, keeping locale-only behavior") {
    val source = Files.readString(Path.of(System.getProperty("user.dir")).resolve("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"))
    val settings = source.substring(source.indexOf("private def saveSettingsFromUi"), source.indexOf("private def resetUiPreferencesToDefaults"))
    assert(settings.indexOf("WorkspaceSettingsPreflight.run(") < settings.indexOf("saveBeforeWorkspaceChange(owner)"))
    assert(!settings.contains("AppConfigPathValidator.loadBlockingIssues(nextConfig)"))
    val settingsOwner = settings.indexOf("WorkspaceSettingsSave.run(")
    assert(settingsOwner >= 0 && settings.indexOf("saveBeforeWorkspaceChange(owner)") < settingsOwner)
    assert(settings.contains("case Left(message) =>") && settings.contains("case Right(savedDraft) => saveSettingsAfterDraft"))
    assert(settings.contains("LocaleDatSnapshotRefresh.canRefreshLocaleOnly"))
    val migration = settings.substring(settings.indexOf("private def prepareManagedOutputSwitch"))
    assert(migration.indexOf("saveBeforeWorkspaceChange(frame)") < migration.indexOf("ManagedOutputFolderTransition.run("))
    assert(migration.contains("managedProjects.current"))
    assert(migration.contains("ManagedOutputSwitchPreflight.run(frame, plan, () => intent.isCurrent)"))
    val observation = migration.indexOf("ManagedMigrationFeedback.observeCommitted(logger)")
    assert(observation >= 0)
    for statement <- Vector("config = desired", "workspaceTransitions.advanceGeneration()",
        "managedProjects.clear()", "snapshot = None", "editDraft = None") do
      val position = migration.indexOf(statement)
      assert(position >= 0 && position < observation, s"$statement must retire old authority before observers")
    assert(migration.indexOf("loadSnapshot()") > observation)
    assert(migration.contains("if committed then") && migration.contains("if !closeStarted then"))
    assert(!settings.contains("AppConfigStore.save("))
    assert(migration.indexOf("ManagedOutputSwitchIntent.capture(") < migration.indexOf("saveBeforeWorkspaceChange(frame)"))
    assert(migration.indexOf("intent.run(") < migration.indexOf("ManagedOutputFolderTransition.run("))
    val health = Files.readString(Path.of(System.getProperty("user.dir")).resolve("src/main/scala/ch/jevans/sc4menu/ui/ManagedHealthActionController.scala"))
    assert(health.indexOf("val capturedSwitch =") < health.indexOf("ManagedHealthDialog.show("))
    assert(settings.contains("if savedDraft then draftReplacesManagedSession = false"))
  }

  test("export writer uses admitted owner and retires before close, preserving background pipeline") {
    val root = Path.of(System.getProperty("user.dir")).resolve("src/main/scala/ch/jevans/sc4menu/ui")
    val main = Files.readString(root.resolve("MainApp.scala"))
    val close = main.substring(main.indexOf("private def closeMainWindow"), main.indexOf("private def mainPanel("))
    assert(close.indexOf("exportWriteController.retire()") >= 0)
    assert(close.indexOf("exportWriteController.retire()") < close.indexOf("managedAutosave.closeAfterExportSettles("))
    assert(close.indexOf("managedAutosave.closeAfterExportSettles(") < close.indexOf("frame.dispose()"))
    assert(main.contains("isOpen = () => !closeStarted"))
    val controller = Files.readString(root.resolve("ExportWriteController.scala"))
    val dispatch = controller.substring(controller.indexOf("private def dispatchWriteRequest"), controller.indexOf("private def exportWriteLogSummary"))
    assert(dispatch.contains("writeWorker.start("))
    assert(dispatch.contains("build = () =>"))
    assert(dispatch.contains("MenuExportWriter.write("))
    assert(dispatch.contains("ExportWritePersistence.complete(result, request.afterWrite, logger)"))
    val persistence = Files.readString(root.resolve("ExportWritePersistence.scala"))
    assert(persistence.contains("try afterWrite(result.output)"))
    assert(dispatch.contains("isCurrent = mayPresent"))
    assert(!controller.contains("new SwingWorker"))
  }

  test("locally created SwingWorkers are executed") {
    val sourceRoot = Path.of(System.getProperty("user.dir")).resolve("src/main/scala")
    val stream = Files.walk(sourceRoot)
    val failures =
      try
        stream
          .iterator()
          .asScala
          .filter(path => Files.isRegularFile(path) && path.toString.endsWith(".scala"))
          .flatMap(auditFile(sourceRoot, _))
          .toVector
      finally stream.close()

    assertEquals(failures, Vector.empty)
  }

  test("foreground analysis uses precise revocation and captured-operation publication") {
    val source = Files.readString(Path.of(System.getProperty("user.dir")).resolve("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"))
    assert(!source.contains("analysisWorker"), "Foreground lifecycle fields must have one owner")
    assert(source.contains("foregroundAnalysisCoordinator.analyze(requiredModeOverride, statusOverride, candidateScopeOverride)"))
    assert(source.contains("foregroundAnalysisCoordinator.render(result, selectFirst, foregroundPublication)"))
    assert(source.contains("targetAnalysisSession, foregroundEntryAnalysis, entryAnalysisBusy,"))
    assert(source.contains("buildTargetAnalysis(value, scope, draft, publish, cancel, options, candidates)"))
    assert(source.contains("def mayApply(value: MenuBuilderSnapshot, scope: Option[String]): Boolean = EntryAnalysisApplyPolicy.canApply("))
    assert(source.contains("capturedParentId = scope, activeParentId = entryScopeParent, sameSnapshot = MainWindow.this.sameSnapshot"))
    val close = source.substring(source.indexOf("private def closeMainWindow"), source.indexOf("private def mainPanel("))
    assert(close.indexOf("foregroundEntryAnalysis.cancelWorker()") >= 0)
    assert(close.indexOf("foregroundEntryAnalysis.forgetWorker()") > close.indexOf("foregroundEntryAnalysis.cancelWorker()"))
    assert(source.contains("entryAnalysisInvalidation.reset(message)"))
    assert(source.contains("entryAnalysisInvalidation.invalidate(invalidation, message)"))
    assert(source.contains("new EntryAnalysisInvalidationController.Effects:"))

  }

  test("Health binds original intent and preserves planner/close/button ownership boundaries") {
    val source = Files.readString(Path.of(System.getProperty("user.dir")).resolve("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"))
    val health = source.substring(source.indexOf("private def showProjectHealth("), source.indexOf("private def refreshExportPreview():"))
    assert(health.contains("if closeStarted || snapshotReloadAutosaveFenceInProgress || snapshotLoadBusy.isActive || !projectHealthWorker.isIdle then return"))
    assert(health.contains("projectHealthState.deepIsCurrent(isProjectHealthIntentCurrent)"))
    assert(health.contains("build = () => exportPreviewRefreshCoordinator.build(input)"))
    assert(health.contains("input.healthIntent.exists(isProjectHealthIntentCurrent) && exportPreviewRefreshCoordinator.isCurrent(input)"))
    assert(health.contains("loadGeneration == snapshotLoadGeneration && !snapshotReloadAutosaveFenceInProgress && !snapshotLoadBusy.isActive"))
    assert(health.contains("publishHealth(input, result)(managedHealthActions.show, mayPublish)"))
    assert(health.contains("if !latestManagedHealthIsCurrent || !latestManagedHealth.canRebuildOutput then showProjectHealth()"))
    assert(source.contains("canRebuildManagedOutput = () => canWriteAfterCacheRebuild && latestManagedHealthIsCurrent && latestManagedHealth.canRebuildOutput"))
    val capture = source.substring(source.indexOf("private def captureExportPreviewRefreshInput"), source.indexOf("private lazy val exportPreviewSources"))
    assert(capture.contains("healthIntent = Some(currentProjectHealthIntent(value))"))
    assert(source.contains("updateProjectHealth(result.health, deepEvaluated = input.scope.deepHealth, intent = input.healthIntent)"))
    val current = source.substring(source.indexOf("private def currentProjectHealthIntent"), source.indexOf("private def latestManagedHealthIsCurrent"))
    assert(!current.contains("previewProject") && !current.contains("capture("), "Health freshness must not derive or recapture preview")
    val close = source.substring(source.indexOf("private def closeMainWindow"), source.indexOf("private def mainPanel("))
    assert(close.indexOf("projectHealthWorker.retire()") >= 0 && close.indexOf("projectHealthWorker.retire()") < close.indexOf("frame.dispose()"))
    val reset = source.substring(source.indexOf("override def cancelForeground"), source.indexOf("override def cancelRowSnapshotPrewarm"))
    assert(reset.contains("projectHealthWorker.retire()"))
    val admission = source.substring(source.indexOf("private lazy val workspaceReloadAdmission"), source.indexOf("private def loadSnapshotNow"))
    assert(admission.indexOf("projectHealthWorker.retire()") < admission.indexOf("mainBusy.begin("))
    assert(admission.contains("maintenanceButton.setEnabled(false)"))
  }

  test("prune uses uncancelled owner with close retirement and original background operation") {
    val source = Files.readString(Path.of(System.getProperty("user.dir")).resolve("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"))
    val prune = source.substring(source.indexOf("private def cleanOldCaches("), source.indexOf("private def startCacheRebuild("))
    assert(prune.contains("cachePruneWorker.start("))
    assert(prune.contains("build = () => " + "CacheMaintenance" + "().pruneObsoleteVersions()"))
    assert(!prune.contains("statusLabel.setText") && !prune.contains("worker.execute()"))
    val close = source.substring(source.indexOf("private def closeMainWindow"), source.indexOf("private def mainPanel("))
    assert(close.indexOf("cachePruneWorker.retire()") >= 0 && close.indexOf("cachePruneWorker.retire()") < close.indexOf("frame.dispose()"))
    val reset = source.substring(source.indexOf("override def cancelForeground"), source.indexOf("override def cancelRowSnapshotPrewarm"))
    assert(!reset.contains("cachePruneWorker"), "Snapshot-independent physical pruning must retain admission across reset")
  }

  test("rebuild preserves workspace and autosave while refresh safety governs every write path") {
    val source = Files.readString(Path.of(System.getProperty("user.dir")).resolve("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"))
    val rebuild = source.substring(source.indexOf("private def startCacheRebuild("), source.indexOf("private def cacheRebuildLogSummary"))
    assert(rebuild.contains("cacheRebuildWorker.startWithProgress("))
    assert(rebuild.contains("rebuildPluginCaches(rebuildConfig"))
    assert(rebuild.contains("cacheRebuildRefresh.rebuilt()"))
    assert(!rebuild.contains("managedAutosave") && !rebuild.contains("editDraft =") && !rebuild.contains("undoStack =") && !rebuild.contains("entryDraftState."))
    assert(!source.contains("private def invalidateLoadedIndexes"))
    assert(source.contains("canWrite = () => canWriteAfterCacheRebuild"))
    val write = source.substring(source.indexOf("private def confirmCachedSnapshotExportSafe"), source.indexOf("private def confirmUnverifiedCachedSnapshot"))
    assert(write.contains("if !cacheRebuildWorker.isIdle then return false") && write.contains("if cacheRebuildRefresh.isRequired then"))
    val delta = source.substring(source.indexOf("private def postExportDeltaSnapshot"), source.indexOf("private def applyPostExportGeneratedOutputRefresh"))
    assert(delta.contains("cacheRebuildRefresh.isRequired || !cacheRebuildWorker.isIdle"))
    val load = source.substring(source.indexOf("private def loadSnapshotNow"), source.indexOf("private def displayResourceFiles"))
    assert(load.contains("prepareFullWorkspaceReload(loadConfig, loadGeneration, rebuildReloadToken)"))
    assert(load.contains("workspaceSnapshotPublication.prepare(loadGeneration, rebuildReloadToken"))
    val admission = Files.readString(Path.of(System.getProperty("user.dir")).resolve("src/main/scala/ch/jevans/sc4menu/ui/WorkspaceReloadAdmission.scala"))
    assert(admission.contains("ManagedSnapshotReloadSave.prepare("))
    assert(admission.contains("try request.save()"))
    val banner = source.substring(source.indexOf("private def renderPluginRefreshRequiredBanner"), source.indexOf("private def rebuildCachesFromCurrentSettings"))
    assert(banner.indexOf("cacheRebuildRefresh.isRequired") < banner.indexOf("pluginRefreshRequiredState match"))
  }

  test("entry row snapshot materialization stays off the EDT") {
    val source =
      Files.readString(Path.of(System.getProperty("user.dir")).resolve("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"), StandardCharsets.UTF_8)
    val callIndex = source.indexOf("EntryRowSearchSnapshots.baseRows")
    assert(callIndex >= 0, "MainApp no longer calls EntryRowSearchSnapshots.baseRows; update this performance audit")
    val operationsIndex = source.lastIndexOf("new EntryRowsBuildOperations:", callIndex)
    // Actual owner/plan contracts qualify hit laziness, background execution and adoption ordering.
    // This audit retains only the application-specific domain wiring boundary.
    assert(operationsIndex >= 0, "Snapshot materialization must stay in captured build operations")
    val missIndex = source.lastIndexOf("EntryBrowsingController.Prepared(cached, () =>", operationsIndex)
    val buildIndex = source.indexOf("build = isCancelled => rowBuildPlan.run(rowBuildOperations, isCancelled)", callIndex)
    val adoptIndex = source.indexOf("adopt = completed =>", buildIndex)
    assert(missIndex >= 0 && buildIndex > callIndex && adoptIndex > buildIndex)
    assert(source.indexOf("outputPreparation.publish()", adoptIndex) > adoptIndex)
  }

  test("all-entry row snapshot prewarm stays full-coverage and off the EDT") {
    val source =
      Files.readString(Path.of(System.getProperty("user.dir")).resolve("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"), StandardCharsets.UTF_8)
    assert(source.contains("entryRowPrewarmCoordinator.queue(value, analysis)"))
    val start = source.indexOf("private lazy val entryRowPrewarmCoordinator")
    val end = source.indexOf("private def allEntriesRowsCurrentlyVisible", start)
    assert(start >= 0 && end > start)
    val adapter = source.substring(start, end)
    assert(adapter.contains("targetAnalysisSession, entryRowSnapshotPrewarm,"))
    assert(adapter.contains("build = isCancelled =>"))
    assert(adapter.contains("EntryTableRowsBuilder.build(input)"))
    assert(adapter.contains("save = result => saveEntryRowSearchIndex(store, result)"))
    assert(adapter.contains("sourceAvailability = pluginFileAvailability"), "Retain existing background availability read")
    assert(adapter.contains("outputCurrent = () => outputPreparation.isCurrent"))
    assert(adapter.contains("publishOutput = () => outputPreparation.publish()"))
    assert(adapter.contains("def adopt(index: EntryRowSearchIndex): Unit = entryRowSearchIndex = Some(index)"))

  }

  test("entry popup batch-move candidates do not build all-entry rows on the EDT") {
    val source =
      Files.readString(Path.of(System.getProperty("user.dir")).resolve("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"), StandardCharsets.UTF_8)
    val methodIndex = source.indexOf("private def batchMoveCandidates()")
    assert(methodIndex >= 0, "MainApp should keep a dedicated batch-move candidate owner")
    val methodEnd = source.indexOf("private def queueBatchMoveSourceProjection", methodIndex)
    assert(methodEnd > methodIndex, "Could not find end of batch-move candidate method")
    val method = source.substring(methodIndex, methodEnd)

    assert(!method.contains("EntryTableRowsBuilder.buildBaseRows"), "Entry popup construction must not build All Entries base rows on the EDT")
    assert(!method.contains("EntryTableRowsBuilder.build("), "Entry popup construction must not build All Entries rows on the EDT")
    assert(method.contains("entryRowsBaseCache.cached"), "Popup batch-move candidates may use already-cached row data")
    assert(method.contains("queueBatchMoveSourceProjection(input)"), "Popup batch-move candidates should queue the background projection when cache is cold")

    val queueEnd = source.indexOf("private def updateEntryDetails", methodEnd)
    assert(queueEnd > methodEnd)
    val queue = source.substring(methodEnd, queueEnd)
    val cacheCheck = queue.indexOf("if batchMoveSourceCache.cached(input).nonEmpty then return")
    val workerCheck = queue.indexOf("if batchMoveProjection.isRunning then return")
    val schedule = queue.indexOf("batchMoveProjection.start(")
    val build = queue.indexOf("build = () => EntryBatchMoveSourceProjection.build(input.draft, input.pluginAnalysis, input.coreAnalysis)")
    val publish = queue.indexOf("onPublish = candidates => batchMoveSourceCache.store(input, candidates)")
    // Controller contracts prove this callback is background; keep actual cache-first wiring qualified.
    assert(cacheCheck >= 0 && workerCheck > cacheCheck && schedule > workerCheck && build > schedule && publish > build)

  }

  test("tree summary cache hit returns before worker scheduling and build stays in background callback") {
    val source = Files.readString(Path.of(System.getProperty("user.dir"))
      .resolve("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"), StandardCharsets.UTF_8)
    assert(source.contains("private lazy val treeFilterSummary = treeSummaryCoordinator.worker"))
    assert(source.contains("treeSummaryCoordinator.ensure(value)"))
    assert(source.contains("treeSummaryCoordinator.prepareAndKeepProvisional(value, tree.getRowCount)"))
    assert(source.contains("def load(value: MenuBuilderSnapshot, draft: MenuEditDraft): TreeEntrySummaryCacheLoad = treeEntrySummaryCache.load(value, draft)"))
    assert(source.contains("treeEntrySummaryCache.resolveLoadedOrBuildAndSave(value, draft, loaded)(buildTreeEntrySummary(value, draft, progress))"))
    assert(source.contains("treeEntrySummaryCache.save(value, draft, summary, sourceComplete)"))
    assert(source.contains("currentPluginAnalysis(value, requested).map"))
    assert(source.contains("def renderWhenReady(value: MenuBuilderSnapshot): Unit = MainWindow.this.renderTreeWhenReady(value)"))

  }

  test("window close releases tree summary ownership before busy cleanup and dispose") {
    val source = Files.readString(Path.of(System.getProperty("user.dir"))
      .resolve("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"), StandardCharsets.UTF_8)
    val start = source.indexOf("private def closeMainWindow()")
    val end = source.indexOf("private def mainPanel(", start)
    assert(start >= 0 && end > start)
    val method = source.substring(start, end)
    val cancel = method.indexOf("treeFilterSummary.cancelWorker()")
    val forget = method.indexOf("treeFilterSummary.forgetWorker()")
    val busy = method.indexOf("finishBackgroundBusyOperations()")
    val dispose = method.indexOf("frame.dispose()")
    assert(cancel >= 0 && forget > cancel && busy > forget && dispose > busy)
  }

  test("tree model close forgets ownership and captured builder keeps background publication gates") {
    val source = Files.readString(Path.of(System.getProperty("user.dir"))
      .resolve("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"), StandardCharsets.UTF_8)
    val closeStart = source.indexOf("private def closeMainWindow()")
    val closeEnd = source.indexOf("private def mainPanel(", closeStart)
    val close = source.substring(closeStart, closeEnd)
    assert(close.indexOf("treeModelBuild.cancelWorker()") >= 0)
    assert(close.indexOf("treeModelBuild.forgetWorker()") >= 0)
    assert(close.indexOf("finishBackgroundBusyOperations()") >= 0)
    assert(close.indexOf("treeModelBuild.cancelWorker()") < close.indexOf("treeModelBuild.forgetWorker()"))
    assert(close.indexOf("treeModelBuild.forgetWorker()") < close.indexOf("finishBackgroundBusyOperations()"))
    assert(source.contains("treeBrowsing.render(value, selectParentOverride, expandParentOverride, renderEntriesOnSelection)"))
    val start = source.indexOf("private def captureTreeModelBuilder(")
    val end = source.indexOf("private def settleStartupEntryRender", start)
    assert(start >= 0 && end > start)
    val capture = source.substring(start, end)
    assert(capture.contains("val draft = currentDraft(value)"))
    assert(capture.contains("isCancelled => MenuTreeModelBuilder.build(input.copy(isCancelled = isCancelled))"))
    assert(source.contains("def isSnapshotCurrent(value: MenuBuilderSnapshot): Boolean = snapshot.exists(sameSnapshot(_, value))"))
    assert(source.contains("def isOpen: Boolean = !closeStarted"))
    assert(source.contains("def settleStartupEntries(): Unit = settleStartupEntryRender()"))
  }

  test("startup completion wiring retains live policy reads without obsolete rebuild reset") {
    val source = Files.readString(Path.of(System.getProperty("user.dir"))
      .resolve("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"), StandardCharsets.UTF_8)
    assert(!source.contains("startupBackgroundCompletion.reset()"))
    assert(source.contains("prewarmIdle = () => pluginPrewarm.isIdle"))
    assert(source.contains("mainBusy = () => mainBusy.isBusy"))
    assert(source.contains("mayPublish = () => pluginRefreshRequiredState.isEmpty"))
    assert(source.contains("isOpen = () => !closeStarted"))
    assert(source.contains("startupBackgroundComplete = startupBackgroundCompletion.reported"))
    assert(source.contains("def activeBackgroundPrewarm: Boolean = !pluginPrewarm.isIdle && !startupBackgroundCompletion.reported"))
    assert(source.contains("def startupComplete: Boolean = startupBackgroundCompletion.reported"))
    assert(source.contains("def rowSearchFactsReady: Boolean = allEntryRowSearchFactsReady"))
    assert(source.contains("backgroundAnalysisCoordinator.afterForeground(value, result)"))
    val start = source.indexOf("private def updateBackgroundActivity(")
    val end = source.indexOf("private def clearBackgroundActivity(", start)
    assert(start >= 0 && end > start)
    val activity = source.substring(start, end)
    assert(activity.indexOf("startupBackgroundCompletion.markStarted(key)") >= 0)
    assert(activity.indexOf("startupBackgroundCompletion.markStarted(key)") < activity.indexOf("backgroundActivityIndicator.updateActivity(key, message)"))
    assert(activity.contains("if hasCompletionMessage then startupBackgroundCompletion.scheduleCheck()"))
  }

  test("snapshot admission delegates to qualified coordinator and keeps display-store assembly") {
    val root = Path.of(System.getProperty("user.dir")).resolve("src/main/scala/ch/jevans/sc4menu/ui")
    val source = Files.readString(root.resolve("MainApp.scala"), StandardCharsets.UTF_8)
    assert(source.contains("private def loadSnapshotNow(forcePluginScan: Boolean): Unit = workspaceSnapshotLoad.load(forcePluginScan)"))
    assert(source.contains("def currentConfig: AppConfig = config"))
    assert(source.contains("LoadedWorkspace(loadedSnapshot, managedProject, prepareEntryDisplayStores(loadedSnapshot, managedProject))"))
    assert(source.contains("snapshotLoader.retireQueued()"))
    // Runtime coordinator contracts replace window-body ordering assertions. Keep manifest transport wiring.
    val owner = Files.readString(root.resolve("WorkspaceSnapshotLoadController.scala"), StandardCharsets.UTF_8)
    assert(owner.contains("SnapshotLoadOperations.withManifestWriter"))
    assert(owner.indexOf("manifestCache.prepareSave(") < owner.indexOf("val issues = validate(loadConfig)"))
    assert(owner.contains("manifestRequest.run(writer => plan.build("))
    assert(owner.contains("finally if !transferred then manifestRequest.abandonQueued()"))
    assert(owner.contains("abandonQueued = () => manifestRequest.abandonQueued()"))
  }

  test("entry rows release ownership on close and gate UI callbacks by window lifetime") {
    val source = Files.readString(Path.of(System.getProperty("user.dir"))
      .resolve("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"), StandardCharsets.UTF_8)
    val start = source.indexOf("private def closeMainWindow()")
    val end = source.indexOf("private def mainPanel(", start)
    assert(start >= 0 && end > start)
    val method = source.substring(start, end)
    val cancel = method.indexOf("entryRowsRefresh.cancelWorker()")
    val forget = method.indexOf("entryRowsRefresh.forgetWorker()")
    val busy = method.indexOf("finishBackgroundBusyOperations()")
    assert(cancel >= 0 && forget > cancel && busy > forget)
    assert(source.contains("onRowsReady = () => if !closeStarted then reopenPendingEntryFilterPopup()"))
    assert(source.contains("onCompletion = () => if !closeStarted then pluginPrewarm.maybeStart()"))
    assert(source.contains("() => outputPreparation.isCurrent && entryScopeParent == scope"))
    assert(source.contains("else !closeStarted && snapshot.exists(sameSnapshot(_, value)) && captured.matches("))
  }

  test("row snapshot prewarm admission and publication respect window close") {
    val source = Files.readString(Path.of(System.getProperty("user.dir"))
      .resolve("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"), StandardCharsets.UTF_8)
    assert(source.contains("def closed: Boolean = closeStarted"))
    assert(source.contains("def snapshotMatches(value: MenuBuilderSnapshot): Boolean = snapshot.exists(sameSnapshot(_, value))"))
    assert(source.contains("def ensureContext(value: MenuBuilderSnapshot): Unit = ensureEntryRowSearchContext(value)"))
    assert(source.contains("def hasCachedRows: Boolean = entryRowSearchIndex.exists(_.snapshotRows.nonEmpty)"))
    assert(source.contains("def fingerprint: String = entryRowSearchContextFingerprint"))
    assert(source.contains("EntryRowSnapshotPrewarmController(logger, () => if !closeStarted then pluginPrewarm.maybeStart())"))

  }

  test("settings and reload delegate to shared qualified admission with window lifetime and UI bridges") {
    val source = Files.readString(Path.of(System.getProperty("user.dir"))
      .resolve("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"), StandardCharsets.UTF_8)
    assert(source.contains("workspaceReloadAdmission.saveBeforeWorkspaceChange(owner)"))
    assert(source.contains("private def loadSnapshot(forcePluginScan: Boolean = false): Unit = workspaceReloadAdmission.load(forcePluginScan)"))
    val start = source.indexOf("private lazy val workspaceReloadAdmission")
    val end = source.indexOf("private def loadSnapshotNow", start)
    assert(start >= 0 && end > start)
    val adapter = source.substring(start, end)
    assert(adapter.contains("def isOpen: Boolean = !closeStarted"))
    assert(adapter.contains("def snapshot: Option[MenuBuilderSnapshot] = MainWindow.this.snapshot"))
    assert(adapter.contains("def config: AppConfig = MainWindow.this.config"))
    assert(adapter.contains("def currentDraft(value: MenuBuilderSnapshot): MenuEditDraft = MainWindow.this.currentDraft(value)"))
    assert(adapter.contains("def retireGeneratedOutput(): Unit = generatedOutputRefreshWorker.retire()"))
    assert(adapter.contains("def clearReplacement(): Unit = draftReplacesManagedSession = false"))
    assert(adapter.contains("def loadNow(forcePluginScan: Boolean): Unit = loadSnapshotNow(forcePluginScan)"))
  }

  private def auditFile(sourceRoot: Path, path: Path): Vector[String] =
    val relativePath = sourceRoot.relativize(path).toString
    val lines = Files.readAllLines(path, StandardCharsets.UTF_8).asScala.toVector
    val workerDeclarations =
      lines.zipWithIndex.flatMap { case (line, index) =>
        ValWorkerPattern.findFirstMatchIn(line).map(matchResult => WorkerDeclaration(matchResult.group(1), index))
      }
    workerDeclarations.flatMap { declaration =>
      val window = lines.slice(declaration.lineIndex + 1, declaration.lineIndex + 81).mkString("\n")
      val executePattern = raw"\b${java.util.regex.Pattern.quote(declaration.name)}\.execute\(\)".r
      Option.when(executePattern.findFirstIn(window).isEmpty)(
        s"$relativePath:${declaration.lineIndex + 1} creates SwingWorker '${declaration.name}' without a nearby execute()"
      )
    }

  private final case class WorkerDeclaration(name: String, lineIndex: Int)

  private val ValWorkerPattern =
    raw"\bval\s+([A-Za-z_][A-Za-z0-9_]*)\s*(?::[^=]+)?=\s*new\s+SwingWorker\b".r
end SwingWorkerExecutionAuditSuite
