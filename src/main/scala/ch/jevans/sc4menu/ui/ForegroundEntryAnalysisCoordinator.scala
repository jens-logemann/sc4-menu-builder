package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.{EntryDisplayResolveOptions, MenuEditDraft}
import java.util.logging.Logger

private[ui] object ForegroundEntryAnalysisCoordinator:
  trait Host[A]:
    def closed: Boolean
    def snapshot: Option[A]
    def scope: Option[String]
    def requiredMode: TargetAnalysisDisplayMode
    def hasScope: Boolean
    def canAnalyze(value: A): Boolean
    def draft(value: A): MenuEditDraft
    def candidateScope(scope: Option[String], draft: MenuEditDraft): Option[AllEntryAnalysisCandidateScope]
    def startupRenderPending: Boolean
    def activeBackgroundPrewarm: Boolean
    def queueStartup(value: A, mode: TargetAnalysisDisplayMode, candidates: Option[AllEntryAnalysisCandidateScope]): Unit
    def queueVisibleIcons(value: A, reason: String): Unit
    def cancelPluginPrewarm(): Unit
    def begin(scopeLabel: String, status: Option[String]): MainWindowBusyOperation
    def build(value: A, scope: Option[String], draft: MenuEditDraft, publish: TargetAnalysisResult => Unit,
        cancel: () => Unit, options: EntryDisplayResolveOptions, candidates: Option[AllEntryAnalysisCandidateScope]): TargetAnalysisResult
    def mayApply(value: A, scope: Option[String]): Boolean
    def partialStatus(result: TargetAnalysisResult): Unit
    def failure(message: String): Unit
    def buttonEnabled(enabled: Boolean): Unit
    def maybeStartPluginPrewarm(): Unit
  trait View[A]:
    def measured(label: String, action: () => Unit): Unit
    def refreshGlobalIconSources(): Unit
    def requestGlobalIconSources(): Unit
    def queueAfterForeground(value: A, result: TargetAnalysisResult): Unit
    def refreshRows(selectFirst: Boolean): Unit
    def targetRows(result: TargetAnalysisResult): () => Unit
    def targetStatus(message: String): Unit
    def targetDetails(details: TargetReferenceStatusDetails): Unit
    def refreshOverview(): Unit
    def entryBusy(busy: Boolean): Unit
    def mainStatus(message: String, busy: Boolean): Unit

/** Foreground admission and accepted publication composed over the existing worker and Session owners. */
private[ui] final class ForegroundEntryAnalysisCoordinator[A](session: TargetAnalysisSession,
    foreground: ForegroundEntryAnalysisController[TargetAnalysisResult], busy: MainWindowBusySlot,
    host: ForegroundEntryAnalysisCoordinator.Host[A], view: ForegroundEntryAnalysisCoordinator.View[A], logger: Logger):
  def cached(scope: Option[String], mode: TargetAnalysisDisplayMode): Option[TargetAnalysisResult] =
    session.cache.best(scope, mode).orElse(session.current
      .filter(result => result.parentId == scope && result.complete && result.scopeCoverage.isFull)
      .filter(result => TargetAnalysisSessionCache.resultSatisfies(result, mode)))

  private def workerSatisfies(scope: Option[String], mode: TargetAnalysisDisplayMode,
      candidates: Option[AllEntryAnalysisCandidateScope]): Boolean =
    foreground.request.exists(request => request.parentId == scope && modeSatisfies(request.mode, mode) && request.candidateScope == candidates)

  private def modeSatisfies(candidate: TargetAnalysisDisplayMode, required: TargetAnalysisDisplayMode): Boolean =
    (candidate, required) match
      case (TargetAnalysisDisplayMode.IconImagesOnly, TargetAnalysisDisplayMode.NamesOnly) => false
      case (_, TargetAnalysisDisplayMode.NamesOnly) => true
      case (TargetAnalysisDisplayMode.WithIcons, _) => true
      case (TargetAnalysisDisplayMode.IconsOnly, TargetAnalysisDisplayMode.IconsOnly) => true
      case (TargetAnalysisDisplayMode.IconsOnly, TargetAnalysisDisplayMode.IconImagesOnly) => true
      case (TargetAnalysisDisplayMode.IconImagesOnly, TargetAnalysisDisplayMode.IconImagesOnly) => true
      case (TargetAnalysisDisplayMode.TextOnly, TargetAnalysisDisplayMode.TextOnly) => true
      case _ => false

  def updateButton(value: A): Unit = host.buttonEnabled(host.hasScope && host.canAnalyze(value) && foreground.isIdle)

  def ensure(value: A, requiredModeOverride: Option[TargetAnalysisDisplayMode] = None,
      statusOverride: Option[String] = None, renderCached: Boolean = true): Unit =
    val scope = host.scope
    val mode = requiredModeOverride.getOrElse(host.requiredMode)
    val draft = host.draft(value)
    val candidates = host.candidateScope(scope, draft)
    cached(scope, mode) match
      case Some(result) =>
        session.select(Some(result))
        if renderCached then render(result, selectFirst = false)
        if scope.isEmpty && mode == TargetAnalysisDisplayMode.NamesOnly then host.queueVisibleIcons(value, "cached all-entry rows")
      case None if host.canAnalyze(value) && EntryAnalysisForegroundPolicy.shouldUseStartupBackgroundAnalysis(
          host.startupRenderPending, scope, mode, candidates) => host.queueStartup(value, mode, candidates)
      case None if host.canAnalyze(value) && !workerSatisfies(scope, mode, candidates) &&
          EntryAnalysisForegroundPolicy.shouldUseActiveBackgroundPrewarm(host.activeBackgroundPrewarm, scope, mode, candidates) =>
        host.queueStartup(value, mode, candidates)
      case None if host.canAnalyze(value) =>
        if !workerSatisfies(scope, mode, candidates) then
          if !foreground.isIdle && foreground.request.exists(_.parentId == scope) then foreground.revoke()
          if foreground.isIdle then analyze(requiredModeOverride, statusOverride, Some(candidates))
      case _ => ()

  def analyze(requiredModeOverride: Option[TargetAnalysisDisplayMode] = None, statusOverride: Option[String] = None,
      candidateScopeOverride: Option[Option[AllEntryAnalysisCandidateScope]] = None): Unit =
    if host.closed then return
    host.snapshot match
      case None => ()
      case Some(_) if !foreground.isIdle => ()
      case Some(_) if !host.hasScope => ()
      case Some(value) if !host.canAnalyze(value) => ()
      case Some(value) =>
        val scope = host.scope
        val mode = requiredModeOverride.getOrElse(host.requiredMode)
        val options = EntryAnalysisDisplayPolicy.optionsFor(mode)
        host.cancelPluginPrewarm()
        val scopeLabel = if scope.nonEmpty then I18n.text("entries.scope.selectedMenu") else I18n.text("entries.scope.allEntries")
        val draft = host.draft(value)
        val candidates = candidateScopeOverride.getOrElse(host.candidateScope(scope, draft))
        logger.info(s"Starting entry analysis; parentId=${scope.getOrElse("all")}; " +
          candidates.map(scope => s"candidateTargets=${scope.targets.size}; candidateReason=${scope.reason}").getOrElse("coverage=full"))
        val operation = host.begin(scopeLabel, statusOverride)
        foreground.start(ForegroundEntryAnalysisController.Request(scope, mode, candidates), operation,
          (cancel, publish) => host.build(value, scope, draft, publish, cancel, options, candidates),
          () => !host.closed && host.mayApply(value, scope),
          (latest, publication) =>
            busy.update(operation, latest.message)
            if publication.isCurrent() then host.partialStatus(latest),
          (result, publication) =>
            session.select(Some(result))
            render(result, selectFirst = false, foregroundPublication = Some(publication)),
          host.failure,
          mayComplete =>
            host.snapshot.foreach(updateButton)
            if mayComplete() then host.maybeStartPluginPrewarm())

  def render(result: TargetAnalysisResult, selectFirst: Boolean = false,
      foregroundPublication: Option[ForegroundEntryAnalysisController.Publication] = None): Unit =
    def mayRender: Boolean = foregroundPublication.forall(_.isCurrent())
    if !mayRender || result.parentId != host.scope then return
    var displayResult = result
    if result.complete then
      view.measured("target analysis cache update", () => {
        session.cacheResult(result)
        displayResult = session.cache.best(result.parentId, host.requiredMode).getOrElse(result)
      })
      if !mayRender then return
      if result.parentId.isEmpty && result.entryDisplaysIncludeIcons then view.refreshGlobalIconSources()
      else if GlobalIconSourcePrewarmPolicy.afterTargetAnalysis(result.parentId, result.entryDisplaysIncludeIcons) then view.requestGlobalIconSources()
      if !mayRender then return
      host.snapshot.foreach(value => view.queueAfterForeground(value, result))
    if !mayRender then return
    val resolution = displayResult.resolution
    session.select(Some(displayResult))
    view.measured("refresh entry table after target analysis", () => view.refreshRows(selectFirst))
    if !mayRender then return
    val targetRows = view.targetRows(displayResult)
    view.measured("refresh target reference diagnostics", targetRows)
    if !mayRender then return
    if !result.complete && resolution.targets.isEmpty then
      view.targetStatus(I18n.text("entries.status.partialElapsed", result.message, result.elapsed.toMillis))
    else view.targetDetails(TargetReferenceStatusDetails(resolution.targets.size, displayResult.entryDisplays.displaysByKey.size,
      resolution.installedCount, resolution.notInstalledCount, resolution.cleanupCandidates.size, result.elapsed.toMillis, result.message))
    if !mayRender then return
    if result.complete then view.measured("refresh diagnostics overview after target analysis", () => view.refreshOverview())
    if !mayRender then return
    if result.complete then
      view.entryBusy(false)
      val scopeLabel = if result.parentId.nonEmpty then I18n.text("entries.scope.selectedEntries") else I18n.text("entries.scope.allEntries")
      val message = I18n.text("entries.status.resolvedScope", scopeLabel, result.elapsed.toMillis)
      if !mayRender then return
      foregroundPublication match
        case Some(publication) => publication.finish(busy, message, () => view.mainStatus(message, false))
        case None if busy.isActive => busy.finishCurrent(Some(message))
        case None => view.mainStatus(message, false)
    else
      view.entryBusy(true)
      if !mayRender then return
      foregroundPublication match
        case Some(publication) => publication.update(busy, result.message, () => view.mainStatus(result.message, true))
        case None if busy.isActive => busy.updateCurrent(result.message)
        case None => view.mainStatus(result.message, true)
