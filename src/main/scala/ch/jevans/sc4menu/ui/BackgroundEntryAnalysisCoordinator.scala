package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{EntryDisplayResolveOptions, MenuEditDraft}
import java.util.logging.Logger

private[ui] object BackgroundEntryAnalysisCoordinator:
  enum Completion:
    case Metadata, Names, Icons
  trait Host[A]:
    def scope: Option[String]
    def filterBySelectedNode: Boolean
    def allEntriesVisible: Boolean
    def requiredMode: TargetAnalysisDisplayMode
    def startupComplete: Boolean
    def rowSearchFactsReady: Boolean
    def hasMetadata(value: A): Boolean
    def globalIconsRequested: Boolean
    def draft(value: A): MenuEditDraft
    def candidates(draft: MenuEditDraft): Option[AllEntryAnalysisCandidateScope]
    def markStarted(): Unit
    def queueNames(value: A, candidates: Option[AllEntryAnalysisCandidateScope]): Unit
    def queueIcons(value: A): Unit
    def yieldValidation(reason: String): Unit
    def maybeStart(): Unit
    def queueRowSnapshot(value: A, analysis: TargetAnalysisResult): Unit
    def refreshRows(): Unit
    def requestGlobalIcons(value: A): Unit
    def refreshGlobalIcons(): Unit
    def completeExportLabels(analysis: TargetAnalysisResult): Unit
    def queueOutputHealth(): Unit
    def refreshOverview(value: A): Unit
    def scheduleCompletionCheck(): Unit
    def status(value: A, completion: Completion, analysis: Option[TargetAnalysisResult]): Option[String]

/** Background display readiness and adoption; physical prewarm scheduling remains with its existing owner. */
private[ui] final class BackgroundEntryAnalysisCoordinator[A](session: TargetAnalysisSession,
    host: BackgroundEntryAnalysisCoordinator.Host[A], logger: Logger):
  import BackgroundEntryAnalysisCoordinator.Completion

  def refreshVisibleRows(): Unit =
    if host.scope.isEmpty && !host.filterBySelectedNode then
      session.cache.allEntryDisplayForRows(host.requiredMode).foreach { analysis =>
        session.select(Some(analysis))
        host.refreshRows()
      }

  def apply(value: A, options: EntryDisplayResolveOptions, analysis: TargetAnalysisResult): Unit =
    analysis.scopeCoverage match
      case TargetAnalysisScopeCoverage.Full =>
        session.cacheResult(None, options, analysis)
        host.queueRowSnapshot(value, analysis)
        refreshVisibleRows()
      case TargetAnalysisScopeCoverage.CandidateTargets(targets)
          if host.scope.isEmpty && !host.filterBySelectedNode &&
            TargetAnalysisSessionCache.resultSatisfies(analysis, host.requiredMode) &&
            host.candidates(host.draft(value)).exists(_.targets == targets) =>
        session.select(Some(analysis))
        host.refreshRows()
      case TargetAnalysisScopeCoverage.CandidateTargets(targets) =>
        logger.fine(s"Discarded stale candidate all-entry prewarm result; candidateTargets=${targets.size}")

  def queue(value: A, candidates: Option[AllEntryAnalysisCandidateScope], includeIcons: Boolean, reason: String): Boolean =
    var queued = false
    if !session.cache.hasAllEntryNames then
      logger.info(s"Queueing all-entry display-name prewarm after $reason" +
        candidates.map(scope => s"; candidateTargets=${scope.targets.size}; candidateReason=${scope.reason}").getOrElse(""))
      host.markStarted()
      host.queueNames(value, candidates)
      queued = true
    if includeIcons && candidates.isEmpty && !session.cache.hasAllEntryIcons then
      logger.info(s"Queueing all-entry icon prewarm after $reason")
      host.markStarted()
      host.queueIcons(value)
      queued = true
    if queued then
      host.yieldValidation(s"all-entry display prewarm queued after $reason")
      host.maybeStart()
    queued

  def includeIcons(mode: TargetAnalysisDisplayMode, candidates: Option[AllEntryAnalysisCandidateScope]): Boolean =
    val needsIcons = mode match
      case TargetAnalysisDisplayMode.WithIcons | TargetAnalysisDisplayMode.IconsOnly | TargetAnalysisDisplayMode.IconImagesOnly => true
      case TargetAnalysisDisplayMode.NamesOnly | TargetAnalysisDisplayMode.TextOnly => false
    AllEntryDisplayPrewarmPolicy.shouldIncludeIcons(host.allEntriesVisible, host.globalIconsRequested, needsIcons, candidates.nonEmpty)

  def queueVisibleIcons(value: A, reason: String): Boolean =
    if host.allEntriesVisible && !session.cache.hasAllEntryIconsForRows then queue(value, None, true, reason)
    else false

  def queueStartup(value: A, mode: TargetAnalysisDisplayMode, candidates: Option[AllEntryAnalysisCandidateScope]): Unit =
    logger.info(s"Deferring startup all-entry foreground analysis; requiredMode=$mode; " +
      candidates.map(scope => s"candidateTargets=${scope.targets.size}; ").getOrElse("") +
      "background prewarm will hydrate entry rows")
    queue(value, candidates, mode != TargetAnalysisDisplayMode.NamesOnly && includeIcons(mode, candidates),
      "startup all-entry foreground deferral")

  def afterForeground(value: A, result: TargetAnalysisResult): Unit =
    if result.parentId.isEmpty || !result.complete || !host.hasMetadata(value) then return
    if !AllEntryDisplayPrewarmPolicy.shouldQueueAfterSelectedMenuAnalysis(host.startupComplete, host.rowSearchFactsReady) then
      if AllEntryDisplayPrewarmPolicy.shouldQueueColdNameRebuildAfterSelectedMenuAnalysis(host.startupComplete, host.rowSearchFactsReady) then
        queue(value, None, false, s"cold selected-menu row-search rebuild after foreground ${result.parentId.getOrElse("all")} analysis")
      logger.info("Skipped broad all-entry display prewarm after selected-menu analysis because entry row search facts are cold")
      return
    queue(value, None, includeIcons(TargetAnalysisDisplayMode.NamesOnly, None), s"foreground ${result.parentId.getOrElse("all")} analysis")
    if host.globalIconsRequested then host.requestGlobalIcons(value)

  def metadataLoaded(value: A): Option[String] =
    host.markStarted()
    queue(value, None, false, "background metadata prewarm")
    if session.cache.hasAllEntryNamesForRows then queueVisibleIcons(value, "background metadata prewarm")
    if host.globalIconsRequested then host.requestGlobalIcons(value)
    host.queueOutputHealth()
    complete(value, Completion.Metadata, None)

  def namesLoaded(value: A, analysis: TargetAnalysisResult): Option[String] =
    host.markStarted()
    apply(value, EntryDisplayResolveOptions.NamesOnly, analysis)
    analysis.scopeCoverage match
      case TargetAnalysisScopeCoverage.Full =>
        host.completeExportLabels(analysis)
        queue(value, None, includeIcons(TargetAnalysisDisplayMode.NamesOnly, None), "background all-entry names prewarm")
      case TargetAnalysisScopeCoverage.CandidateTargets(_) =>
        if host.globalIconsRequested then host.requestGlobalIcons(value)
    complete(value, Completion.Names, Some(analysis))

  def iconsLoaded(value: A, analysis: TargetAnalysisResult): Option[String] =
    host.markStarted()
    apply(value, EntryDisplayResolveOptions.IconImagesOnly, analysis)
    host.refreshGlobalIcons()
    complete(value, Completion.Icons, Some(analysis))

  private def complete(value: A, completion: Completion, analysis: Option[TargetAnalysisResult]): Option[String] =
    host.refreshOverview(value)
    host.scheduleCompletionCheck()
    host.status(value, completion, analysis)
