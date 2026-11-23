package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{TreeEntrySummaryCacheLoad, TreeEntrySummaryCacheResolution, TreeEntrySummaryCacheStatus}
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.{MenuEditDraft, MenuEditOperation, MenuEntryRef, MenuTreeEntrySummary, MenuTreeEntrySummaryDelta}
import ch.jevans.sc4menu.cache.DisplaySnapshotRequest
import java.util.logging.Logger

private[ui] object TreeEntrySummaryCoordinator:
  trait Host[A]:
    def snapshot: Option[A]
    def needsSummary: Boolean
    def draft(value: A): MenuEditDraft
    def load(value: A, draft: MenuEditDraft): TreeEntrySummaryCacheLoad
    def resolve(value: A, draft: MenuEditDraft, loaded: TreeEntrySummaryCacheLoad, progress: String => Unit): TreeEntrySummaryCacheResolution
    def save(value: A, draft: MenuEditDraft, summary: MenuTreeEntrySummary, sourceComplete: Boolean): Either[String, Boolean]
    def cachedInstalledClassifier(value: A, request: DisplaySnapshotRequest): Option[MenuEntryRef => Boolean]
    def entryRef(row: EntryTableRow): MenuEntryRef
    def preparationDetails: String
    def progress(message: String): Unit
    def failure(): Unit
    def updateFilterUi(): Unit
    def refreshOverview(value: A): Unit
    def refreshOverview(): Unit
    def render(value: A): Unit
    def renderWhenReady(value: A): Unit
    def maybeStartPluginPrewarm(): Unit

/** Owns summary readiness, cache adoption and incremental draft updates over the existing physical worker. */
private[ui] final class TreeEntrySummaryCoordinator[A](busy: MainWindowBusySlot, host: TreeEntrySummaryCoordinator.Host[A], logger: Logger):
  private var selected: Option[MenuTreeEntrySummary] = None
  private var completeSource = false
  val worker = TreeFilterSummaryController[TreeEntrySummaryCacheResolution](busy, logger, host.progress, host.failure,
    () => host.snapshot.foreach(host.renderWhenReady),
    () => { host.updateFilterUi(); host.refreshOverview(); host.maybeStartPluginPrewarm() })
  def summary: Option[MenuTreeEntrySummary] = selected
  def sourceComplete: Boolean = completeSource
  def clear(): Unit = selected = None
  def needsPreparation: Boolean = host.needsSummary && selected.isEmpty
  def loading: Boolean = worker.hasWorker || needsPreparation
  def prepareAndKeepProvisional(value: A, currentTreeRows: => Int): Boolean =
    ensure(value)
    TreeEntrySummaryRenderPolicy.shouldKeepProvisionalTree(selected.nonEmpty, currentTreeRows)

  def ensure(value: A): Unit =
    if !host.needsSummary || selected.nonEmpty || worker.hasWorker then return
    val draft = host.draft(value)
    val cached = host.load(value, draft)
    cached match
      case load if load.status == TreeEntrySummaryCacheStatus.Hit && load.summary.nonEmpty =>
        val summary = load.summary.get
        selected = Some(summary)
        completeSource = true
        logger.info(s"Loaded tree filter summary cache; parents=${summary.countsByParentId.size}")
        host.updateFilterUi()
        host.refreshOverview(value)
        return
      case load if load.status == TreeEntrySummaryCacheStatus.Corrupt =>
        load.message.foreach(message => logger.warning(s"Tree filter summary cache was corrupt; preparing a replacement: $message"))
      case _ => ()
    logger.info(host.preparationDetails)
    val message = I18n.text("tree.status.preparingFilters")
    host.progress(message)
    val operation = busy.begin(message)
    worker.start(operation,
      progress => host.resolve(value, draft, cached, progress),
      result =>
        val summary = result.summary
        if host.draft(value).operations == draft.operations then
          selected = Some(summary)
          completeSource = result.sourceComplete
          val source = if result.built then I18n.text("tree.status.prepared") else I18n.text("tree.status.loaded")
          logger.info(s"$source tree filter summary; parents=${summary.countsByParentId.size}")
          result.saveMessage.foreach(message => logger.warning(s"Could not save tree filter summary cache: $message"))
          host.snapshot.foreach(host.render)
          TreeFilterSummaryApplyResult.Applied(Some(I18n.text("tree.status.filtersPrepared")))
        else
          logger.info("Discarding stale tree filter summary because draft operations changed while it was building")
          clear()
          TreeFilterSummaryApplyResult.RetryLatestSummary(I18n.text("tree.status.filtersChanged")))

  def updateDraft(operations: Vector[MenuEditOperation], rows: Vector[EntryTableRow]): Unit =
    selected = for
      value <- host.snapshot
      summary <- selected
      installed <- classifier(value, operations, rows)
      updated <- MenuTreeEntrySummaryDelta.applyOperations(summary, operations, installed)
    yield updated
    for
      value <- host.snapshot
      summary <- selected
    do host.save(value, host.draft(value), summary, completeSource).left.foreach(message =>
      logger.warning(s"Could not save tree filter summary cache: $message"))
    host.refreshOverview()

  private def classifier(value: A, operations: Vector[MenuEditOperation], rows: Vector[EntryTableRow]): Option[MenuEntryRef => Boolean] =
    val entries = MenuTreeEntrySummaryDelta.entriesForInstalledLookup(operations)
    val rowInstalled = rows.flatMap(row => row.installed.map(installed => host.entryRef(row) -> installed)).toMap
    if entries.nonEmpty && entries.forall(rowInstalled.contains) then Some(entry => rowInstalled.getOrElse(entry, false))
    else
      val requested = DisplaySnapshotRequest.targeted(MenuTreeEntrySummaryDelta.entryTgisForInstalledLookup(operations))
      host.cachedInstalledClassifier(value, requested).orElse(Option.when(requested == DisplaySnapshotRequest.None)((_: MenuEntryRef) => false))
