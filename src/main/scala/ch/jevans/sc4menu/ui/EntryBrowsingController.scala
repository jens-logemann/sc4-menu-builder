package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.MenuEntryRef
import ch.jevans.sc4menu.perf.PerformanceTiming
import java.util.concurrent.Executor
import java.util.logging.{Level, Logger}
import javax.swing.{JTable, SwingUtilities}
import scala.concurrent.duration.Duration
import scala.util.control.NonFatal

private[ui] object EntryBrowsingController:
  type RowKey = (String, MenuEntryRef)
  final case class Admission[S](value: S, scope: Option[String], selectMenuRequired: Boolean)
  final case class Miss(build: (() => Boolean) => EntryRowsRefreshController.Result,
      adopt: EntryRowsRefreshController.Result => Unit)
  /** Miss-only materialization and persistence are deferred until the projection cache misses. */
  final case class Prepared(cacheHit: Option[EntryTableRowsBuilder.Result], miss: () => Miss, isCurrent: () => Boolean)
  trait Host[S]:
    def prepareContext(): Option[Admission[S]]
    def prepareRows(value: S, scope: Option[String]): Prepared
    def dragSelection: Option[TableSelectionState[RowKey]]
    def rowsInstalled(): Unit
    def savedSelection(keys: Vector[RowKey], selectFirst: Boolean): Option[TableSelectionState[RowKey]]
    def finishSelection(hasRestoredSelection: Boolean, selectFirst: Boolean): Unit
    def updateDetails(): Unit
    def editorReady: Boolean
    def focusEditor(row: EntryTableRow): Unit
    def rowsReady(): Unit
    def cacheHitReady(): Unit
    def isOpen: Boolean

/** Owns row admission, accepted table publication, restoration and selected-icon view lifetime. */
private[ui] final class EntryBrowsingController[S](table: JTable, model: EntryTableModel, bar: SearchFilterBar,
    worker: EntryRowsRefreshController, iconExecutor: Executor, logger: Logger, host: EntryBrowsingController.Host[S]):
  import EntryBrowsingController.*
  private var displayed = Vector.empty[EntryTableRow]
  private var menuRowsValue = Vector.empty[EntryTableRow]
  private var publishedScope: Option[Option[String]] = None
  private var counts = EntryFilterCounts.Empty
  private var pendingViewport: Option[TableViewportState[RowKey]] = None
  private var pendingSelection: Option[TableSelectionState[RowKey]] = None
  private var pendingEditor: Option[RowKey] = None
  @volatile private var iconEpoch = 0L

  def displayedRows: Vector[EntryTableRow] = displayed
  def menuRows: Vector[EntryTableRow] = menuRowsValue
  def filterCounts: EntryFilterCounts = counts
  def stageRestoration(viewport: Option[TableViewportState[RowKey]], selection: Option[TableSelectionState[RowKey]]): Unit =
    requireEdt()
    pendingViewport = viewport
    pendingSelection = selection
  /** Edit refresh prefers a fresh capture; ordinary refresh prefers already staged intent. */
  def preserveCurrentRestoration(): Unit =
    requireEdt()
    pendingViewport = TableViewportPreserver.capture(table, MenuEntryUiKeys.rowKeys(displayed)).orElse(pendingViewport)
    pendingSelection = host.dragSelection.orElse(TableSelectionPreserver.capture(table, MenuEntryUiKeys.rowKeys(displayed)))
      .orElse(pendingSelection)
  def clearRestoration(): Unit = stageRestoration(None, None)
  def deferEditor(key: RowKey): Unit =
    requireEdt()
    pendingEditor = Some(key)
  /** Full-load callers retain their existing model-clear and worker reset boundaries. */
  def forgetPublishedRows(): Unit =
    requireEdt()
    displayed = Vector.empty
    menuRowsValue = Vector.empty
    publishedScope = None

  def refresh(selectFirst: Boolean): Unit =
    requireEdt()
    host.prepareContext().foreach { admission =>
      if selectFirst then clearRestoration()
      if admission.selectMenuRequired then
        clearPendingRows(I18n.text("entries.status.selectMenu"), busy = false)
        host.rowsReady()
      else
        val scope = admission.scope
        if EntryScopeRefreshPolicy.shouldClearRowsBeforeScopeRefresh(publishedScope, scope, displayed.size) then
          clearPendingRows(I18n.text("entries.status.building"), busy = true)
        val viewport = Option.when(!selectFirst)(pendingViewport.orElse(
          TableViewportPreserver.capture(table, MenuEntryUiKeys.rowKeys(displayed)))).flatten
        val selection = Option.when(!selectFirst)(host.dragSelection.orElse(pendingSelection).orElse(
          TableSelectionPreserver.capture(table, MenuEntryUiKeys.rowKeys(displayed)))).flatten
        iconEpoch += 1
        val request = worker.beginRequest()
        val prepared = host.prepareRows(admission.value, scope)
        prepared.cacheHit match
          case Some(result) =>
            publish(result, selectFirst, viewport, selection, scope)
            host.cacheHitReady()
          case None =>
            bar.setStatus(I18n.text("entries.status.building"), busy = true)
            val miss = prepared.miss()
            worker.start(request, miss.build, prepared.isCurrent,
              completed =>
                miss.adopt(completed)
                publish(completed.rows, selectFirst, viewport, selection, scope),
              Some(() => if host.isOpen then refresh(selectFirst)))
    }

  def clearPendingRows(message: String, busy: Boolean): Unit =
    requireEdt()
    iconEpoch += 1
    worker.beginRequest()
    forgetPublishedRows()
    model.clearRows()
    bar.setStatus(message, busy = busy)
    host.updateDetails()

  private[ui] def publish(result: EntryTableRowsBuilder.Result, selectFirst: Boolean,
      viewport: Option[TableViewportState[RowKey]], selection: Option[TableSelectionState[RowKey]], scope: Option[String]): Unit =
    requireEdt()
    val started = System.nanoTime()
    try
      menuRowsValue = result.menuScopeRows
      counts = result.filterCounts
      bar.setActiveFilterCount(result.activeFilterCount)
      displayed = result.displayedRows
      publishedScope = Some(scope)
      host.rowsInstalled()
      EntryNameRenderer.setDecodeIconsOnRender(table, enabled = scope.isEmpty)
      model.setRows(result.displayedRows)
      scheduleIcons(result.displayedRows, scope)
      val suffix = s" (${result.displayedRows.size} of ${result.availableCount})"
      bar.setStatus(MenuLabelText.withoutTrailingButtonId(result.scopeLabel) + suffix, busy = false)
      if result.displayedRows.nonEmpty && selectFirst then table.setRowSelectionInterval(0, 0)
      val keys = MenuEntryUiKeys.rowKeys(displayed)
      val savedSelection = host.savedSelection(keys, selectFirst)
      val selectionToRestore = selection.orElse(savedSelection)
      if viewport.nonEmpty && viewport.forall(state => TableViewportPreserver.canResolve(state, keys)) then
        TableViewportPreserver.restoreLater(table, viewport, keys)
        pendingViewport = None
      if selectionToRestore.nonEmpty && selectionToRestore.forall(state => TableSelectionPreserver.canResolve(state, keys)) then
        TableSelectionPreserver.restoreLater(table, selectionToRestore, keys)
        pendingSelection = None
      host.finishSelection(selectionToRestore.nonEmpty, selectFirst)
      openPendingEditor()
      host.rowsReady()
    finally
      val elapsed = Duration.fromNanos(System.nanoTime() - started).toMillis
      if elapsed >= 250L then logger.warning(s"Slow UI phase: apply entry rows took $elapsed ms")

  private def openPendingEditor(): Unit =
    pendingEditor.foreach { (parent, entry) =>
      if host.editorReady then
        pendingEditor = None
        menuRowsValue.find(row => row.parentId == parent && MenuEntryUiKeys.entryRef(row) == entry)
          .orElse(displayed.find(row => row.parentId == parent && MenuEntryUiKeys.entryRef(row) == entry))
          .foreach(row => SwingUtilities.invokeLater(() => host.focusEditor(row)))
    }

  private def scheduleIcons(rows: Vector[EntryTableRow], scope: Option[String]): Unit =
    if !EntryRowIconPreparation.shouldPrepare(scope, rows.size) then return
    val requestId = iconEpoch
    val rowsToPrepare = rows.take(EntryRowIconPreparation.MaxPreparedSelectedMenuRows)
    if !rowsToPrepare.exists(row => row.displayIcon.nonEmpty && !row.isDisplayIconPrepared) then return
    try iconExecutor.execute(() =>
      val started = System.nanoTime()
      val prepared = EntryRowIconPreparation.prepareRows(rowsToPrepare,
        () => requestId != iconEpoch || Thread.currentThread().isInterrupted)
      val elapsed = Duration.fromNanos(System.nanoTime() - started)
      if prepared > 0 && requestId == iconEpoch then
        if elapsed.toMillis >= 1000 then logger.info(
          s"Prepared selected entry icons asynchronously in ${PerformanceTiming.format(elapsed)}; " +
            s"icons=$prepared; rows=${rowsToPrepare.size}; scope=${scope.getOrElse("all")}")
        SwingUtilities.invokeLater(() =>
          if requestId == iconEpoch && publishedScope.contains(scope) &&
            rowsToPrepare.exists(row => displayed.exists(_ eq row)) then table.repaint()))
    catch case NonFatal(error) => logger.log(Level.FINE, "Could not schedule selected entry icon preparation", error)

  private def requireEdt(): Unit = require(SwingUtilities.isEventDispatchThread, "Entry browsing belongs to EDT")
