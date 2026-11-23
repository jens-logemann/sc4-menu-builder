package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import javax.swing.{JTree, SwingUtilities}
import javax.swing.tree.{DefaultMutableTreeNode, DefaultTreeModel, TreePath}

private[ui] object TreeBrowsingController:
  final case class SelectionFacts(currentParent: Option[String], workspaceRestore: Boolean, savedParent: Option[String])
  type Builder = (() => Boolean) => MenuTreeModelBuilder.Result
  trait Host[S]:
    def isOpen: Boolean
    def selectionFacts: SelectionFacts
    def expandedParentIds: Option[Set[String]]
    def needsSummaryPreparation: Boolean
    def prepareSummaryAndKeepProvisional(value: S): Boolean
    def captureBuilder(value: S): Builder
    def isSnapshotCurrent(value: S): Boolean
    def renderingStarted(): Unit
    def countsPublished(): Unit
    def revealExportButtons(): Boolean
    def settleStartupEntries(): Unit

/** Owns filtered tree admission, accepted model publication and view restoration on EDT. */
private[ui] final class TreeBrowsingController[S](tree: JTree, worker: TreeModelBuildController[MenuTreeModelBuilder.Result],
    busy: MainWindowBusySlot, initialParent: Option[String], host: TreeBrowsingController.Host[S]):
  private var pendingViewport: Option[TreeViewportState] = None
  private var restoreSelectionViewport = true
  private var revealParent = initialParent
  private var revealToken = 0L
  private var renderSelectionEntries = true
  private var suppressExpansionPreferences = false
  private var visible = 0
  private var total = 0

  def visibleCount: Int = visible
  def totalCount: Int = total
  def pendingParent: Option[String] = revealParent
  def selectionRendersEntries: Boolean = renderSelectionEntries
  def expansionPreferencesSuppressed: Boolean = suppressExpansionPreferences

  def recordCounts(visibleCount: Int, totalCount: Int): Unit =
    requireEdt()
    visible = visibleCount
    total = totalCount

  def prepareReloadSelection(parent: Option[String]): Unit =
    requireEdt()
    restoreSelectionViewport = parent.nonEmpty
    revealParent = parent
    revealToken += 1

  def revealContainingParent(parent: String): Unit =
    requireEdt()
    revealParent = Some(parent)
    restoreSelectionViewport = true

  def renderWhenReady(value: S, selectParent: Option[String] = None, expandParent: Option[String] = None,
      renderEntriesOnSelection: Boolean = true): Unit =
    requireEdt()
    if host.needsSummaryPreparation then
      if !restoreSelectionViewport then pendingViewport = pendingViewport.orElse(TreeViewportPreserver.capture(tree))
      if host.prepareSummaryAndKeepProvisional(value) then return
    render(value, selectParent, expandParent, renderEntriesOnSelection)

  def render(value: S, selectParent: Option[String] = None, expandParent: Option[String] = None,
      renderEntriesOnSelection: Boolean = true): Unit =
    requireEdt()
    if !host.isOpen then return
    val facts = host.selectionFacts
    val selectedParent = selectParent.orElse(facts.currentParent)
      .orElse(Option.when(restoreSelectionViewport)(revealParent).flatten)
      .orElse(Option.when(facts.workspaceRestore)(revealParent).flatten)
      .orElse(Option.when(facts.workspaceRestore)(facts.savedParent).flatten)
    val pending = Option.unless(restoreSelectionViewport)(pendingViewport).flatten
    val current = Option.unless(restoreSelectionViewport)(TreeViewportPreserver.capture(tree)).flatten
    val request = worker.beginRequest()
    host.renderingStarted()
    val operation = busy.begin(I18n.text("tree.status.renderingFilteredTree"))
    val build = host.captureBuilder(value)
    worker.start(request, operation, build,
      isContextCurrent = () => host.isOpen && host.isSnapshotCurrent(value),
      onPublish = result => publish(result, selectedParent, expandParent, pending, current, renderEntriesOnSelection),
      onSettled = () => if renderEntriesOnSelection then host.settleStartupEntries())

  private[ui] def publish(result: MenuTreeModelBuilder.Result, selectedParent: Option[String], expandParent: Option[String],
      pending: Option[TreeViewportState], current: Option[TreeViewportState], renderEntriesOnSelection: Boolean): Unit =
    requireEdt()
    def applyModel(): Unit =
      tree.setModel(DefaultTreeModel(result.root))
      recordCounts(result.visibleCount, result.totalCount)
      host.countsPublished()
      restoreExpansion()
      expandParent.flatMap(findVisibleParentPath).foreach(tree.expandPath)
      val restoredParentPath = if host.revealExportButtons() then None else selectVisibleParent(selectedParent)
      if restoredParentPath.isEmpty && tree.getSelectionPath == null && tree.getRowCount > 0 then tree.setSelectionRow(0)
      val keys = TreeViewportPreserver.rowKeys(tree)
      val shouldReveal = restoreSelectionViewport && selectedParent.exists(id => revealParent.contains(id))
      if shouldReveal && restoredParentPath.nonEmpty then
        val token = revealToken
        restoredParentPath.foreach(path => TreeViewportPreserver.scrollPathToTopLater(tree, path, () =>
          if revealToken == token then
            restoreSelectionViewport = false
            revealParent = None
            pendingViewport = None))
        pendingViewport = None
      else
        val viewport = TreeViewportPreserver.chooseRestorable(pending, current, keys)
        viewport.foreach { value =>
          TreeViewportPreserver.restoreNow(tree, value)
          TreeViewportPreserver.restoreLater(tree, Some(value))
        }
        if pending.exists(viewport.contains) then pendingViewport = None
    if renderEntriesOnSelection then applyModel() else withoutSelectionEntryRender(applyModel())
    host.settleStartupEntries()

  def restoreExpansion(): Unit =
    requireEdt()
    withoutExpansionPreferenceCapture {
      host.expandedParentIds match
        case Some(ids) => TreeExpansionSupport.restoreExpandedParentIds(tree, ids)
        case None => TreeExpansionSupport.expandAll(tree)
    }

  def withoutSelectionEntryRender[A](body: => A): A =
    requireEdt()
    val previous = renderSelectionEntries
    renderSelectionEntries = false
    try body finally renderSelectionEntries = previous

  private[ui] def withoutExpansionPreferenceCapture[A](body: => A): A =
    requireEdt()
    val previous = suppressExpansionPreferences
    suppressExpansionPreferences = true
    try body finally suppressExpansionPreferences = previous

  private def selectVisibleParent(parent: Option[String]): Option[TreePath] =
    parent.flatMap(findVisibleParentPath).map { path => tree.setSelectionPath(path); path }

  private[ui] def findVisibleParentPath(parent: String): Option[TreePath] =
    requireEdt()
    var row = 0
    while row < tree.getRowCount do
      val path = tree.getPathForRow(row)
      path.getLastPathComponent match
        case node: DefaultMutableTreeNode => node.getUserObject match
          case payload: MenuTreePayload if payload.parentId.exists(_.equalsIgnoreCase(parent)) => return Some(path)
          case _ => ()
        case _ => ()
      row += 1
    None

  private def requireEdt(): Unit = require(SwingUtilities.isEventDispatchThread, "Tree browsing belongs to EDT")
