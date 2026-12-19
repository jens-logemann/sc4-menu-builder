package ch.jevans.sc4menu.ui

import javax.swing.SwingUtilities

private[ui] object WorkspaceSnapshotRenderer:
  final case class Selection(entriesTabSelected: Boolean, filterBySelectedMenu: Boolean,
      pendingTreeParent: Option[String], currentEntryParent: Option[String],
      savedEntryParent: Option[String], savedTreeParent: Option[String])
  trait Host[S]:
    def restoreDraft(value: S, startup: Boolean): Unit
    def refreshDraftChrome(): Unit
    def stageStartup(pending: Boolean): Unit
    def selection: Selection
    def renderEntries(value: S, parent: Option[String]): Unit
    def renderTree(value: S, renderEntriesOnSelection: Boolean): Unit
    def refreshInspection(value: S): Unit
    def queueMetadata(value: S): Unit
    def validateManifest(value: S, generation: Long): Unit

/** Accepted snapshot rendering order; locale refresh deliberately retains its distinct edit-preserving path. */
private[ui] final class WorkspaceSnapshotRenderer[S](host: WorkspaceSnapshotRenderer.Host[S]):
  def render(value: S, generation: Long, startup: Boolean): Unit =
    require(SwingUtilities.isEventDispatchThread, "Snapshot rendering belongs to EDT")
    host.restoreDraft(value, startup)
    host.refreshDraftChrome()
    host.stageStartup(startup)
    val selected = host.selection
    val initialParent = StartupEntryRenderSelection.parentForInitialRender(startup,
      selected.entriesTabSelected, selected.filterBySelectedMenu, selected.pendingTreeParent,
      selected.currentEntryParent, selected.savedEntryParent, selected.savedTreeParent)
    initialParent.foreach(parent => host.renderEntries(value, parent))
    host.renderTree(value, renderEntriesOnSelection = startup && initialParent.isEmpty)
    host.refreshInspection(value)
    if startup then
      host.queueMetadata(value)
      host.validateManifest(value, generation)
