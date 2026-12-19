package ch.jevans.sc4menu.ui

import javax.swing.SwingUtilities
import scala.util.control.NonFatal

private[ui] object WorkspaceSnapshotPublication:
  trait Host[A]:
    def isOpen: Boolean
    def installSnapshot(loaded: A): Unit
    def installManagedProject(loaded: A): Unit
    def installDisplayStores(loaded: A): Unit
    def reportLoaded(loaded: A): Unit
    /** Blocks editing after a failure that left the snapshot installed without its saved draft. */
    def withdrawWorkspace(): Unit
    def renderLoaded(loaded: A, generation: Long): Unit
    def loadedStatus(loaded: A): String
    def afterLoaded(loaded: A, message: String): Unit
  trait View:
    def updateProgress(message: String): Unit
    def finishBusy(message: Option[String]): Unit
    def maintenanceAvailable(): Unit
    def refreshRebuildBanner(): Unit

/** Accepted full-load publication; the worker retains physical IO and completion admission. */
private[ui] final class WorkspaceSnapshotPublication[A](transitions: WorkspaceTransitionState,
    rebuild: CacheRebuildRefreshState, host: WorkspaceSnapshotPublication.Host[A]):
  def prepare(generation: Long, rebuildToken: Long, view: WorkspaceSnapshotPublication.View): SnapshotLoadHost[A] =
    require(SwingUtilities.isEventDispatchThread, "Snapshot publication preparation belongs to EDT")
    new SnapshotLoadHost[A]:
      def isOpen: Boolean = host.isOpen
      def isCurrent: Boolean = generation == transitions.generation
      def updateProgress(message: String): Unit = view.updateProgress(message)
      def publishLoaded(loaded: A): String =
        try
          host.installSnapshot(loaded)
          host.installManagedProject(loaded)
          host.installDisplayStores(loaded)
          host.reportLoaded(loaded)
        catch
          case NonFatal(error) =>
            // Rendering restores the saved draft. Without it, the first edit would start from an empty draft.
            try host.withdrawWorkspace()
            catch case NonFatal(cleanup) => error.addSuppressed(cleanup)
            throw error
        host.renderLoaded(loaded, generation)
        if isOpen && isCurrent then
          rebuild.loaded(rebuildToken)
          view.refreshRebuildBanner()
        host.loadedStatus(loaded)
      def finish(isCurrentLoad: Boolean, message: Option[String]): Unit =
        view.finishBusy(message)
        if isCurrentLoad then view.maintenanceAvailable()
      def afterLoaded(loaded: A, message: String): Unit = host.afterLoaded(loaded, message)
