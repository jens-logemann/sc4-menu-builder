package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.MenuExportPlan

import java.util.concurrent.atomic.AtomicReference
import javax.swing.SwingUtilities

/** One pending Write request, resumed only after its preview was published. */
final class ExportWritePreviewRefresh:
  private final class Request:
    val published = AtomicReference[Option[MenuExportPlan]](None)

  private val active = AtomicReference[Request]()

  def isPending: Boolean = active.get() != null

  def request(
      message: String,
      refreshAndPublish: () => Option[MenuExportPlan],
      isRequestCurrent: () => Boolean,
      canWrite: MenuExportPlan => Boolean,
      write: MenuExportPlan => Unit
  )(schedule: (MainWindowBusyStage, () => Unit) => Unit): Unit =
    require(SwingUtilities.isEventDispatchThread, "Write requests must be captured on the EDT")
    val request = Request()
    if !active.compareAndSet(null, request) then return
    val stage = MainWindowBusyStage.background(message) {
      try
        require(!SwingUtilities.isEventDispatchThread, "Export preview planning must run off the EDT")
        if isRequestCurrent() then request.published.set(refreshAndPublish())
      catch
        case error: Throwable =>
          active.compareAndSet(request, null)
          throw error
    }
    val complete = () => {
      require(SwingUtilities.isEventDispatchThread, "Write continuation must run on the EDT")
      if active.compareAndSet(request, null) && isRequestCurrent() then
        request.published.get().filter(canWrite).foreach(write)
    }
    try schedule(stage, complete)
    catch
      case error: Throwable =>
        active.compareAndSet(request, null)
        throw error
