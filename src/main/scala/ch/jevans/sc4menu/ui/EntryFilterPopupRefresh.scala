package ch.jevans.sc4menu.ui

import javax.swing.{JComponent, JPopupMenu, SwingUtilities}
import scala.util.control.NonFatal

/** EDT-owned admission for reopening Entries filters after row publication. */
final class EntryFilterPopupRefresh(show: JComponent => Unit):
  private final class Request(val anchor: JComponent):
    var queued = false
  private var active = Option.empty[Request]

  def request(anchor: JComponent, popup: JPopupMenu)(refresh: => Unit): Unit =
    requireEdt()
    val request = Request(anchor)
    popup.setVisible(false)
    active = Some(request)
    try refresh
    catch
      case NonFatal(error) =>
        if active.contains(request) then active = None
        throw error

  def rowsReady(): Unit =
    requireEdt()
    active.filterNot(_.queued).foreach { request =>
      request.queued = true
      SwingUtilities.invokeLater(() =>
        if active.contains(request) then
          active = None
          if request.anchor.isShowing then show(request.anchor)
      )
    }

  private def requireEdt(): Unit =
    require(SwingUtilities.isEventDispatchThread, "Entry popup refresh lifecycle must run on the EDT")
