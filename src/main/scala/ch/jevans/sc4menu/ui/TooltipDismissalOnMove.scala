package ch.jevans.sc4menu.ui

import java.awt.{AWTEvent, Component, IllegalComponentStateException, Point, Toolkit, Window}
import java.awt.event.{AWTEventListener, MouseEvent}
import javax.swing.{JToolTip, SwingUtilities, ToolTipManager}

object TooltipDismissalOnMove:
  val DefaultThresholdPixels = 6

  private val installLock = new Object
  private var installed = false
  private var lastScreenPoint: Option[Point] = None

  def install(thresholdPixels: Int = DefaultThresholdPixels): Unit =
    installLock.synchronized {
      if installed then return
      Toolkit.getDefaultToolkit.addAWTEventListener(
        listener(thresholdPixels),
        AWTEvent.MOUSE_MOTION_EVENT_MASK
      )
      installed = true
    }

  private def listener(thresholdPixels: Int): AWTEventListener =
    (event: AWTEvent) =>
      event match
        case mouse: MouseEvent
            if mouse.getID == MouseEvent.MOUSE_MOVED || mouse.getID == MouseEvent.MOUSE_DRAGGED =>
          screenPoint(mouse).foreach { current =>
            if lastScreenPoint.exists(previous => shouldDismiss(previous, current, thresholdPixels)) then
              dismissCurrentTooltip(mouse.getComponent)
            lastScreenPoint = Some(Point(current))
          }
        case _ =>
          ()

  def shouldDismiss(previous: Point, current: Point, thresholdPixels: Int = DefaultThresholdPixels): Boolean =
    val dx = current.x - previous.x
    val dy = current.y - previous.y
    dx * dx + dy * dy > thresholdPixels * thresholdPixels

  private def screenPoint(event: MouseEvent): Option[Point] =
    try Some(event.getLocationOnScreen)
    catch case _: IllegalComponentStateException => None

  private def dismissCurrentTooltip(source: Component): Unit =
    if source != null then hideTooltipPopup(source)
    val manager = ToolTipManager.sharedInstance()
    if manager.isEnabled then
      manager.setEnabled(false)
      manager.setEnabled(true)

  def isTooltipEventSource(source: Component): Boolean =
    source != null && tooltipAncestor(source).nonEmpty

  private def hideTooltipPopup(source: Component): Unit =
    tooltipAncestor(source).foreach { tooltip =>
      tooltip.setVisible(false)
      Option(tooltip.getParent).foreach { parent =>
        parent.revalidate()
        parent.repaint()
      }
      Option(SwingUtilities.getWindowAncestor(tooltip))
        .filter(_.getType == Window.Type.POPUP)
        .foreach(_.setVisible(false))
    }

  private def tooltipAncestor(source: Component): Option[JToolTip] =
    source match
      case tooltip: JToolTip => Some(tooltip)
      case component =>
        Option(SwingUtilities.getAncestorOfClass(classOf[JToolTip], component)).collect { case tooltip: JToolTip =>
          tooltip
        }
