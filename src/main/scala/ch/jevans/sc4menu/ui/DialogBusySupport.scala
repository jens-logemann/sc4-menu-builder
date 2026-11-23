package ch.jevans.sc4menu.ui

import java.awt.{Component, Container, Cursor}
import java.util.{Collections, IdentityHashMap}
import javax.swing.{JComponent, JDialog, JLabel, JProgressBar, SwingUtilities, Timer}
import scala.util.control.NonFatal

object DialogBusySupport:
  private val PreviousCursorKey = "ch.jevans.sc4menu.ui.DialogBusySupport.previousCursor"

  def prepareThenShow[A](
      dialog: JDialog,
      statusLabel: JLabel,
      progress: Option[JProgressBar],
      busyMessage: String,
      setStatus: String => Unit
  )(prepare: => A)(show: A => Unit): Unit =
    val previousStatus = statusLabel.getText
    setStatus(busyMessage)
    setBusy(dialog, progress, busy = true)
    val timer = Timer(
      80,
      _ =>
        val prepared =
          try Right(prepare)
          catch case NonFatal(error) => Left(error)
        setBusy(dialog, progress, busy = false)
        if statusLabel.getText == busyMessage then setStatus(previousStatus)
        prepared match
          case Right(value) =>
            SwingUtilities.invokeLater(() =>
              try show(value)
              finally setBusy(dialog, progress, busy = false)
            )
          case Left(error)  => throw error
    )
    timer.setRepeats(false)
    timer.start()

  def configureProgress(progress: JProgressBar): Unit =
    progress.setIndeterminate(true)
    progress.setVisible(false)
    progress.setPreferredSize(java.awt.Dimension(120, 8))

  private def setBusy(dialog: JDialog, progress: Option[JProgressBar], busy: Boolean): Unit =
    if busy then
      applyBusyState(dialog.getRootPane, dialog.getLayeredPane, dialog.getGlassPane, dialog.getContentPane, progress, busy)
      dialog.setCursor(Cursor.getPredefinedCursor(Cursor.WAIT_CURSOR))
    else
      dialog.setCursor(Cursor.getDefaultCursor)
      applyBusyState(dialog.getRootPane, dialog.getLayeredPane, dialog.getGlassPane, dialog.getContentPane, progress, busy)
    dialog.getGlassPane.setVisible(busy)
    dialog.getRootPane.revalidate()
    dialog.getRootPane.repaint()
    if dialog.isShowing then
      SwingUtilities.invokeLater(() => dialog.getRootPane.paintImmediately(dialog.getRootPane.getBounds))

  private[ui] def applyBusyState(
      rootPane: JComponent,
      layeredPane: JComponent,
      glassPane: Component,
      contentPane: Container,
      progress: Option[JProgressBar],
      busy: Boolean
  ): Unit =
    val cursor = if busy then Cursor.getPredefinedCursor(Cursor.WAIT_CURSOR) else Cursor.getDefaultCursor
    val visited = Collections.newSetFromMap(IdentityHashMap[Component, java.lang.Boolean]())
    setCursorTree(rootPane, cursor, busy, visited)
    setCursorTree(layeredPane, cursor, busy, visited)
    setCursorTree(glassPane, cursor, busy, visited)
    setCursorTree(contentPane, cursor, busy, visited)
    progress.foreach { bar =>
      bar.setIndeterminate(busy)
      bar.setVisible(busy)
      bar.revalidate()
      bar.repaint()
    }

  private def setCursorTree(component: Component, cursor: Cursor, busy: Boolean, visited: java.util.Set[Component]): Unit =
    if !visited.add(component) then return
    if busy then
      component match
        case container: Container =>
          container.getComponents.foreach(child => setCursorTree(child, cursor, busy, visited))
        case _ =>
      setComponentCursor(component, cursor, busy)
    else
      setComponentCursor(component, cursor, busy)
      component match
        case container: Container =>
          container.getComponents.foreach(child => setCursorTree(child, cursor, busy, visited))
        case _ =>

  private def setComponentCursor(component: Component, cursor: Cursor, busy: Boolean): Unit =
    component match
      case swing: JComponent if busy =>
        if swing.getClientProperty(PreviousCursorKey) == null then
          swing.putClientProperty(PreviousCursorKey, PreviousCursor(component.getCursor))
        component.setCursor(cursor)
      case swing: JComponent =>
        swing.getClientProperty(PreviousCursorKey) match
          case PreviousCursor(value) =>
            component.setCursor(value)
            swing.putClientProperty(PreviousCursorKey, null)
          case _ => ()
      case _ =>
        if busy then component.setCursor(cursor)

  private final case class PreviousCursor(cursor: Cursor)
end DialogBusySupport
