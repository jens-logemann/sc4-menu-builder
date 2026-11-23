package ch.jevans.sc4menu.ui

import java.awt.{Component, Dimension}
import java.awt.event.{MouseAdapter, MouseEvent}
import javax.swing.{BorderFactory, JScrollBar, JScrollPane, JTable, Timer, UIManager}

final class AutoHideScrollPane(view: Component) extends JScrollPane(view):
  private val hideDelayMs = 950
  private val hideTimer = Timer(hideDelayMs, _ => setBarsVisible(false))
  hideTimer.setRepeats(false)

  setBorder(BorderFactory.createEmptyBorder())
  setMinimumSize(Dimension(0, 0))
  setOpaque(false)
  view match
    case _: JTable =>
      getViewport.setOpaque(true)
      getViewport.setBackground(UIManager.getColor("Table.background"))
    case _ =>
      getViewport.setOpaque(false)
  getVerticalScrollBar.setUnitIncrement(24)
  getHorizontalScrollBar.setUnitIncrement(24)
  configureBar(getVerticalScrollBar)
  configureBar(getHorizontalScrollBar)
  setBarsVisible(false)

  addMouseWheelListener(_ => showBarsTemporarily())
  addMouseListener(new MouseAdapter:
    override def mouseEntered(event: MouseEvent): Unit = showBarsTemporarily()
  )
  view.addMouseListener(new MouseAdapter:
    override def mouseEntered(event: MouseEvent): Unit = showBarsTemporarily()
  )

  private def configureBar(bar: JScrollBar): Unit =
    bar.setOpaque(false)
    bar.setBackground(UIManager.getColor("Panel.background"))

  private def showBarsTemporarily(): Unit =
    setBarsVisible(true)
    hideTimer.restart()

  private def setBarsVisible(value: Boolean): Unit =
    getVerticalScrollBar.setVisible(value)
    getHorizontalScrollBar.setVisible(value)
    revalidate()
    repaint()

object AutoHideScrollPane:
  def apply(view: Component): AutoHideScrollPane = new AutoHideScrollPane(view)
