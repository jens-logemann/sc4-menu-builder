package ch.jevans.sc4menu.ui

import javax.swing.{JComponent, JPopupMenu, SwingUtilities}

object FilterPopupSupport:
  def reopen(anchor: JComponent, popup: JPopupMenu)(show: JComponent => Unit): Unit =
    SwingUtilities.invokeLater(() =>
      popup.setVisible(false)
      if anchor.isShowing then show(anchor)
    )

  def reopen(popup: JPopupMenu)(show: => Unit): Unit =
    SwingUtilities.invokeLater(() =>
      popup.setVisible(false)
      show
    )
end FilterPopupSupport
