package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import java.awt.{BorderLayout, Component, Dialog, Window}
import javax.swing.{JDialog, JLabel, JPanel, JProgressBar, SwingUtilities, WindowConstants}

/** Shared modal progress presentation; physical ownership belongs to the caller. */
private[ui] object ManagedMigrationProgress:
  type Presenter = ((() => Unit) => Unit) => Unit

  def present(owner: Component, title: String = I18n.text("healthAction.switchOutputFolder.title")): Presenter = start =>
    val dialog = JDialog(owner match
      case window: Window => window
      case _ => SwingUtilities.getWindowAncestor(owner), title, Dialog.ModalityType.APPLICATION_MODAL)
    dialog.setDefaultCloseOperation(WindowConstants.DO_NOTHING_ON_CLOSE)
    val progress = JProgressBar()
    progress.setIndeterminate(true)
    val content = JPanel(BorderLayout(0, 8))
    content.add(JLabel(title), BorderLayout.NORTH)
    content.add(progress, BorderLayout.CENTER)
    dialog.add(content)
    dialog.pack()
    dialog.setLocationRelativeTo(owner)
    try presentUntilFinished(start)(() => dialog.dispose(), () => dialog.setVisible(true))
    finally dialog.dispose()

  /** Synchronous scheduling rejection may finish before the presenter enters its modal loop. */
  private[ui] def presentUntilFinished(start: (() => Unit) => Unit)(close: () => Unit, show: () => Unit): Unit =
    var finished = false
    start(() => { finished = true; close() })
    if !finished then show()
