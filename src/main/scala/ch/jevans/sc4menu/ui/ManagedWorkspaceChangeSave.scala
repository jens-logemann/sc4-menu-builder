package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.config.AppConfig
import java.awt.Component
import java.util.logging.{Level, Logger}
import javax.swing.{JDialog, JLabel, SwingUtilities, SwingWorker, WindowConstants}
import scala.util.control.NonFatal

/** Modal event pumping preserves synchronous settings callers without waiting on IO on EDT. */
private[ui] object ManagedWorkspaceChangeSave:
  def pathsChanged(before: AppConfig, after: AppConfig): Boolean =
    def normalized(path: java.nio.file.Path) = path.toAbsolutePath.normalize()
    normalized(before.outputFolder) != normalized(after.outputFolder) ||
      normalized(before.pluginsFolder) != normalized(after.pluginsFolder) ||
      before.gameDataFolder.map(normalized) != after.gameDataFolder.map(normalized) ||
      before.canonicalTreeSourceFolder.map(normalized) != after.canonicalTreeSourceFolder.map(normalized) ||
      before.buttonOverlaySourceFolder.map(normalized) != after.buttonOverlaySourceFolder.map(normalized)

  def run(owner: Component, request: ManagedSnapshotReloadSave, logger: Logger): Either[String, Unit] =
    require(SwingUtilities.isEventDispatchThread, "Workspace changes must start on EDT")
    val dialog = JDialog(owner match
      case window: java.awt.Window => window
      case _ => SwingUtilities.getWindowAncestor(owner), I18n.text("settings.title"),
      java.awt.Dialog.ModalityType.APPLICATION_MODAL)
    dialog.setDefaultCloseOperation(WindowConstants.DO_NOTHING_ON_CLOSE)
    dialog.add(JLabel(I18n.text("draft.status.autosavePending", "")))
    dialog.pack()
    dialog.setLocationRelativeTo(owner)
    await(request, logger)(start =>
      start(() => dialog.dispose())
      dialog.setVisible(true))

  /** Presenter runs a nested event loop until finish; injectable for headless contracts. */
  private[ui] def await(request: ManagedSnapshotReloadSave, logger: Logger)(
      present: ((() => Unit) => Unit) => Unit): Either[String, Unit] =
    require(SwingUtilities.isEventDispatchThread, "Workspace changes must start on EDT")
    var result: Either[String, Unit] = Left(I18n.text("managedProject.reload.rejected"))
    var started = false
    var completed = false
    val fallbackLoop = java.awt.Toolkit.getDefaultToolkit.getSystemEventQueue.createSecondaryLoop()
    var presentationFailed = false
    try present { finish =>
      require(!started, "Workspace save must start once")
      started = true
      val worker = new SwingWorker[ch.jevans.sc4menu.managed.ManagedProjectSaveOutcome, Unit]:
        override def doInBackground() = request.save()
        override def done(): Unit =
          try
            request.settle(get())(() => (), _ => result = Right(()), message => result = Left(message))
          catch
            case NonFatal(error) =>
              val cause = Option(error.getCause).getOrElse(error)
              result = Left(Option(cause.getMessage).getOrElse(cause.getClass.getSimpleName))
              try logger.log(Level.WARNING, "Managed save before workspace change failed", cause)
              catch case NonFatal(reporting) => cause.addSuppressed(reporting)
          finally
            completed = true
            try finish()
            finally fallbackLoop.exit()
      try worker.execute()
      catch
        case NonFatal(error) =>
          completed = true
          finish()
          throw error
    }
    catch case NonFatal(_) => presentationFailed = true
    // A hidden/disposed presenter must not release persistence/recovery ownership early.
    val endedEarly = !completed
    if started && !completed then require(fallbackLoop.enter(), "Could not settle workspace save")
    if presentationFailed || endedEarly || !started || (result.isRight && !request.isCurrent) then
      Left(I18n.text("managedProject.reload.rejected"))
    else result
