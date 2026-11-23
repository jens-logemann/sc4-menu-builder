package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.{AppConfig, AppConfigAutosaveController}
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.util.OutputWriteAdmission
import java.awt.{Component, Toolkit}
import java.util.logging.{Level, Logger}
import javax.swing.{SwingUtilities, SwingWorker}
import scala.util.control.NonFatal

/** Owns root/config authority through background persistence and silent EDT adoption. */
private[ui] object WorkspaceSettingsSave:
  def run(owner: Component, previous: AppConfig, next: AppConfig, controller: AppConfigAutosaveController,
      logger: Logger, isCurrent: () => Boolean)(adopt: (AppConfig, Boolean) => Unit): Either[String, AppConfig] =
    await(previous, next, controller, logger, isCurrent)(adopt)(
      ManagedMigrationProgress.present(owner, I18n.text("settings.title")))

  private[ui] def await(previous: AppConfig, next: AppConfig, controller: AppConfigAutosaveController,
      logger: Logger, isCurrent: () => Boolean,
      ensureFolder: java.nio.file.Path => Either[String, Unit] = AppConfig.ensureOutputFolder)(
      adopt: (AppConfig, Boolean) => Unit)(present: ManagedMigrationProgress.Presenter): Either[String, AppConfig] =
    require(SwingUtilities.isEventDispatchThread, "Settings saves must start on EDT")
    if previous != controller.currentConfig || !isCurrent() then return rejected()
    val admission =
      if ManagedWorkspaceChangeSave.pathsChanged(previous, next) then
        OutputWriteAdmission.shared.reserveMigration(Vector(previous.outputFolder, next.outputFolder)).map(Some(_))
      else Right(None)
    admission.flatMap { roots =>
      controller.beginSettingsTransition(previous, next) match
        case Left(message) => roots.foreach(_.close()); Left(message)
        case Right(settings) =>
          val fallback = Toolkit.getDefaultToolkit.getSystemEventQueue.createSecondaryLoop()
          var result: Either[String, AppConfig] = rejected()
          var started = false
          var completed = false
          var presentationError: Option[Throwable] = None
          def settle(outcome: Either[String, Unit]): Unit =
            val baseline = if outcome.isRight then next else previous
            try
              val settlement = settings.completeBeforeRelease(baseline) { desired =>
                try adopt(desired, outcome.isRight)
                finally roots.foreach(_.close())
              }
              result = outcome.map(_ => settlement.getOrElse(controller.currentConfig))
              settlement.left.foreach(message => observeCommitted(logger)(logger.warning(message)))
            finally
              roots.foreach(_.close())
              settings.close()
              completed = true
          try
            present { finish =>
              require(!started, "Settings save must start once")
              val worker = new SwingWorker[Either[String, Unit], Unit]:
                override def doInBackground(): Either[String, Unit] = attempt {
                  if !SwingDispatch.onEdtAndWait(isCurrent()) then rejected()
                  else ensureFolder(next.outputFolder).flatMap { _ =>
                    if !SwingDispatch.onEdtAndWait(isCurrent()) then rejected()
                    else settings.save(next)
                  }
                }
                override def done(): Unit =
                  try settle(attempt(get()))
                  finally
                    try observeCommitted(logger)(finish())
                    finally fallback.exit()
              started = true
              try worker.execute()
              catch case NonFatal(error) =>
                settle(Left(message(error)))
                observeCommitted(logger)(finish())
            }
          catch case NonFatal(error) => presentationError = Some(error)
          finally
            if started && !completed then require(fallback.enter(), "Could not settle admitted Settings save")
            if !started then settle(rejected())
          presentationError.foreach(error => observeCommitted(logger)(logger.log(Level.WARNING, "Settings save presenter failed", error)))
          result
    }

  /** Post-commit reporting/refresh cannot turn persisted Settings into a failed save. */
  private[ui] def observeCommitted(logger: Logger)(operation: => Unit): Unit =
    try operation
    catch case NonFatal(error) =>
      try logger.log(Level.WARNING, "Committed Settings observer failed", error)
      catch case NonFatal(_) => ()

  private def rejected[A](): Either[String, A] = Left(I18n.text("managedProject.reload.workspaceChanged"))
  private def message(error: Throwable): String =
    val root = Option(error.getCause).getOrElse(error)
    Option(root.getMessage).getOrElse(root.getClass.getSimpleName)
  private def attempt[A](operation: => Either[String, A]): Either[String, A] =
    try operation
    catch case NonFatal(error) => Left(message(error))
