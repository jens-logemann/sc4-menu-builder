package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.{AppConfig, AppConfigAutosaveController}
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{ManagedOutputFolderMigration, ManagedOutputFolderMigrationResult, ManagedOutputMigrationPlan, ManagedProjectLoad}
import ch.jevans.sc4menu.util.OutputWriteAdmission
import java.awt.{Component, Toolkit}
import java.util.logging.Logger
import javax.swing.{SwingUtilities, SwingWorker}
import scala.util.control.NonFatal

/** Own physical/config admission through background IO and silent EDT host adoption. */
private[ui] object ManagedOutputFolderTransition:
  type Result = Either[String, Option[ManagedOutputFolderMigrationResult]]

  def run(owner: Component, previous: AppConfig, next: AppConfig, project: Option[ManagedProjectLoad],
      plan: ManagedOutputMigrationPlan, controller: AppConfigAutosaveController, logger: Logger,
      isCurrent: () => Boolean)(adopt: (AppConfig, Boolean) => Unit): Result =
    await(previous, next, project, plan, controller, logger, isCurrent)(adopt)(ManagedMigrationProgress.present(owner))

  private[ui] def await(previous: AppConfig, next: AppConfig, project: Option[ManagedProjectLoad],
      plan: ManagedOutputMigrationPlan, controller: AppConfigAutosaveController, logger: Logger,
      isCurrent: () => Boolean,
      migrate: Option[(ManagedProjectLoad, OutputWriteAdmission.shared.MigrationLease) => Either[String, ManagedOutputFolderMigrationResult]] = None)(
      adopt: (AppConfig, Boolean) => Unit)(present: ManagedMigrationProgress.Presenter): Result =
    require(SwingUtilities.isEventDispatchThread, "Migration must start on EDT")
    if previous != controller.currentConfig || previous.outputFolder.toAbsolutePath.normalize() != plan.currentRoot ||
        next.outputFolder.toAbsolutePath.normalize() != plan.targetRoot then
      return Left(I18n.text("managedProject.migration.invalidPlan"))
    val fallback = Toolkit.getDefaultToolkit.getSystemEventQueue.createSecondaryLoop()
    val migrateProject = migrate.getOrElse((load, lease) =>
      ManagedMigrationFeedback.toEither(ManagedOutputFolderMigration.migrateAdmitted(load.project, plan, lease)))
    val roots = Vector(plan.currentRoot, plan.targetRoot)
    OutputWriteAdmission.shared.reserveMigration(roots).flatMap { physical =>
      controller.beginTransition(next) match
        case Left(message) => physical.close(); Left(message)
        case Right(settings) =>
          var result: Result = Left(I18n.text("managedProject.migration.invalidPlan"))
          var started = false
          var completed = false
          var presentationError: Option[String] = None
          def settle(outcome: Result): Unit =
            result = outcome
            val baseline = if outcome.isRight then next else previous
            try
              val settlement = settings.completeBeforeRelease(baseline) { desired =>
                try adopt(desired, outcome.isRight)
                finally physical.close() // Observers/deferred close run only after both host adoption and root release.
              }
              settlement.left.foreach(message => ManagedMigrationFeedback.observeCommitted(logger)(logger.warning(message)))
            finally
              settings.close()
              physical.close()
              completed = true
          try
            present { finish =>
              require(!started, "Migration must start once")
              val worker = new SwingWorker[Result, Unit]:
                override def doInBackground(): Result =
                  attempt {
                    plan.validateFiles().flatMap { _ =>
                      if !SwingDispatch.onEdtAndWait(isCurrent()) then Left(I18n.text("managedProject.migration.invalidPlan"))
                      else AppConfig.ensureOutputFolder(plan.targetRoot).flatMap { _ =>
                        ManagedOutputFolderSwitch.run(previous, next, project, plan.recommendation)(
                          settings.save, (load, _) => migrateProject(load, physical),
                          () => SwingDispatch.onEdtAndWait(isCurrent()))
                      }
                    }
                  }
                override def done(): Unit =
                  try settle(attempt(get()))
                  finally
                    try ManagedMigrationFeedback.observeCommitted(logger)(finish())
                    finally fallback.exit()
              started = true
              try worker.execute()
              catch case NonFatal(error) =>
                settle(Left(message(error)))
                ManagedMigrationFeedback.observeCommitted(logger)(finish())
            }
          catch case NonFatal(error) =>
            presentationError = Some(message(error))
          finally
            // Presentation loss is not cancellation of admitted writes or authority release.
            if started && !completed then require(fallback.enter(), "Could not settle managed folder migration")
            if !started then settle(result)
          presentationError.foreach(error => ManagedMigrationFeedback.observeCommitted(logger)(logger.warning(error)))
          result
    }

  private def attempt(operation: => Result): Result =
    try operation
    catch case NonFatal(error) => Left(message(Option(error.getCause).getOrElse(error)))
  private def message(error: Throwable): String =
    I18n.text("managedProject.migration.unexpectedFailure", Option(error.getMessage).getOrElse(error.getClass.getSimpleName))
