package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{ManagedMigrationRecoveryArtifact, ManagedOutputFolderMigrationOutcome, ManagedOutputFolderMigrationResult}
import java.awt.Component
import java.util.logging.{Level, Logger}
import scala.util.control.NonFatal
import javax.swing.JOptionPane

private[ui] object ManagedMigrationFeedback:
  def toEither(outcome: ManagedOutputFolderMigrationOutcome): Either[String, ManagedOutputFolderMigrationResult] = outcome match
    case ManagedOutputFolderMigrationOutcome.RecoveryRequired(message, artifacts) =>
      Left(I18n.text("managedProject.migration.recoveryRequired", message, describe(artifacts)))
    case _ => outcome.toEither

  /** Post-commit refresh/reporting cannot revoke successful file and settings publication. */
  def observeCommitted(logger: Logger)(operation: => Unit): Unit =
    try operation
    catch case NonFatal(error) =>
      try logger.log(Level.WARNING, "Committed migration observer failed", error)
      catch case NonFatal(_) => ()

  def reportRetained(result: ManagedOutputFolderMigrationResult, owner: Component,
      logger: Logger, isOpen: () => Boolean, showWarning: Option[String => Unit] = None): Unit =
    if result.retainedRecovery.nonEmpty then
      val message = I18n.text("managedProject.migration.retainedBackup", describe(result.retainedRecovery))
      try logger.warning(message)
      catch case NonFatal(_) => () // Reporting cannot revoke a committed migration.
      if isOpen() then
        try
          showWarning match
            case Some(show) => show(message)
            case None => JOptionPane.showMessageDialog(owner, message, I18n.text("healthAction.switchOutputFolder.title"), JOptionPane.WARNING_MESSAGE)
        catch
          case NonFatal(error) =>
            try logger.log(Level.WARNING, "Could not present committed migration recovery details", error)
            catch case NonFatal(_) => ()

  private def describe(artifacts: Vector[ManagedMigrationRecoveryArtifact]): String =
    artifacts.map(a => s"${a.path}${a.destination.fold("")(p => s" -> $p")}: ${a.problem}").mkString("\n")
