package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedProjectSaveOutcome
import java.util.logging.{Level, Logger}

/** Keeps the physical save result when a managed restore or repair cannot complete. */
private[ui] enum ManagedProjectRestoreFailure:
  case NotSaved(message: String)
  case AfterSave(error: Throwable)

  def log(logger: Logger): Unit = this match
    case NotSaved(message) => logger.warning(message)
    case AfterSave(error) => logger.log(Level.WARNING, "Managed project was saved, but a later step failed", error)

  def userMessage(notSaved: String => String): String = this match
    case NotSaved(message) => notSaved(message)
    case AfterSave(error) => ManagedSaveFollowUpFailure.message(error)

private[ui] object ManagedProjectRestoreFailure:
  def from(outcome: ManagedProjectSaveOutcome): Option[ManagedProjectRestoreFailure] = outcome match
    case ManagedProjectSaveOutcome.Published(_) => None
    case ManagedProjectSaveOutcome.PublicationFailed(_, error) => Some(AfterSave(error))
    case other => other.toEither.swap.toOption.map(message =>
      if other.physicallySaved then AfterSave(IllegalStateException(message)) else NotSaved(message))
