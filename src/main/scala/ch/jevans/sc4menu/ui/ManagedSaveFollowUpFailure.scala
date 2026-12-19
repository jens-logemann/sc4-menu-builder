package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.ManagedProjectSaveOutcome

/** Warning text for a step that failed after the managed project was already saved. */
private[ui] object ManagedSaveFollowUpFailure:
  def message(error: Throwable): String =
    I18n.text("managedSave.savedButLaterStepFailed", Option(error.getMessage).getOrElse(error.getClass.getSimpleName))

  /** An autosave that reached the disk is never reported as failed. */
  def autosaveStatus(outcome: ManagedProjectSaveOutcome): String = outcome.toEither match
    case Right(_) => I18n.text("managedProject.status.autosaved")
    case Left(text) => unapplied(outcome).getOrElse(I18n.text("managedProject.status.autosaveFailed", text))

  /** Text for a save that reached the disk without becoming the current session state. */
  def unapplied(outcome: ManagedProjectSaveOutcome): Option[String] = outcome match
    case ManagedProjectSaveOutcome.PublicationFailed(_, error) => Some(message(error))
    case ManagedProjectSaveOutcome.Unpublished(_) => outcome.toEither.left.toOption.map(text => message(IllegalStateException(text)))
    case _ => None
