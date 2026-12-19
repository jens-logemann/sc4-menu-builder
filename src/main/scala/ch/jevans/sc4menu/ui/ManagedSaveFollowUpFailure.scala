package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

/** Warning text for a step that failed after the managed project was already saved. */
private[ui] object ManagedSaveFollowUpFailure:
  def message(error: Throwable): String =
    I18n.text("managedSave.savedButLaterStepFailed", Option(error.getMessage).getOrElse(error.getClass.getSimpleName))
