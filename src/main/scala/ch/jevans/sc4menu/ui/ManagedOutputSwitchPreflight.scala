package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.ManagedOutputMigrationPlan
import java.awt.Component

/** Read-only validation must settle before the original draft or target can be written. */
private[ui] object ManagedOutputSwitchPreflight:
  def run(owner: Component, plan: ManagedOutputMigrationPlan, isCurrent: () => Boolean): Either[String, Unit] =
    await(plan, isCurrent)(ManagedMigrationProgress.present(owner))

  private[ui] def await(plan: ManagedOutputMigrationPlan, isCurrent: () => Boolean,
      validate: Option[() => Either[String, Unit]] = None)(
      present: ManagedMigrationProgress.Presenter): Either[String, Unit] =
    WorkspaceReadOnlyPreflight.await(isCurrent, validate.getOrElse(() => plan.validateFiles()),
      Left(I18n.text("managedProject.migration.invalidPlan")),
      error => I18n.text("managedProject.migration.unexpectedFailure",
        Option(error.getMessage).getOrElse(error.getClass.getSimpleName)))(present)
