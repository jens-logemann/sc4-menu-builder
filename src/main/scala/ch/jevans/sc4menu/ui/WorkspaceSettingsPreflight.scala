package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.{AppConfig, AppConfigPathValidator, ConfigPathIssue}
import ch.jevans.sc4menu.i18n.I18n
import java.awt.Component

/** Path observations precede original-draft saving without blocking the EDT. */
private[ui] object WorkspaceSettingsPreflight:
  def run(owner: Component, config: AppConfig, isCurrent: () => Boolean): Either[String, Vector[ConfigPathIssue]] =
    await(config, isCurrent)(ManagedMigrationProgress.present(owner, I18n.text("settings.title")))

  private[ui] def await(config: AppConfig, isCurrent: () => Boolean,
      validate: AppConfig => Vector[ConfigPathIssue] = AppConfigPathValidator.loadBlockingIssues)(
      present: ManagedMigrationProgress.Presenter): Either[String, Vector[ConfigPathIssue]] =
    WorkspaceReadOnlyPreflight.await(isCurrent, () => Right(validate(config)),
      Left(I18n.text("managedProject.reload.workspaceChanged")),
      error => Option(error.getMessage).getOrElse(error.getClass.getSimpleName))(present)
