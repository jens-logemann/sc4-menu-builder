package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{ManagedMigrationAuthority, ManagedOutputFolderRepairRecommendation, ManagedOutputMigrationPlan, ManagedProjectSession}
import javax.swing.SwingUtilities
import scala.util.control.NonFatal

/** Captured before Health/confirmation; keeps only tokens, paths and the requested inventory. */
private[ui] final class ManagedOutputSwitchIntent private (
    session: ManagedProjectSession, authority: ManagedMigrationAuthority,
    capturedConfig: AppConfig, config: () => AppConfig, isHostCurrent: () => Boolean,
    plan: Either[String, ManagedOutputMigrationPlan]
):
  def isCurrent: Boolean =
    try isHostCurrent() && !ManagedWorkspaceChangeSave.pathsChanged(capturedConfig, config()) &&
      session.isMigrationAuthorityCurrent(authority)
    catch case NonFatal(_) => false

  private def validated(preflight: ManagedOutputMigrationPlan => Either[String, Unit]): Either[String, ManagedOutputMigrationPlan] =
    if !isCurrent then Left(I18n.text("managedProject.migration.invalidPlan"))
    else plan.flatMap(value => preflight(value).flatMap { _ =>
      if isCurrent then Right(value) else Left(I18n.text("managedProject.migration.invalidPlan")) })

  def run(saveDraft: () => Either[String, Boolean], preflight: ManagedOutputMigrationPlan => Either[String, Unit])(
      apply: (Boolean, ManagedOutputMigrationPlan, () => Boolean) => Either[String, Unit]): Either[String, Unit] =
    require(SwingUtilities.isEventDispatchThread, "Workspace switching must start on EDT")
    for
      _ <- validated(preflight)
      saved <- saveDraft()
      current <- validated(preflight)
      result <- apply(saved, current, () => isCurrent)
    yield result

private[ui] object ManagedOutputSwitchIntent:
  def capture(session: ManagedProjectSession, recommendation: ManagedOutputFolderRepairRecommendation,
      config: () => AppConfig, isHostCurrent: () => Boolean): Either[String, ManagedOutputSwitchIntent] =
    require(SwingUtilities.isEventDispatchThread, "Workspace switching must be captured on EDT")
    try
      val authority = session.captureMigrationAuthority()
      val capturedConfig = config()
      val plan = ManagedOutputMigrationPlan.prepare(authority.projectFile, recommendation).flatMap { value =>
        if capturedConfig.outputFolder.toAbsolutePath.normalize() == value.currentRoot then Right(value)
        else Left(I18n.text("managedProject.migration.invalidPlan")) }
      Right(new ManagedOutputSwitchIntent(session, authority, capturedConfig, config, isHostCurrent, plan))
    catch case NonFatal(_) => Left(I18n.text("managedProject.migration.invalidPlan"))
