package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.i18n.I18n
import scala.util.control.NonFatal
import ch.jevans.sc4menu.managed.{ManagedOutputFolderMigrationResult, ManagedOutputFolderRepairRecommendation, ManagedProjectLoad, ManagedOutputMigrationPlan, ManagedProjectStore}

private[ui] object ManagedOutputFolderSwitch:
  private[ui] def run(
      previousConfig: AppConfig,
      nextConfig: AppConfig,
      currentProject: Option[ManagedProjectLoad],
      recommendation: ManagedOutputFolderRepairRecommendation
  )(
      saveConfig: AppConfig => Either[String, Unit],
      migrate: (ManagedProjectLoad, ManagedOutputFolderRepairRecommendation) => Either[String, ManagedOutputFolderMigrationResult],
      isCurrent: () => Boolean = () => true
  ): Either[String, Option[ManagedOutputFolderMigrationResult]] =
    val validated = attempt { for
      plan <- ManagedOutputMigrationPlan.prepare(currentProject.map(_.path).getOrElse(ManagedProjectStore.defaultPath(previousConfig.outputFolder)), recommendation)
      _ <- if previousConfig.outputFolder.toAbsolutePath.normalize() == plan.currentRoot &&
          nextConfig.outputFolder.toAbsolutePath.normalize() == plan.targetRoot then Right(()) else Left(I18n.text("managedProject.migration.invalidPlan"))
      _ <- plan.validateFiles()
      _ <- if isCurrent() then Right(()) else Left(I18n.text("managedProject.migration.invalidPlan"))
    yield plan }.flatten
    def restoreSettings(message: String): Either[String, Option[ManagedOutputFolderMigrationResult]] =
      attempt(saveConfig(previousConfig)).flatten match
        case Right(_) => Left(message)
        case Left(rollbackMessage) => Left(I18n.text("managedProject.migration.settingsRestoreFailed", message, rollbackMessage))

    validated.flatMap { plan =>
      // A thrown save may have taken effect. A returned Left retains the Store's failure contract.
      attempt(saveConfig(nextConfig)) match
        case Left(message) => restoreSettings(message)
        case Right(Left(message)) => Left(message)
        case Right(Right(_)) =>
          val migration = attempt {
            if !isCurrent() then Left(I18n.text("managedProject.migration.invalidPlan")) else currentProject match
              case Some(load) => migrate(load, plan.recommendation).map(Some(_))
              case None       => Right(None)
          }.flatten
          migration match
            case success @ Right(_) => success // No observers execute after committed success here.
            case Left(message) => restoreSettings(message)
    }

  private def attempt[A](operation: => A): Either[String, A] =
    try Right(operation)
    catch case NonFatal(error) =>
      Left(I18n.text("managedProject.migration.unexpectedFailure", Option(error.getMessage).getOrElse(error.getClass.getSimpleName)))
