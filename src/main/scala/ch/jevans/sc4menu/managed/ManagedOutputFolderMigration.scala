package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.util.OutputWriteAdmission
import java.nio.file.Path
import scala.util.control.NonFatal

final case class ManagedOutputFolderMigrationResult(
    projectFile: Path,
    movedProjectFile: Boolean,
    movedOutputFiles: Vector[(Path, Path)],
    missingOutputFiles: Vector[Path],
    retainedRecovery: Vector[ManagedMigrationRecoveryArtifact] = Vector.empty
)

object ManagedOutputFolderMigration:
  def migrate(
      project: ManagedMenuProject,
      currentProjectFile: Path,
      recommendation: ManagedOutputFolderRepairRecommendation
  ): Either[String, ManagedOutputFolderMigrationResult] =
    migrateOutcome(project, currentProjectFile, recommendation).toEither

  def migrateOutcome(project: ManagedMenuProject, currentProjectFile: Path,
      recommendation: ManagedOutputFolderRepairRecommendation): ManagedOutputFolderMigrationOutcome =
    migrateWithIO(project, currentProjectFile, recommendation, new ManagedMigrationIO {})

  private[managed] def migrateWithIO(project: ManagedMenuProject, currentProjectFile: Path,
      recommendation: ManagedOutputFolderRepairRecommendation, io: ManagedMigrationIO): ManagedOutputFolderMigrationOutcome =
    try
      ManagedOutputMigrationPlan.prepare(currentProjectFile, recommendation) match
        case Left(message) => ManagedOutputFolderMigrationOutcome.Failed(message)
        case Right(plan) => OutputWriteAdmission.shared.reserveMigration(Vector(plan.currentRoot, plan.targetRoot)) match
          case Left(message) => ManagedOutputFolderMigrationOutcome.Failed(message)
          case Right(admission) =>
            try executeAdmitted(project, plan, admission, io)
            finally admission.close()
    catch case NonFatal(error) => ManagedOutputFolderMigrationOutcome.Failed(
      s"Could not prepare managed output migration: ${Option(error.getMessage).getOrElse(error.getClass.getSimpleName)}")
  /** Borrowed authority remains owned by the outer settings/host transition. */
  private[sc4menu] def migrateAdmitted(project: ManagedMenuProject, plan: ManagedOutputMigrationPlan,
      admission: OutputWriteAdmission.shared.MigrationLease): ManagedOutputFolderMigrationOutcome =
    try executeAdmitted(project, plan, admission, new ManagedMigrationIO {})
    catch case NonFatal(error) => ManagedOutputFolderMigrationOutcome.Failed(
      s"Could not prepare managed output migration: ${Option(error.getMessage).getOrElse(error.getClass.getSimpleName)}")

  private def executeAdmitted(project: ManagedMenuProject, plan: ManagedOutputMigrationPlan,
      admission: OutputWriteAdmission.shared.MigrationLease, io: ManagedMigrationIO): ManagedOutputFolderMigrationOutcome =
    if !admission.ownsRoots(Vector(plan.currentRoot, plan.targetRoot)) then
      ManagedOutputFolderMigrationOutcome.Failed("Managed migration admission is retired or belongs to different roots")
    else plan.validateFiles() match
      case Left(message) => ManagedOutputFolderMigrationOutcome.Failed(message)
      case Right(()) =>
        val (existing, missing) = plan.outputPairs.partition(pair => ManagedMigrationFileIdentity.exists(pair._1))
        new ManagedMigrationTransaction(io).execute(project, plan.projectFile, plan.targetProjectFile, existing, missing.map(_._1), admission)

end ManagedOutputFolderMigration
