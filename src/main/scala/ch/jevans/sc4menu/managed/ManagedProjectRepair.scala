package ch.jevans.sc4menu.managed

final case class ManagedProjectRepairResult(
    project: ManagedMenuProject,
    disabledExportSetIds: Vector[String]
):
  def changed: Boolean = disabledExportSetIds.nonEmpty

object ManagedProjectRepair:
  def conflictingExportSetIds(health: ManagedProjectHealth): Vector[String] =
    health.issues
      .collect { case ManagedProjectHealthIssue.ExportSetConflict(_, exportSets) =>
        exportSets.map(_.id).filterNot(_ == ManagedMenuProject.DefaultExportSetId)
      }
      .flatten
      .distinct
      .sorted

  def disableConflictingExportSets(
      project: ManagedMenuProject,
      health: ManagedProjectHealth
  ): ManagedProjectRepairResult =
    val ids = conflictingExportSetIds(health).toSet
    if ids.isEmpty then ManagedProjectRepairResult(project, Vector.empty)
    else
      val disabled = Vector.newBuilder[String]
      val nextExportSets = project.exportSets.map { exportSet =>
        if ids.contains(exportSet.id) && exportSet.enabled then
          disabled += exportSet.id
          exportSet.copy(enabled = false)
        else exportSet
      }
      ManagedProjectRepairResult(project.copy(exportSets = nextExportSets), disabled.result())
