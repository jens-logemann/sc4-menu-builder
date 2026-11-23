package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{MenuExportPlan, MenuExportWriteFailure, MenuExportWriteIssue}
import ch.jevans.sc4menu.model.Sc4SubmenuProperties

final case class ExportWriteFailureAction(
    label: String,
    run: () => Unit
)

object ExportWriteFailureRepair:
  def aliasRowsFor(
      failure: MenuExportWriteFailure,
      rows: Vector[ExportPreviewRow]
  ): Option[Vector[ExportPreviewRow]] =
    if failure.ioMessage.nonEmpty then None
    else
      val failingKeys = failure.issues.collect {
        case MenuExportWriteIssue.MultipleItemSubmenuParentsUnsupported(key, _) => key
      }.distinct
      if failingKeys.isEmpty || failingKeys.size != failure.issues.size then None
      else
        val convertibleByKey =
          rows
            .filter(canTurnIntoAlias)
            .groupBy(_.target.key)
            .view
            .mapValues(_.head)
            .toMap
        val repairRows = failingKeys.flatMap(convertibleByKey.get)
        Option.when(repairRows.size == failingKeys.size)(repairRows)

  def canTurnIntoAlias(row: ExportPreviewRow): Boolean =
    row.isPending &&
      row.target.key.sourcePropertyId == Sc4SubmenuProperties.ItemSubmenuParentId &&
      row.target.addedParents.nonEmpty &&
      row.target.desiredParents.size > 1

  def continueWriteAfterRefresh(
      refreshedPlan: MenuExportPlan,
      write: MenuExportPlan => Unit
  ): Unit =
    write(refreshedPlan)

  def requirePublishedPlan(
      attempts: Int = 3
  )(
      refreshAndPublish: () => Option[MenuExportPlan]
  ): MenuExportPlan =
    var remaining = math.max(1, attempts)
    while remaining > 0 do
      refreshAndPublish() match
        case Some(plan) => return plan
        case None       => remaining -= 1
    throw IllegalStateException("Could not publish the refreshed Export plan for write continuation")
end ExportWriteFailureRepair
