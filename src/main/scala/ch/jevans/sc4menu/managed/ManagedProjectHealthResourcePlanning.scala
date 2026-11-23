package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.dbpf.TgiLookup
import ch.jevans.sc4menu.model.{GeneratedPatchIds, TgiKey}
import ch.jevans.sc4menu.resource.DisplayResourcePlan
import java.nio.file.Path

/** Plans display resources against captured targeted index evidence without a corpus scan. */
private[managed] object ManagedProjectHealthResourcePlanning:
  final case class ManagedResourcePlanning(
      plan: DisplayResourcePlan,
      keysByChangeId: Map[String, Set[ManagedResourceOutputKey]]
  )

  def managedResourcePlanning(
      project: ManagedMenuProject,
      generatedButtons: Vector[ManagedGeneratedMenuButton],
      outputFiles: Vector[Path],
      pluginsFolder: Path,
      resourceIndex: Option[TgiLookup]
  ): ManagedResourcePlanning =
    val resourceEdits = ManagedDisplayResourceEdits.fromProject(project)
    val generatedResourcePlan = ManagedGeneratedMenuButtons.toResourcePlan(generatedButtons)
    if resourceEdits.isEmpty && generatedResourcePlan.isEmpty then ManagedResourcePlanning(DisplayResourcePlan.Empty, Map.empty)
    else
      val matcher = ManagedOutputPath.matcher(outputFiles, pluginsFolder)
      val plannedEdits =
        ManagedDisplayResourceEdits.toPlannedEdits(
          resourceEdits,
          isReservedTgi = displayResourceReservationPredicate(resourceIndex, matcher)
        )
      val displayPlan = ManagedDisplayResourceEdits.toPlanFromPlanned(plannedEdits)
      ManagedResourcePlanning(
        plan = DisplayResourcePlan(
          patches = displayPlan.patches ++ generatedResourcePlan.patches,
          ltexts = displayPlan.ltexts ++ generatedResourcePlan.ltexts,
          pngs = displayPlan.pngs ++ generatedResourcePlan.pngs,
          conflicts = displayPlan.conflicts
        ),
        keysByChangeId = plannedEdits.map(planned => planned.edit.changeId -> planned.outputKeys).toMap
      )

  private def isDisplayResourceReservationTgi(tgi: TgiKey): Boolean =
    tgi match
      case TgiKey(TgiKey.CohortType, GeneratedPatchIds.ExemplarPatchGroupId, _) => true
      case TgiKey(TgiKey.LTextType, GeneratedPatchIds.GeneratedResourceGroupId, _) => true
      case TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, _) => true
      case _ => false

  private def displayResourceReservationPredicate(
      resourceIndex: Option[TgiLookup],
      matcher: ManagedOutputPathMatcher
  ): TgiKey => Boolean =
    resourceIndex match
      case None => _ => false
      case Some(index) =>
        tgi =>
          isDisplayResourceReservationTgi(tgi) &&
            index
              .occurrences(tgi)
              .exists(occurrence => !matcher.matches(occurrence.file.path) && !matcher.matches(occurrence.file.relativePath))
