package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{
  FloraCycleIndex,
  LocatedSubmenuButton,
  MenuAssignmentIndex,
  MenuButtonExportPlan,
  MenuButtonExportTargetPlan,
  MenuEditDraft,
  MenuExportBaseState,
  MenuExportGeneratedTargetKey,
  MenuExportIssue,
  MenuExportPlan,
  MenuExportTargetPlan,
  MenuParentRef,
  MenuTopology,
  SubmenuPackageFacts,
  VanillaMenuEntryIndex
}
import ch.jevans.sc4menu.model.TgiKey

import java.nio.file.Path

final case class ManagedOutputPlanProjection(
    draft: MenuEditDraft,
    entryPlan: MenuExportPlan,
    buttonPlan: MenuButtonExportPlan,
    explainedRetiredKeys: Set[MenuExportGeneratedTargetKey] = Set.empty,
    requiresReversibleProvenance: Boolean = false
)

final case class PublishedManagedOutputPlanProjection(
    displayPlan: MenuExportPlan,
    project: ManagedMenuProject,
    projection: ManagedOutputPlanProjection
):
  def forWrite(currentDisplayPlan: MenuExportPlan, currentProject: ManagedMenuProject): Option[ManagedOutputPlanProjection] =
    Option.when(
      displayPlan == currentDisplayPlan &&
        PublishedManagedOutputPlanProjection.sameOutputIntent(project, currentProject)
    )(projection)

object PublishedManagedOutputPlanProjection:
  def sameOutputIntent(left: ManagedMenuProject, right: ManagedMenuProject): Boolean =
    def changeSignatures(changes: Vector[ManagedMenuChange]): Vector[(String, Boolean)] =
      changes.map(change => change.operation.semanticKey -> change.enabled)
    left.exportSets == right.exportSets &&
      changeSignatures(left.changes) == changeSignatures(right.changes) &&
      left.draftOverlay.map(overlay =>
        changeSignatures(overlay.baselineChanges) -> changeSignatures(overlay.changes)
      ) == right.draftOverlay.map(overlay =>
        changeSignatures(overlay.baselineChanges) -> changeSignatures(overlay.changes)
      )

object ManagedOutputPlanProjection:
  def build(
      project: ManagedMenuProject,
      submenuFacts: Vector[SubmenuPackageFacts],
      outputFolder: Path,
      pluginsFolder: Path,
      implicitEntries: Option[VanillaMenuEntryIndex] = None,
      extraParents: Vector[MenuParentRef] = Vector.empty,
      extraButtons: Vector[LocatedSubmenuButton] = Vector.empty,
      displayEntryPlan: Option[MenuExportPlan] = None,
      displayButtonPlan: Option[MenuButtonExportPlan] = None,
      floraCycleIndex: Option[FloraCycleIndex] = None
  ): ManagedOutputPlanProjection =
    val baselineFacts =
      ManagedOutputBaseline
        .unmanagedFacts(submenuFacts, Some(project), outputFolder, pluginsFolder)
        .getOrElse(submenuFacts)
    val assignmentIndex = MenuAssignmentIndex.fromFacts(baselineFacts)
    val baseState = implicitEntries
      .map(MenuExportBaseState.fromIndex(assignmentIndex).withImplicitEntries)
      .getOrElse(MenuExportBaseState.fromIndex(assignmentIndex))
    val draft = project.toReversibleDraft(assignmentIndex)
    val rawEntryPlan = MenuExportPlan.fromDraft(draft, baseState)
    val scope = ManagedOutputOverlayScope.fromProject(project)
    val rawButtonPlan =
      if scope.buttonTgis.nonEmpty then
        MenuButtonExportPlan.fromDraft(MenuTopology.fromFacts(baselineFacts, extraParents), draft, extraButtons)
      else MenuButtonExportPlan.Empty
    val entryPlan = displayEntryPlan match
      case Some(display) => reconcileEntryPlan(display, rawEntryPlan, scope.entryTgis)
      case None          => overlayChangedEntryPlan(rawEntryPlan, scope.entryTgis)
    val buttonPlan = displayButtonPlan match
      case Some(display) => reconcileButtonPlan(display, rawButtonPlan, scope.buttonTgis)
      case None          => overlayChangedButtonPlan(rawButtonPlan, scope.buttonTgis)
    val requiresReversibleProvenance =
      rawEntryPlan.targets.exists(target => scope.entryTgis.contains(target.key.target.exemplarTgi) && target.isChanged) ||
        rawButtonPlan.targets.exists(target => scope.buttonTgis.contains(target.targetTgi) && target.isChanged)
    val explainedRetiredKeys =
      (for
        displayEntries <- displayEntryPlan
        displayButtons <- displayButtonPlan
      yield
        val priorKeys =
          displayEntries.targets
            .filter(target => scope.entryTgis.contains(target.key.target.exemplarTgi))
            .flatMap(MenuExportGeneratedTargetKey.forManagedOutputTarget(_, floraCycleIndex))
            .toSet ++
            MenuExportGeneratedTargetKey.forManagedOutputButtonPlan(
              MenuButtonExportPlan(displayButtons.targets.filter(target => scope.buttonTgis.contains(target.targetTgi)))
            )
        val replacementKeys =
          MenuExportGeneratedTargetKey.forManagedOutputPlan(entryPlan, floraCycleIndex) ++
            MenuExportGeneratedTargetKey.forManagedOutputButtonPlan(buttonPlan)
        priorKeys.diff(replacementKeys)
      ).getOrElse(Set.empty)
    ManagedOutputPlanProjection(
      draft = draft,
      entryPlan = entryPlan,
      buttonPlan = buttonPlan,
      explainedRetiredKeys = explainedRetiredKeys,
      requiresReversibleProvenance = requiresReversibleProvenance
    )

  private def reconcileEntryPlan(
      display: MenuExportPlan,
      replacement: MenuExportPlan,
      affectedTgis: Set[TgiKey]
  ): MenuExportPlan =
    val targets =
      display.targets.filterNot(target => affectedTgis.contains(target.key.target.exemplarTgi)) ++
        replacement.targets.filter(target => affectedTgis.contains(target.key.target.exemplarTgi) && target.isChanged)
    val issues =
      display.issues.filterNot(issue => affectedTgis.contains(issueTgi(issue))) ++
        replacement.issues.filter(issue => affectedTgis.contains(issueTgi(issue)))
    MenuExportPlan(sortEntryTargets(targets), issues.distinct)

  private def overlayChangedEntryPlan(plan: MenuExportPlan, affectedTgis: Set[TgiKey]): MenuExportPlan =
    MenuExportPlan(
      plan.targets.filter(target => !affectedTgis.contains(target.key.target.exemplarTgi) || target.isChanged),
      plan.issues
    )

  private def reconcileButtonPlan(
      display: MenuButtonExportPlan,
      replacement: MenuButtonExportPlan,
      affectedTgis: Set[TgiKey]
  ): MenuButtonExportPlan =
    MenuButtonExportPlan(
      sortButtonTargets(
        display.targets.filterNot(target => affectedTgis.contains(target.targetTgi)) ++
          replacement.targets.filter(target => affectedTgis.contains(target.targetTgi) && target.isChanged)
      )
    )

  private def overlayChangedButtonPlan(plan: MenuButtonExportPlan, affectedTgis: Set[TgiKey]): MenuButtonExportPlan =
    MenuButtonExportPlan(plan.targets.filter(target => !affectedTgis.contains(target.targetTgi) || target.isChanged))

  private def issueTgi(issue: MenuExportIssue): TgiKey =
    issue match
      case MenuExportIssue.ClearsAllParents(key)       => key.target.exemplarTgi
      case MenuExportIssue.UnknownItemKind(key)        => key.target.exemplarTgi
      case MenuExportIssue.MultipleOrderHints(key, _)  => key.target.exemplarTgi

  private def sortEntryTargets(targets: Vector[MenuExportTargetPlan]): Vector[MenuExportTargetPlan] =
    targets.distinct.sortBy(target =>
      (
        target.key.sourcePropertyId,
        target.key.itemKind.toString,
        target.key.target.exemplarTgi.display,
        target.key.buttonClass.getOrElse(Int.MinValue)
      )
    )

  private def sortButtonTargets(targets: Vector[MenuButtonExportTargetPlan]): Vector[MenuButtonExportTargetPlan] =
    targets.distinct.sortBy(target => (target.sourceFile.toString.toLowerCase(java.util.Locale.ROOT), target.targetTgi.display))

private final case class ManagedOutputOverlayScope(entryTgis: Set[TgiKey], buttonTgis: Set[TgiKey])

private object ManagedOutputOverlayScope:
  def fromProject(project: ManagedMenuProject): ManagedOutputOverlayScope =
    project.draftOverlay match
      case None => ManagedOutputOverlayScope(Set.empty, Set.empty)
      case Some(overlay) =>
        val baselineById = overlay.baselineChanges.map(change => change.id -> change).toMap
        val projectedById = project.changes.map(change => change.id -> change).toMap
        val changedIds = (baselineById.keySet ++ projectedById.keySet).filter { id =>
          baselineById.get(id).map(changeSignature) != projectedById.get(id).map(changeSignature)
        }
        val changedOperations =
          overlay.changes.map(_.operation) ++
            changedIds.toVector.flatMap(id => baselineById.get(id).toVector ++ projectedById.get(id).toVector).map(_.operation)
        ManagedOutputOverlayScope(
          entryTgis = changedOperations.flatMap(outputEntryTgis).toSet,
          buttonTgis = changedOperations.flatMap(outputButtonTgis).toSet
        )

  private def changeSignature(change: ManagedMenuChange): (String, Boolean) =
    change.operation.semanticKey -> change.enabled

  private def outputEntryTgis(operation: ManagedMenuOperation): Set[TgiKey] =
    operation match
      case ManagedMenuOperation.Reorder(_, _, changedEntries, _, _) => changedEntries.map(_.targetTgi)
      case _                                                        => operation.affectedEntries.map(_.targetTgi)

  private def outputButtonTgis(operation: ManagedMenuOperation): Set[TgiKey] =
    operation match
      case ManagedMenuOperation.MoveButton(_, _, button)                 => Set(button.entryTgi)
      case ManagedMenuOperation.ReorderButtons(_, _, changedButtons, _)  => changedButtons.map(_.entryTgi)
      case _                                                             => Set.empty
