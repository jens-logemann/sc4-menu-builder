package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{
  GeneratedEntryAlias,
  GeneratedMenuButton,
  MenuAssignmentIndex,
  MenuButtonRef,
  MenuEditDraft,
  MenuEntryRef,
  MenuPlacementOrderTrigger,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.Hex
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceTarget}

import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import java.time.Instant

final case class ManagedMenuProject(
    schemaVersion: Int,
    projectId: String,
    changes: Vector[ManagedMenuChange],
    exportSets: Vector[ManagedExportSet],
    locationReviews: Vector[ManagedEntryLocationReview] = Vector.empty,
    draftOverlay: Option[ManagedDraftOverlay] = None
):
  def normalizedSemanticChanges: ManagedMenuProject =
    ManagedMenuProject.withNormalizedChanges(this, changes, updateOutputFileName = false)

  def normalizedActiveMoveChains: ManagedMenuProject =
    normalizedSemanticChanges

  def enabledChanges(exportSetId: Option[String] = None): Vector[ManagedMenuChange] =
    val includedChangeIds = exportSetId.flatMap(id => exportSets.find(_.id == id).map(_.changeIds.toSet))
    changes.filter(change => change.enabled && includedChangeIds.forall(_.contains(change.id)))

  def commitDraftOverlay: ManagedMenuProject =
    copy(schemaVersion = ManagedMenuProject.SchemaVersion, draftOverlay = None)

  def toDraft(base: MenuAssignmentIndex, exportSetId: Option[String] = None): MenuEditDraft =
    enabledChanges(exportSetId).foldLeft(MenuEditDraft(base)) { case (draft, change) =>
      change.operation.applyTo(draft)
    }

  def toReversibleDraft(base: MenuAssignmentIndex): MenuEditDraft =
    draftOverlay match
      case Some(overlay) =>
        (overlay.baselineChanges ++ overlay.changes).filter(_.enabled).foldLeft(MenuEditDraft(base)) { case (draft, change) =>
          change.operation.applyTo(draft)
        }
      case None =>
        toDraft(base)

  def withDefaultExportSet(
      label: String = ManagedMenuProject.DefaultExportSetLabel,
      outputFileName: String = ManagedMenuProject.DefaultOutputFileName,
      updateOutputFileName: Boolean = true
  ): ManagedMenuProject =
    val defaultChangeIds = changes.map(_.id)
    val defaultSet = ManagedExportSet(
      id = ManagedMenuProject.DefaultExportSetId,
      label = label,
      outputFileName = outputFileName,
      changeIds = defaultChangeIds,
      enabled = true
    )
    val defaultIndex = exportSets.indexWhere(_.id == ManagedMenuProject.DefaultExportSetId)
    if defaultIndex < 0 then copy(exportSets = exportSets :+ defaultSet)
    else
      val existing = exportSets(defaultIndex)
      val nextOutputFileName = if updateOutputFileName then outputFileName else existing.outputFileName
      copy(exportSets = exportSets.updated(defaultIndex, existing.copy(outputFileName = nextOutputFileName, changeIds = defaultChangeIds)))

  def withDisplayResourceEdit(
      target: DisplayResourceTarget,
      binding: DisplayResourceBinding,
      edits: Vector[DisplayResourceEdit],
      sessionId: String,
      timestamp: Instant
  ): ManagedMenuProject =
    draftOverlay match
      case Some(overlay) =>
        val operation = ManagedMenuOperation.EditDisplayResources(target, binding, edits)
        val nextBaseline = ManagedMenuProject.withoutStableReplacementOwner(overlay, Vector(operation))
        val draftProject = copy(changes = overlay.changes, exportSets = Vector.empty, draftOverlay = None)
        val updated = draftProject.withDisplayResourceEdit(target, binding, edits, sessionId, timestamp)
        ManagedMenuProject.rebuildDraftOverlay(
          this,
          nextBaseline.copy(changes = updated.changes)
        )
      case None =>
        val operation = ManagedMenuOperation.EditDisplayResources(target, binding, edits)
        val preservedChanges = changes.filterNot {
          case ManagedMenuChange(_, ManagedMenuOperation.EditDisplayResources(candidateTarget, candidateBinding, _), _, _) =>
            candidateTarget.sameIdentity(target) && candidateBinding == binding
          case _ =>
            false
        }
        val metadata = ManagedChangeMetadata.created(sessionId, timestamp)
        copy(
          schemaVersion = ManagedMenuProject.SchemaVersion,
          changes = preservedChanges :+ ManagedMenuProject.changeFor(operation, preservedChanges.size, metadata)
        ).withDefaultExportSet(updateOutputFileName = false)

  def withGeneratedButton(
      button: GeneratedMenuButton,
      sessionId: String,
      timestamp: Instant
  ): ManagedMenuProject =
    draftOverlay match
      case Some(overlay) =>
        val operation = ManagedMenuOperation.CreateButton(button)
        val nextBaseline = ManagedMenuProject.withoutStableReplacementOwner(overlay, Vector(operation))
        val draftProject = copy(changes = overlay.changes, exportSets = Vector.empty, draftOverlay = None)
        val updated = draftProject.withGeneratedButton(button, sessionId, timestamp)
        ManagedMenuProject.rebuildDraftOverlay(
          this,
          nextBaseline.copy(changes = updated.changes)
        )
      case None =>
        val operation = ManagedMenuOperation.CreateButton(button)
        val preservedChanges = changes.filterNot {
          case ManagedMenuChange(_, ManagedMenuOperation.CreateButton(candidate), _, _) =>
            candidate.entryTgi == button.entryTgi || candidate.id == button.id
          case _ =>
            false
        }
        val metadata = ManagedChangeMetadata.created(sessionId, timestamp)
        copy(
          schemaVersion = ManagedMenuProject.SchemaVersion,
          changes = preservedChanges :+ ManagedMenuProject.changeFor(operation, preservedChanges.size, metadata)
        ).withDefaultExportSet(updateOutputFileName = false)

  def withGeneratedEntryAlias(
      alias: GeneratedEntryAlias,
      sessionId: String,
      timestamp: Instant
  ): ManagedMenuProject =
    withGeneratedEntryAliases(Vector(alias), sessionId, timestamp)

  def withGeneratedEntryAliases(
      aliases: Vector[GeneratedEntryAlias],
      sessionId: String,
      timestamp: Instant
  ): ManagedMenuProject =
    if aliases.isEmpty then this
    else if draftOverlay.nonEmpty then
      val overlay = draftOverlay.get
      val operations = aliases.map(ManagedMenuOperation.CreateEntryAlias.apply)
      val nextBaseline = ManagedMenuProject.withoutStableReplacementOwner(overlay, operations)
      val draftProject = copy(changes = overlay.changes, exportSets = Vector.empty, draftOverlay = None)
      val updated = draftProject.withGeneratedEntryAliases(aliases, sessionId, timestamp)
      ManagedMenuProject.rebuildDraftOverlay(
        this,
        nextBaseline.copy(changes = updated.changes)
      )
    else
      val aliasTgis = aliases.map(_.entryTgi).toSet
      val aliasTargets = aliases.map(alias => alias.spec.sourceEntry -> alias.spec.targetParentId)
      val operations = aliases.map(ManagedMenuOperation.CreateEntryAlias.apply)
      val metadata = ManagedChangeMetadata.created(sessionId, timestamp)
      val preservedChanges = changes.filterNot {
        case ManagedMenuChange(_, ManagedMenuOperation.CreateEntryAlias(candidate), _, _) =>
          aliasTgis.contains(candidate.entryTgi) ||
            aliasTargets.exists { case (entry, targetParentId) =>
              candidate.spec.targetParentId == targetParentId &&
                ManagedMenuOperation.sameEntry(candidate.spec.sourceEntry, entry)
            }
        case _ =>
          false
      }
      copy(
        schemaVersion = ManagedMenuProject.SchemaVersion,
        changes = preservedChanges ++ operations.zipWithIndex.map { case (operation, index) =>
          ManagedMenuProject.changeFor(operation, preservedChanges.size + index, metadata)
        }
      ).withDefaultExportSet(updateOutputFileName = false)

  def withLocationReviews(
      parentEntries: Vector[(String, MenuEntryRef)],
      sessionId: String,
      timestamp: Instant
  ): ManagedMenuProject =
    if parentEntries.isEmpty then this
    else
      val additions =
        parentEntries.distinct.map { case (parentId, entry) =>
          ManagedEntryLocationReview(parentId, entry, timestamp, sessionId)
        }
      copy(
        schemaVersion = ManagedMenuProject.SchemaVersion,
        locationReviews =
          additions.foldLeft(locationReviews) { case (reviews, addition) =>
            reviews.filterNot(existing =>
              existing.parentId == addition.parentId &&
                ManagedMenuOperation.sameEntry(existing.entry, addition.entry)
            ) :+ addition
          }
      )

  def withoutLocationReviews(parentEntries: Vector[(String, MenuEntryRef)]): ManagedMenuProject =
    if parentEntries.isEmpty then this
    else
      copy(
        schemaVersion = ManagedMenuProject.SchemaVersion,
        locationReviews = locationReviews.filterNot(review =>
          parentEntries.exists { case (parentId, entry) =>
            review.parentId == parentId && ManagedMenuOperation.sameEntry(review.entry, entry)
          }
        )
      )

  def previewRemoval(removal: ManagedChangeRemoval): ManagedChangeRemovalPreview =
    ManagedProjectRemoval.previewRemoval(this, removal)

  def removeChanges(removal: ManagedChangeRemoval, timestamp: Instant): ManagedChangeRemovalResult =
    ManagedProjectRemoval.removeChanges(this, removal, timestamp)

  def previewRemoveCreatedButton(
      button: MenuButtonRef,
      disposition: ManagedButtonRemovalDisposition
  ): ManagedButtonRemovalResult =
    ManagedProjectRemoval.previewRemoveCreatedButton(this, button, disposition)

  def removeCreatedButton(
      button: MenuButtonRef,
      disposition: ManagedButtonRemovalDisposition,
      timestamp: Instant
  ): ManagedButtonRemovalResult =
    ManagedProjectRemoval.removeCreatedButton(this, button, disposition, timestamp)

object ManagedMenuProject:
  val SchemaVersion = 12
  val MinimumSupportedSchemaVersion = 1
  val DefaultExportSetId = "default"
  val DefaultExportSetLabel = "Managed changes"
  val DefaultOutputFileName = "sc4-menu-builder-patches.dat"

  def empty(projectId: String): ManagedMenuProject =
    ManagedMenuProject(SchemaVersion, projectId, Vector.empty, Vector.empty).withDefaultExportSet()

  def fromDraft(
      projectId: String,
      draft: MenuEditDraft,
      sessionId: String = ManagedChangeMetadata.LegacySessionId,
      timestamp: Instant = ManagedChangeMetadata.LegacyTimestamp
  ): ManagedMenuProject =
    ManagedProjectDraftConversion.fromDraft(projectId, draft, sessionId, timestamp)

  def mergeDraft(
      projectId: String,
      existing: Option[ManagedMenuProject],
      draft: MenuEditDraft,
      sessionId: String = ManagedChangeMetadata.LegacySessionId,
      timestamp: Instant = ManagedChangeMetadata.LegacyTimestamp
  ): ManagedMenuProject =
    ManagedProjectDraftConversion.mergeDraft(projectId, existing, draft, sessionId, timestamp)

  // Autosave rewrites the current app-run session but keeps earlier sessions as durable managed intent.
  def replaceSessionDraft(
      projectId: String,
      existing: Option[ManagedMenuProject],
      draft: MenuEditDraft,
      sessionId: String,
      timestamp: Instant
  ): ManagedMenuProject =
    ManagedProjectDraftConversion.replaceSessionDraft(projectId, existing, draft, sessionId, timestamp)

  def entry(itemKind: PatchedItemKind, groupId: Int, instanceId: Int, buttonClass: Option[Int] = None): MenuEntryRef =
    MenuEntryRef(itemKind, PatchTargetReference(groupId, instanceId), buttonClass)

  private[managed] def withNormalizedChanges(
      project: ManagedMenuProject,
      nextChanges: Vector[ManagedMenuChange],
      updateOutputFileName: Boolean
  ): ManagedMenuProject =
    val normalizedChanges = normalizeChanges(nextChanges)
    val validIds = normalizedChanges.map(_.id).toSet
    val filteredExportSets =
      project.exportSets.map(exportSet => exportSet.copy(changeIds = exportSet.changeIds.filter(validIds.contains)))
    project
      .copy(schemaVersion = SchemaVersion, changes = normalizedChanges, exportSets = filteredExportSets)
      .withDefaultExportSet(updateOutputFileName = updateOutputFileName)

  private[managed] def rebuildDraftOverlay(
      project: ManagedMenuProject,
      overlay: ManagedDraftOverlay
  ): ManagedMenuProject =
    val projected =
      withNormalizedChanges(
        project.copy(
          schemaVersion = SchemaVersion,
          changes = overlay.baselineChanges ++ overlay.changes,
          exportSets = overlay.baselineExportSets,
          draftOverlay = None
        ),
        overlay.baselineChanges ++ overlay.changes,
        updateOutputFileName = false
      )
    if overlay.changes.isEmpty then projected
    else projected.copy(draftOverlay = Some(overlay))

  private def withoutStableReplacementOwner(
      overlay: ManagedDraftOverlay,
      replacements: Vector[ManagedMenuOperation]
  ): ManagedDraftOverlay =
    val nextBaselineChanges = overlay.baselineChanges.filterNot(change =>
      replacements.exists(stableOperationsShareOwner(change.operation, _))
    )
    val validIds = nextBaselineChanges.map(_.id).toSet
    overlay.copy(
      baselineChanges = nextBaselineChanges,
      baselineExportSets = overlay.baselineExportSets.map(exportSet =>
        exportSet.copy(changeIds = exportSet.changeIds.filter(validIds.contains))
      )
    )

  private def stableOperationsShareOwner(first: ManagedMenuOperation, second: ManagedMenuOperation): Boolean =
    (first, second) match
      case (
            ManagedMenuOperation.EditDisplayResources(firstTarget, firstBinding, _),
            ManagedMenuOperation.EditDisplayResources(secondTarget, secondBinding, _)
          ) =>
        firstTarget.sameIdentity(secondTarget) && firstBinding == secondBinding
      case (ManagedMenuOperation.CreateButton(firstButton), ManagedMenuOperation.CreateButton(secondButton)) =>
        firstButton.entryTgi == secondButton.entryTgi || firstButton.id == secondButton.id
      case (ManagedMenuOperation.CreateEntryAlias(firstAlias), ManagedMenuOperation.CreateEntryAlias(secondAlias)) =>
        firstAlias.entryTgi == secondAlias.entryTgi ||
          (firstAlias.spec.targetParentId == secondAlias.spec.targetParentId &&
            ManagedMenuOperation.sameEntry(firstAlias.spec.sourceEntry, secondAlias.spec.sourceEntry))
      case _ =>
        false

  private[managed] def normalizeChanges(changes: Vector[ManagedMenuChange]): Vector[ManagedMenuChange] =
    ManagedProjectChangeNormalization.normalizeChanges(changes)

  private[managed] def updateDerivedReorder(
      change: ManagedMenuChange,
      parentId: String,
      entries: Vector[MenuEntryRef],
      changedEntries: Set[MenuEntryRef],
      orderValues: Vector[Int],
      triggers: Vector[MenuPlacementOrderTrigger],
      removedTriggers: Vector[MenuPlacementOrderTrigger],
      timestamp: Instant
  ): ChangeRemovalTransform =
    ManagedProjectChangeNormalization.updateDerivedReorder(change, parentId, entries, changedEntries,
      orderValues, triggers, removedTriggers, timestamp)

  private def stableChangeId(operation: ManagedMenuOperation, index: Int): String =
    val digest = MessageDigest.getInstance("SHA-256")
    val bytes = digest.digest(s"${ManagedOperationIdentity.idSeed(operation)}|$index".getBytes(StandardCharsets.UTF_8))
    "chg-" + bytes.take(8).map(byte => f"${byte & 0xff}%02x").mkString

  private[managed] def changeFor(operation: ManagedMenuOperation, index: Int, metadata: ManagedChangeMetadata): ManagedMenuChange =
    ManagedMenuChange(
      id = stableChangeId(operation, index),
      operation = operation,
      metadata = metadata
    )
