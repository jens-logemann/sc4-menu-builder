package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{MenuButtonRef, MenuEntryRef, MenuPlacementOrderTrigger, MenuReorderOrigin}
import ch.jevans.sc4menu.model.Hex
import ch.jevans.sc4menu.resource.DisplayResourceOwnerKind
import java.time.Instant

/** Pure removal, overlay reconciliation and review updates against one immutable project. */
private[managed] object ManagedProjectRemoval:
  private val LocationReviewRemovalKinds: Set[ManagedChangeKind] =
    Set(
      ManagedChangeKind.Add,
      ManagedChangeKind.Copy,
      ManagedChangeKind.Move,
      ManagedChangeKind.Remove,
      ManagedChangeKind.Reorder,
      ManagedChangeKind.DerivedReorder,
      ManagedChangeKind.EntryAlias,
      ManagedChangeKind.ButtonCreate,
      ManagedChangeKind.Orphan
    )

  def previewRemoval(source: ManagedMenuProject, removal: ManagedChangeRemoval): ManagedChangeRemovalPreview =
    removeChanges(source, removal, ManagedChangeMetadata.LegacyTimestamp).preview

  def removeChanges(source: ManagedMenuProject, removal: ManagedChangeRemoval, timestamp: Instant): ManagedChangeRemovalResult =
    source.draftOverlay match
      case Some(overlay) => removeOverlayChanges(source, overlay, removal, timestamp)
      case None          => removeProjectedChanges(source, removal, timestamp)

  private def removeProjectedChanges(source: ManagedMenuProject, removal: ManagedChangeRemoval, timestamp: Instant): ManagedChangeRemovalResult =
    val directMatches = source.changes.count(change => change.operation.directlyMatches(removal))
    val nextChanges = Vector.newBuilder[ManagedMenuChange]
    val removed = Vector.newBuilder[ManagedMenuChange]
    val updated = Vector.newBuilder[ManagedMenuChange]
    source.changes.foreach { change =>
      transformChange(change, removal, timestamp) match
        case ChangeRemovalTransform.Keep(nextChange) =>
          nextChanges += nextChange
        case ChangeRemovalTransform.Update(nextChange) =>
          nextChanges += nextChange
          updated += nextChange
        case ChangeRemovalTransform.Remove =>
          removed += change
    }
    val removedChanges = removed.result()
    val updatedChanges = updated.result()
    val removedIds = removedChanges.map(_.id).toSet
    val nextLocationReviews =
      if removedChanges.nonEmpty || updatedChanges.nonEmpty then locationReviewsAfterRemoval(source.locationReviews, removal)
      else source.locationReviews
    val project =
      source.copy(
        changes = nextChanges.result(),
        exportSets = source.exportSets.map(exportSet => exportSet.copy(changeIds = exportSet.changeIds.filterNot(removedIds))),
        locationReviews = nextLocationReviews
      ).withDefaultExportSet(updateOutputFileName = false)
    ManagedChangeRemovalResult(project, removedChanges, updatedChanges, directMatches)

  private def removeOverlayChanges(
      source: ManagedMenuProject,
      overlay: ManagedDraftOverlay,
      removal: ManagedChangeRemoval,
      timestamp: Instant
  ): ManagedChangeRemovalResult =
    val preferredSessionId =
      Option.when(removal.kinds.size == 1 && removal.scope != ManagedChangeScope.WholeGame) {
        overlay.changes.reverseIterator.find(_.operation.directlyMatches(removal)).map(_.metadata.sessionId)
      }.flatten

    preferredSessionId match
      case Some(sessionId) =>
        val sessionChanges = overlay.changes.filter(_.metadata.sessionId == sessionId)
        val sessionProject =
          source.copy(changes = sessionChanges, exportSets = Vector.empty, locationReviews = Vector.empty, draftOverlay = None)
            .withDefaultExportSet(updateOutputFileName = false)
        val sessionResult = removeProjectedChanges(sessionProject, removal, timestamp)
        val removedIds = sessionResult.removedChanges.map(_.id).toSet
        val updatedById = sessionResult.updatedChanges.map(change => change.id -> change).toMap
        val nextOverlayChanges =
          overlay.changes.flatMap { change =>
            if change.metadata.sessionId != sessionId then Some(change)
            else if removedIds.contains(change.id) then None
            else Some(updatedById.getOrElse(change.id, change))
          }
        val nextOverlay = overlay.copy(changes = nextOverlayChanges)
        val nextReviews =
          if sessionResult.affectedChanges > 0 then locationReviewsAfterRemoval(source.locationReviews, removal)
          else source.locationReviews
        val nextProject = ManagedMenuProject.rebuildDraftOverlay(source.copy(locationReviews = nextReviews), nextOverlay)
        ManagedChangeRemovalResult(
          project = nextProject,
          removedChanges = sessionResult.removedChanges,
          updatedChanges = sessionResult.updatedChanges,
          directMatches = sessionResult.directMatches
        )
      case None =>
        if removal.kinds.size > 1 || removal.scope == ManagedChangeScope.WholeGame then
          val rawProject =
            source.copy(
              changes = overlay.baselineChanges ++ overlay.changes,
              exportSets = overlay.baselineExportSets,
              draftOverlay = None
            )
          val result = removeProjectedChanges(rawProject, removal, timestamp)
          result.copy(project = result.project.normalizedSemanticChanges)
        else
          val baselineProject =
            source.copy(changes = overlay.baselineChanges, exportSets = overlay.baselineExportSets, draftOverlay = None)
          val baselineResult = removeProjectedChanges(baselineProject, removal, timestamp)
          val nextOverlay = overlay.copy(
            baselineChanges = baselineResult.project.changes,
            baselineExportSets = baselineResult.project.exportSets
          )
          baselineResult.copy(project = ManagedMenuProject.rebuildDraftOverlay(baselineResult.project, nextOverlay))

  def previewRemoveCreatedButton(
      source: ManagedMenuProject,
      button: MenuButtonRef,
      disposition: ManagedButtonRemovalDisposition
  ): ManagedButtonRemovalResult =
    removeCreatedButton(source, button, disposition, ManagedChangeMetadata.LegacyTimestamp)

  def removeCreatedButton(
      source: ManagedMenuProject,
      button: MenuButtonRef,
      disposition: ManagedButtonRemovalDisposition,
      timestamp: Instant
  ): ManagedButtonRemovalResult =
    source.draftOverlay match
      case Some(overlay) => removeCreatedButtonFromOverlay(source, overlay, button, disposition, timestamp)
      case None          => removeCreatedButtonProjected(source, button, disposition, timestamp)

  private def removeCreatedButtonProjected(
      source: ManagedMenuProject,
      button: MenuButtonRef,
      disposition: ManagedButtonRemovalDisposition,
      timestamp: Instant
  ): ManagedButtonRemovalResult =
    val buttonId = Hex.u32(button.entryTgi.iid)
    val directMatches = source.changes.count(_.operation.directlyMatches(ManagedChangeRemoval(ManagedChangeScope.MenuButton(button), Set(ManagedChangeKind.ButtonCreate))))
    val nextChanges = Vector.newBuilder[ManagedMenuChange]
    val removed = Vector.newBuilder[ManagedMenuChange]
    val orphaned = Vector.newBuilder[ManagedMenuChange]

    source.changes.foreach { change =>
      if isGeneratedButtonOwnedChange(change.operation, button) then
        removed += change
      else if entryChangeTouchesParent(change.operation, buttonId) then
        disposition match
          case ManagedButtonRemovalDisposition.RemoveContainedChanges =>
            removed += change
          case ManagedButtonRemovalDisposition.OrphanContainedEntries =>
            val orphans = orphanedEntryChanges(change, buttonId, button, timestamp)
            if orphans.isEmpty then removed += change
            else
              removed += change
              orphans.foreach { orphan =>
                nextChanges += orphan
                orphaned += orphan
              }
      else nextChanges += change
    }

    val removedChanges = removed.result()
    val orphanedChanges = orphaned.result()
    val removedIds = removedChanges.map(_.id).toSet
    val removedButtonParentId = Hex.u32(button.entryTgi.iid)
    val nextLocationReviews =
      if removedChanges.nonEmpty || orphanedChanges.nonEmpty then source.locationReviews.filterNot(_.parentId == removedButtonParentId)
      else source.locationReviews
    val project =
      source.copy(
        changes = nextChanges.result(),
        exportSets = source.exportSets.map(exportSet => exportSet.copy(changeIds = exportSet.changeIds.filterNot(removedIds))),
        locationReviews = nextLocationReviews
      ).withDefaultExportSet(updateOutputFileName = false)
    ManagedButtonRemovalResult(project, removedChanges, orphanedChanges, directMatches, disposition)

  private def removeCreatedButtonFromOverlay(
      source: ManagedMenuProject,
      overlay: ManagedDraftOverlay,
      button: MenuButtonRef,
      disposition: ManagedButtonRemovalDisposition,
      timestamp: Instant
  ): ManagedButtonRemovalResult =
    val baselineProject =
      source.copy(
        changes = overlay.baselineChanges,
        exportSets = overlay.baselineExportSets,
        locationReviews = Vector.empty,
        draftOverlay = None
      )
    val overlayProject =
      source.copy(changes = overlay.changes, exportSets = Vector.empty, locationReviews = Vector.empty, draftOverlay = None)
        .withDefaultExportSet(updateOutputFileName = false)
    val baselineResult = removeCreatedButtonProjected(baselineProject, button, disposition, timestamp)
    val overlayResult = removeCreatedButtonProjected(overlayProject, button, disposition, timestamp)
    val nextOverlay = overlay.copy(
      baselineChanges = baselineResult.project.changes,
      baselineExportSets = baselineResult.project.exportSets,
      changes = overlayResult.project.changes
    )
    val affected = baselineResult.affectedChanges + overlayResult.affectedChanges
    val buttonParentId = Hex.u32(button.entryTgi.iid)
    val nextReviews = if affected > 0 then source.locationReviews.filterNot(_.parentId == buttonParentId) else source.locationReviews
    val nextProject = ManagedMenuProject.rebuildDraftOverlay(source.copy(locationReviews = nextReviews), nextOverlay)
    ManagedButtonRemovalResult(
      project = nextProject,
      removedChanges = baselineResult.removedChanges ++ overlayResult.removedChanges,
      orphanedChanges = baselineResult.orphanedChanges ++ overlayResult.orphanedChanges,
      directMatches = baselineResult.directMatches + overlayResult.directMatches,
      disposition = disposition
    )

  private def locationReviewsAfterRemoval(
      reviews: Vector[ManagedEntryLocationReview],
      removal: ManagedChangeRemoval
  ): Vector[ManagedEntryLocationReview] =
    if !removal.kinds.exists(LocationReviewRemovalKinds.contains) then reviews
    else
      removal.scope match
        case ManagedChangeScope.WholeGame =>
          Vector.empty
        case ManagedChangeScope.Parent(parentId) =>
          reviews.filterNot(_.parentId == parentId)
        case ManagedChangeScope.Menu(parentId, entries) =>
          if entries.isEmpty then reviews.filterNot(_.parentId == parentId)
          else
            reviews.filterNot(review =>
              review.parentId == parentId &&
                entries.exists(ManagedMenuOperation.sameEntry(review.entry, _))
            )
        case ManagedChangeScope.Entry(entry) =>
          reviews.filterNot(review => ManagedMenuOperation.sameEntry(review.entry, entry))
        case ManagedChangeScope.Entries(entries) =>
          reviews.filterNot(review => entries.exists(ManagedMenuOperation.sameEntry(review.entry, _)))
        case ManagedChangeScope.MenuButton(button) if removal.kinds.contains(ManagedChangeKind.ButtonCreate) =>
          val buttonParentId = Hex.u32(button.entryTgi.iid)
          reviews.filterNot(_.parentId == buttonParentId)
        case ManagedChangeScope.MenuButton(_) =>
          reviews
        case ManagedChangeScope.ResourceTarget(_) =>
          reviews

  private def transformChange(
      change: ManagedMenuChange,
      removal: ManagedChangeRemoval,
      timestamp: Instant
  ): ChangeRemovalTransform =
    if change.operation.directlyMatches(removal) then
      change.operation match
        case ManagedMenuOperation.Reorder(parentId, entries, changedEntries, orderValues, MenuReorderOrigin.Explicit)
            if isEntryRemoval(removal.scope) =>
          val remainingChanged = changedEntries.filterNot(entry => removal.scope.matchesEntry(entry))
          if remainingChanged == changedEntries then ChangeRemovalTransform.Keep(change)
          else if remainingChanged.isEmpty then ChangeRemovalTransform.Remove
          else
            ChangeRemovalTransform.Update(
              change.copy(
                operation = ManagedMenuOperation.Reorder(parentId, entries, remainingChanged, orderValues, MenuReorderOrigin.Explicit),
                metadata = change.metadata.copy(updatedAt = timestamp)
              )
            )
        case ManagedMenuOperation.Reorder(parentId, entries, changedEntries, orderValues, MenuReorderOrigin.DerivedFromPlacement(triggers))
            if removal.kinds.contains(ManagedChangeKind.DerivedReorder) =>
          ManagedMenuProject.updateDerivedReorder(
            change,
            parentId,
            entries,
            changedEntries,
            orderValues,
            triggers,
            directDerivedTriggersToRemove(triggers, removal.scope),
            timestamp
          )
        case _ =>
          ChangeRemovalTransform.Remove
    else
      transformDependentChange(change, removal, timestamp)

  private def transformDependentChange(
      change: ManagedMenuChange,
      removal: ManagedChangeRemoval,
      timestamp: Instant
  ): ChangeRemovalTransform =
    change.operation match
      case operation if removal.kinds.contains(ManagedChangeKind.ButtonCreate) && generatedButtonRemovalParent(removal).exists(entryChangeTouchesParent(operation, _)) =>
        ChangeRemovalTransform.Remove
      case ManagedMenuOperation.Reorder(parentId, entries, changedEntries, orderValues, MenuReorderOrigin.DerivedFromPlacement(triggers)) =>
        ManagedMenuProject.updateDerivedReorder(
          change,
          parentId,
          entries,
          changedEntries,
          orderValues,
          triggers,
          triggers.filter(triggerMatchesRemoval(_, removal)),
          timestamp
        )
      case _ =>
        ChangeRemovalTransform.Keep(change)

  private def directDerivedTriggersToRemove(
      triggers: Vector[MenuPlacementOrderTrigger],
      scope: ManagedChangeScope
  ): Vector[MenuPlacementOrderTrigger] =
    scope match
      case ManagedChangeScope.WholeGame =>
        triggers
      case ManagedChangeScope.Parent(parentId) =>
        triggers.filter(_.parentIds.contains(parentId))
      case ManagedChangeScope.Menu(parentId, entries) =>
        triggers.filter(trigger =>
          trigger.parentIds.contains(parentId) &&
            (entries.isEmpty || entries.exists(ManagedMenuOperation.sameEntry(trigger.entry, _)))
        )
      case ManagedChangeScope.Entry(entry) =>
        triggers.filter(trigger => ManagedMenuOperation.sameEntry(trigger.entry, entry))
      case ManagedChangeScope.Entries(entries) =>
        triggers.filter(trigger => entries.exists(ManagedMenuOperation.sameEntry(trigger.entry, _)))
      case ManagedChangeScope.MenuButton(_) =>
        Vector.empty
      case ManagedChangeScope.ResourceTarget(_) =>
        Vector.empty

  private def triggerMatchesRemoval(trigger: MenuPlacementOrderTrigger, removal: ManagedChangeRemoval): Boolean =
    removal.kinds.contains(ManagedMenuOperation.kindForPlacementTrigger(trigger)) && {
      removal.scope match
        case ManagedChangeScope.WholeGame =>
          true
        case ManagedChangeScope.Parent(parentId) =>
          trigger.parentIds.contains(parentId)
        case ManagedChangeScope.Menu(parentId, entries) =>
          trigger.parentIds.contains(parentId) &&
            (entries.isEmpty || entries.exists(ManagedMenuOperation.sameEntry(trigger.entry, _)))
        case ManagedChangeScope.Entry(entry) =>
          ManagedMenuOperation.sameEntry(trigger.entry, entry)
        case ManagedChangeScope.Entries(entries) =>
          entries.exists(ManagedMenuOperation.sameEntry(trigger.entry, _))
        case ManagedChangeScope.MenuButton(_) =>
          false
        case ManagedChangeScope.ResourceTarget(_) =>
          false
    }

  private def generatedButtonRemovalParent(removal: ManagedChangeRemoval): Option[String] =
    removal.scope match
      case ManagedChangeScope.MenuButton(button) if removal.kinds.contains(ManagedChangeKind.ButtonCreate) =>
        Some(Hex.u32(button.entryTgi.iid))
      case _ =>
        None

  private def isGeneratedButtonOwnedChange(operation: ManagedMenuOperation, button: MenuButtonRef): Boolean =
    operation match
      case ManagedMenuOperation.CreateButton(generated) =>
        MenuButtonRef(generated.entryTgi) == button
      case ManagedMenuOperation.MoveButton(_, _, affected) =>
        affected == button
      case ManagedMenuOperation.ReorderButtons(_, _, changedButtons, _) =>
        changedButtons.contains(button)
      case ManagedMenuOperation.EditDisplayResources(target, _, _) =>
        target.ownerKind == DisplayResourceOwnerKind.MenuButton && target.targetTgi == button.entryTgi
      case ManagedMenuOperation.OrphanAssignment(_, _, removedButton) =>
        removedButton == button
      case _ =>
        false

  private def entryChangeTouchesParent(operation: ManagedMenuOperation, parentId: String): Boolean =
    operation match
      case ManagedMenuOperation.AddAssignment(candidate, _) =>
        candidate == parentId
      case ManagedMenuOperation.CopyAssignment(sourceParentId, targetParentId, _) =>
        sourceParentId == parentId || targetParentId == parentId
      case ManagedMenuOperation.MoveAssignment(sourceParentId, targetParentId, _) =>
        sourceParentId == parentId || targetParentId == parentId
      case ManagedMenuOperation.RemoveAssignment(candidate, _) =>
        candidate == parentId
      case ManagedMenuOperation.CreateEntryAlias(alias) =>
        alias.targetParentIdHex == parentId
      case ManagedMenuOperation.Reorder(candidate, _, _, _, MenuReorderOrigin.Explicit) =>
        candidate == parentId
      case ManagedMenuOperation.Reorder(candidate, _, _, _, MenuReorderOrigin.DerivedFromPlacement(triggers)) =>
        candidate == parentId || triggers.exists(_.parentIds.contains(parentId))
      case _ =>
        false

  private def orphanedEntryChanges(
      change: ManagedMenuChange,
      parentId: String,
      button: MenuButtonRef,
      timestamp: Instant
  ): Vector[ManagedMenuChange] =
    orphanedEntries(change.operation, parentId).zipWithIndex.map { case (entry, index) =>
      change.copy(
        id = s"${change.id}-orphan-$index",
        operation = ManagedMenuOperation.OrphanAssignment(parentId, entry, button),
        metadata = change.metadata.copy(updatedAt = timestamp)
      )
    }

  private def orphanedEntries(operation: ManagedMenuOperation, parentId: String): Vector[MenuEntryRef] =
    operation match
      case ManagedMenuOperation.AddAssignment(candidate, entry) if candidate == parentId =>
        Vector(entry)
      case ManagedMenuOperation.CopyAssignment(sourceParentId, targetParentId, entry) if sourceParentId == parentId || targetParentId == parentId =>
        Vector(entry)
      case ManagedMenuOperation.MoveAssignment(sourceParentId, targetParentId, entry) if sourceParentId == parentId || targetParentId == parentId =>
        Vector(entry)
      case ManagedMenuOperation.CreateEntryAlias(alias) if alias.targetParentIdHex == parentId =>
        Vector(alias.entryRef)
      case ManagedMenuOperation.Reorder(candidate, entries, changedEntries, _, _) if candidate == parentId =>
        if changedEntries.nonEmpty then changedEntries.toVector.sortBy(_.targetTgi.display) else entries
      case _ =>
        Vector.empty

  private def isEntryRemoval(scope: ManagedChangeScope): Boolean =
    scope match
      case ManagedChangeScope.Entry(_)   => true
      case ManagedChangeScope.Entries(_) => true
      case ManagedChangeScope.Menu(_, entries) if entries.nonEmpty => true
      case _                             => false
