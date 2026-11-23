package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{ManagedChangeRemovalResult, ManagedMenuOperation}
import ch.jevans.sc4menu.resource.{DisplayResourceEdit, DisplayResourceOwnerKind, DisplayTextField}

final case class MainWindowRefreshRequest(
    doneMessage: String,
    failurePrefix: String,
    uiMessage: String,
    refreshEntries: Boolean,
    refreshTree: Boolean,
    invalidateTreeIcons: Boolean,
    refreshExportPreview: Boolean,
    refreshDeepHealth: Boolean,
    updateAnalyzeTargets: Boolean,
    refreshEntryDetails: Boolean,
    analysisInvalidation: Option[DraftAnalysisInvalidation] = None,
    refreshSelectedTreeDetails: Boolean = false,
    renderEntriesOnTreeSelection: Boolean = true,
    selectTreeParentId: Option[String] = None,
    expandTreeParentId: Option[String] = None
):
  def hasUiStage: Boolean =
    refreshEntries || refreshTree || updateAnalyzeTargets || refreshEntryDetails || refreshSelectedTreeDetails

  def exportRefreshScope: ExportPreviewRefreshScope =
    ExportPreviewRefreshScope.fromFlags(refreshExportPreview, refreshDeepHealth)

  def stageMessages: Vector[String] =
    Vector(
      Option.when(hasUiStage)(uiMessage),
      Option.when(exportRefreshScope.refreshes)(exportRefreshScope.stageMessage)
    ).flatten

object MainWindowRefreshRequest:
  def draftChanged(doneMessage: String, refreshTree: Boolean = true): MainWindowRefreshRequest =
    MainWindowRefreshRequest(
      doneMessage = doneMessage,
      failurePrefix = I18n.text("refresh.failure.draft"),
      uiMessage = I18n.text("refresh.stage.affectedEntries"),
      refreshEntries = true,
      refreshTree = refreshTree,
      invalidateTreeIcons = false,
      refreshExportPreview = true,
      refreshDeepHealth = false,
      updateAnalyzeTargets = true,
      refreshEntryDetails = false
    )

  def draftChanged(
      doneMessage: String,
      delta: MainWindowMutationDelta,
      treeFiltersActive: Boolean,
      analysisInvalidation: Option[DraftAnalysisInvalidation]
  ): MainWindowRefreshRequest =
    if delta == MainWindowMutationDelta.Empty then
      draftChanged(doneMessage, refreshTree = false).copy(analysisInvalidation = analysisInvalidation)
    else
      val refreshTree = delta.affectsTree || (treeFiltersActive && delta.entryPlacementOrOrderAffected)
      MainWindowRefreshRequest(
        doneMessage = doneMessage,
        failurePrefix = I18n.text("refresh.failure.draft"),
        uiMessage =
          if refreshTree && delta.affectsEntryRows then I18n.text("refresh.stage.affectedMenusAndEntries")
          else if refreshTree then I18n.text("refresh.stage.affectedMenus")
          else I18n.text("refresh.stage.affectedEntries"),
        refreshEntries = delta.affectsEntryRows,
        refreshTree = refreshTree,
        invalidateTreeIcons = delta.buttonIconPossiblyAffected,
        refreshExportPreview = true,
        refreshDeepHealth = false,
        updateAnalyzeTargets = delta.affectsEntryAnalysis,
        refreshEntryDetails = false,
        analysisInvalidation = analysisInvalidation,
        refreshSelectedTreeDetails = delta.buttonDisplayAffected || delta.buttonTopologyAffected,
        renderEntriesOnTreeSelection = false
      )

  def managedChangesRemoved(doneMessage: String): MainWindowRefreshRequest =
    MainWindowRefreshRequest(
      doneMessage = doneMessage,
      failurePrefix = I18n.text("refresh.failure.managedChange"),
      uiMessage = I18n.text("refresh.stage.affectedMenusAndEntries"),
      refreshEntries = true,
      refreshTree = true,
      invalidateTreeIcons = true,
      refreshExportPreview = true,
      refreshDeepHealth = true,
      updateAnalyzeTargets = true,
      refreshEntryDetails = true
    )

  def managedChangesRemoved(
      doneMessage: String,
      result: ManagedChangeRemovalResult,
      treeFiltersActive: Boolean = true
  ): MainWindowRefreshRequest =
    if ManagedRemovalRefreshPolicy.isGeneratedButtonOnlyRemoval(result) then
      managedGeneratedButtonRemoved(doneMessage)
    else managedChangesRemoved(doneMessage, MainWindowMutationDelta.fromRemovalResult(result), treeFiltersActive)

  def managedChangesRemoved(
      doneMessage: String,
      delta: MainWindowMutationDelta,
      treeFiltersActive: Boolean
  ): MainWindowRefreshRequest =
    if delta == MainWindowMutationDelta.Empty then
      managedChangesRemoved(doneMessage)
    else
      val updateAnalyzeTargets = delta.affectsEntryAnalysis
      val refreshTree = delta.affectsTree || (treeFiltersActive && delta.entryPlacementOrOrderAffected)
      MainWindowRefreshRequest(
        doneMessage = doneMessage,
        failurePrefix = I18n.text("refresh.failure.managedChange"),
        uiMessage =
          if refreshTree && delta.affectsEntryRows then I18n.text("refresh.stage.affectedMenusAndEntries")
          else if refreshTree then I18n.text("refresh.stage.affectedMenus")
          else I18n.text("refresh.stage.affectedEntries"),
        refreshEntries = delta.affectsEntryRows,
        refreshTree = refreshTree,
        invalidateTreeIcons = delta.buttonIconPossiblyAffected,
        refreshExportPreview = true,
        refreshDeepHealth = true,
        updateAnalyzeTargets = updateAnalyzeTargets,
        refreshEntryDetails = delta.entryDisplayAffected || delta.entryPlacementOrOrderAffected,
        analysisInvalidation = Option.when(updateAnalyzeTargets) {
          DraftAnalysisInvalidation.Partial(delta.parentIds.map(parentId => Some(parentId): Option[String]) + None)
        },
        refreshSelectedTreeDetails = delta.buttonDisplayAffected || delta.buttonTopologyAffected,
        renderEntriesOnTreeSelection = false
      )

  private def managedGeneratedButtonRemoved(doneMessage: String): MainWindowRefreshRequest =
    MainWindowRefreshRequest(
      doneMessage = doneMessage,
      failurePrefix = I18n.text("refresh.failure.managedChange"),
      uiMessage = I18n.text("refresh.stage.affectedMenus"),
      refreshEntries = false,
      refreshTree = true,
      invalidateTreeIcons = true,
      refreshExportPreview = true,
      refreshDeepHealth = true,
      updateAnalyzeTargets = false,
      refreshEntryDetails = false,
      refreshSelectedTreeDetails = false,
      renderEntriesOnTreeSelection = false
    )

  def entryDisplayChanged(doneMessage: String): MainWindowRefreshRequest =
    MainWindowRefreshRequest(
      doneMessage = doneMessage,
      failurePrefix = I18n.text("refresh.failure.entryDisplay"),
      uiMessage = I18n.text("refresh.stage.editedEntryDisplay"),
      refreshEntries = true,
      refreshTree = false,
      invalidateTreeIcons = false,
      refreshExportPreview = true,
      refreshDeepHealth = false,
      updateAnalyzeTargets = false,
      refreshEntryDetails = true
    )

  def menuButtonDisplayChanged(doneMessage: String): MainWindowRefreshRequest =
    MainWindowRefreshRequest(
      doneMessage = doneMessage,
      failurePrefix = I18n.text("refresh.failure.menuButtonDisplay"),
      uiMessage = I18n.text("refresh.stage.editedMenuButton"),
      refreshEntries = true,
      refreshTree = true,
      invalidateTreeIcons = true,
      refreshExportPreview = true,
      refreshDeepHealth = false,
      updateAnalyzeTargets = false,
      refreshEntryDetails = false,
      refreshSelectedTreeDetails = true,
      renderEntriesOnTreeSelection = false
    )

  def menuButtonDisplayChanged(doneMessage: String, edits: Vector[DisplayResourceEdit]): MainWindowRefreshRequest =
    val nameChanged = edits.exists {
      case DisplayResourceEdit.Text(DisplayTextField.Name, _) => true
      case _                                                  => false
    }
    val descriptionChanged = edits.exists {
      case DisplayResourceEdit.Text(DisplayTextField.Description, _) => true
      case _                                                         => false
    }
    val iconChanged = edits.exists {
      case DisplayResourceEdit.IconPng(_) => true
      case _                              => false
    }
    MainWindowRefreshRequest(
      doneMessage = doneMessage,
      failurePrefix = I18n.text("refresh.failure.menuButtonDisplay"),
      uiMessage = I18n.text("refresh.stage.editedMenuButton"),
      refreshEntries = nameChanged,
      refreshTree = nameChanged || descriptionChanged || iconChanged,
      invalidateTreeIcons = iconChanged,
      refreshExportPreview = true,
      refreshDeepHealth = false,
      updateAnalyzeTargets = false,
      refreshEntryDetails = false,
      refreshSelectedTreeDetails = nameChanged || descriptionChanged || iconChanged,
      renderEntriesOnTreeSelection = false
    )

  def generatedMenuButtonCreated(
      buttonIdHex: String,
      label: String
  ): MainWindowRefreshRequest =
    generatedMenuButtonCreated(buttonIdHex, label, selectTreeParentId = Some(buttonIdHex), expandTreeParentId = None)

  def generatedMenuButtonCreated(
      buttonIdHex: String,
      label: String,
      selectTreeParentId: Option[String]
  ): MainWindowRefreshRequest =
    generatedMenuButtonCreated(buttonIdHex, label, selectTreeParentId = selectTreeParentId, expandTreeParentId = None)

  def generatedMenuButtonCreated(
      buttonIdHex: String,
      label: String,
      selectTreeParentId: Option[String],
      expandTreeParentId: Option[String]
  ): MainWindowRefreshRequest =
    MainWindowRefreshRequest(
      doneMessage = I18n.text("refresh.done.generatedButtonCreated", label),
      failurePrefix = I18n.text("refresh.failure.generatedButton"),
      uiMessage = I18n.text("refresh.stage.addingSubmenuButton"),
      refreshEntries = false,
      refreshTree = true,
      invalidateTreeIcons = true,
      refreshExportPreview = true,
      refreshDeepHealth = false,
      updateAnalyzeTargets = false,
      refreshEntryDetails = false,
      selectTreeParentId = selectTreeParentId,
      expandTreeParentId = expandTreeParentId
    )

private object ManagedRemovalRefreshPolicy:
  def isGeneratedButtonOnlyRemoval(result: ManagedChangeRemovalResult): Boolean =
    result.updatedChanges.isEmpty &&
      result.removedChanges.exists(change => isGeneratedButtonCreate(change.operation)) &&
      result.removedChanges.forall(change => isGeneratedButtonOwnedNonEntryOperation(change.operation))

  private def isGeneratedButtonCreate(operation: ManagedMenuOperation): Boolean =
    operation match
      case ManagedMenuOperation.CreateButton(_) => true
      case _                                    => false

  private def isGeneratedButtonOwnedNonEntryOperation(operation: ManagedMenuOperation): Boolean =
    operation match
      case ManagedMenuOperation.CreateButton(_) =>
        true
      case ManagedMenuOperation.MoveButton(_, _, _) =>
        true
      case ManagedMenuOperation.ReorderButtons(_, _, _, _) =>
        true
      case ManagedMenuOperation.EditDisplayResources(target, _, _) =>
        target.ownerKind == DisplayResourceOwnerKind.MenuButton
      case ManagedMenuOperation.OrphanAssignment(_, _, _) =>
        true
      case _ =>
        false
