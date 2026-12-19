package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{
  ManagedDisplayResourceEdit,
  ManagedGeneratedEntryAlias,
  ManagedGeneratedMenuButton,
  ManagedMenuProject,
  ManagedOutputFolderRepair,
  ManagedOutputFolderRepairRecommendation,
  ManagedOutputPath,
  ManagedProjectHealth,
  ManagedProjectHealthIssue,
  ManagedProjectLoad,
  ManagedProjectRepair,
  ManagedProjectSession
}
import ch.jevans.sc4menu.menu.{MenuButtonExportPlan, MenuEditDraft, MenuExportPlan}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

import java.nio.file.Path
import java.util.logging.Logger
import javax.swing.{JFrame, JOptionPane}

final class ManagedHealthActionController(
    owner: JFrame,
    managedProjects: ManagedProjectSession,
    pluginsFolder: () => Path,
    outputFolder: () => Path,
    defaultOutputFolder: () => Path,
    currentSnapshot: () => Option[MenuBuilderSnapshot],
    currentDraft: MenuBuilderSnapshot => MenuEditDraft,
    currentPreviewPlan: (MenuBuilderSnapshot, MenuEditDraft) => MenuExportPlan,
    currentButtonPreviewPlan: (MenuBuilderSnapshot, MenuEditDraft) => MenuButtonExportPlan,
    currentResourceEdits: () => Vector[ManagedDisplayResourceEdit],
    currentGeneratedButtons: () => Vector[ManagedGeneratedMenuButton],
    currentGeneratedAliases: () => Vector[ManagedGeneratedEntryAlias],
    exportWriteController: ExportWriteController,
    prepareSaveAfterExport: (Option[MenuEditDraft], Boolean) => (Path => Vector[String]),
    draftReplacesManagedSession: () => Boolean,
    prepareProjectSave: (ManagedMenuProject, (ManagedProjectLoad, () => Boolean) => Unit, (ManagedProjectRestoreFailure, () => Boolean) => Unit) => (() => Boolean),
    refreshExportPreview: () => Unit,
    switchOutputFolder: ManagedOutputFolderRepairRecommendation => Either[String, Unit],
    openFileReference: Path => Unit,
    resolveFileTarget: String => Option[Path],
    statusLabel: PulsingLabel,
    logger: Logger,
    rebuildDispatcher: Option[ManagedOutputRebuildRequest => Unit] = None,
    canWrite: () => Boolean = () => true,
    isOpen: () => Boolean = () => true,
    captureOutputSwitch: Option[ManagedOutputFolderRepairRecommendation => (() => Either[String, Unit])] = None
):
  // Export sets are persisted but do not have a user-facing management workflow yet.
  // Keep conflict diagnostics visible, but hide repair actions until that UI exists.
  private val ExportSetConflictRepairVisible = false
  private val dispatchRebuild = rebuildDispatcher.getOrElse { request =>
    exportWriteController.writeManagedOutput(
      request.plan,
      request.buttonPlan,
      request.output,
      request.resourceEdits,
      request.generatedButtons.map(_.button),
      request.generatedAliases.map(_.alias),
      request.afterWrite
    )
  }

  def show(health: ManagedProjectHealth): Unit =
    val outputFolderRepair =
      ManagedOutputFolderRepair.recommend(
        health = health,
        pluginsFolder = pluginsFolder(),
        currentOutputFolder = outputFolder(),
        recommendedOutputFolder = defaultOutputFolder()
      )
    val capturedSwitch = outputFolderRepair.map(recommendation => recommendation -> capturedOutputSwitch(recommendation))
    ManagedHealthDialog.show(
      owner = owner,
      health = health,
      canRebuildOutput = canRebuildManagedOutput(health),
      canResolveExportSets = ExportSetConflictRepairVisible && ManagedProjectRepair.conflictingExportSetIds(health).nonEmpty,
      outputFolderRepair = outputFolderRepair,
      onRebuildOutput = () => rebuildManagedOutput(health),
      onResolveExportSets = () => disableConflictingExportSets(health),
      onSwitchOutputFolder = recommendation => capturedSwitch.filter(_._1 == recommendation).foreach { (_, action) =>
        switchManagedOutputFolder(recommendation, action)
      },
      openFileReference = openFileReference,
      resolveFileTarget = resolveFileTarget
    )

  def rebuildOutput(health: ManagedProjectHealth): Unit =
    rebuildManagedOutput(health)

  private def canRebuildManagedOutput(health: ManagedProjectHealth): Boolean =
    canWrite() && defaultManagedOutputPath.exists { defaultOutput =>
      health.issues.exists(ManagedHealthRepairPolicy.canRebuild(_, defaultOutput))
    }

  private def rebuildManagedOutput(health: ManagedProjectHealth): Unit =
    if !canWrite() then return
    (currentSnapshot(), defaultManagedOutputPath) match
      case (Some(snapshot), Some(output)) =>
        val draft = currentDraft(snapshot)
        val plan = currentPreviewPlan(snapshot, draft)
        val buttonPlan = currentButtonPreviewPlan(snapshot, draft)
        val resourceEdits = currentResourceEdits()
        val generatedButtons = currentGeneratedButtons()
        val generatedAliases = currentGeneratedAliases()
        val canClearStaleOutput =
          health.issues.exists(ManagedHealthRepairPolicy.canClearStaleOutput)
        val hasManagedTargets =
          plan.targets.exists(_.hasManagedOutputIntent) ||
            buttonPlan.targets.exists(_.hasManagedOutputIntent) ||
            resourceEdits.nonEmpty ||
            generatedButtons.nonEmpty ||
            generatedAliases.nonEmpty
        if !hasManagedTargets && !canClearStaleOutput then
          showInfo(
            I18n.text("healthAction.repairManagedOutput.title"),
            I18n.text("healthAction.repairManagedOutput.nothingToRebuild")
          )
        else if canWrite() then
          dispatchRebuild(ManagedOutputRebuildRequest(
            plan = plan,
            buttonPlan = buttonPlan,
            output = output,
            resourceEdits = resourceEdits,
            generatedButtons = generatedButtons,
            generatedAliases = generatedAliases,
            afterWrite = prepareSaveAfterExport(Some(draft), draftReplacesManagedSession())
          ))
      case _ =>
        showInfo(I18n.text("healthAction.repairManagedOutput.title"), I18n.text("healthAction.repairManagedOutput.noOutputPath"))

  private def disableConflictingExportSets(health: ManagedProjectHealth): Unit =
    resolveExportSets(health, confirmDisableExportSets)

  private[ui] def resolveExportSets(health: ManagedProjectHealth, confirm: Vector[String] => Boolean): Unit =
    if !isOpen() || !canWrite() then return
    managedProjects.current match
      case None =>
        showInfo(I18n.text("healthAction.resolveExportSets.title"), I18n.text("healthAction.resolveExportSets.noProject"))
      case Some(load) =>
        val repair = ManagedProjectRepair.disableConflictingExportSets(load.project, health)
        if !repair.changed then
          showInfo(I18n.text("healthAction.resolveExportSets.title"), I18n.text("healthAction.resolveExportSets.noConflicts"))
        else
          val save = prepareProjectSave(repair.project,
            (saved, current) =>
              logger.info(s"Saved managed project after disabling export sets: ${repair.disabledExportSetIds.mkString(", ")} at ${saved.path}")
              if current() then
                statusLabel.setText(I18n.text("healthAction.resolveExportSets.disabled", repair.disabledExportSetIds.size))
                if current() then refreshExportPreview(),
            (failure, current) =>
              failure.log(logger)
              if current() then showInfo(I18n.text("healthAction.resolveExportSets.title"),
                failure.userMessage(I18n.text("healthAction.resolveExportSets.saveFailed", _))))
          if confirm(repair.disabledExportSetIds) && isOpen() && canWrite() then save()

  private[ui] def capturedOutputSwitch(recommendation: ManagedOutputFolderRepairRecommendation): () => Either[String, Unit] =
    captureOutputSwitch.fold[() => Either[String, Unit]](() => switchOutputFolder(recommendation))(_(recommendation))

  private def switchManagedOutputFolder(recommendation: ManagedOutputFolderRepairRecommendation, action: () => Either[String, Unit]): Unit =
    if isOpen() && confirmSwitchOutputFolder(recommendation) then applyOutputFolderSwitch(recommendation, action)

  private[ui] def applyOutputFolderSwitch(recommendation: ManagedOutputFolderRepairRecommendation): Unit =
    applyOutputFolderSwitch(recommendation, capturedOutputSwitch(recommendation))

  private[ui] def applyOutputFolderSwitch(recommendation: ManagedOutputFolderRepairRecommendation, action: () => Either[String, Unit]): Unit =
    if !isOpen() then return
    action() match
      case Right(()) if isOpen() =>
        statusLabel.setText(I18n.text("healthAction.switchOutputFolder.saved", recommendation.recommendedOutputFolder))
      case Left(message) =>
        logger.warning(message)
        if isOpen() then showInfo(I18n.text("healthAction.switchOutputFolder.title"), I18n.text("healthAction.switchOutputFolder.failed", message))
      case Right(()) => ()

  private def confirmSwitchOutputFolder(recommendation: ManagedOutputFolderRepairRecommendation): Boolean =
    val message =
      I18n.text(
        "healthAction.switchOutputFolder.confirm",
        recommendation.currentOutputFolder,
        recommendation.recommendedOutputFolder
      )
    JOptionPane.showConfirmDialog(
      owner,
      message,
      I18n.text("healthAction.switchOutputFolder.title"),
      JOptionPane.OK_CANCEL_OPTION,
      JOptionPane.WARNING_MESSAGE
    ) == JOptionPane.OK_OPTION

  private def confirmDisableExportSets(ids: Vector[String]): Boolean =
    val message =
      I18n.text("healthAction.resolveExportSets.confirm", ids.mkString(System.lineSeparator))
    JOptionPane.showConfirmDialog(
      owner,
      message,
      I18n.text("healthAction.resolveExportSets.title"),
      JOptionPane.OK_CANCEL_OPTION,
      JOptionPane.WARNING_MESSAGE
    ) == JOptionPane.OK_OPTION

  private def defaultManagedOutputPath: Option[Path] =
    managedProjects.current.flatMap { load =>
      load.project.exportSets
        .find(_.id == ManagedMenuProject.DefaultExportSetId)
        .flatMap(set => ManagedOutputPath.resolve(outputFolder(), set.outputFileName))
    }

  private def showInfo(title: String, message: String): Unit =
    JOptionPane.showMessageDialog(owner, message, title, JOptionPane.INFORMATION_MESSAGE)

private[ui] final case class ManagedOutputRebuildRequest(
    plan: MenuExportPlan,
    buttonPlan: MenuButtonExportPlan,
    output: Path,
    resourceEdits: Vector[ManagedDisplayResourceEdit],
    generatedButtons: Vector[ManagedGeneratedMenuButton],
    generatedAliases: Vector[ManagedGeneratedEntryAlias],
    afterWrite: Path => Vector[String]
)

private[sc4menu] object ManagedHealthRepairPolicy:
  def canRebuild(issue: ManagedProjectHealthIssue, defaultOutput: Path): Boolean =
    issue match
      case ManagedProjectHealthIssue.MissingOutput(path) => path == defaultOutput
      case ManagedProjectHealthIssue.StaleOutput(_) => true
      case ManagedProjectHealthIssue.StaleResourceOutput(_) => true
      case ManagedProjectHealthIssue.StaleGeneratedButtonOutput(_) => true
      case ManagedProjectHealthIssue.StaleGeneratedEntryAliasOutput(_) => true
      case ManagedProjectHealthIssue.ExtraOutputTargets(_) => true
      case ManagedProjectHealthIssue.ExtraOutputResources(_) => true
      case ManagedProjectHealthIssue.ExtraGeneratedButtons(_) => true
      case ManagedProjectHealthIssue.ExtraGeneratedEntryAliases(_) => true
      case _ => false

  def canClearStaleOutput(issue: ManagedProjectHealthIssue): Boolean =
    issue match
      case ManagedProjectHealthIssue.ExtraOutputTargets(_) => true
      case ManagedProjectHealthIssue.ExtraOutputResources(_) => true
      case ManagedProjectHealthIssue.ExtraGeneratedButtons(_) => true
      case ManagedProjectHealthIssue.ExtraGeneratedEntryAliases(_) => true
      case _ => false
