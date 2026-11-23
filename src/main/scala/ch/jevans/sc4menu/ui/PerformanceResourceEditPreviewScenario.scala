package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedDisplayResourceEdits, ManagedGeneratedMenuButtons, ManagedProjectHealth, ManagedProjectLoad}
import ch.jevans.sc4menu.menu.{LocatedSubmenuButton, MenuButtonExportPlan, MenuEditDraft, MenuEntryRef, MenuExportPlan}
import ch.jevans.sc4menu.perf.PerformanceRecorder
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot
import java.time.Instant

private[ui] object PerformanceResourceEditPreviewScenario:
  trait Shared:
    def generatedLocatedButtons(load: ManagedProjectLoad): Vector[LocatedSubmenuButton]
    def parentLabel(parentId: String): String

  def run(snapshot: MenuBuilderSnapshot, managedLoad: ManagedProjectLoad, baseDraft: MenuEditDraft,
      recorder: PerformanceRecorder, shared: Shared): Unit =
    val target =
      snapshot.assignmentIndex.assignments.headOption
        .map(assignment => MenuEntryRef(assignment.itemKind, assignment.target, assignment.buttonClass))
        .orElse {
          val basePlan =
            recorder.time("resource edit fallback entry export plan") {
              MenuExportPlan.fromDraft(baseDraft, snapshot.menuExportBaseState)
            }
          basePlan.targets.headOption.map(_.key.entry)
        }

    target match
      case None =>
        recorder.event(
          "resource edit preview result",
          "status" -> "Skipped",
          "reason" -> "no menu entry target available"
        )
      case Some(entry) =>
        val targetTgi = entry.target.exemplarTgi
        val editedProject =
          managedLoad.project.withDisplayResourceEdit(
            DisplayResourceTarget(DisplayResourceOwnerKind.Entry, targetTgi, Some("Performance Resource Edit")),
            DisplayResourceBinding(targetTgi),
            Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Performance Resource Edit")),
            sessionId = "performance-resource-edit",
            timestamp = Instant.EPOCH
          )
        val editedLoad = managedLoad.copy(project = editedProject)
        val draft =
          recorder.time("resource edit managed project to draft") {
            editedProject.toDraft(snapshot.assignmentIndex)
          }
        val generatedLocated = shared.generatedLocatedButtons(editedLoad)
        val plan =
          recorder.time("resource edit entry export plan") {
            MenuExportPlan.fromDraft(draft, snapshot.menuExportBaseState)
          }
        val buttonPlan =
          recorder.time("resource edit button export plan") {
            MenuButtonExportPlan.fromDraft(snapshot.topology, draft, generatedLocated)
          }
        val unmanagedBase =
          recorder.time("resource edit unmanaged baseline") {
            ch.jevans.sc4menu.managed.ManagedOutputBaseline.unmanagedAssignmentIndex(
              snapshot.submenuFacts,
              Some(editedProject),
              snapshot.config.outputFolder,
              snapshot.config.pluginsFolder
            )
          }
        val health =
          recorder.time("resource edit preview health") {
            ManagedProjectHealth.evaluatePreviewOnly(
              Some(editedLoad),
              plan,
              snapshot.config.outputFolder,
              buttonPlan
            )
          }
        val resourceEdits = ManagedDisplayResourceEdits.fromProject(editedProject)
        val intentResolver =
          recorder.time("resource edit export intent resolver") {
            ExportPreviewIntentResolver.fromDraft(draft)
          }
        val previewModel =
          recorder.time("resource edit export preview model") {
            ExportPreviewModel.fromPlan(
              plan,
              entryLabel = entry => entry.targetTgi.display,
              parentLabel = shared.parentLabel,
              intentLabels = intentResolver.labelsFor,
              unmanagedBase = unmanagedBase,
              resourceEdits = resourceEdits,
              generatedButtons = ManagedGeneratedMenuButtons.fromProject(editedProject),
              managedHealth = health,
              buttonPlan = buttonPlan
            )
          }
        recorder.event(
          "resource edit preview result",
          "target" -> targetTgi.display,
          "entryTargets" -> plan.targets.size,
          "entryChanged" -> plan.changedTargets.size,
          "resourceEdits" -> resourceEdits.size,
          "health" -> health.summaryLabel,
          "healthIssues" -> health.issueCount,
          "previewRows" -> (previewModel.rows.size + previewModel.buttonRows.size + previewModel.generatedButtonRows.size + previewModel.resourceRows.size)
        )
