package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedMenuChange, ManagedMenuProject, ManagedProjectLoad}
import ch.jevans.sc4menu.menu.MenuEditOperation
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot
import java.nio.file.Path

/** Raw immutable request context; never derives a preview or walks installed game data. */
final case class ProjectHealthIntent(
    snapshot: MenuBuilderSnapshot,
    loadGeneration: Long,
    draftOperations: Vector[MenuEditOperation],
    replacesManagedSession: Boolean,
    managedLoad: Option[ManagedProjectLoad],
    outputFolder: Path,
    pluginsFolder: Path,
    generatedButtonRelativePath: Path
):
  def matches(current: ProjectHealthIntent): Boolean =
    (snapshot eq current.snapshot) && loadGeneration == current.loadGeneration &&
      draftOperations == current.draftOperations && replacesManagedSession == current.replacesManagedSession &&
      outputFolder == current.outputFolder && pluginsFolder == current.pluginsFolder &&
      generatedButtonRelativePath == current.generatedButtonRelativePath && sameLoad(managedLoad, current.managedLoad)

  private def sameLoad(left: Option[ManagedProjectLoad], right: Option[ManagedProjectLoad]): Boolean =
    (left, right) match
      case (None, None) => true
      case (Some(a), Some(b)) =>
        (a eq b) || (a.path == b.path && a.diagnostics == b.diagnostics && sameProject(a.project, b.project))
      case _ => false

  private def sameProject(left: ManagedMenuProject, right: ManagedMenuProject): Boolean =
    (left eq right) || (
      left.schemaVersion == right.schemaVersion && left.projectId == right.projectId &&
        left.exportSets == right.exportSets && sameChanges(left.changes, right.changes) &&
        ((left.draftOverlay, right.draftOverlay) match
          case (None, None) => true
          case (Some(a), Some(b)) =>
            (a eq b) || (a.baselineExportSets == b.baselineExportSets &&
              sameChanges(a.baselineChanges, b.baselineChanges) && sameChanges(a.changes, b.changes))
          case _ => false)
    )

  private def sameChanges(left: Vector[ManagedMenuChange], right: Vector[ManagedMenuChange]): Boolean =
    (left eq right) || (left.size == right.size && left.iterator.zip(right.iterator).forall { (a, b) =>
      (a eq b) || (a.id == b.id && a.operation == b.operation && a.enabled == b.enabled && a.metadata.sessionId == b.metadata.sessionId)
    })
