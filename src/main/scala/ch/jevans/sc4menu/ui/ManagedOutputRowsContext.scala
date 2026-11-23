package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedDisplayResourceEdit, ManagedProjectLoad}
import ch.jevans.sc4menu.menu.{FloraCycleIndex, MenuEditDraft}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot
import java.nio.file.Path

/** Captured authority for managed-output row labels and cache adoption. */
final case class ManagedOutputRowsContext(
    snapshot: MenuBuilderSnapshot,
    generation: Long,
    draft: MenuEditDraft,
    resourceEdits: Vector[ManagedDisplayResourceEdit],
    project: Option[ManagedProjectLoad],
    outputFolder: Path,
    pluginsFolder: Path,
    replacesSession: Boolean,
    flora: Option[FloraCycleIndex],
    implicitSources: CapturedManagedOutputUiState.ImplicitSources
):
  def matches(other: ManagedOutputRowsContext): Boolean =
    def same[A <: AnyRef](left: Option[A], right: Option[A]): Boolean = (left, right) match
      case (Some(l), Some(r)) => l eq r
      case (None, None) => true
      case _ => false
    (snapshot eq other.snapshot) && generation == other.generation && draft == other.draft &&
      resourceEdits == other.resourceEdits && same(project, other.project) && outputFolder == other.outputFolder &&
      pluginsFolder == other.pluginsFolder && replacesSession == other.replacesSession && same(flora, other.flora) &&
      implicitSources.sameReferences(other.implicitSources)
