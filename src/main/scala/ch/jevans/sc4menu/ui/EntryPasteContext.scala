package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.MenuEditDraft
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot
import java.nio.file.Path

/** Edit authority excludes navigation, row projections and incidental analysis-cache identities. */
final case class EntryPasteContext(
    snapshot: MenuBuilderSnapshot,
    revision: Long,
    draft: MenuEditDraft,
    replacesSession: Boolean,
    projectIdentity: AnyRef,
    outputFolder: Path,
    pluginsFolder: Path
):
  def matches(other: EntryPasteContext): Boolean =
    (snapshot eq other.snapshot) && revision == other.revision && draft == other.draft &&
      replacesSession == other.replacesSession && (projectIdentity eq other.projectIdentity) &&
      outputFolder == other.outputFolder && pluginsFolder == other.pluginsFolder

  def isOwnedSuccessor(other: EntryPasteContext, applied: MenuEditDraft): Boolean =
    copy(revision = revision + 1, draft = applied, replacesSession = true).matches(other)
