package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.MenuEditDraft
import java.nio.file.Path

/** Scheduling authority retains tokens and paths, never an old project snapshot. */
private[sc4menu] final class ManagedDraftSaveRequest private[managed] (
    private[managed] val owner: ManagedProjectSession,
    private[managed] val lifetime: AnyRef,
    private[managed] val sessionId: String,
    private[managed] val root: Path,
    val draft: MenuEditDraft
)
