package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.MenuEditDraft
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceTarget}

/** Display intent captured before dispatch; compatible ordinary draft saves may precede it. */
private[sc4menu] final class ManagedDisplayResourceSaveRequest private[managed] (
    private[managed] val owner: ManagedProjectSession,
    private[managed] val context: ManagedProjectSaveContext,
    val target: DisplayResourceTarget,
    val binding: DisplayResourceBinding,
    val edits: Vector[DisplayResourceEdit],
    val draft: MenuEditDraft,
    val replaceCurrentSession: Boolean
)
