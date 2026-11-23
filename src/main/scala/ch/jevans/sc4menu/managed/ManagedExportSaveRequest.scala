package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.MenuEditDraft

/** Session-owned intent captured before export dispatch; construction and IO remain deferred. */
private[sc4menu] final class ManagedExportSaveRequest private[managed] (
    private[managed] val owner: ManagedProjectSession,
    private[managed] val context: ManagedProjectSaveContext,
    val draft: MenuEditDraft,
    val replaceCurrentSession: Boolean,
    val preserveDraftOverlay: Boolean
)
