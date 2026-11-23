package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{GeneratedEntryAlias, MenuEditDraft}

/** Alias intent captured before dispatch; compatible ordinary draft saves may precede it. */
private[sc4menu] final class ManagedGeneratedEntryAliasSaveRequest private[managed] (
    private[managed] val owner: ManagedProjectSession,
    private[managed] val context: ManagedProjectSaveContext,
    val alias: GeneratedEntryAlias,
    val draft: MenuEditDraft,
    val replaceCurrentSession: Boolean
)
