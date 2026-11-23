package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{GeneratedMenuButton, MenuEditDraft}

/** Explicit button intent captured before worker dispatch; preceding ordinary draft saves may advance it. */
private[sc4menu] final class ManagedGeneratedButtonSaveRequest private[managed] (
    private[managed] val owner: ManagedProjectSession,
    private[managed] val context: ManagedProjectSaveContext,
    val button: GeneratedMenuButton,
    val draft: MenuEditDraft,
    val replaceCurrentSession: Boolean
)
