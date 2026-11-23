package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedProjectLoad
import ch.jevans.sc4menu.menu.{MenuEditDraft, MenuEntryRef}

/** Identity of one physical attempt, distinct even when drafts and generations match. */
private[ui] final class ManagedAutosaveAttempt(
    val draft: MenuEditDraft,
    val reviewedLocations: Vector[(String, MenuEntryRef)]
)

/** Observed matching publication; callers must separately validate current Session/root authority. */
private[ui] final case class ManagedAutosavePublication(attempt: ManagedAutosaveAttempt, load: ManagedProjectLoad)

private[ui] final case class ManagedExportAutosaveDrain(
    reviewedLocations: Vector[(String, MenuEntryRef)],
    publication: Option[ManagedAutosavePublication],
    recovery: Option[ManagedExportReviewRecovery] = None,
    admitted: Boolean = true
)
