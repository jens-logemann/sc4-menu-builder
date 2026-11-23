package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.MenuEntryRef

/** Review intent captured before queueing; compatible ordinary draft publications may precede it. */
private[sc4menu] final class ManagedLocationReviewSaveRequest private[managed] (
    private[managed] val owner: ManagedProjectSession,
    private[managed] val context: ManagedProjectSaveContext,
    val intent: ManagedLocationReviewIntent,
    val targets: Vector[(String, MenuEntryRef)]
)

private[sc4menu] final case class ManagedLocationReviewSaveOutcome(
    persistence: ManagedProjectSaveOutcome,
    previousProject: Option[ManagedMenuProject]
)
