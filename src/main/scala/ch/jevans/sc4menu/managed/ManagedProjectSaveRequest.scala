package ch.jevans.sc4menu.managed

/** A constructed project retains its originating workspace and explicit-edit lineage. */
private[sc4menu] final class ManagedProjectSaveRequest private[managed] (
    private[managed] val owner: ManagedProjectSession,
    private[managed] val context: ManagedProjectSaveContext,
    val project: ManagedMenuProject,
    private[managed] val allowDraftSuccessors: Boolean
)
