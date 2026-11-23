package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.MenuEditDraft

/** Semantic removal captured before dispatch, independent of its UI surface. */
private[sc4menu] final class ManagedChangeRemovalSaveRequest private[managed] (
    private[managed] val owner: ManagedProjectSession,
    private[managed] val context: ManagedProjectSaveContext,
    val removal: ManagedChangeRemoval,
    val draft: MenuEditDraft,
    val replaceCurrentSession: Boolean
)

private[sc4menu] enum ManagedChangeRemovalSaveOutcome:
  case Saved(persistence: ManagedProjectSaveOutcome, result: ManagedChangeRemovalResult)
  case Unchanged(result: ManagedChangeRemovalResult)
  case Rejected(message: String)

  def toEither: Either[String, ManagedChangeRemovalResult] = this match
    case Saved(persistence, result) => persistence.toEither.map(load => result.copy(project = load.project))
    case Unchanged(result) => Right(result)
    case Rejected(message) => Left(message)
