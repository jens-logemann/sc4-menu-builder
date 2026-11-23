package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{MenuButtonRef, MenuEditDraft}

/** Origin captured before the modal choice; disposition is supplied only after acceptance. */
private[sc4menu] final class ManagedCreatedButtonRemovalSaveRequest private[managed] (
    private[managed] val owner: ManagedProjectSession,
    private[managed] val context: ManagedProjectSaveContext,
    val button: MenuButtonRef,
    val draft: MenuEditDraft,
    val replaceCurrentSession: Boolean
)

private[sc4menu] enum ManagedCreatedButtonRemovalSaveOutcome:
  case Saved(persistence: ManagedProjectSaveOutcome, result: ManagedButtonRemovalResult)
  case Unchanged(result: ManagedButtonRemovalResult)
  case Rejected(message: String)

  def toEither: Either[String, ManagedButtonRemovalResult] = this match
    case Saved(persistence, result) => persistence.toEither.map(load => result.copy(project = load.project))
    case Unchanged(result) => Right(result)
    case Rejected(message) => Left(message)
