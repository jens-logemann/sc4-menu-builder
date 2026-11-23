package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.MenuEditDraft

/** Conversion origin captured before lazy source preparation and worker dispatch. */
private[sc4menu] final class ManagedAliasConversionSaveRequest private[managed] (
    private[managed] val owner: ManagedProjectSession,
    private[managed] val context: ManagedProjectSaveContext,
    val draft: MenuEditDraft,
    val replaceCurrentSession: Boolean
)

/** No-op conversion preserves the legacy non-persisting result without inventing a publication. */
private[sc4menu] enum ManagedAliasConversionSaveOutcome:
  case Saved(persistence: ManagedProjectSaveOutcome, result: ManagedChangeRemovalResult)
  case Unchanged(result: ManagedChangeRemovalResult)
  case Rejected(message: String)

  def toEither: Either[String, ManagedChangeRemovalResult] = this match
    case Saved(persistence, result) => persistence.toEither.map(load => result.copy(project = load.project))
    case Unchanged(result) => Right(result)
    case Rejected(message) => Left(message)
