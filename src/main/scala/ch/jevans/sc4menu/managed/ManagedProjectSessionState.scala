package ch.jevans.sc4menu.managed

import java.util.concurrent.atomic.AtomicReference
import ch.jevans.sc4menu.menu.MenuEditDraft

private[managed] object ManagedProjectSessionState:
  final case class DraftPublication(predecessor: AnyRef, draft: MenuEditDraft)
  final case class Snapshot(loaded: Option[ManagedProjectLoad], draftSessionId: String,
      draftPublication: Option[DraftPublication] = None, lifetime: AnyRef = new Object(), projectOrigin: AnyRef = new Object()):
    val identity: AnyRef = new Object()

/** Lock-free snapshots; mutation serializes only with final rename, never construction or encoding. */
private[managed] final class ManagedProjectSessionState(sessionId: String):
  import ManagedProjectSessionState.{DraftPublication, Snapshot}
  private val mutation = new Object()
  private val state = AtomicReference(Snapshot(None, sessionId))

  def snapshot: Snapshot = state.get()

  def isCurrent(expected: Snapshot): Boolean = state.get() eq expected

  def set(load: Option[ManagedProjectLoad]): Unit = mutation.synchronized {
    state.updateAndGet(current => current.copy(loaded = load, draftPublication = None, lifetime = new Object(), projectOrigin = new Object()))
    ()
  }

  /** Final rename only; no root/intent callbacks, serialization or observers under this lock. */
  def replaceIfCurrent(expected: Snapshot)(replace: () => Unit): Boolean = mutation.synchronized {
    if !isCurrent(expected) then false
    else
      replace()
      true
  }

  def publish(expected: Snapshot, load: ManagedProjectLoad, nextDraftSessionId: Option[String],
      draft: Option[MenuEditDraft] = None): Boolean = mutation.synchronized {
    state.compareAndSet(expected, Snapshot(Some(load), nextDraftSessionId.getOrElse(expected.draftSessionId),
      draft.map(value => DraftPublication(expected.identity, value)), expected.lifetime, if draft.nonEmpty then expected.projectOrigin else new Object()))
  }
