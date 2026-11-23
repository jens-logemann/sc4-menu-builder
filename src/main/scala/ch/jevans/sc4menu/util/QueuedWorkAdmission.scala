package ch.jevans.sc4menu.util

/** Scheduling failure may follow dispatch; only work that has not begun can be abandoned. */
private[sc4menu] final class QueuedWorkAdmission(admission: Option[AutoCloseable]):
  private enum State:
    case Queued, Running, Finished
  private var state = State.Queued

  def begin(): Boolean = synchronized {
    if state != State.Queued then false
    else
      state = State.Running
      true
  }

  def isRunning: Boolean = synchronized(state == State.Running)

  def complete(): Unit = release(onlyQueued = false)
  def abandonQueued(): Unit = release(onlyQueued = true)

  private def release(onlyQueued: Boolean): Unit =
    val close = synchronized {
      if state == State.Finished || (onlyQueued && state != State.Queued) then false
      else
        state = State.Finished
        true
    }
    if close then admission.foreach(_.close())
