package ch.jevans.sc4menu.util

import java.nio.file.Path
import scala.collection.mutable

/** Orders successful replacement of concurrent saves, without locking serialization. */
private[sc4menu] final class PathSaveOrdering:
  private class State:
    var users = 0
    var next = 0L
    @volatile var committed = 0L
  private val paths = mutable.HashMap.empty[Path, State]

  def reserve(path: Path): Reservation = paths.synchronized {
    val key = path.toAbsolutePath.normalize()
    val state = paths.getOrElseUpdate(key, State())
    state.users += 1
    state.next += 1
    new Reservation(key, state, state.next, state.committed)
  }

  private[sc4menu] def retainedPathCount: Int = paths.synchronized(paths.size)

  final class Reservation private[PathSaveOrdering] (key: Path, state: State, ticket: Long, initialCommitted: Long) extends AutoCloseable:
    private val lifetime = new Object
    private var closed = false
    private var attempted = false

    def commit(replace: () => Unit): Boolean = commitIfCurrent(() => { replace(); true })

    /** Guard/rename only: callbacks must not close reservations or invoke observers. */
    def commitIfCurrent(replace: () => Boolean): Boolean = lifetime.synchronized {
      state.synchronized {
        require(!closed && !attempted, "Path save reservation can commit only once")
        attempted = true
        if ticket < state.committed then false
        else
          val committed = replace()
          if committed then state.committed = ticket
          committed
      }
    }

    /** None means the persisted baseline changed: encode outside the lock, using this ticket. */
    def acceptUnchangedIfCurrent(accept: () => Boolean): Option[Boolean] = lifetime.synchronized {
      state.synchronized {
        require(!closed && !attempted, "Path save reservation can commit only once")
        if ticket < state.committed then
          attempted = true
          Some(false)
        else if state.committed != initialCommitted then None
        else Some(commitIfCurrent(accept))
      }
    }

    // Retiring a queued reservation must not wait for another reservation's final file IO.
    override def close(): Unit = lifetime.synchronized {
      if !closed then
        closed = true
        paths.synchronized {
          state.users -= 1
          if state.users == 0 then paths.remove(key)
        }
    }
