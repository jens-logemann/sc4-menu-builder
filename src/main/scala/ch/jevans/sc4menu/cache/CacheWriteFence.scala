package ch.jevans.sc4menu.cache

import java.nio.file.{Files, Path, StandardCopyOption}
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.locks.ReentrantReadWriteLock

private[sc4menu] object CacheWriteFence:
  private[cache] final class State:
    val lock = ReentrantReadWriteLock()
    var generation = 0L

  final case class Token private[CacheWriteFence] (state: State, generation: Long)

  private val states = ConcurrentHashMap[Path, State]()

  def capture(key: Path): Token =
    val state = stateFor(key)
    val readLock = state.lock.readLock()
    readLock.lock()
    try Token(state, state.generation)
    finally readLock.unlock()

  def invalidate(key: Path): Unit =
    val state = stateFor(key)
    val writeLock = state.lock.writeLock()
    writeLock.lock()
    try state.generation += 1
    finally writeLock.unlock()

  def commitIfCurrent(token: Token)(commit: => Unit): Boolean =
    val readLock = token.state.lock.readLock()
    readLock.lock()
    try
      if token.generation != token.state.generation then false
      else
        commit
        true
    finally readLock.unlock()

  def replaceIfCurrent(token: Token, temp: Path, destination: Path): Boolean =
    commitIfCurrent(token) {
      try Files.move(temp, destination, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
      catch case _: java.nio.file.AtomicMoveNotSupportedException =>
        Files.move(temp, destination, StandardCopyOption.REPLACE_EXISTING)
    }

  private def stateFor(key: Path): State =
    states.computeIfAbsent(key.toAbsolutePath.normalize(), _ => State())
