package ch.jevans.sc4menu.cache

import java.nio.file.Path
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.locks.ReentrantLock

/** Coordinates graph files across cooperating cache instances in this JVM. */
private[cache] object GraphCachePublication:
  private val owners = ConcurrentHashMap[Path, ReentrantLock]()

  def withOwnership[A](path: Path)(body: => A): A =
    val lock = owners.computeIfAbsent(path.toAbsolutePath.normalize(), _ => ReentrantLock())
    lock.lock()
    try body
    finally lock.unlock()
