package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.model.TgiKey
import java.nio.file.Path

/** One memoized snapshot/output result. Expensive construction never holds the publication lock. */
final class ExportTgiReservationCache[S <: AnyRef]:
  private case class Cached(source: S, output: Path, reservations: Set[TgiKey])
  private val lock = new Object
  private var generation = 0L
  private var cached: Option[Cached] = None

  def invalidate(): Unit = lock.synchronized {
    generation += 1
    cached = None
  }

  def capture(source: S)(build: Path => Set[TgiKey]): Path => Set[TgiKey] =
    val epoch = lock.synchronized(generation)
    output =>
      val path = output.toAbsolutePath.normalize()
      val hit = lock.synchronized {
        Option.when(epoch == generation)(cached.collect {
          case value if (value.source eq source) && value.output == path => value.reservations
        }).flatten
      }
      hit.getOrElse {
        val result = build(path)
        lock.synchronized {
          if epoch == generation then cached = Some(Cached(source, path, result))
        }
        result
      }
