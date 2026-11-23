package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.util.QueuedWorkAdmission
import java.nio.file.Path
import java.util.concurrent.CancellationException

/** One original profile ticket/fence across cooperative validation retries. No IO under this monitor. */
private[sc4menu] final class PluginManifestValidationAdmission private[cache] (
    cache: PluginManifestCache,
    root: Path,
    includeDisabled: Boolean,
    fence: CacheWriteFence.Token,
    reservation: PluginManifestCache.saveOrdering.Reservation
) extends AutoCloseable:
  private var retired = false
  private var claimed = false
  private var active: Option[PluginManifestValidationAttempt] = None

  def canRetry: Boolean = synchronized(!retired && !claimed)

  def hasActiveAttempt: Boolean = synchronized(active.nonEmpty)

  def newAttempt(): Option[PluginManifestValidationAttempt] = synchronized {
    if retired || claimed || active.nonEmpty then None
    else
      val attempt = PluginManifestValidationAttempt(cache, root, includeDisabled, fence, reservation,
        () => claimPublication(), settled)
      active = Some(attempt)
      Some(attempt)
  }

  private def claimPublication(): Boolean = synchronized {
    if claimed then false
    else
      claimed = true
      true
  }

  private def settled(attempt: PluginManifestValidationAttempt): Unit =
    val release = synchronized {
      if !active.contains(attempt) then false
      else
        active = None
        if claimed then retired = true
        retired
    }
    if release then reservation.close()

  override def close(): Unit =
    val previous = synchronized {
      retired = true
      active
    }
    previous match
      case Some(attempt) => attempt.abandonQueued()
      case None => reservation.close()

/** A retry has its own physical lifetime; escaped writers cannot become active in a later attempt. */
private[sc4menu] final class PluginManifestValidationAttempt private[cache] (
    cache: PluginManifestCache,
    root: Path,
    includeDisabled: Boolean,
    fence: CacheWriteFence.Token,
    reservation: PluginManifestCache.saveOrdering.Reservation,
    claimPublication: () => Boolean,
    settled: PluginManifestValidationAttempt => Unit
):
  private val physical = QueuedWorkAdmission(Some(new AutoCloseable:
    override def close(): Unit = settled(PluginManifestValidationAttempt.this)
  ))
  private val writer = PluginManifestSaveWriter(cache, root, includeDisabled, fence, reservation,
    () => physical.isRunning, claimPublication)

  def abandonQueued(): Unit = physical.abandonQueued()

  def run[A](body: PluginManifestSaveWriter => A): A =
    if !physical.begin() then throw CancellationException("Manifest validation attempt was abandoned or already settled")
    try body(writer)
    finally physical.complete()
