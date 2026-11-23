package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.scan.{PluginDirectoryMetadata, PluginFile}
import ch.jevans.sc4menu.util.QueuedWorkAdmission
import java.nio.file.Path
import java.util.concurrent.CancellationException

private[sc4menu] enum PluginManifestSaveResult:
  case Saved, Unchanged
  case Rejected(message: String)
  def toEither: Either[String, Unit] = this match
    case Rejected(message) => Left(message)
    case _ => Right(())

/** Captured profile authority survives queueing and closes only when physical work settles. */
private[sc4menu] final class PluginManifestSaveRequest private[cache] (
    cache: PluginManifestCache,
    root: Path,
    includeDisabled: Boolean,
    fence: CacheWriteFence.Token,
    reservation: PluginManifestCache.saveOrdering.Reservation
):
  private val physical = QueuedWorkAdmission(Some(reservation))
  private val writer = PluginManifestSaveWriter(cache, root, includeDisabled, fence, reservation, () => physical.isRunning)

  def abandonQueued(): Unit = physical.abandonQueued()

  def run[A](body: PluginManifestSaveWriter => A): A =
    if !physical.begin() then throw CancellationException("Manifest producer admission was abandoned or already settled")
    try body(writer)
    finally physical.complete()

/** One writer bound to its prepared profile and physical run scope. */
private[sc4menu] final class PluginManifestSaveWriter private[cache] (
    cache: PluginManifestCache,
    root: Path,
    includeDisabled: Boolean,
    fence: CacheWriteFence.Token,
    reservation: PluginManifestCache.saveOrdering.Reservation,
    isRunning: () => Boolean,
    claimPublication: () => Boolean = () => true
):
  def matchesProfile(candidateRoot: Path, candidateIncludeDisabled: Boolean): Boolean =
    PluginManifestCache.rootKey(root) == PluginManifestCache.rootKey(candidateRoot) && includeDisabled == candidateIncludeDisabled

  def matchesCache(candidate: PluginManifestCache): Boolean =
    cache.cacheRoot.toAbsolutePath.normalize() == candidate.cacheRoot.toAbsolutePath.normalize()

  private var attempted = false
  private def claim(): Boolean = synchronized {
    if attempted || !isRunning() || !claimPublication() then false
    else
      attempted = true
      true
  }

  /** Unchanged requires equal files AND directories from a baseline read after preparation. */
  def saveInventory(files: Vector[PluginFile], directories: Vector[PluginDirectoryMetadata] = Vector.empty,
      unchangedFromPreparedBaseline: Boolean = false, afterStaging: Path => Unit = _ => ()): PluginManifestSaveResult =
    if !claim() then return PluginManifestSaveResult.Rejected("Manifest producer admission was already used or settled")
    if unchangedFromPreparedBaseline then
      var maintenanceRejected = false
      reservation.acceptUnchangedIfCurrent(() => {
        val accepted = CacheWriteFence.commitIfCurrent(fence) { () }
        maintenanceRejected = !accepted
        accepted
      }) match
        case Some(true) => return PluginManifestSaveResult.Unchanged
        case Some(false) =>
          return PluginManifestSaveResult.Rejected(if maintenanceRejected then "Cache write was invalidated by cache maintenance"
            else "Cache write was superseded by a newer successful manifest save")
        case None => () // A prior producer replaced the baseline; serialize this inventory outside commit locks.
    cache.writeProfile(root, includeDisabled, files, directories, fence, reservation, afterStaging) match
      case Right(_) => PluginManifestSaveResult.Saved
      case Left(message) => PluginManifestSaveResult.Rejected(message)
