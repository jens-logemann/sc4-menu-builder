package ch.jevans.sc4menu.config

import java.util.concurrent.{Executors, ScheduledExecutorService, ScheduledFuture, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger
import scala.collection.mutable
import scala.util.control.NonFatal

final class AppConfigAutosaveController(
    initialConfig: AppConfig,
    debounceMillis: Long = AppConfigAutosaveController.DefaultDebounceMillis,
    saveConfig: (AppConfig, (() => Unit) => Boolean) => Either[String, Unit] =
      (config, commit) => AppConfigStore.saveGuarded(config)(commit),
    onConfigChanged: AppConfig => Unit = _ => (),
    onSaveCompleted: Either[String, Unit] => Unit = _ => (),
    scheduler: ScheduledExecutorService = AppConfigAutosaveController.daemonScheduler()
) extends AutoCloseable:
  private class Request(val revision: Long, val value: AppConfig, val explicit: Boolean,
      val transition: Option[Transition] = None):
    var committed = false
  private class Timer:
    var future: Option[ScheduledFuture[?]] = None
  private val lock = Object()
  private var config = initialConfig
  private var revision = 0L
  private var dirty = false
  private var pendingSave: Option[Timer] = None
  private val active = mutable.HashSet.empty[Request]
  private var closing = false
  private var closed = false
  private var transition: Option[Transition] = None
  private var finalizingClose = false
  private var closeCallbacks = Vector.empty[() => Unit]

  def currentConfig: AppConfig = lock.synchronized(config)

  def update(transform: AppConfig => AppConfig): AppConfig =
    val (nextConfig, changed, schedulingFailure, changedRevision) = lock.synchronized {
      if closed || closing then (config, false, None, revision)
      else if transition.nonEmpty then
        val lease = transition.get
        if lease.settling then (config, false, None, revision)
        else
          val next = transform(lease.deferred)
          if AppConfigPreferenceOverlay.sameWorkspace(lease.original, next) then lease.deferred = next
          (lease.deferred, false, None, revision) // Do not publish the intermediate saved workspace.
      else
        val next = transform(config)
        if next == config then (config, false, None, revision)
        else
          config = next
          revision += 1
          dirty = true
          val failure = scheduleSaveLocked()
          (next, true, failure, revision)
    }
    if changed then onConfigChanged(nextConfig)
    if lock.synchronized(revision == changedRevision && !closed && !closing) then
      schedulingFailure.foreach(message => reportCompleted(Left(message)))
    nextConfig

  def updateUi(transform: UiPreferences => UiPreferences): AppConfig =
    update(config => config.copy(ui = transform(config.ui)))

  /** Revoke passive authority before IO; host publication remains the caller's responsibility. */
  def saveExplicit(nextConfig: AppConfig): Either[String, Unit] =
    val request = lock.synchronized {
      if closed || closing || transition.nonEmpty then None
      else
        cancelPendingSaveLocked()
        Some(captureLocked(nextConfig, explicit = true))
    }
    request.fold[Either[String, Unit]](Left("Settings controller is closing or a workspace transition is active"))(persist)

  def flush(): Either[String, Unit] =
    val (blocked, request) = lock.synchronized {
      if transition.nonEmpty then (true, None)
      else if closed || closing then (false, None)
      else
        cancelPendingSaveLocked()
        (false, Option.when(dirty)(captureLocked(config, explicit = false)))
    }
    if blocked then Left("Settings workspace transition is active")
    else request.fold[Either[String, Unit]](Right(()))(persist)

  /** Workspace-only; preference changes belong to update/updateUi, not the transition payload. */
  def beginTransition(nextConfig: AppConfig): Either[String, Transition] =
    begin(nextConfig, allowPreferenceChanges = false, None)

  /** Full dialog payload; only its approved preferences may accompany the workspace change. */
  def beginSettingsTransition(previous: AppConfig, nextConfig: AppConfig): Either[String, Transition] =
    begin(nextConfig, allowPreferenceChanges = true, Some(previous))

  private def begin(nextConfig: AppConfig, allowPreferenceChanges: Boolean, expected: Option[AppConfig]): Either[String, Transition] = lock.synchronized {
    if expected.exists(_ != config) then Left("Settings transition belongs to a changed configuration")
    else if !allowPreferenceChanges && !AppConfigPreferenceOverlay.samePreferences(config, nextConfig) then
      Left("Workspace transition payload cannot change preferences")
    else if closed || closing || transition.nonEmpty then Left("Settings controller is closing or a workspace transition is active")
    else
      revision += 1
      cancelPendingSaveLocked()
      val lease = new Transition(config, nextConfig, dirty, allowPreferenceChanges)
      transition = Some(lease)
      Right(lease)
  }

  final class Transition private[AppConfigAutosaveController] (
      private[AppConfigAutosaveController] val original: AppConfig,
      approved: AppConfig, originalDirty: Boolean, allowPreferenceChanges: Boolean) extends AutoCloseable:
    private[AppConfigAutosaveController] var deferred = original
    private[AppConfigAutosaveController] var committed: Option[AppConfig] = None
    private[AppConfigAutosaveController] var settling = false
    private def accepts(value: AppConfig): Boolean =
      AppConfigPreferenceOverlay.sameWorkspace(original, value) || AppConfigPreferenceOverlay.sameWorkspace(approved, value)
    private def acceptsPreferences(value: AppConfig): Boolean =
      AppConfigPreferenceOverlay.samePreferences(original, value) ||
        (allowPreferenceChanges && AppConfigPreferenceOverlay.samePreferences(approved, value))
    def save(value: AppConfig): Either[String, Unit] =
      val request = lock.synchronized {
        if closed || settling || !transition.contains(this) || !accepts(value) ||
            !acceptsPreferences(value) || active.exists(_.transition.contains(this)) then None
        else
          val next = AppConfigPreferenceOverlay(original, deferred, value)
          val request = captureLocked(next, explicit = true, Some(this))
          Some(request)
      }
      request.fold[Either[String, Unit]](Left("Settings transition save is stale, busy or belongs to another workspace"))(persist)

    /** Silent final desired baseline; caller publishes the returned config to its host. */
    def complete(value: AppConfig): Either[String, AppConfig] =
      finish(value, abandon = false)(_ => ())

    /** Adopt metadata outside the monitor, while authority still excludes saves and close disposal. */
    def completeBeforeRelease(value: AppConfig)(adopt: AppConfig => Unit): Either[String, AppConfig] =
      finish(value, abandon = false)(adopt)

    override def close(): Unit =
      finish(original, abandon = true)(_ => ())
      ()

    private def finish(value: AppConfig, abandon: Boolean)(adopt: AppConfig => Unit): Either[String, AppConfig] =
      val prepared = lock.synchronized {
        if closed || settling || !transition.contains(this) || !accepts(value) ||
            (allowPreferenceChanges && !acceptsPreferences(value)) ||
            (!abandon && active.exists(_.transition.contains(this))) then Left("Settings transition cannot settle while stale or saving")
        else
          config = AppConfigPreferenceOverlay(original, deferred, value)
          dirty = committed.fold(originalDirty || config != original)(_ != config)
          revision += 1
          settling = true
          Right(config)
      }
      prepared.flatMap { desired =>
        var adoptionError: Option[String] = None
        try adopt(desired)
        catch case NonFatal(error) => adoptionError = Some(s"Could not adopt settings transition: ${error.getMessage}")
        finally
          val (closeRequested, failure) = lock.synchronized {
            transition = None
            (closing, if dirty && !closing then scheduleSaveLocked() else None)
          }
          failure.foreach(message => reportCompleted(Left(message)))
          if closeRequested then startDeferredClose()
        adoptionError.fold[Either[String, AppConfig]](Right(desired))(Left(_))
      }

  override def close(): Unit = closeWhenSettled(() => ())

  /** Callback runs after final persistence/retirement; a deferred close runs on a background thread. */
  def closeWhenSettled(onClosed: () => Unit): Unit =
    val (alreadyClosed, ready) = lock.synchronized {
      if closed then (true, false)
      else
        closeCallbacks :+= onClosed
        val firstClose = !closing
        closing = true
        cancelPendingSaveLocked()
        (false, firstClose && transition.isEmpty)
    }
    if alreadyClosed then observeClosed(onClosed)
    else if ready then finishClose()

  private def startDeferredClose(): Unit =
    try scheduler.execute(() => finishClose())
    catch case NonFatal(_) =>
      val thread = Thread(() => finishClose(), "sc4-config-close")
      thread.setDaemon(true)
      thread.start()

  private def finishClose(): Unit =
    val (ownsClose, request) = lock.synchronized {
      if closed || finalizingClose || transition.nonEmpty then (false, None)
      else
        finalizingClose = true
        closing = true
        val needsSave = dirty || active.exists(!_.committed)
        revision += 1
        (true, Option.when(needsSave)(captureLocked(config, explicit = false)))
    }
    if ownsClose then
      var completion: Option[Either[String, Unit]] = None
      var callbacks = Vector.empty[() => Unit]
      try completion = request.map(persist)
      finally
        callbacks = lock.synchronized {
          closed = true
          closing = false
          revision += 1
          val pending = closeCallbacks
          closeCallbacks = Vector.empty
          pending
        }
        try scheduler.shutdown()
        catch case NonFatal(error) => reportCompleted(Left(s"Could not shut down settings scheduler: ${error.getMessage}"))
      completion.foreach(reportCompleted)
      callbacks.foreach(observeClosed)

  private def observeClosed(callback: () => Unit): Unit =
    try callback()
    catch case NonFatal(_) => ()

  private def captureLocked(value: AppConfig, explicit: Boolean, owner: Option[Transition] = None): Request =
    revision += 1
    val request = new Request(revision, value, explicit, owner)
    active += request
    request

  private def persist(request: Request): Either[String, Unit] =
    val attempted =
      try saveConfig(request.value, action => lock.synchronized {
        if closed || revision != request.revision || !active.contains(request) || request.committed ||
            request.transition.exists(owner => !transition.contains(owner)) then false
        else
          action() // Final rename only: serialization and observers remain outside this monitor.
          request.committed = true
          if request.explicit then config = request.value
          request.transition.foreach(_.committed = Some(request.value))
          dirty = false
          true
      })
      catch case NonFatal(error) => Left(s"Could not save settings: ${Option(error.getMessage).getOrElse(error.getClass.getSimpleName)}")
    val (result, report) = lock.synchronized {
      active -= request
      val result =
        if request.committed then Right(())
        else attempted.flatMap(_ => Left("Settings save was rejected before commit"))
      (result, !request.explicit && !closed && !closing && revision == request.revision)
    }
    if report then reportCompleted(result)
    result

  private def reportCompleted(result: Either[String, Unit]): Unit =
    try onSaveCompleted(result)
    catch case NonFatal(_) => () // Observation cannot revoke persistence or break close settlement.

  private def scheduleSaveLocked(): Option[String] =
    cancelPendingSaveLocked()
    val timer = new Timer
    pendingSave = Some(timer)
    try
      timer.future = Some(scheduler.schedule(
        new Runnable:
          override def run(): Unit = savePending(timer)
        , debounceMillis.max(0L), TimeUnit.MILLISECONDS))
      None
    catch
      case NonFatal(error) =>
        if pendingSave.contains(timer) then pendingSave = None
        Some(s"Could not schedule settings save: ${Option(error.getMessage).getOrElse(error.getClass.getSimpleName)}")
        // Dirty intent and host publication survive rejected scheduler admission.

  private def savePending(timer: Timer): Unit =
    val request = lock.synchronized {
      if !pendingSave.contains(timer) then None
      else
        pendingSave = None
        if closed || closing || transition.nonEmpty || !dirty then None
        else Some(captureLocked(config, explicit = false))
    }
    request.foreach(persist)

  private def cancelPendingSaveLocked(): Unit =
    pendingSave.foreach(_.future.foreach(_.cancel(false)))
    pendingSave = None

object AppConfigAutosaveController:
  val DefaultDebounceMillis: Long = 500L
  private val ThreadCounter = AtomicInteger(0)

  def daemonScheduler(): ScheduledExecutorService =
    Executors.newSingleThreadScheduledExecutor { runnable =>
      val thread = Thread(runnable, s"sc4-config-autosave-${ThreadCounter.incrementAndGet()}")
      thread.setDaemon(true)
      thread
    }
