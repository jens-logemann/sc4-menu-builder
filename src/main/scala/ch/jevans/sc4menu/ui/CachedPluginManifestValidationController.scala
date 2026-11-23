package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.cache.{PluginManifestCache, PluginManifestValidationAdmission, PluginManifestValidationAttempt}
import ch.jevans.sc4menu.scan.{DiagnosticSeverity, PluginScanResult, PluginScanSource}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

import java.util.concurrent.CancellationException
import java.util.logging.{Level, Logger}
import javax.swing.{SwingUtilities, SwingWorker}
import scala.util.control.NonFatal

enum CachedPluginManifestValidationState:
  case NotRequired
  case Pending
  case Deferred
  case Verified
  case Changed
  case Failed

final class CachedPluginManifestValidationController(
    logger: Logger,
    currentSnapshot: () => Option[MenuBuilderSnapshot],
    currentLoadGeneration: () => Long,
    sameSnapshot: (MenuBuilderSnapshot, MenuBuilderSnapshot) => Boolean,
    canStart: () => Boolean,
    onProgress: String => Unit,
    onFinish: Option[String] => Unit,
    onCancel: () => Unit = () => (),
    validationDelayMillis: Int = 3000,
    retryDelayMillis: Int = 1000,
    manifestCache: PluginManifestCache = PluginManifestCache(),
    execute: Option[SwingWorker[?, String] => Unit] = None,
    operations: CachedPluginManifestValidationOperations = CachedPluginManifestValidationOperations.Default
):
  private final class Request(val value: MenuBuilderSnapshot, val generation: Long, val revision: Long,
      val admission: PluginManifestValidationAdmission):
    var delayMillis = validationDelayMillis

  private var request: Option[Request] = None
  private var physicalWorker: Option[ValidationWorker] = None
  private var timer: Option[(Request, javax.swing.Timer)] = None
  private var revision = 0L
  private var validationState = CachedPluginManifestValidationState.NotRequired
  private var latestValidatedScan: Option[PluginScanResult] = None

  def state: CachedPluginManifestValidationState = validationState
  def validatedScan: Option[PluginScanResult] = latestValidatedScan
  def isIdle: Boolean = request.isEmpty && timer.isEmpty && physicalWorker.isEmpty

  def reset(): Unit = cancel()

  def cancel(): Unit =
    requireEdt()
    revision += 1
    val oldRequest = request
    val oldWorker = physicalWorker
    val oldTimer = timer
    request = None
    timer = None
    validationState = CachedPluginManifestValidationState.NotRequired
    latestValidatedScan = None
    oldTimer.foreach(_._2.stop())
    try oldRequest.foreach(_.admission.close())
    finally oldWorker.foreach(_.cancelAttempt())
    onCancel()

  def startIfNeeded(value: MenuBuilderSnapshot, loadGeneration: Long): Unit =
    requireEdt()
    val before = revision
    if value.pluginsScan.source != PluginScanSource.CachedManifest then
      if matchesCurrent(value, loadGeneration) && revision == before then cancel()
      return
    val admission = manifestCache.prepareValidation(value.config.pluginsFolder, value.config.includeDisabledFiles)
    var adopted = false
    try
      if !matchesCurrent(value, loadGeneration) || revision != before then return
      cancel()
      if revision != before + 1 || !matchesCurrent(value, loadGeneration) || revision != before + 1 then return
      val captured = Request(value, loadGeneration, revision, admission)
      request = Some(captured)
      validationState = CachedPluginManifestValidationState.Pending
      adopted = true
      try
        onProgress(I18n.text("cachedPlugins.validation.background"))
        if owns(captured) then
          if isCurrent(captured) && owns(captured) then schedule(captured)
          else if owns(captured) then cancel()
      catch
        case NonFatal(error) =>
          if owns(captured) then complete(captured, Some(Left(error)))
          else throw error
    finally if !adopted then admission.close()

  def yieldToForegroundWork(reason: String): Unit =
    requireEdt()
    request.foreach { captured =>
      if validationState == CachedPluginManifestValidationState.Pending then
        captured.delayMillis = retryDelayMillis
        timer.filter(_._1 eq captured).foreach(_._2.stop())
        timer = timer.filterNot(_._1 eq captured)
        physicalWorker match
          case Some(current) if current.captured eq captured =>
            current.yielded = true
            current.cancelAttempt()
            if owns(captured) then onCancel()
            if owns(captured) then logger.fine(s"Yielding Cached Plugins manifest validation to foreground work: $reason")
          case _ => schedule(captured)
    }

  private def schedule(captured: Request): Unit =
    if !owns(captured) || timer.nonEmpty || physicalWorker.nonEmpty then return
    val nextTimer = javax.swing.Timer(captured.delayMillis, event =>
      if timer.exists { case (owner, scheduled) => (owner eq captured) && (scheduled eq event.getSource) } then
        timer = None
        startPendingIfReady(captured)
    )
    nextTimer.setRepeats(false)
    timer = Some(captured -> nextTimer)
    nextTimer.start()

  private def startPendingIfReady(captured: Request): Unit =
    if !owns(captured) || physicalWorker.nonEmpty then return
    try
      val current = matchesCurrent(captured.value, captured.generation)
      if !owns(captured) then return
      if !current then
        cancel()
        return
      val allowed = canStart()
      if !owns(captured) then return
      if !isCurrent(captured) then
        if owns(captured) then cancel()
        return
      if !allowed then
        captured.delayMillis = retryDelayMillis
        schedule(captured)
        return
      logger.info(s"Starting Cached Plugins manifest validation; files=${captured.value.pluginsScan.files.size}; " +
        s"directories=${captured.value.pluginsScan.directories.size}")
      if !owns(captured) then return
      if !isCurrent(captured) then
        if owns(captured) then cancel()
        return
      captured.admission.newAttempt() match
        case None => complete(captured, None)
        case Some(attempt) =>
          val next = new ValidationWorker(captured, attempt)
          physicalWorker = Some(next)
          try
            execute match
              case Some(dispatch) => dispatch(next)
              case None => next.execute()
          catch case NonFatal(error) => next.rejectDispatch(error)
    catch
      case NonFatal(error) =>
        if owns(captured) then complete(captured, Some(Left(error)))
        else throw error

  private final class ValidationWorker(val captured: Request, attempt: PluginManifestValidationAttempt)
      extends SwingWorker[CachedPluginManifestValidationResult, String]:
    var yielded = false // EDT only
    private var futureDone = false
    private var settled = false
    private var dispatchFailure: Option[Throwable] = None
    @volatile private var physicalOutcome: Option[Either[Throwable, CachedPluginManifestValidationResult]] = None

    override def doInBackground(): CachedPluginManifestValidationResult =
      try attempt.run { writer =>
        try
          val result = operations.run(captured.value, manifestCache, writer, logger,
            message => publish(message), () =>
              if isCancelled then throw CancellationException("Cached Plugins manifest validation yielded to foreground work")
          )
          physicalOutcome = Some(Right(result))
          result
        catch
          case error: Throwable =>
            physicalOutcome = Some(Left(error))
            throw error
      }
      finally SwingUtilities.invokeLater(() => settleIfReady())

    override def process(chunks: java.util.List[String]): Unit =
      if !chunks.isEmpty && owns(captured) && isCurrent(captured) then onProgress(chunks.get(chunks.size() - 1))

    override def done(): Unit =
      futureDone = true
      attempt.abandonQueued()
      settleIfReady()

    // An unexecuted cancelled SwingWorker need not deliver done(); settle its abandoned queue explicitly.
    def cancelAttempt(): Unit =
      this.cancel(true)
      attempt.abandonQueued()
      if !captured.admission.hasActiveAttempt then futureDone = true
      settleIfReady()

    def rejectDispatch(error: Throwable): Unit =
      dispatchFailure = Some(error)
      futureDone = true
      this.cancel(true)
      attempt.abandonQueued()
      settleIfReady()

    private def settleIfReady(): Unit =
      requireEdt()
      if settled || !futureDone || captured.admission.hasActiveAttempt then return
      settled = true
      val ownsPhysical = physicalWorker.exists(_ eq this)
      if ownsPhysical then physicalWorker = None
      try
        if ownsPhysical && owns(captured) then
          if yielded && captured.admission.canRetry then
            captured.delayMillis = retryDelayMillis
          else
            val outcome = physicalOutcome.orElse(dispatchFailure.map(error => Left(error)))
            complete(captured, outcome)
        else captured.admission.close()
      finally request.foreach(schedule)

  private def complete(captured: Request, outcome: Option[Either[Throwable, CachedPluginManifestValidationResult]]): Unit =
    if !owns(captured) then
      captured.admission.close()
      return
    request = None
    captured.admission.close()
    var finishMessage: Option[String] = None
    try
      if isCurrent(captured) then
        outcome match
          case Some(Right(result)) =>
            present(result, captured.value, message => finishMessage = message)
          case Some(Left(_: CancellationException)) | None =>
            validationState = CachedPluginManifestValidationState.Deferred
            latestValidatedScan = None
            finishMessage = Some(I18n.text("cachedPlugins.validation.deferred"))
            logger.fine("Cached Plugins manifest validation cancelled before completion")
          case Some(Left(error)) =>
            val root = Option(error.getCause).getOrElse(error)
            validationState = CachedPluginManifestValidationState.Failed
            latestValidatedScan = None
            finishMessage = Some(I18n.text("cachedPlugins.validation.failed", Option(root.getMessage).getOrElse(root.getClass.getSimpleName)))
            logger.log(Level.WARNING, "Cached Plugins manifest validation failed", root)
    finally
      if isCurrent(captured) && finishMessage.nonEmpty then onFinish(finishMessage)

  private def owns(captured: Request): Boolean = revision == captured.revision && request.exists(_ eq captured)
  private def isCurrent(captured: Request): Boolean =
    revision == captured.revision && matchesCurrent(captured.value, captured.generation) && revision == captured.revision
  private def matchesCurrent(value: MenuBuilderSnapshot, generation: Long): Boolean =
    currentLoadGeneration() == generation && currentSnapshot().exists(current => sameSnapshot(current, value))
  private def requireEdt(): Unit = require(SwingUtilities.isEventDispatchThread, "Manifest validation lifecycle must run on the EDT")

  private def present(result: CachedPluginManifestValidationResult, value: MenuBuilderSnapshot,
      captureMessage: Option[String] => Unit): Unit =
    var finishMessage: Option[String] = None
    latestValidatedScan = Some(result.scan)
    val errorCount = result.scan.diagnostics.count(_.severity == DiagnosticSeverity.Error)
    val warningCount = result.scan.diagnostics.count(_.severity == DiagnosticSeverity.Warning)
    if result.validationDeferred then
      validationState = CachedPluginManifestValidationState.Deferred
      latestValidatedScan = None
      finishMessage = Some(
        CachedPluginManifestValidationController.withCacheSaveSuffix(
          I18n.text("cachedPlugins.validation.deferred"),
          result.saveResult
        )
      )
      captureMessage(finishMessage)
      result.saveResult.collect { case Left(message) =>
        logger.warning(s"Cached Plugins manifest directory self-heal could not be saved: $message")
      }
      logger.info(
        s"Cached Plugins manifest validation deferred within its background budget; " +
          s"fastValidation=${result.fastValidation}; save=${result.saveResult}"
      )
    else if errorCount > 0 then
      validationState = CachedPluginManifestValidationState.Failed
      finishMessage = Some(I18n.text("cachedPlugins.validation.failedWithErrors", errorCount))
      captureMessage(finishMessage)
      logger.warning(s"Cached Plugins manifest validation failed; errors=$errorCount warnings=$warningCount")
    else if result.matches then
      validationState = CachedPluginManifestValidationState.Verified
      val fastSuffix =
        result.fastValidation
          .filter(_.isVerified)
          .map(fast => s" (${fast.checkedFiles} files, ${fast.checkedDirectories} folders checked).")
          .getOrElse(".")
      val saveSuffix = CachedPluginManifestValidationController.cacheSaveSuffix(result.saveResult)
      finishMessage = Some(I18n.text("cachedPlugins.validation.verified", s"$fastSuffix$saveSuffix"))
      captureMessage(finishMessage)
      logger.info(
        s"Cached Plugins manifest verified; files=${result.scan.files.size}; warnings=$warningCount; " +
          s"fastValidation=${result.fastValidation}; save=${result.saveResult}"
      )
    else
      validationState = CachedPluginManifestValidationState.Changed
      val saveSuffix = CachedPluginManifestValidationController.cacheSaveSuffix(result.saveResult)
      finishMessage = Some(I18n.text("cachedPlugins.validation.changed", saveSuffix))
      captureMessage(finishMessage)
      logger.info(
        s"Cached Plugins manifest differs from filesystem; cachedFiles=${value.pluginsScan.files.size}; " +
          s"scannedFiles=${result.scan.files.size}; warnings=$warningCount; save=${result.saveResult}"
      )

private[ui] object CachedPluginManifestValidationController:
  def cacheSaveSuffix(saveResult: Option[Either[String, Unit]]): String =
    val suffix =
      saveResult match
        case Some(Right(_))      => I18n.text("cachedPlugins.validation.cacheUpdatedSuffix")
        case Some(Left(message)) => I18n.text("cachedPlugins.validation.cacheUpdateFailedSuffix", message)
        case None                => ""
    Option(suffix).map(_.trim).filter(_.nonEmpty).map(value => s" $value").getOrElse("")

  def withCacheSaveSuffix(message: String, saveResult: Option[Either[String, Unit]]): String =
    s"$message${cacheSaveSuffix(saveResult)}"
