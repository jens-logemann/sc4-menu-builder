package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginVanillaAnalysis}

import java.util.concurrent.{CancellationException, ExecutionException}
import java.util.logging.{Level, Logger}
import javax.swing.{SwingWorker, Timer}

/** Coordinates startup prewarm in priority tiers.
  *
  * Metadata prewarm is broadly useful for foreground entry analysis and should usually keep running. All-entry target
  * analysis tiers are speculative UI comfort work, so foreground entry analysis may cancel them until the current model
  * grows cooperative pause/resume checkpoints inside the DBPF/read loops.
  */
final class PluginAnalysisPrewarmController(
    busy: MainWindowBusySlot,
    logger: Logger,
    currentSnapshot: () => Option[MenuBuilderSnapshot],
    sameSnapshot: (MenuBuilderSnapshot, MenuBuilderSnapshot) => Boolean,
    canRun: () => Boolean,
    hasMetadata: MenuBuilderSnapshot => Boolean,
    hasAllEntryNames: MenuBuilderSnapshot => Boolean,
    hasAllEntryIcons: MenuBuilderSnapshot => Boolean,
    loadMetadata: (MenuBuilderSnapshot, String => Unit, () => Unit) => PluginVanillaAnalysis,
    loadAllEntryNames: (MenuBuilderSnapshot, Option[AllEntryAnalysisCandidateScope], String => Unit, () => Unit) => TargetAnalysisResult,
    loadAllEntryIcons: (MenuBuilderSnapshot, Option[AllEntryAnalysisCandidateScope], String => Unit, () => Unit) => TargetAnalysisResult,
    onMetadataLoaded: (MenuBuilderSnapshot, PluginVanillaAnalysis) => Option[String],
    onAllEntryNamesLoaded: (MenuBuilderSnapshot, TargetAnalysisResult) => Option[String],
    onAllEntryIconsLoaded: (MenuBuilderSnapshot, TargetAnalysisResult) => Option[String],
    passiveStatus: String => Unit = _ => (),
    passiveFinished: Option[String] => Unit = _ => (),
    metadataDelayMillis: Int = 250,
    namesDelayMillis: Int = 250,
    iconDelayMillis: Int = 1200,
    targetRetryDelayMillis: Int = 250
):
  private var metadataWorker: Option[SwingWorker[PluginVanillaAnalysis, String]] = None
  private var metadataPending: Option[MenuBuilderSnapshot] = None
  private var metadataTimer: Option[Timer] = None

  private val namesTier =
    TargetAnalysisTier(
      label = "entry names",
      busyMessage = I18n.text("prewarm.entryNames.busy"),
      progressPrefix = I18n.text("prewarm.entryNames.prefix"),
      delayMillis = namesDelayMillis,
      has = hasAllEntryNames,
      load = loadAllEntryNames,
      onLoaded = onAllEntryNamesLoaded,
      canStart = () => metadataIdle && canRun(),
      afterDone = () => maybeStart(),
      showBusy = true
    )

  private val iconTier =
    TargetAnalysisTier(
      label = "entry icons",
      busyMessage = I18n.text("prewarm.entryIcons.busy"),
      progressPrefix = I18n.text("prewarm.entryIcons.prefix"),
      delayMillis = iconDelayMillis,
      has = hasAllEntryIcons,
      load = loadAllEntryIcons,
      onLoaded = onAllEntryIconsLoaded,
      canStart = () => metadataIdle && namesTier.isIdle && canRun(),
      afterDone = () => maybeStart(),
      showBusy = false
    )

  def queueMetadata(value: MenuBuilderSnapshot): Unit =
    if hasMetadata(value) || !isCurrent(value) then return
    metadataPending = Some(value)
    maybeStart()

  def queueAllEntryNames(value: MenuBuilderSnapshot, candidateScope: Option[AllEntryAnalysisCandidateScope] = None): Unit =
    namesTier.queue(value, candidateScope)

  def queueAllEntryIcons(value: MenuBuilderSnapshot, candidateScope: Option[AllEntryAnalysisCandidateScope] = None): Unit =
    iconTier.queue(value, candidateScope)

  def cancel(cancelMetadata: Boolean = true): Unit =
    if cancelMetadata then
      metadataPending = None
      metadataTimer.foreach(_.stop())
      metadataTimer = None
      metadataWorker.foreach(_.cancel(true))
      metadataWorker = None
    cancelTargetAnalysisPrewarm()

  def cancelTargetAnalysisPrewarm(): Unit =
    namesTier.cancel()
    iconTier.cancel()
    if metadataWorker.forall(_.isDone) then busy.cancel()

  def isIdle: Boolean =
    metadataIdle && namesTier.isIdle && iconTier.isIdle

  def maybeStart(): Unit =
    maybeStartMetadata()
    namesTier.maybeStart()
    iconTier.maybeStart()

  private def maybeStartMetadata(): Unit =
    metadataPending match
      case Some(value) if !isCurrent(value) || hasMetadata(value) =>
        metadataPending = None
        metadataTimer.foreach(_.stop())
        metadataTimer = None
      case Some(value) if metadataTimer.isEmpty && metadataWorker.forall(_.isDone) && canRun() =>
        metadataTimer = Some(startTimer(metadataDelayMillis) {
          metadataTimer = None
          metadataPending match
            case Some(pending) if isCurrent(pending) && !hasMetadata(pending) && canRun() =>
              metadataPending = None
              startMetadata(pending)
            case Some(_) => maybeStart()
            case None    => ()
        })
      case _ => ()

  private def startMetadata(value: MenuBuilderSnapshot): Unit =
    if hasMetadata(value) then return
    if !canRun() then
      queueMetadata(value)
      return

    logger.info("Starting background plugin metadata prewarm")
    val operation = busy.begin(I18n.text("prewarm.menuData.busy"))
    val worker = new SwingWorker[PluginVanillaAnalysis, String]:
      @volatile private var yieldedToForeground = false

      override def doInBackground(): PluginVanillaAnalysis =
        publish(I18n.text("prewarm.menuData.busy"))
        def cancelIfRequested(): Unit =
          if isCancelled then throw CancellationException("plugin metadata prewarm cancelled")
          if !canRun() then
            yieldedToForeground = true
            throw CancellationException("plugin metadata prewarm yielded to foreground work")
        loadMetadata(value, message => publish(I18n.text("prewarm.menuData.progress", message)), cancelIfRequested)

      override def process(chunks: java.util.List[String]): Unit =
        if !chunks.isEmpty && isCurrent(value) && canRun() then
          busy.update(operation, chunks.get(chunks.size() - 1))

      override def done(): Unit =
        var finishMessage: Option[String] = None
        def handleCancelled(): Unit =
          if yieldedToForeground && isCurrent(value) && !hasMetadata(value) then
            logger.fine("Background plugin metadata prewarm yielded to foreground work")
            metadataPending = Some(value)
          else logger.fine("Background plugin metadata prewarm cancelled")
        try
          val analysis = get()
          if isCurrent(value) then
            logger.info(
              s"Background plugin metadata prewarmed in ${analysis.elapsed.toMillis} ms; " +
                s"entries=${analysis.vanillaEntries.size}"
            )
            finishMessage = onMetadataLoaded(value, analysis)
        catch
          case _: CancellationException =>
            handleCancelled()
          case error: ExecutionException if error.getCause.isInstanceOf[CancellationException] =>
            handleCancelled()
          case error: Exception =>
            val root = Option(error.getCause).getOrElse(error)
            logger.log(Level.WARNING, "Background plugin metadata prewarm failed", root)
            if isCurrent(value) then
              finishMessage = Some(I18n.text("prewarm.menuData.failed", Option(root.getMessage).getOrElse(root.getClass.getSimpleName)))
        finally
          metadataWorker = metadataWorker.filterNot(_.isDone)
          busy.finish(operation, finishMessage)
          maybeStart()

    metadataWorker = Some(worker)
    worker.execute()

  private def isCurrent(value: MenuBuilderSnapshot): Boolean =
    currentSnapshot().exists(sameSnapshot(_, value))

  private def metadataIdle: Boolean =
    metadataPending.isEmpty && metadataTimer.isEmpty && metadataWorker.forall(_.isDone)

  private def startTimer(delayMillis: Int)(run: => Unit): Timer =
    val timer = Timer(delayMillis, _ => run)
    timer.setRepeats(false)
    timer.start()
    timer

  private final class TargetAnalysisTier(
      label: String,
      busyMessage: String,
      progressPrefix: String,
      delayMillis: Int,
      has: MenuBuilderSnapshot => Boolean,
      load: (MenuBuilderSnapshot, Option[AllEntryAnalysisCandidateScope], String => Unit, () => Unit) => TargetAnalysisResult,
      onLoaded: (MenuBuilderSnapshot, TargetAnalysisResult) => Option[String],
      canStart: () => Boolean,
      afterDone: () => Unit,
      showBusy: Boolean
  ):
    private var worker: Option[SwingWorker[TargetAnalysisResult, String]] = None
    private var pending: Option[TargetAnalysisPrewarmRequest] = None
    private var timer: Option[Timer] = None

    def isIdle: Boolean =
      pending.isEmpty && timer.isEmpty && worker.forall(_.isDone)

    def queue(value: MenuBuilderSnapshot, candidateScope: Option[AllEntryAnalysisCandidateScope] = None): Unit =
      if has(value) || !isCurrent(value) then return
      pending match
        case Some(existing)
            if (existing.snapshot.asInstanceOf[AnyRef] eq value.asInstanceOf[AnyRef]) &&
              existing.candidateScope.nonEmpty &&
              candidateScope.isEmpty =>
          ()
        case _ =>
          pending = Some(TargetAnalysisPrewarmRequest(value, candidateScope))
      maybeStart()

    def cancel(): Unit =
      pending = None
      timer.foreach(_.stop())
      timer = None
      worker.foreach(_.cancel(true))
      worker = None
      if !showBusy then passiveFinished(None)

    def maybeStart(): Unit =
      pending match
        case Some(request) if !isCurrent(request.snapshot) || has(request.snapshot) =>
          pending = None
          timer.foreach(_.stop())
          timer = None
        case Some(_) if timer.isEmpty && worker.forall(_.isDone) =>
          val nextDelay = if canStart() then delayMillis else targetRetryDelayMillis
          timer = Some(startTimer(nextDelay) {
            timer = None
            pending match
              case Some(pendingValue) if isCurrent(pendingValue.snapshot) && !has(pendingValue.snapshot) && canStart() =>
                pending = None
                start(pendingValue)
              case Some(_) => afterDone()
              case None    => ()
          })
        case _ => ()

    private def start(request: TargetAnalysisPrewarmRequest): Unit =
      val value = request.snapshot
      if has(value) then return
      if !canStart() then
        queue(value, request.candidateScope)
        return

      val candidateDetail =
        request.candidateScope
          .map(scope => s"; candidateTargets=${scope.targets.size}; candidateReason=${scope.reason}")
          .getOrElse("")
      logger.info(s"Starting background $label prewarm$candidateDetail")
      val operation = Option.when(showBusy)(busy.begin(busyMessage))
      if operation.isEmpty then passiveStatus(busyMessage.stripSuffix("..."))
      val nextWorker = new SwingWorker[TargetAnalysisResult, String]:
        @volatile private var yieldedToForeground = false

        override def doInBackground(): TargetAnalysisResult =
          publish(busyMessage)
          def cancelIfRequested(): Unit =
            if isCancelled then throw CancellationException(s"$label prewarm cancelled")
            if !canStart() then
              yieldedToForeground = true
              throw CancellationException(s"$label prewarm yielded to foreground work")
          load(value, request.candidateScope, message => publish(I18n.text("prewarm.progress", progressPrefix, message)), cancelIfRequested)

        override def process(chunks: java.util.List[String]): Unit =
          if !chunks.isEmpty && isCurrent(value) && canRun() then
            val message = chunks.get(chunks.size() - 1)
            operation match
              case Some(value) => busy.update(value, message)
              case None        => passiveStatus(message)

        override def done(): Unit =
          var finishMessage: Option[String] = None
          def handleCancelled(): Unit =
            if yieldedToForeground && isCurrent(value) && !has(value) then
              logger.fine(s"Background $label prewarm yielded to foreground work")
              pending = Some(request)
            else logger.fine(s"Background $label prewarm cancelled")
          try
            val analysis = get()
            if isCurrent(value) then
              logger.info(
                s"Background $label analysis prewarmed in ${analysis.elapsed.toMillis} ms; " +
                  s"entries=${analysis.vanillaEntries.size}"
              )
              finishMessage = onLoaded(value, analysis)
          catch
            case _: CancellationException =>
              handleCancelled()
            case error: ExecutionException if error.getCause.isInstanceOf[CancellationException] =>
              handleCancelled()
            case error: Exception =>
              val root = Option(error.getCause).getOrElse(error)
              logger.log(Level.WARNING, s"Background $label prewarm failed", root)
              if isCurrent(value) then
                finishMessage = Some(I18n.text("prewarm.failed", busyMessage.stripSuffix("..."), Option(root.getMessage).getOrElse(root.getClass.getSimpleName)))
          finally
            worker = worker.filterNot(_.isDone)
            operation match
              case Some(value) => busy.finish(value, finishMessage)
              case None        => passiveFinished(finishMessage)
            afterDone()

      worker = Some(nextWorker)
      nextWorker.execute()

  private final case class TargetAnalysisPrewarmRequest(
      snapshot: MenuBuilderSnapshot,
      candidateScope: Option[AllEntryAnalysisCandidateScope]
  )
end PluginAnalysisPrewarmController
