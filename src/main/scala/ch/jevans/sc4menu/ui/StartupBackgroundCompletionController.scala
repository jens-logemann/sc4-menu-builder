package ch.jevans.sc4menu.ui

import javax.swing.{SwingUtilities, Timer}

/** Completion scheduling only; activity presentation and localized status remain window-owned. */
final class StartupBackgroundCompletionController(
    startupKeys: Set[String],
    isOpen: () => Boolean,
    prewarmIdle: () => Boolean,
    mainBusy: () => Boolean,
    mayPublish: () => Boolean,
    onReport: () => Unit,
    createTimer: (Int, () => Unit) => Timer = (delay, tick) => Timer(delay, _ => tick())
):
  private var activityStarted = false
  @volatile private var completionReported = false
  private lazy val timer =
    val value = createTimer(700, () => reportIfIdle())
    value.setRepeats(false)
    value

  def reported: Boolean = completionReported

  def markStarted(key: String): Unit =
    requireEdt()
    if startupKeys.contains(key) && !completionReported then
      activityStarted = true
      timer.stop()

  def activityChanged(activeKeys: Set[String]): Unit =
    requireEdt()
    if StartupBackgroundCompletionPolicy.hasActiveStartupWork(activeKeys, startupKeys) then timer.stop()
    else scheduleCheck()

  def scheduleCheck(): Unit =
    requireEdt()
    if activityStarted && !completionReported then timer.restart()

  private def reportIfIdle(): Unit =
    requireEdt()
    if !isOpen() || !activityStarted || completionReported then return
    if !StartupBackgroundCompletionPolicy.canReportComplete(prewarmIdle(), mainBusy()) then
      scheduleCheck()
      return
    completionReported = true
    if mayPublish() then onReport()

  private def requireEdt(): Unit =
    require(SwingUtilities.isEventDispatchThread, "Startup completion lifecycle must run on the EDT")
