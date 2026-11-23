package ch.jevans.sc4menu.ui

object StartupBackgroundCompletionPolicy:
  def hasActiveStartupWork(activeKeys: Set[String], startupKeys: Set[String]): Boolean =
    activeKeys.exists(startupKeys.contains)

  def canReportComplete(prewarmIdle: Boolean, mainBusy: Boolean): Boolean =
    prewarmIdle && !mainBusy
