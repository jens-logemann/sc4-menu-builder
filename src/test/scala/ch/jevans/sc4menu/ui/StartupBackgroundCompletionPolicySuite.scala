package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.StartupBackgroundCompletionPolicy

class StartupBackgroundCompletionPolicySuite extends munit.FunSuite:
  test("cached Plugins validation activity does not hold startup background completion open") {
    val startupKeys = Set("plugin-prewarm", "entry-icon-prewarm")

    assert(!StartupBackgroundCompletionPolicy.hasActiveStartupWork(Set("plugin-validation"), startupKeys))
    assert(StartupBackgroundCompletionPolicy.hasActiveStartupWork(Set("plugin-validation", "plugin-prewarm"), startupKeys))
  }

  test("startup completion waits for prewarm and foreground busy work only") {
    assert(StartupBackgroundCompletionPolicy.canReportComplete(prewarmIdle = true, mainBusy = false))
    assert(!StartupBackgroundCompletionPolicy.canReportComplete(prewarmIdle = false, mainBusy = false))
    assert(!StartupBackgroundCompletionPolicy.canReportComplete(prewarmIdle = true, mainBusy = true))
  }
