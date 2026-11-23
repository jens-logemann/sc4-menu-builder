package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.AllEntryDisplayPrewarmPolicy

class AllEntryDisplayPrewarmPolicySuite extends munit.FunSuite:
  test("does not queue broad selected-menu prewarm during cold startup row-search rebuild") {
    assert(
      !AllEntryDisplayPrewarmPolicy.shouldQueueAfterSelectedMenuAnalysis(
        startupBackgroundComplete = false,
        allEntryRowSearchFactsReady = false
      )
    )
  }

  test("queues broad selected-menu prewarm when stable row-search facts are available") {
    assert(
      AllEntryDisplayPrewarmPolicy.shouldQueueAfterSelectedMenuAnalysis(
        startupBackgroundComplete = false,
        allEntryRowSearchFactsReady = true
      )
    )
  }

  test("queues broad selected-menu prewarm after startup background work completes") {
    assert(
      AllEntryDisplayPrewarmPolicy.shouldQueueAfterSelectedMenuAnalysis(
        startupBackgroundComplete = true,
        allEntryRowSearchFactsReady = false
      )
    )
  }

  test("queues names-only selected-menu rebuild during cold startup row-search rebuild") {
    assert(
      AllEntryDisplayPrewarmPolicy.shouldQueueColdNameRebuildAfterSelectedMenuAnalysis(
        startupBackgroundComplete = false,
        allEntryRowSearchFactsReady = false
      )
    )
  }

  test("does not queue cold names-only rebuild after row-search facts are available") {
    assert(
      !AllEntryDisplayPrewarmPolicy.shouldQueueColdNameRebuildAfterSelectedMenuAnalysis(
        startupBackgroundComplete = false,
        allEntryRowSearchFactsReady = true
      )
    )
  }

  test("does not queue cold names-only rebuild after startup background work completes") {
    assert(
      !AllEntryDisplayPrewarmPolicy.shouldQueueColdNameRebuildAfterSelectedMenuAnalysis(
        startupBackgroundComplete = true,
        allEntryRowSearchFactsReady = false
      )
    )
  }

  test("does not include broad icons for selected-menu startup by default") {
    assert(
      !AllEntryDisplayPrewarmPolicy.shouldIncludeIcons(
        allEntriesVisible = false,
        globalIconSourcesRequested = false,
        requiredModeNeedsIcons = false,
        candidateScopePresent = false
      )
    )
  }

  test("includes broad icons while all entries are visible") {
    assert(
      AllEntryDisplayPrewarmPolicy.shouldIncludeIcons(
        allEntriesVisible = true,
        globalIconSourcesRequested = false,
        requiredModeNeedsIcons = false,
        candidateScopePresent = false
      )
    )
  }

  test("does not include broad icons only because global icon sources were requested") {
    assert(
      !AllEntryDisplayPrewarmPolicy.shouldIncludeIcons(
        allEntriesVisible = false,
        globalIconSourcesRequested = true,
        requiredModeNeedsIcons = false,
        candidateScopePresent = false
      )
    )
  }

  test("includes broad icons when the requested mode needs icons") {
    assert(
      AllEntryDisplayPrewarmPolicy.shouldIncludeIcons(
        allEntriesVisible = false,
        globalIconSourcesRequested = false,
        requiredModeNeedsIcons = true,
        candidateScopePresent = false
      )
    )
  }

  test("does not include broad icons for candidate-limited prewarm") {
    assert(
      !AllEntryDisplayPrewarmPolicy.shouldIncludeIcons(
        allEntriesVisible = true,
        globalIconSourcesRequested = true,
        requiredModeNeedsIcons = true,
        candidateScopePresent = true
      )
    )
  }
end AllEntryDisplayPrewarmPolicySuite
