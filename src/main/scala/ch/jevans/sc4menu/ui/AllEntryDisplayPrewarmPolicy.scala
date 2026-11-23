package ch.jevans.sc4menu.ui

object AllEntryDisplayPrewarmPolicy:
  def shouldQueueAfterSelectedMenuAnalysis(
      startupBackgroundComplete: Boolean,
      allEntryRowSearchFactsReady: Boolean
  ): Boolean =
    startupBackgroundComplete || allEntryRowSearchFactsReady

  def shouldQueueColdNameRebuildAfterSelectedMenuAnalysis(
      startupBackgroundComplete: Boolean,
      allEntryRowSearchFactsReady: Boolean
  ): Boolean =
    !startupBackgroundComplete && !allEntryRowSearchFactsReady

  def shouldIncludeIcons(
      allEntriesVisible: Boolean,
      globalIconSourcesRequested: Boolean,
      requiredModeNeedsIcons: Boolean,
      candidateScopePresent: Boolean
  ): Boolean =
    !candidateScopePresent && (requiredModeNeedsIcons || allEntriesVisible)
