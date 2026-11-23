package ch.jevans.sc4menu.ui

object EntryAnalysisForegroundPolicy:
  def shouldUseStartupBackgroundAnalysis(
      startupPending: Boolean,
      scope: Option[String],
      requiredMode: TargetAnalysisDisplayMode,
      candidateScope: Option[AllEntryAnalysisCandidateScope]
  ): Boolean =
    startupPending &&
      scope.isEmpty &&
      requiredMode == TargetAnalysisDisplayMode.NamesOnly

  def shouldUseActiveBackgroundPrewarm(
      backgroundPrewarmActive: Boolean,
      scope: Option[String],
      requiredMode: TargetAnalysisDisplayMode,
      candidateScope: Option[AllEntryAnalysisCandidateScope]
  ): Boolean =
    backgroundPrewarmActive &&
      scope.isEmpty &&
      requiredMode == TargetAnalysisDisplayMode.NamesOnly

  def shouldDeferAllEntryAnalysis(
      allowed: Boolean,
      scope: Option[String],
      requiredMode: TargetAnalysisDisplayMode,
      cache: TargetAnalysisSessionCache
  ): Boolean =
    allowed &&
      scope.isEmpty &&
      (requiredMode match
        case TargetAnalysisDisplayMode.NamesOnly =>
          cache.hasAllEntryNamesForRows
        case TargetAnalysisDisplayMode.TextOnly =>
          cache
            .allEntryDisplayForRows(TargetAnalysisDisplayMode.TextOnly)
            .exists(result => result.complete && result.entryDisplaysIncludeDescriptions)
        case _ =>
          false
      )

  def shouldSuppressPostExportForegroundAnalysis(allowed: Boolean, scope: Option[String]): Boolean =
    allowed && scope.isEmpty
