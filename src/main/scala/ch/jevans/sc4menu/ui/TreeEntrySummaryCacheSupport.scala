package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{TreeEntrySummaryCache, TreeEntrySummaryCacheLoad, TreeEntrySummaryCacheResolution}
import ch.jevans.sc4menu.menu.{MenuEditDraft, MenuTreeEntrySummary}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

final class TreeEntrySummaryCacheSupport(cache: TreeEntrySummaryCache = TreeEntrySummaryCache()):
  def load(value: MenuBuilderSnapshot, draft: MenuEditDraft): TreeEntrySummaryCacheLoad =
    cache.load(fingerprint(value, draft))

  def save(value: MenuBuilderSnapshot, draft: MenuEditDraft, summary: MenuTreeEntrySummary, sourceComplete: Boolean): Either[String, Boolean] =
    if sourceComplete then cache.save(fingerprint(value, draft), summary).map(_ => true) else Right(false)

  def resolveLoadedOrBuildAndSave(
      value: MenuBuilderSnapshot,
      draft: MenuEditDraft,
      loaded: TreeEntrySummaryCacheLoad,
      shouldSave: () => Boolean = () => true
  )(build: => TreeEntrySummaryBuild): TreeEntrySummaryCacheResolution =
    var sourceComplete = false
    val result = cache.resolveLoadedOrBuildAndSave(fingerprint(value, draft), loaded, () => sourceComplete && shouldSave()) {
      val built = build
      sourceComplete = built.sourceComplete
      built.summary
    }
    result.copy(sourceComplete = !result.built || sourceComplete)

  private def fingerprint(value: MenuBuilderSnapshot, draft: MenuEditDraft): String =
    TreeEntrySummaryCache.fingerprint(
      includeDisabled = value.config.includeDisabledFiles,
      pluginFiles = value.pluginsScan.files,
      coreFiles = value.coreGameScan.files,
      localeFiles = value.localeScan.files,
      operations = draft.operations
    )
