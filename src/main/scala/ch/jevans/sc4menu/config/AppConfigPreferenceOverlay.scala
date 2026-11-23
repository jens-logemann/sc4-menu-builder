package ch.jevans.sc4menu.config

/** Rebase only preferences actually changed during a workspace transition. */
private[config] object AppConfigPreferenceOverlay:
  def sameWorkspace(a: AppConfig, b: AppConfig): Boolean =
    def path(value: java.nio.file.Path) = value.toAbsolutePath.normalize()
    path(a.pluginsFolder) == path(b.pluginsFolder) && path(a.outputFolder) == path(b.outputFolder) &&
      a.gameDataFolder.map(path) == b.gameDataFolder.map(path) &&
      a.localeDatFile.map(path) == b.localeDatFile.map(path) &&
      a.canonicalTreeSourceFolder.map(path) == b.canonicalTreeSourceFolder.map(path) &&
      a.buttonOverlaySourceFolder.map(path) == b.buttonOverlaySourceFolder.map(path)

  def samePreferences(a: AppConfig, b: AppConfig): Boolean =
    a.copy(pluginsFolder = b.pluginsFolder, gameDataFolder = b.gameDataFolder,
      localeDatFile = b.localeDatFile, outputFolder = b.outputFolder,
      canonicalTreeSourceFolder = b.canonicalTreeSourceFolder,
      buttonOverlaySourceFolder = b.buttonOverlaySourceFolder) == b

  def apply(baseline: AppConfig, deferred: AppConfig, next: AppConfig): AppConfig =
    def changed[A](before: A, desired: A, supplied: A): A = if desired != before then desired else supplied
    next.copy(
      uiLanguageTag = changed(baseline.uiLanguageTag, deferred.uiLanguageTag, next.uiLanguageTag),
      includeDisabledFiles = changed(baseline.includeDisabledFiles, deferred.includeDisabledFiles, next.includeDisabledFiles),
      disabledSwitchMode = changed(baseline.disabledSwitchMode, deferred.disabledSwitchMode, next.disabledSwitchMode),
      treeFilters = changed(baseline.treeFilters, deferred.treeFilters, next.treeFilters),
      entryFilters = changed(baseline.entryFilters, deferred.entryFilters, next.entryFilters),
      iconBuilder = changed(baseline.iconBuilder, deferred.iconBuilder, next.iconBuilder),
      ui = changed(baseline.ui, deferred.ui, next.ui)
    )
