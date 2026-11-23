package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{PluginManifestCache, PluginManifestSaveWriter, PluginManifestValidationPolicy}
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.scan.{DiagnosticSeverity, PluginScanResult, PluginScanner}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot
import java.util.logging.Logger

private[ui] trait CachedPluginManifestValidationOperations:
  def run(value: MenuBuilderSnapshot, cache: PluginManifestCache, writer: PluginManifestSaveWriter,
      logger: Logger, progress: String => Unit, cancelIfRequested: () => Unit): CachedPluginManifestValidationResult =
    CachedPluginManifestValidationWork.run(value, cache, writer, logger, progress, cancelIfRequested)

private[ui] object CachedPluginManifestValidationOperations:
  val Default: CachedPluginManifestValidationOperations = new CachedPluginManifestValidationOperations {}

/** Existing fast-check/reconciliation/fallback IO; no Swing or live workspace state. */
private[ui] object CachedPluginManifestValidationWork:
  def run(value: MenuBuilderSnapshot, manifestCache: PluginManifestCache, writer: PluginManifestSaveWriter,
      logger: Logger, progress: String => Unit, cancelIfRequested: () => Unit): CachedPluginManifestValidationResult =
    val capturedConfig = value.config
    val cachedFiles = value.pluginsScan.files
    def saveInventory(scan: PluginScanResult): Either[String, Unit] =
      cancelIfRequested()
      writer.saveInventory(scan.files, scan.directories).toEither
    cancelIfRequested()
    progress(I18n.text("cachedPlugins.validation.metadata"))
    val fastStarted = System.nanoTime()
    val fastValidation =
      manifestCache.fastValidate(
        capturedConfig.pluginsFolder,
        value.pluginsScan,
        includeDisabled = capturedConfig.includeDisabledFiles,
        cancelIfRequested = cancelIfRequested
      )
    val fastElapsedMillis = (System.nanoTime() - fastStarted) / 1000000L
    logger.info(
      s"Cached Plugins manifest fast validation ${fastValidation.status} in $fastElapsedMillis ms; " +
        s"checkedFiles=${fastValidation.checkedFiles}; checkedDirectories=${fastValidation.checkedDirectories}; " +
        s"directoryMs=${fastValidation.directoryElapsedMillis}; fileMs=${fastValidation.fileElapsedMillis}; " +
        s"fileParallelism=${fastValidation.fileParallelism}; " +
        s"message=${fastValidation.message}"
    )
    if fastValidation.isVerified then
      val refreshedScan = PluginManifestCache.withRefreshedDirectories(value.pluginsScan, fastValidation.refreshedDirectories)
      val saveResult =
        Option.when(fastValidation.refreshedDirectories.nonEmpty)(
          saveInventory(refreshedScan)
        )
      return CachedPluginManifestValidationResult(
        refreshedScan,
        matches = true,
        saveResult = saveResult,
        fastValidation = Some(fastValidation),
        validationDeferred = false
      )

    if !PluginManifestValidationPolicy.shouldRunFullScan(fastValidation) then
      val refreshedScan = PluginManifestCache.withRefreshedDirectories(value.pluginsScan, fastValidation.refreshedDirectories)
      val saveResult =
        Option.when(fastValidation.refreshedDirectories.nonEmpty)(
          saveInventory(refreshedScan)
        )
      return CachedPluginManifestValidationResult(
        refreshedScan,
        matches = true,
        saveResult = saveResult,
        fastValidation = Some(fastValidation),
        validationDeferred = true
      )

    progress(I18n.text("cachedPlugins.validation.scanningAfterFastCheck", fastValidation.message))
    val scanStarted = System.nanoTime()
    val scanned = PluginScanner().scan(
      capturedConfig.pluginsFolder,
      capturedConfig.includeDisabledFiles,
      progress = message =>
        progress(I18n.text("cachedPlugins.validation.scanningProgress", message.stripPrefix("Scanning Plugins folder: "))),
      cancelIfRequested = cancelIfRequested
    )
    logger.info(
      s"Cached Plugins manifest fallback scan completed in ${(System.nanoTime() - scanStarted) / 1000000L} ms; " +
        s"files=${scanned.files.size}; directories=${scanned.directories.size}; diagnostics=${scanned.diagnostics.size}"
    )
    val hasErrors = scanned.diagnostics.exists(_.severity == DiagnosticSeverity.Error)
    val matches = !hasErrors && PluginManifestCache.sameFiles(cachedFiles, scanned.files)
    val needsDirectoryUpgrade = value.pluginsScan.directories.isEmpty && scanned.directories.nonEmpty
    val shouldRefreshManifest =
      PluginManifestValidationPolicy.shouldSaveAfterScan(
        hasErrors,
        matchesCachedFiles = matches,
        needsDirectoryUpgrade,
        fastValidation = Some(fastValidation)
      )
    val saveResult =
      if shouldRefreshManifest then
        Some(
          saveInventory(scanned)
        )
      else None
    CachedPluginManifestValidationResult(
      scanned,
      matches,
      saveResult,
      fastValidation = Some(fastValidation),
      validationDeferred = false
    )


private[ui] final case class CachedPluginManifestValidationResult(
    scan: PluginScanResult,
    matches: Boolean,
    saveResult: Option[Either[String, Unit]],
    fastValidation: Option[ch.jevans.sc4menu.cache.PluginManifestFastValidation],
    validationDeferred: Boolean
)
