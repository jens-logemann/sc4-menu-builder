package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{PluginManifestCache, PluginManifestValidationPolicy}
import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.perf.PerformanceRecorder
import ch.jevans.sc4menu.scan.{DiagnosticSeverity, PluginScanResult, PluginScanner}

/** Isolated manifest scenario; CLI argument policy and progress presentation stay with its caller. */
private[ui] object PerformanceManifestValidationScenario:
  def run(config: AppConfig, cachedScan: PluginScanResult, recorder: PerformanceRecorder, parallelism: Int,
      progress: String => Unit, progressDetails: () => Vector[(String, Any)],
      manifestCache: PluginManifestCache = PluginManifestCache()): Unit =
    val request = manifestCache.prepareSave(config.pluginsFolder, config.includeDisabledFiles)
    request.run { writer =>
      val fastValidation =
        recorder.time("cached manifest fast validation") {
          manifestCache.fastValidate(
            config.pluginsFolder,
            cachedScan,
            includeDisabled = config.includeDisabledFiles,
            parallelism = parallelism
          )
        }
      val reconciledScan =
        PluginManifestCache.withRefreshedDirectories(cachedScan, fastValidation.refreshedDirectories)
      def saveReconciledDirectories(): Option[Either[String, Unit]] =
        Option.when(fastValidation.refreshedDirectories.nonEmpty)(
          recorder.time("cached manifest reconciled directory save") {
            writer.saveInventory(reconciledScan.files, reconciledScan.directories).toEither
          }
        )
      val (scanned, matches, saveResult, validationMode) =
        if fastValidation.isVerified then
          (reconciledScan, Some(true), saveReconciledDirectories(), "fast")
        else if !PluginManifestValidationPolicy.shouldRunFullScan(fastValidation) then
          (reconciledScan, None, saveReconciledDirectories(), "deferred")
        else
          val scanned =
            recorder.time("cached manifest validation scan", progressDetails()) {
              PluginScanner().scan(config.pluginsFolder, config.includeDisabledFiles, progress)
            }
          val matches =
            recorder.time(
              "cached manifest validation comparison",
              Vector(
                "cachedFiles" -> cachedScan.files.size,
                "scannedFiles" -> scanned.files.size
              )
            ) {
              scanned.diagnostics.forall(_.severity != DiagnosticSeverity.Error) &&
                PluginManifestCache.sameFiles(cachedScan.files, scanned.files)
            }
          val needsDirectoryUpgrade = cachedScan.directories.isEmpty && scanned.directories.nonEmpty
          val hasErrors = scanned.diagnostics.exists(_.severity == DiagnosticSeverity.Error)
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
                recorder.time("cached manifest validation cache save") {
                  writer.saveInventory(scanned.files, scanned.directories).toEither
                }
              )
            else None
          (scanned, Some(matches), saveResult, "scan")
      recorder.event(
        "cached manifest fast validation result",
        "status" -> fastValidation.status,
        "message" -> fastValidation.message,
        "checkedFiles" -> fastValidation.checkedFiles,
        "checkedDirectories" -> fastValidation.checkedDirectories,
        "directoryMs" -> fastValidation.directoryElapsedMillis,
        "fileMs" -> fastValidation.fileElapsedMillis,
        "fileParallelism" -> fastValidation.fileParallelism
      )
      recorder.event(
        "cached manifest validation result",
        "matches" -> matches.map(_.toString).getOrElse("not fully checked"),
        "mode" -> validationMode,
        "cachedFiles" -> cachedScan.files.size,
        "cachedDirectories" -> cachedScan.directories.size,
        "scannedFiles" -> scanned.files.size,
        "scannedDirectories" -> scanned.directories.size,
        "errors" -> scanned.diagnostics.count(_.severity == DiagnosticSeverity.Error),
        "warnings" -> scanned.diagnostics.count(_.severity == DiagnosticSeverity.Warning),
        "save" -> saveResult.map(_.fold(message => s"failed: $message", _ => "saved")).getOrElse("skipped")
      )
    }
