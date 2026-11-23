package ch.jevans.sc4menu.cache

object PluginManifestValidationPolicy:
  def shouldRunFullScan(fastValidation: PluginManifestFastValidation): Boolean =
    fastValidation.status match
      case PluginManifestFastValidationStatus.Changed | PluginManifestFastValidationStatus.Unavailable => true
      case PluginManifestFastValidationStatus.Verified | PluginManifestFastValidationStatus.TimedOut    => false

  def shouldSaveAfterScan(
      hasErrors: Boolean,
      matchesCachedFiles: Boolean,
      needsDirectoryUpgrade: Boolean,
      fastValidation: Option[PluginManifestFastValidation]
  ): Boolean =
    !hasErrors && (
      !matchesCachedFiles ||
        needsDirectoryUpgrade ||
        fastValidation.exists(result =>
          result.status == PluginManifestFastValidationStatus.Changed ||
            result.status == PluginManifestFastValidationStatus.TimedOut
        )
    )
end PluginManifestValidationPolicy
