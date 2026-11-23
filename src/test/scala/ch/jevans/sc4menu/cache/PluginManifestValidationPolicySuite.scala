package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.cache.{
  PluginManifestFastValidation,
  PluginManifestFastValidationStatus,
  PluginManifestValidationPolicy
}

class PluginManifestValidationPolicySuite extends munit.FunSuite:
  test("refreshes manifest after directory-only fast-validation changes") {
    val fastChanged =
      PluginManifestFastValidation(
        PluginManifestFastValidationStatus.Changed,
        "Cached plugin directory metadata changed: 899-submenus",
        checkedFiles = 41625,
        checkedDirectories = 7106
      )

    assert(
      PluginManifestValidationPolicy.shouldSaveAfterScan(
        hasErrors = false,
        matchesCachedFiles = true,
        needsDirectoryUpgrade = false,
        fastValidation = Some(fastChanged)
      )
    )
  }

  test("refreshes manifest after file differences or missing directory metadata upgrades") {
    assert(
      PluginManifestValidationPolicy.shouldSaveAfterScan(
        hasErrors = false,
        matchesCachedFiles = false,
        needsDirectoryUpgrade = false,
        fastValidation = None
      )
    )
    assert(
      PluginManifestValidationPolicy.shouldSaveAfterScan(
        hasErrors = false,
        matchesCachedFiles = true,
        needsDirectoryUpgrade = true,
        fastValidation = None
      )
    )
  }

  test("a timed-out fast check remains bounded instead of starting a complete scan") {
    val fastTimedOut =
      PluginManifestFastValidation(
        PluginManifestFastValidationStatus.TimedOut,
        "File metadata budget exceeded",
        checkedFiles = 4096,
        checkedDirectories = 7106
      )

    assert(!PluginManifestValidationPolicy.shouldRunFullScan(fastTimedOut))
  }

  test("changed and unavailable fast checks still require an authoritative scan") {
    Vector(PluginManifestFastValidationStatus.Changed, PluginManifestFastValidationStatus.Unavailable).foreach { status =>
      val result = PluginManifestFastValidation(status, status.toString, checkedFiles = 0, checkedDirectories = 1)
      assert(PluginManifestValidationPolicy.shouldRunFullScan(result))
    }
  }

  test("does not refresh unchanged manifests or scans with errors") {
    val fastVerified =
      PluginManifestFastValidation(
        PluginManifestFastValidationStatus.Verified,
        "Cached plugin file and directory metadata still matches",
        checkedFiles = 1,
        checkedDirectories = 1
      )

    assert(
      !PluginManifestValidationPolicy.shouldSaveAfterScan(
        hasErrors = false,
        matchesCachedFiles = true,
        needsDirectoryUpgrade = false,
        fastValidation = Some(fastVerified)
      )
    )
    assert(
      !PluginManifestValidationPolicy.shouldSaveAfterScan(
        hasErrors = true,
        matchesCachedFiles = false,
        needsDirectoryUpgrade = true,
        fastValidation = Some(fastVerified)
      )
    )
  }
end PluginManifestValidationPolicySuite
