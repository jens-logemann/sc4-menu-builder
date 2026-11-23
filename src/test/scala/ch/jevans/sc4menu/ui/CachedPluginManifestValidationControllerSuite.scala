package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

class CachedPluginManifestValidationControllerSuite extends munit.FunSuite:
  test("deferred validation surfaces a reconciled manifest save failure") {
    val base = I18n.text("cachedPlugins.validation.deferred")
    val message =
      CachedPluginManifestValidationController.withCacheSaveSuffix(
        base,
        Some(Left("synthetic disk failure"))
      )

    assert(message.startsWith(base))
    assert(message.contains(I18n.text("cachedPlugins.validation.cacheUpdateFailedSuffix", "synthetic disk failure")))
  }

  test("deferred validation reports a successful reconciled manifest save") {
    val message =
      CachedPluginManifestValidationController.withCacheSaveSuffix(
        I18n.text("cachedPlugins.validation.deferred"),
        Some(Right(()))
      )

    assert(message.contains(I18n.text("cachedPlugins.validation.cacheUpdatedSuffix")))
  }
end CachedPluginManifestValidationControllerSuite
