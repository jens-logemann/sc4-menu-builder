package ch.jevans.sc4menu.ui

class CacheRebuildRefreshStateSuite extends munit.FunSuite:
  test("refresh requirement survives failed reload and older accepted reload") {
    val state = CacheRebuildRefreshState()
    val older = state.reloadToken
    state.rebuilt()
    assert(state.isRequired)
    state.loaded(older)
    assert(state.isRequired)
    // Failure publishes no loaded token; current requirement remains.
    val latest = state.reloadToken
    state.loaded(latest)
    assert(!state.isRequired)
  }

  test("new rebuild while reload runs cannot be cleared by the old reload") {
    val state = CacheRebuildRefreshState()
    state.rebuilt()
    val oldReload = state.reloadToken
    state.rebuilt()
    state.loaded(oldReload)
    assert(state.isRequired)
    state.loaded(state.reloadToken)
    assert(!state.isRequired)
  }

  test("source context rejects new snapshot generation and source paths without comparing UI preferences") {
    val input = ExportPreviewTestInputs.request(ExportPreviewRefreshScope.DeepHealth)
    val config = ch.jevans.sc4menu.config.AppConfig.Default.copy(pluginsFolder = input.pluginsFolder, outputFolder = input.outputFolder)
    val context = CacheRebuildContext(Some(input.value), 1L, config)
    assert(context.matches(context))
    assert(!context.matches(context.copy(snapshot = Some(input.value.copy()))))
    assert(!context.matches(context.copy(generation = 2L)))
    for next <- Vector(
      config.copy(pluginsFolder = config.pluginsFolder.resolve("new")),
      config.copy(outputFolder = config.outputFolder.resolve("new")),
      config.copy(includeDisabledFiles = !config.includeDisabledFiles),
      config.copy(gameDataFolder = Some(config.pluginsFolder)),
      config.copy(localeDatFile = Some(config.pluginsFolder.resolve("locale.dat"))),
      config.copy(canonicalTreeSourceFolder = Some(config.pluginsFolder)),
      config.copy(buttonOverlaySourceFolder = Some(config.pluginsFolder))
    ) do assert(!context.matches(context.copy(config = next)))
    assert(context.matches(context.copy(config = config.copy(uiLanguageTag = "de"))))
  }
