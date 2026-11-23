package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.menu.{
  EntryDisplay,
  EntryDisplayKey,
  EntryDisplayResolution,
  FloraCycleIndex,
  NativeBuildingOrdering,
  NativeFloraOrdering,
  PatchedItemKind,
  PatchTargetResolution,
  VanillaMenuEntryIndex
}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.resource.DisplayResourceBinding
import ch.jevans.sc4menu.ui.{
  EntryAnalysisForegroundPolicy,
  TargetAnalysisDisplayMode,
  TargetAnalysisResult,
  TargetAnalysisSessionCache
}

import scala.concurrent.duration.Duration

class EntryAnalysisForegroundPolicySuite extends munit.FunSuite:
  test("uses background prewarm instead of foreground full all-entry names analysis during startup") {
    assert(
      EntryAnalysisForegroundPolicy.shouldUseStartupBackgroundAnalysis(
        startupPending = true,
        scope = None,
        requiredMode = TargetAnalysisDisplayMode.NamesOnly,
        candidateScope = None
      )
    )
  }

  test("routes startup all-entry search candidates to scoped background prewarm") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)

    assert(
      EntryAnalysisForegroundPolicy.shouldUseStartupBackgroundAnalysis(
        startupPending = true,
        scope = None,
        requiredMode = TargetAnalysisDisplayMode.NamesOnly,
        candidateScope = Some(ch.jevans.sc4menu.ui.AllEntryAnalysisCandidateScope(Set(target), "search index"))
      )
    )
  }

  test("does not redirect selected-menu or post-startup analysis to startup prewarm") {
    assert(
      !EntryAnalysisForegroundPolicy.shouldUseStartupBackgroundAnalysis(
        startupPending = true,
        scope = Some("0xAAAA0001"),
        requiredMode = TargetAnalysisDisplayMode.NamesOnly,
        candidateScope = None
      )
    )
    assert(
      !EntryAnalysisForegroundPolicy.shouldUseStartupBackgroundAnalysis(
        startupPending = false,
        scope = None,
        requiredMode = TargetAnalysisDisplayMode.NamesOnly,
        candidateScope = None
      )
    )
  }

  test("uses active startup background prewarm for all-entry scope switches") {
    assert(
      EntryAnalysisForegroundPolicy.shouldUseActiveBackgroundPrewarm(
        backgroundPrewarmActive = true,
        scope = None,
        requiredMode = TargetAnalysisDisplayMode.NamesOnly,
        candidateScope = None
      )
    )
    assert(
      !EntryAnalysisForegroundPolicy.shouldUseActiveBackgroundPrewarm(
        backgroundPrewarmActive = false,
        scope = None,
        requiredMode = TargetAnalysisDisplayMode.NamesOnly,
        candidateScope = None
      )
    )
    assert(
      !EntryAnalysisForegroundPolicy.shouldUseActiveBackgroundPrewarm(
        backgroundPrewarmActive = true,
        scope = Some("0xAAAA0001"),
        requiredMode = TargetAnalysisDisplayMode.NamesOnly,
        candidateScope = None
      )
    )
    assert(
      !EntryAnalysisForegroundPolicy.shouldUseActiveBackgroundPrewarm(
        backgroundPrewarmActive = true,
        scope = None,
        requiredMode = TargetAnalysisDisplayMode.WithIcons,
        candidateScope = None
      )
    )
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    assert(
      EntryAnalysisForegroundPolicy.shouldUseActiveBackgroundPrewarm(
        backgroundPrewarmActive = true,
        scope = None,
        requiredMode = TargetAnalysisDisplayMode.NamesOnly,
        candidateScope = Some(ch.jevans.sc4menu.ui.AllEntryAnalysisCandidateScope(Set(target), "search index"))
      )
    )
  }

  test("keeps explicit all-entry icon/description requests on the foreground path") {
    assert(
      !EntryAnalysisForegroundPolicy.shouldUseStartupBackgroundAnalysis(
        startupPending = true,
        scope = None,
        requiredMode = TargetAnalysisDisplayMode.TextOnly,
        candidateScope = None
      )
    )
    assert(
      !EntryAnalysisForegroundPolicy.shouldUseStartupBackgroundAnalysis(
        startupPending = true,
        scope = None,
        requiredMode = TargetAnalysisDisplayMode.WithIcons,
        candidateScope = None
      )
    )
  }

  test("suppresses only all-entry foreground analysis during post-export refresh") {
    assert(
      EntryAnalysisForegroundPolicy.shouldSuppressPostExportForegroundAnalysis(
        allowed = true,
        scope = None
      )
    )
    assert(
      !EntryAnalysisForegroundPolicy.shouldSuppressPostExportForegroundAnalysis(
        allowed = false,
        scope = None
      )
    )
    assert(
      !EntryAnalysisForegroundPolicy.shouldSuppressPostExportForegroundAnalysis(
        allowed = true,
        scope = Some("0xAAAA0001")
      )
    )
  }

  test("defers names-only all-entry analysis when row names survived invalidation") {
    val cache =
      TargetAnalysisSessionCache.Empty
        .updated(result(includeIcons = false, includeDescriptions = false, includeNames = true))
        .withoutAnalysesPreservingDisplayFallbacks

    assert(
      EntryAnalysisForegroundPolicy.shouldDeferAllEntryAnalysis(
        allowed = true,
        scope = None,
        requiredMode = TargetAnalysisDisplayMode.NamesOnly,
        cache = cache
      )
    )
  }

  test("defers searched all-entry text analysis when row descriptions survived invalidation") {
    val cache =
      TargetAnalysisSessionCache.Empty
        .updated(result(includeIcons = false, includeDescriptions = true, includeNames = true))
        .withoutAnalysesPreservingDisplayFallbacks

    assert(
      EntryAnalysisForegroundPolicy.shouldDeferAllEntryAnalysis(
        allowed = true,
        scope = None,
        requiredMode = TargetAnalysisDisplayMode.TextOnly,
        cache = cache
      )
    )
  }

  test("does not defer searched all-entry text analysis with names-only fallback") {
    val cache =
      TargetAnalysisSessionCache.Empty
        .updated(result(includeIcons = false, includeDescriptions = false, includeNames = true))
        .withoutAnalysesPreservingDisplayFallbacks

    assert(
      !EntryAnalysisForegroundPolicy.shouldDeferAllEntryAnalysis(
        allowed = true,
        scope = None,
        requiredMode = TargetAnalysisDisplayMode.TextOnly,
        cache = cache
      )
    )
  }

  test("does not defer selected-menu or disallowed foreground analysis") {
    val cache =
      TargetAnalysisSessionCache.Empty
        .updated(result(includeIcons = false, includeDescriptions = true, includeNames = true))
        .withoutAnalysesPreservingDisplayFallbacks

    assert(
      !EntryAnalysisForegroundPolicy.shouldDeferAllEntryAnalysis(
        allowed = true,
        scope = Some("0xAAAA0001"),
        requiredMode = TargetAnalysisDisplayMode.NamesOnly,
        cache = cache
      )
    )
    assert(
      !EntryAnalysisForegroundPolicy.shouldDeferAllEntryAnalysis(
        allowed = false,
        scope = None,
        requiredMode = TargetAnalysisDisplayMode.NamesOnly,
        cache = cache
      )
    )
  }

  private def result(includeIcons: Boolean, includeDescriptions: Boolean, includeNames: Boolean): TargetAnalysisResult =
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val icon =
      Option.when(includeIcons) {
        ImageResourceSnapshot(
          TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x33333333),
          ResourceKind.PngImage,
          byteSize = 3,
          width = Some(44),
          height = Some(44),
          bytes = Array[Byte](1, 2, 3)
        )
      }
    val display =
      EntryDisplay(
        key = EntryDisplayKey(PatchedItemKind.Building, target),
        name = Option.when(includeNames)("Small Fire Station"),
        description = Option.when(includeDescriptions)("A small fire station."),
        icon = icon,
        itemOrder = Some(1),
        plopCost = None,
        worth = None,
        catalogLotSize = None,
        sourcePath = None,
        sourceLoadOrder = None,
        binding = DisplayResourceBinding(target),
        blocked = false,
        installed = true
      )
    TargetAnalysisResult(
      parentId = None,
      resolution = PatchTargetResolution(Vector.empty, Vector.empty),
      entryDisplays = EntryDisplayResolution(Map(display.key -> display), Vector.empty),
      vanillaEntries = VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty),
      suppressedVanillaEntries = VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty),
      floraCycleIndex = FloraCycleIndex.Empty,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty,
      diagnostics = Vector.empty,
      elapsed = Duration.Zero,
      message = "test",
      complete = true,
      entryDisplaysIncludeNames = includeNames,
      entryDisplaysIncludeIcons = includeIcons,
      entryDisplaysIncludeDescriptions = includeDescriptions
    )
end EntryAnalysisForegroundPolicySuite
