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
import ch.jevans.sc4menu.ui.{TargetAnalysisDisplayMode, TargetAnalysisResult, TargetAnalysisScopeCoverage, TargetAnalysisSessionCache}

import scala.concurrent.duration.Duration

class TargetAnalysisSessionCacheSuite extends munit.FunSuite:
  test("names-only all-entry analysis is visible but does not satisfy text or icon completion") {
    val cache = TargetAnalysisSessionCache.Empty.updated(namesResult(None))

    assert(cache.hasAllEntryNames)
    assert(!cache.hasAllEntryText)
    assert(!cache.hasAllEntryIcons)
    assertEquals(cache.visible(None).map(_.entryDisplaysIncludeDescriptions), Some(false))
    assertEquals(cache.exact(None, TargetAnalysisDisplayMode.NamesOnly).map(_.complete), Some(true))
    assertEquals(cache.exact(None, TargetAnalysisDisplayMode.TextOnly), None)
  }

  test("text-only all-entry analysis satisfies visible text but not icon completion") {
    val cache =
      TargetAnalysisSessionCache.Empty
        .updated(namesResult(None))
        .updated(textResult(None))

    assert(cache.hasAllEntryNames)
    assert(cache.hasAllEntryText)
    assert(!cache.hasAllEntryIcons)
    assertEquals(cache.visible(None).map(_.entryDisplaysIncludeIcons), Some(false))
    assertEquals(cache.visible(None).map(_.entryDisplaysIncludeDescriptions), Some(true))
    assertEquals(cache.exact(None, TargetAnalysisDisplayMode.WithIcons), None)
  }

  test("icon-image-only all-entry analysis is visible but does not satisfy name or text completion") {
    val cache =
      TargetAnalysisSessionCache.Empty
        .updated(result(None, includeIcons = true, includeDescriptions = false, includeNames = false))

    assert(!cache.hasAllEntryNames)
    assert(cache.hasAllEntryIcons)
    assert(!cache.hasAllEntryText)
    assertEquals(cache.best(None, TargetAnalysisDisplayMode.NamesOnly), None)
    assertEquals(cache.exact(None, TargetAnalysisDisplayMode.IconImagesOnly).map(_.complete), Some(true))
    assertEquals(cache.best(None, TargetAnalysisDisplayMode.TextOnly), None)
    assertEquals(cache.best(None, TargetAnalysisDisplayMode.WithIcons), None)
  }

  test("named icon-only all-entry analysis satisfies both name and icon completion") {
    val cache =
      TargetAnalysisSessionCache.Empty
        .updated(result(None, includeIcons = true, includeDescriptions = false, includeNames = true))

    assert(cache.hasAllEntryNames)
    assert(cache.hasAllEntryIcons)
    assertEquals(cache.exact(None, TargetAnalysisDisplayMode.IconsOnly).map(_.complete), Some(true))
    assertEquals(cache.best(None, TargetAnalysisDisplayMode.NamesOnly).map(_.entryDisplaysIncludeIcons), Some(true))
  }

  test("text-only and icon-only all-entry analyses merge into a complete display result") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val icon = ImageResourceSnapshot(
      TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x33333333),
      ResourceKind.PngImage,
      byteSize = 3,
      width = Some(44),
      height = Some(44),
      bytes = Array[Byte](1, 2, 3)
    )
    val cache =
      TargetAnalysisSessionCache.Empty
        .updated(result(None, includeIcons = false, includeDescriptions = true, entryDisplay = Some(display(target, description = Some("Fire station"), icon = None))))
        .updated(result(None, includeIcons = true, includeDescriptions = false, includeNames = false, entryDisplay = Some(display(target, description = None, icon = Some(icon), name = None))))

    val visible = cache.visible(None).getOrElse(fail("expected merged all-entry display"))
    val merged = visible.entryDisplays.displayForKey(EntryDisplayKey(PatchedItemKind.Building, target))

    assert(visible.entryDisplaysIncludeDescriptions)
    assert(visible.entryDisplaysIncludeIcons)
    assertEquals(merged.description, Some("Fire station"))
    assertEquals(merged.icon.map(_.entryTgi), Some(icon.entryTgi))
    assertEquals(cache.best(None, TargetAnalysisDisplayMode.WithIcons).map(_.entryDisplaysIncludeDescriptions), Some(true))
  }

  test("icon image analysis borrows names from the names-only tier for visible rows") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val icon = ImageResourceSnapshot(
      TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x33333333),
      ResourceKind.PngImage,
      byteSize = 3,
      width = Some(44),
      height = Some(44),
      bytes = Array[Byte](1, 2, 3)
    )
    val cache =
      TargetAnalysisSessionCache.Empty
        .updated(result(None, includeIcons = false, includeDescriptions = false, entryDisplay = Some(display(target, description = None, icon = None))))
        .updated(result(None, includeIcons = true, includeDescriptions = false, includeNames = false, entryDisplay = Some(display(target, description = None, icon = Some(icon), name = None))))

    val visible = cache.visible(None).getOrElse(fail("expected visible all-entry display"))
    val merged = visible.entryDisplays.displayForKey(EntryDisplayKey(PatchedItemKind.Building, target))

    assert(visible.entryDisplaysIncludeIcons)
    assert(!visible.entryDisplaysIncludeDescriptions)
    assertEquals(merged.name, Some("Small Fire Station"))
    assertEquals(merged.icon.map(_.entryTgi), Some(icon.entryTgi))
  }

  test("merged visible analysis is identity-stable across repeated lookups") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val icon = ImageResourceSnapshot(
      TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x33333333),
      ResourceKind.PngImage,
      byteSize = 3,
      width = Some(44),
      height = Some(44),
      bytes = Array[Byte](1, 2, 3)
    )
    val cache =
      TargetAnalysisSessionCache.Empty
        .updated(result(None, includeIcons = false, includeDescriptions = false, entryDisplay = Some(display(target, description = None, icon = None))))
        .updated(result(None, includeIcons = true, includeDescriptions = false, includeNames = false, entryDisplay = Some(display(target, description = None, icon = Some(icon), name = None))))

    val first = cache.visible(None).getOrElse(fail("expected merged visible analysis"))
    val second = cache.visible(None).getOrElse(fail("expected merged visible analysis"))
    val best = cache.best(None, TargetAnalysisDisplayMode.NamesOnly).getOrElse(fail("expected merged best analysis"))

    assert(first.asInstanceOf[AnyRef] eq second.asInstanceOf[AnyRef])
    assert(first.asInstanceOf[AnyRef] eq best.asInstanceOf[AnyRef])
  }

  test("full all-entry analysis satisfies text and is preferred for visible all entries") {
    val cache =
      TargetAnalysisSessionCache.Empty
        .updated(textResult(None))
        .updated(fullResult(None))

    assert(cache.hasAllEntryText)
    assert(cache.hasAllEntryIcons)
    assertEquals(cache.visible(None).map(_.entryDisplaysIncludeIcons), Some(true))
  }

  test("scope invalidation removes every display mode for the affected scope") {
    val menuScope = Some("0x12345678")
    val cache =
      TargetAnalysisSessionCache.Empty
        .updated(textResult(None))
        .updated(namesResult(None))
        .updated(fullResult(None))
        .updated(fullResult(menuScope))

    val next = cache.withoutScopes(Set(None))

    assert(!next.hasAllEntryText)
    assert(!next.hasAllEntryIcons)
    assert(!next.hasAllEntryNames)
    assertEquals(next.visible(menuScope).map(_.parentId), Some(menuScope))
  }

  test("scope invalidation preserves display fallback only for entry rows") {
    val menuScope = Some("0x12345678")
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val cache =
      TargetAnalysisSessionCache.Empty.updated(
        result(
          menuScope,
          includeIcons = true,
          includeDescriptions = true,
          entryDisplay = Some(display(target, description = Some("Display description"), icon = None, name = Some("Resolved Name")))
        )
      )

    val next = cache.withoutScopes(Set(menuScope))

    assertEquals(next.visible(menuScope), None)
    assertEquals(next.best(menuScope, TargetAnalysisDisplayMode.NamesOnly), None)
    val rowDisplay =
      next
        .forEntryRows(menuScope, TargetAnalysisDisplayMode.NamesOnly, None)
        .getOrElse(fail("expected entry-row fallback analysis"))
        .entryDisplays
        .displayForKey(targetDisplayKey(target))
    assertEquals(rowDisplay.name, Some("Resolved Name"))
    assertEquals(rowDisplay.description, Some("Display description"))
  }

  test("full draft invalidation preserves all-entry display fallback only for entry rows") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val cache =
      TargetAnalysisSessionCache.Empty.updated(
        result(
          None,
          includeIcons = true,
          includeDescriptions = true,
          entryDisplay = Some(display(target, description = Some("Display description"), icon = None, name = Some("Resolved Name")))
        )
      )

    val next = cache.withoutAnalysesPreservingDisplayFallbacks

    assertEquals(next.visible(None), None)
    assertEquals(next.best(None, TargetAnalysisDisplayMode.NamesOnly), None)
    val rowDisplay =
      next
        .forEntryRows(None, TargetAnalysisDisplayMode.NamesOnly, None)
        .getOrElse(fail("expected all-entry display fallback for row rendering"))
        .entryDisplays
        .displayForKey(targetDisplayKey(target))
    assertEquals(rowDisplay.name, Some("Resolved Name"))
    assertEquals(rowDisplay.description, Some("Display description"))
  }

  test("all-entry row fallback retains names and icons after draft invalidation") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val icon = ImageResourceSnapshot(
      TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x33333333),
      ResourceKind.PngImage,
      byteSize = 3,
      width = Some(44),
      height = Some(44),
      bytes = Array[Byte](1, 2, 3)
    )
    val cache =
      TargetAnalysisSessionCache.Empty
        .updated(namesResult(None, Some(display(target, description = None, icon = None, name = Some("Resolved Name")))))
        .updated(result(None, includeIcons = true, includeDescriptions = false, includeNames = false, entryDisplay = Some(display(target, description = None, icon = Some(icon), name = None))))

    val next = cache.withoutAnalysesPreservingDisplayFallbacks

    assert(!next.hasAllEntryNames)
    assert(!next.hasAllEntryIcons)
    assert(next.hasAllEntryNamesForRows)
    assert(next.hasAllEntryIconsForRows)

    val rowDisplay =
      next
        .allEntryDisplayForRows(TargetAnalysisDisplayMode.IconsOnly)
        .getOrElse(fail("expected all-entry display fallback for row rendering"))
        .entryDisplays
        .displayForKey(targetDisplayKey(target))
    assertEquals(rowDisplay.name, Some("Resolved Name"))
    assertEquals(rowDisplay.icon.map(_.entryTgi), Some(icon.entryTgi))
  }

  test("entry row fallback fills display gaps without replacing fresh scope data") {
    val menuScope = Some("0x12345678")
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val fallback =
      result(
        menuScope,
        includeIcons = true,
        includeDescriptions = true,
        entryDisplay = Some(display(target, description = Some("Old description"), icon = None, name = Some("Old Name")))
      )
    val freshNames =
      result(
        menuScope,
        includeIcons = false,
        includeDescriptions = false,
        entryDisplay = Some(display(target, description = None, icon = None, name = Some("Fresh Name")))
      )
    val cache =
      TargetAnalysisSessionCache.Empty
        .updated(fallback)
        .withoutScopes(Set(menuScope))
        .updated(freshNames)

    val rowDisplay =
      cache
        .forEntryRows(menuScope, TargetAnalysisDisplayMode.TextOnly, None)
        .getOrElse(fail("expected merged entry-row fallback analysis"))
        .entryDisplays
        .displayForKey(targetDisplayKey(target))

    assertEquals(rowDisplay.name, Some("Fresh Name"))
    assertEquals(rowDisplay.description, Some("Old description"))
  }

  test("entry rows prefer cached visible display over an in-flight placeholder result") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val cached =
      namesResult(None, Some(display(target, description = None, icon = None, name = Some("Resolved Name"))))
    val inFlightPlaceholder =
      result(
        None,
        includeIcons = false,
        includeDescriptions = false,
        entryDisplay = Some(display(target, description = None, icon = None, name = None)),
        complete = false
      )
    val cache = TargetAnalysisSessionCache.Empty.updated(cached)

    val selected =
      cache
        .forEntryRows(None, TargetAnalysisDisplayMode.NamesOnly, Some(inFlightPlaceholder))
        .getOrElse(fail("expected cached entry-row analysis"))
        .entryDisplays
        .displayForKey(EntryDisplayKey(PatchedItemKind.Building, target))

    assertEquals(selected.name, Some("Resolved Name"))
  }

  test("all-entry rows borrow selected-menu icons without satisfying global icon prewarm") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val icon = ImageResourceSnapshot(
      TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x33333333),
      ResourceKind.PngImage,
      byteSize = 3,
      width = Some(44),
      height = Some(44),
      bytes = Array[Byte](1, 2, 3)
    )
    val cache =
      TargetAnalysisSessionCache.Empty
        .updated(namesResult(None, Some(display(target, description = None, icon = None, name = Some("All Entry Name")))))
        .updated(
          result(
            Some("0x12345678"),
            includeIcons = true,
            includeDescriptions = false,
            entryDisplay = Some(display(target, description = None, icon = Some(icon), name = Some("Menu Name")))
          )
        )

    assert(!cache.hasAllEntryIcons)
    assert(!cache.hasAllEntryIconsForRows)
    val strict =
      cache
        .best(None, TargetAnalysisDisplayMode.NamesOnly)
        .getOrElse(fail("expected strict all-entry names"))
        .entryDisplays
        .displayForKey(targetDisplayKey(target))
    val rowDisplay =
      cache
        .allEntryDisplayForRows(TargetAnalysisDisplayMode.NamesOnly)
        .getOrElse(fail("expected all-entry row display"))
        .entryDisplays
        .displayForKey(targetDisplayKey(target))

    assertEquals(strict.name, Some("All Entry Name"))
    assertEquals(strict.icon, None)
    assertEquals(rowDisplay.name, Some("All Entry Name"))
    assertEquals(rowDisplay.icon.map(_.entryTgi), Some(icon.entryTgi))
  }

  test("all-entry rows do not use selected-menu data as the only row source") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val cache =
      TargetAnalysisSessionCache.Empty.updated(
        result(
          Some("0x12345678"),
          includeIcons = true,
          includeDescriptions = true,
          entryDisplay = Some(display(target, description = Some("Menu description"), icon = None, name = Some("Menu Name")))
        )
      )

    assertEquals(cache.allEntryDisplayForRows(TargetAnalysisDisplayMode.NamesOnly), None)
  }

  test("entry rows keep a stronger current analysis when it beats cached visible data") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val cache =
      TargetAnalysisSessionCache.Empty.updated(
        namesResult(None, Some(display(target, description = None, icon = None, name = Some("Cached Name"))))
      )
    val current =
      fullResult(None).copy(
        entryDisplays = EntryDisplayResolution(
          Map(targetDisplayKey(target) -> display(target, description = Some("Current Description"), icon = None, name = Some("Current Name"))),
          Vector.empty
        )
      )

    val selected =
      cache
        .forEntryRows(None, TargetAnalysisDisplayMode.NamesOnly, Some(current))
        .getOrElse(fail("expected entry-row analysis"))
        .entryDisplays
        .displayForKey(targetDisplayKey(target))

    assertEquals(selected.name, Some("Current Name"))
    assertEquals(selected.description, Some("Current Description"))
  }

  test("candidate-limited all-entry analysis remains transient cache coverage") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val candidate =
      namesResult(None, Some(display(target, description = None, icon = None, name = Some("Candidate Name")))).copy(
        scopeCoverage = TargetAnalysisScopeCoverage.CandidateTargets(Set(target))
      )
    val cache = TargetAnalysisSessionCache.Empty.updated(candidate)

    assertEquals(cache.best(None, TargetAnalysisDisplayMode.NamesOnly), None)
    assert(!cache.hasAllEntryNames)
    assert(!cache.hasAllEntryNamesForRows)

    val currentRow =
      cache
        .forEntryRows(None, TargetAnalysisDisplayMode.NamesOnly, Some(candidate))
        .getOrElse(fail("expected transient candidate result to be usable while current"))
        .entryDisplays
        .displayForKey(targetDisplayKey(target))

    assertEquals(currentRow.name, Some("Candidate Name"))
  }

  private def namesResult(parentId: Option[String], entryDisplay: Option[EntryDisplay] = None): TargetAnalysisResult =
    result(parentId, includeIcons = false, includeDescriptions = false, entryDisplay = entryDisplay)

  private def textResult(parentId: Option[String]): TargetAnalysisResult =
    result(parentId, includeIcons = false, includeDescriptions = true)

  private def fullResult(parentId: Option[String]): TargetAnalysisResult =
    result(parentId, includeIcons = true, includeDescriptions = true)

  private def result(
      parentId: Option[String],
      includeIcons: Boolean,
      includeDescriptions: Boolean,
      includeNames: Boolean = true,
      entryDisplay: Option[EntryDisplay] = None,
      complete: Boolean = true
  ): TargetAnalysisResult =
    TargetAnalysisResult(
      parentId = parentId,
      resolution = PatchTargetResolution(Vector.empty, Vector.empty),
      entryDisplays = EntryDisplayResolution(entryDisplay.map(display => display.key -> display).toMap, Vector.empty),
      vanillaEntries = VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty),
      suppressedVanillaEntries = VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty),
      floraCycleIndex = FloraCycleIndex.Empty,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty,
      diagnostics = Vector.empty,
      elapsed = Duration.Zero,
      message = "test",
      complete = complete,
      entryDisplaysIncludeNames = includeNames,
      entryDisplaysIncludeIcons = includeIcons,
      entryDisplaysIncludeDescriptions = includeDescriptions
    )

  private def display(
      target: TgiKey,
      description: Option[String],
      icon: Option[ImageResourceSnapshot],
      name: Option[String] = Some("Small Fire Station")
  ): EntryDisplay =
    val key = targetDisplayKey(target)
    EntryDisplay(
      key = key,
      name = name,
      description = description,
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

  private def targetDisplayKey(target: TgiKey): EntryDisplayKey =
    EntryDisplayKey(PatchedItemKind.Building, target)
end TargetAnalysisSessionCacheSuite
