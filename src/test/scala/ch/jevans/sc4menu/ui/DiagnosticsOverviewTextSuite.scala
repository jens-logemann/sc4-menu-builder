package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{EntryDisplayResourceCacheStats, MenuTreeEntryCounts, MenuTreeEntrySummary}

class DiagnosticsOverviewTextSuite extends munit.FunSuite:
  test("runtime tree summary distinguishes loading, not loaded, and populated states") {
    assertEquals(DiagnosticsOverviewText.treeSummaryText(None, loading = true), "loading")
    assertEquals(DiagnosticsOverviewText.treeSummaryText(None, loading = false), "not loaded")

    val summary =
      MenuTreeEntrySummary(
        Map(
          "0xAAAA0001" -> MenuTreeEntryCounts(totalEntries = 4, installedEntries = 3),
          "0xBBBB0002" -> MenuTreeEntryCounts(totalEntries = 2, installedEntries = 1)
        )
      )

    assertEquals(
      DiagnosticsOverviewText.treeSummaryText(Some(summary), loading = false),
      "2 menus, 6 entries, 4 installed"
    )
  }

  test("entry display resource stats report loaded cache activity") {
    assertEquals(
      DiagnosticsOverviewText.resourceStatsText(EntryDisplayResourceCacheStats()),
      "not used yet"
    )

    assertEquals(
      DiagnosticsOverviewText.resourceStatsText(
        EntryDisplayResourceCacheStats(
          targetedLTextHits = 3,
          targetedTextAndImageReads = 2,
          targetedImageReads = 1,
          exemplarHits = 4
        )
      ),
      "3 reads, 7 cache hits"
    )
  }

  test("cache lines clarify runtime-sensitive cache layers") {
    val treeLayer = ch.jevans.sc4menu.cache.CacheLayerStatus("Tree entry summary", java.nio.file.Path.of("tree"), 1, 512)
    val displayLayer = ch.jevans.sc4menu.cache.CacheLayerStatus("Entry display resources", java.nio.file.Path.of("display"), 2, 2048)
    val nameSearchLayer =
      ch.jevans.sc4menu.cache.CacheLayerStatus("Entry display-name search", java.nio.file.Path.of("display-names"), 1, 128)

    assertEquals(DiagnosticsOverviewText.cacheLayerLine(treeLayer), "Tree entry summary cache: 1 files, 512 B")
    assertEquals(DiagnosticsOverviewText.cacheLayerLine(displayLayer), "Entry display resources cache: 2 files, 2.0 KiB")
    assertEquals(DiagnosticsOverviewText.cacheLayerLine(nameSearchLayer), "Entry display-name search cache: 1 files, 128 B")
  }
end DiagnosticsOverviewTextSuite
