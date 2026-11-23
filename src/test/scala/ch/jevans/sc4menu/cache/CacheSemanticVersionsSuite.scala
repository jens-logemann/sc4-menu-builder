package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.cache.{
  CacheSemanticVersions,
  EntryDisplayNameSearchStore,
  EntryDisplayResourceStore,
  EntryRowSearchStore,
  PluginMenuMetadataBundleCache,
  PluginVanillaGraphCache,
  StartupMenuGraphCache,
  TreeEntrySummaryCache
}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.Path

class CacheSemanticVersionsSuite extends munit.FunSuite:
  test("derived cache dependency chains include lower-layer semantics") {
    val metadata = CacheSemanticVersions.PluginMetadataBundleDependencies.toSet
    val startup = CacheSemanticVersions.StartupMenuGraphDependencies.toSet
    val graph = CacheSemanticVersions.PluginVanillaGraphDependencies.toSet
    val treeSummary = CacheSemanticVersions.TreeEntrySummaryDependencies.toSet

    assert(metadata.contains(CacheSemanticVersions.ExemplarSnapshotProperties))
    assert(metadata.contains(CacheSemanticVersions.PluginLoadOrder))
    assert(metadata.subsetOf(startup))
    assert(metadata.subsetOf(graph))
    assert(graph.subsetOf(treeSummary))
    assert(startup.contains(CacheSemanticVersions.StartupMenuGraph))
    assert(CacheSemanticVersions.ButtonResourceDependencies.toSet.subsetOf(startup))
    assertEquals(CacheSemanticVersions.ButtonResourceDependencies, CacheSemanticVersions.EntryDisplayResourceDependencies)
    assert(graph.contains(CacheSemanticVersions.VanillaPlacementRules))
    assert(graph.contains(CacheSemanticVersions.DisplaySnapshotBinding))
    assert(treeSummary.contains(CacheSemanticVersions.TreeEntrySummaryRules))
    assertEquals(
      CacheSemanticVersions.EntryDisplayResourceDependencies,
      Vector(CacheSemanticVersions.ExemplarSnapshotProperties, CacheSemanticVersions.EntryDisplayResourceSelection)
    )
    assert(CacheSemanticVersions.EntryDisplayResourceDependencies.toSet.subsetOf(CacheSemanticVersions.EntryDisplayNameSearchDependencies.toSet))
    assert(CacheSemanticVersions.EntryDisplayNameSearchDependencies.contains(CacheSemanticVersions.EntryDisplayNameSearch))
    assertEquals(CacheSemanticVersions.EntryRowSearchStableDependencies, CacheSemanticVersions.EntryDisplayNameSearchDependencies)
    assert(CacheSemanticVersions.EntryDisplayNameSearchDependencies.toSet.subsetOf(CacheSemanticVersions.EntryRowSnapshotDependencies.toSet))
    assert(CacheSemanticVersions.EntryRowSnapshotDependencies.contains(CacheSemanticVersions.EntryRowSearch))
    assert(!CacheSemanticVersions.EntryRowSearchStableDependencies.contains(CacheSemanticVersions.EntryRowSearch))
    assertEquals(CacheSemanticVersions.EntryRowSearchDependencies, CacheSemanticVersions.EntryRowSnapshotDependencies)
  }

  test("layer fingerprints are separated by semantic dependencies") {
    val files = Vector(pluginFile("sample.dat"))

    val metadata =
      PluginMenuMetadataBundleCache.fingerprint(files, includeDisabled = false)
    val startup =
      StartupMenuGraphCache.fingerprint(files, includeDisabled = false)
    val graph =
      PluginVanillaGraphCache.fingerprint(files, includeDisabled = false, coreFiles = Vector.empty, localeFiles = Vector.empty)
    val tree =
      TreeEntrySummaryCache.fingerprint(
        includeDisabled = false,
        pluginFiles = files,
        coreFiles = Vector.empty,
        localeFiles = Vector.empty,
        operations = Vector.empty
      )

    assertNotEquals(startup, metadata)
    assertNotEquals(graph, metadata)
    assertNotEquals(tree, metadata)
    assertNotEquals(graph, startup)
    assertNotEquals(tree, graph)
  }

  test("public cache versions point at the central semantic contracts") {
    assertEquals(PluginVanillaGraphCache.RulesVersion, CacheSemanticVersions.VanillaPlacementRules.value)
    assertEquals(EntryDisplayResourceStore.Version, 6)
    assertEquals(EntryDisplayResourceStore.DefaultRoot.getFileName.toString, "entry-display-resources-v3")
    assertEquals(EntryDisplayNameSearchStore.Version, 1)
    assertEquals(EntryDisplayNameSearchStore.DefaultPath.getFileName.toString, "entry-display-name-search-v1.bin")
    assertEquals(EntryRowSearchStore.Version, 5)
    assertEquals(EntryRowSearchStore.DefaultPath.getFileName.toString, "entry-row-search-v5.bin")
  }

  private def pluginFile(relative: String): PluginFile =
    PluginFile(
      path = Path.of("/plugins").resolve(relative),
      relativePath = Path.of(relative),
      kind = PluginFileKind.Dat,
      state = PluginFileState.Enabled,
      sizeBytes = 42L,
      modifiedMillis = 1234L
    )
end CacheSemanticVersionsSuite
