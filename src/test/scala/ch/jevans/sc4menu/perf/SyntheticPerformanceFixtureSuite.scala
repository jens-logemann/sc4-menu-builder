package ch.jevans.sc4menu.perf

import ch.jevans.sc4menu.dbpf.{DbpfIndexReader, DbpfPackageIndexer}
import ch.jevans.sc4menu.menu.SubmenuPackageDiscovery
import ch.jevans.sc4menu.model.{ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.perf.{SyntheticPerformanceFixture, SyntheticPerformanceFixtureOptions}
import ch.jevans.sc4menu.scan.{PluginFileState, PluginScanner}

import java.nio.file.Files

class SyntheticPerformanceFixtureSuite extends munit.FunSuite:
  test("creates a deterministic mini SC4 corpus for performance checks") {
    val root = Files.createTempDirectory("sc4-synthetic-performance-fixture")
    val fixture =
      SyntheticPerformanceFixture
        .create(SyntheticPerformanceFixtureOptions(root, packageCount = 2, entriesPerPackage = 3, menuCount = 2))
        .fold(fail(_), identity)

    assert(Files.exists(fixture.pluginsFolder))
    assert(Files.exists(fixture.gameDataFolder.resolve("SimCity_1.dat")))
    assert(Files.exists(fixture.localeDatFile))
    assert(Files.exists(fixture.outputFolder))
    assertEquals(fixture.pluginPackages, 3)
    assertEquals(fixture.buildingEntries, 6)
    assertEquals(fixture.submenuButtons, 2)

    val scan = PluginScanner().scan(fixture.pluginsFolder, includeDisabled = true)
    assertEquals(scan.diagnostics, Vector.empty)
    assertEquals(scan.files.size, 3)

    val index = DbpfPackageIndexer().index(scan.files, includeDisabled = true)
    assertEquals(index.packages.size, 3)
    assert(index.count(ResourceKind.Exemplar) >= 8)
    assert(index.count(ResourceKind.LText) >= 16)
    assert(index.count(ResourceKind.PngImage) >= 8)

    val facts = index.packages.map(SubmenuPackageDiscovery.discover)
    assertEquals(facts.map(_.submenuButtonCount).sum, 2)

    val firstBuildingPackage = scan.files.find(_.relativePath.toString.contains("synthetic-buildings")).get
    val snapshots =
      DbpfIndexReader
        .readExemplarSnapshots(firstBuildingPackage.path, Set(Sc4SubmenuProperties.BuildingSubmenus, Sc4SubmenuProperties.UserVisibleNameKey))
        .fold(diagnostic => fail(diagnostic.message), identity)
    assertEquals(snapshots.size, 3)
    assert(snapshots.forall(_.hasProperty(Sc4SubmenuProperties.BuildingSubmenus)))
    assert(snapshots.forall(_.hasProperty(Sc4SubmenuProperties.UserVisibleNameKey)))
  }

  test("refuses to overwrite a non-empty fixture root") {
    val root = Files.createTempDirectory("sc4-synthetic-performance-fixture")
    Files.writeString(root.resolve("existing.txt"), "keep me")

    val result = SyntheticPerformanceFixture.create(SyntheticPerformanceFixtureOptions(root))
    assert(result.isLeft)
  }

  test("can add messy packages for expanded performance coverage") {
    val root = Files.createTempDirectory("sc4-synthetic-performance-fixture")
    val fixture =
      SyntheticPerformanceFixture
        .create(SyntheticPerformanceFixtureOptions(root, packageCount = 2, entriesPerPackage = 3, menuCount = 2, includeMessyCases = true))
        .fold(fail(_), identity)

    assertEquals(fixture.pluginPackages, 10)
    assertEquals(fixture.buildingEntries, 10)
    assertEquals(fixture.submenuButtons, 2)
    assertEquals(fixture.overrideEntries, 1)
    assertEquals(fixture.inheritedEntries, 1)
    assertEquals(fixture.splitResourceEntries, 1)
    assertEquals(fixture.disabledPackages, 1)
    assertEquals(fixture.corruptPackages, 1)
    assertEquals(fixture.notInstalledPatchTargets, 1)

    val scan = PluginScanner().scan(fixture.pluginsFolder, includeDisabled = true)
    assertEquals(scan.diagnostics, Vector.empty)
    assertEquals(scan.files.size, 10)
    assert(scan.files.exists(file => file.state == PluginFileState.Disabled && file.relativePath.toString.endsWith(".dat.disabled")))
    assert(scan.files.exists(_.relativePath.toString.contains("synthetic-corrupt.dat")))
    assert(scan.files.exists(_.relativePath.toString.contains("synthetic-split-resources.dat")))

    val index = DbpfPackageIndexer().index(scan.files, includeDisabled = true)
    assertEquals(index.packages.size, 9)
    assert(index.diagnostics.exists(_.path.exists(_.getFileName.toString == "synthetic-corrupt.dat")))
    assert(index.count(ResourceKind.Exemplar) >= 12)
    assert(index.count(ResourceKind.Cohort) >= 2)
    assert(index.count(ResourceKind.LText) >= 24)
    assert(index.count(ResourceKind.PngImage) >= 12)

    val firstBaseTgi = TgiKey(TgiKey.ExemplarType, 0x61000000, 0x71000000)
    assertEquals(index.packages.flatMap(_.index.entries).count(_.tgi == firstBaseTgi), 2)

    val facts = index.packages.map(SubmenuPackageDiscovery.discover)
    assertEquals(facts.map(_.submenuButtonCount).sum, 2)
    assertEquals(facts.map(_.patchCohortCount).sum, 1)
  }
