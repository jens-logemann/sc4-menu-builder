package ch.jevans.sc4menu.workspace

import ch.jevans.sc4menu.dbpf.{DbpfIndex, DbpfPackageIndex, DbpfPropertyValue, ExemplarPropertySnapshot}
import ch.jevans.sc4menu.model.{ExemplarTypes, Hex, Sc4SubmenuProperties, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}
import ch.jevans.sc4menu.workspace.{PluginMenuMetadataAnalysis, PluginMenuMetadataSource}

import java.nio.file.Path
import java.util.concurrent.CancellationException

class PluginMenuMetadataAnalysisSuite extends munit.FunSuite:
  test("lazy metadata source remains unloaded when cooperative cancellation is requested") {
    val source =
      PluginMenuMetadataSource.lazyFromStartupGraph(
        pluginFiles = Vector.empty,
        includeDisabled = true,
        pluginPackageCountValue = 0,
        initialDiagnostics = Vector.empty
      )

    intercept[CancellationException] {
      source.load(_ => (), () => throw CancellationException("yield to foreground"))
    }

    assert(!source.isLoaded)
  }

  test("derives submenu buttons from cached metadata regardless of folder name") {
    val packageIndex = dbpfPackage("610-safety/fire-station-menu.dat")
    val snapshot =
      ExemplarPropertySnapshot(
        entryTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x12345678),
        isCohort = false,
        parent = TgiKey.DbdfDirectory,
        properties = Map(
          Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.MiscCatalog)),
          Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000001"),
          Sc4SubmenuProperties.ItemButtonId -> DbpfPropertyValue.Single("0x12345678"),
          Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single(Hex.u32(TopLevelMenuIds.Fire))
        )
      )

    val facts = PluginMenuMetadataAnalysis.menuFacts(Vector(packageIndex -> Vector(snapshot)))

    assertEquals(facts.map(_.packageIndex.file.relativePath.toString), Vector("610-safety/fire-station-menu.dat"))
    assertEquals(facts.flatMap(_.submenuButtons).flatMap(_.buttonId), Vector("0x12345678"))
  }

  test("drops packages without submenu buttons or patch cohorts from topology facts") {
    val packageIndex = dbpfPackage("610-safety/plain-fire-station.dat")
    val snapshot =
      ExemplarPropertySnapshot(
        entryTgi = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0x03100000),
        isCohort = false,
        parent = TgiKey.DbdfDirectory,
        properties = Map(
          Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
          Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x03100000")
        )
      )

    assertEquals(PluginMenuMetadataAnalysis.menuFacts(Vector(packageIndex -> Vector(snapshot))), Vector.empty)
  }

  private def dbpfPackage(relativePath: String): DbpfPackageIndex =
    DbpfPackageIndex(
      PluginFile(
        path = Path.of("/plugins").resolve(relativePath),
        relativePath = Path.of(relativePath),
        kind = PluginFileKind.Dat,
        state = PluginFileState.Enabled,
        sizeBytes = 1,
        modifiedMillis = 1
      ),
      DbpfIndex(Vector.empty)
    )
end PluginMenuMetadataAnalysisSuite
