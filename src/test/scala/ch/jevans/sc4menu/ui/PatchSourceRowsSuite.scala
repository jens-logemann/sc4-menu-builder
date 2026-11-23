package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{PluginDirectoryCacheStats, PluginExemplarMetadataCacheStats}
import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.dbpf.{DbpfIndex, DbpfPackageIndex, DbpfPackageIndexResult, DbpfPropertyValue, ExemplarPropertySnapshot, TgiIndex}
import ch.jevans.sc4menu.menu.{
  ButtonIconResolution,
  ButtonResourceResolution,
  CoreMenuIconResolution,
  FloraCycleIndex,
  MenuAssignmentIndex,
  MenuTopology,
  SubmenuPackageDiscovery,
  SubmenuPackageFacts
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState, PluginScanResult}
import ch.jevans.sc4menu.ui.PatchSourceRows
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginMenuMetadataAnalysis, PluginMenuMetadataSource}

import java.nio.file.Path
import scala.concurrent.duration.Duration

class PatchSourceRowsSuite extends munit.FunSuite:
  test("rows use effective assignments for contents and mark overridden source files as non-effective") {
    val earlier =
      patchFact(
        path = "400-industrial/package/submenus/patches/source.dat",
        parentId = "0x11111111",
        cohortIid = 0x00000001
      )
    val later =
      patchFact(
        path = "899-submenus/user/patches/source.dat",
        parentId = "0x22222222",
        cohortIid = 0x00000002
      )
    val rows = PatchSourceRows.build(
      value = snapshot(Vector(earlier, later)),
      parentLabel = {
        case "0x11111111" => "Earlier Menu"
        case "0x22222222" => "Later Menu"
        case other        => other
      },
      absoluteFile = relative => Some(Path.of("/plugins").resolve(relative))
    )

    val earlierRow = rows.find(_.file == earlier.packageIndex.file.relativePath).get
    val laterRow = rows.find(_.file == later.packageIndex.file.relativePath).get

    assert(!earlierRow.hasEffectiveMenuAssignments)
    assertEquals(earlierRow.declaredAssignmentCount, 1)
    assertEquals(earlierRow.overriddenAssignmentCount, 1)
    assertEquals(earlierRow.assignmentSummary, "No active menu assignments")
    assertEquals(earlierRow.contentFilter, None)
    assert(laterRow.hasEffectiveMenuAssignments)
    assertEquals(laterRow.assignmentSummary, "1 building entry -> Later Menu")
    assertEquals(laterRow.contentFilter.map(_.parentIds), Some(Set("0x22222222")))
  }

  private def patchFact(path: String, parentId: String, cohortIid: Int): SubmenuPackageFacts =
    val relativePath = Path.of(path)
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, cohortIid),
      isCohort = true,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(Vector("0xCF94DBB8", "0x0FA34506")),
        Sc4SubmenuProperties.BuildingSubmenus -> DbpfPropertyValue.Multi(Vector(parentId))
      )
    )
    SubmenuPackageDiscovery.fromSnapshots(
      packageIndex = DbpfPackageIndex(
        PluginFile(relativePath, relativePath, PluginFileKind.Dat, PluginFileState.Enabled, 0, 0),
        DbpfIndex(Vector.empty)
      ),
      snapshots = Vector(snapshot)
    )

  private def snapshot(facts: Vector[SubmenuPackageFacts]): MenuBuilderSnapshot =
    val emptyIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty)
    val emptyScan = PluginScanResult(Vector.empty, Vector.empty)
    val metadata = PluginMenuMetadataAnalysis(
      pluginIndex = emptyIndex,
      pluginTgiIndex = TgiIndex.Empty,
      packageSnapshots = Vector.empty,
      menuPackageIndex = emptyIndex,
      menuTgiIndex = TgiIndex.Empty,
      submenuFacts = facts,
      floraCycleIndex = FloraCycleIndex.Empty,
      directoryStats = PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
      exemplarStats = PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0),
      diagnostics = Vector.empty,
      elapsed = Duration.Zero
    )
    MenuBuilderSnapshot(
      config = AppConfig.Default,
      coreGameScan = emptyScan,
      localeScan = emptyScan,
      coreMenuIconIndex = emptyIndex,
      coreMenuIcons = CoreMenuIconResolution(Map.empty, Map.empty, Vector.empty),
      pluginsScan = emptyScan,
      menuMetadataSource = PluginMenuMetadataSource.eager(metadata),
      submenuIndex = emptyIndex,
      submenuTgiIndex = TgiIndex.Empty,
      submenuFacts = facts,
      buttonTexts = ButtonResourceResolution(Vector.empty, Vector.empty),
      buttonIcons = ButtonIconResolution(Vector.empty, Vector.empty),
      assignmentIndex = MenuAssignmentIndex.fromFacts(facts),
      canonicalTree = None,
      topology = MenuTopology(Vector.empty, Map.empty, Map.empty, Vector.empty, Vector.empty),
      elapsed = Duration.Zero
    )
end PatchSourceRowsSuite
