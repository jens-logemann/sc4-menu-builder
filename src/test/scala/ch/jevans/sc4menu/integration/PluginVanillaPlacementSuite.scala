package ch.jevans.sc4menu.integration

import ch.jevans.sc4menu.testing.LocalTestPaths

import ch.jevans.sc4menu.dbpf.{DbpfIndexReader, DbpfPackageIndexer, TgiIndex}
import ch.jevans.sc4menu.menu.{CatalogLotBindingIndex, PatchedItemKind, VanillaMenuEntryIndexer}
import ch.jevans.sc4menu.model.{Hex, StandardSubmenuIds, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.{Files, Path}

class PluginVanillaPlacementSuite extends munit.FunSuite:
  test("detects Pyrmont Fire Station as a vanilla Fire building when the local sample is available") {
    val sample = LocalTestPaths.plugin(
      "610-safety/mattb325.pyrmont-fire-station.standard.1.0.sc4pac/CV2x2_mattb325_Pyrmont_Fire_Station_730542e8.SC4Lot"
    )

    if !Files.exists(sample) then
      println(s"Skipping local plugin placement integration test; missing $sample")
    else
      val snapshots =
        DbpfIndexReader.readExemplarSnapshots(sample, VanillaMenuEntryIndexer.InterestingProperties).fold(
          diagnostic => fail(diagnostic.message),
          identity
        )
      val entries =
        VanillaMenuEntryIndexer.entriesFromSnapshots(
          sourcePath = sample,
          sourceFile = sample.getFileName,
          sourceState = PluginFileState.Enabled,
          snapshots = snapshots,
          isEffective = _ => true
        ).collect { case VanillaMenuEntryIndexer.EntryState.Active(entry) => entry }

      val fireEntries = entries.filter(_.parentId == Hex.u32(TopLevelMenuIds.Fire))
      assertEquals(fireEntries.size, 1)
      assertEquals(fireEntries.head.itemKind, PatchedItemKind.Building)
      assertEquals(fireEntries.head.placement.sourceValue, "0x00001502")
  }

  test("classifies the CAM Small Fire Station blocker through the effective lot binding when local files are available") {
    val camRoot = LocalTestPaths.plugin(
      "900-overrides/cam.colossus-addon-mod-core-experimental.4032.0801.sc4pac/2 CAM Building"
    )
    val blocker = camRoot.resolve("CAM_Maxis_Buildings_Blocker.dat")
    val fireBuildings = camRoot.resolve("CAM_Police_Fire_Buildings.dat")

    if !Files.exists(blocker) || !Files.exists(fireBuildings) then
      println(s"Skipping local CAM blocker integration test; missing $camRoot")
    else
      val files = Vector(blocker, fireBuildings).map(pluginFile)
      val index = DbpfPackageIndexer().index(files, includeDisabled = true)
      val tgiIndex = TgiIndex.fromPackages(index.packages)
      val packageSnapshots =
        index.packages.map { packageIndex =>
          val snapshots =
            DbpfIndexReader.readExemplarSnapshots(packageIndex.file.path, VanillaMenuEntryIndexer.InterestingProperties).fold(
              diagnostic => fail(diagnostic.message),
              identity
            )
          packageIndex -> snapshots
        }
      val lotBindingIndex = CatalogLotBindingIndex.fromSnapshots(packageSnapshots, tgiIndex)
      val vanillaEntries = VanillaMenuEntryIndexer().indexSnapshots(packageSnapshots, tgiIndex, lotBindingIndex)

      val blockerTgi = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0x03100000)
      val replacementTgi = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0x640875ee)
      assert(vanillaEntries.blockedEntries.exists(_.targetTgi == blockerTgi))
      assert(vanillaEntries.entries.exists(_.targetTgi == replacementTgi))
  }

  test("keeps the PEG CDK3 Seaport Bus Stop Water Transit catalog alias active when local files are available") {
    val root = LocalTestPaths.plugin("700-transit/peg.cdk3-sp-dock-bus-stop.1.0.0.sc4pac")
    val busStop = root.resolve("PEG-CDK3-SP_Dock-BusStop.dat")
    val waterTransitAlias = root.resolve("PEG-CDK3-SP_Dock-BusStop_WT-IconDupe.dat")

    if !Files.exists(busStop) || !Files.exists(waterTransitAlias) then
      println(s"Skipping local PEG CDK3 bus stop integration test; missing $root")
    else
      val files = Vector(busStop, waterTransitAlias).map(pluginFile)
      val index = DbpfPackageIndexer().index(files, includeDisabled = true)
      val tgiIndex = TgiIndex.fromPackages(index.packages)
      val packageSnapshots =
        index.packages.map { packageIndex =>
          val snapshots =
            DbpfIndexReader.readExemplarSnapshots(packageIndex.file.path, VanillaMenuEntryIndexer.InterestingProperties).fold(
              diagnostic => fail(diagnostic.message),
              identity
            )
          packageIndex -> snapshots
        }
      val lotBindingIndex = CatalogLotBindingIndex.fromSnapshots(packageSnapshots, tgiIndex)
      val vanillaEntries = VanillaMenuEntryIndexer().indexSnapshots(packageSnapshots, tgiIndex, lotBindingIndex)

      val aliasTgi = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0xe4b460f9)
      assert(vanillaEntries.entries.exists(entry => entry.targetTgi == aliasTgi && entry.parentId == Hex.u32(TopLevelMenuIds.WaterTransit)))
      assert(!vanillaEntries.blockedEntries.exists(_.targetTgi == aliasTgi))
  }

  test("detects local ploppable farm landmarks as DLL implicit Ploppable Farms entries when available") {
    val samples =
      Vector(
        LocalTestPaths.plugin(
          "410-agriculture/simmer2.brooks-farm-feed.2.0.0.sc4pac/SM2 Brooks Farm Feed/PLOP_4x5_SM2 Brooks Farm Feed_7d8cd192.SC4Lot"
        ),
        LocalTestPaths.plugin("410-agriculture/peg.chicken-ranch.1.1-1.sc4pac/PEG_Chicken Ranch_205.dat")
      )

    if samples.exists(path => !Files.exists(path)) then
      println(s"Skipping local ploppable farms integration test; missing one of ${samples.mkString(", ")}")
    else
      val entries =
        samples.flatMap { sample =>
          val snapshots =
            DbpfIndexReader.readExemplarSnapshots(sample, VanillaMenuEntryIndexer.InterestingProperties).fold(
              diagnostic => fail(diagnostic.message),
              identity
            )
          VanillaMenuEntryIndexer.entriesFromSnapshots(
            sourcePath = sample,
            sourceFile = sample.getFileName,
            sourceState = PluginFileState.Enabled,
            snapshots = snapshots,
            isEffective = _ => true
          ).collect { case VanillaMenuEntryIndexer.EntryState.Active(entry) => entry }
        }

      val farmEntries = entries.filter(_.parentId == Hex.u32(StandardSubmenuIds.PloppableFarms))
      assertEquals(farmEntries.map(_.itemKind).distinct, Vector(PatchedItemKind.Building))
      assertEquals(farmEntries.map(_.targetTgi).toSet.size, 2)
      assert(farmEntries.forall(_.sourceLabel == "implicit submenu category"))
  }

  test("does not use Capacity Satisfied payload to force local mixed commercial buildings into CS$") {
    val sample = LocalTestPaths.plugin(
      "200-residential/mattb325.lansdowne-terrace.standard.1.2-1.sc4pac/Mattb325_Lansdowne_Terrace_53a4a269.SC4Lot"
    )

    if !Files.exists(sample) then
      println(s"Skipping local mixed commercial placement integration test; missing $sample")
    else
      val snapshots =
        DbpfIndexReader.readExemplarSnapshots(sample, VanillaMenuEntryIndexer.InterestingProperties).fold(
          diagnostic => fail(diagnostic.message),
          identity
        )
      val entries =
        VanillaMenuEntryIndexer.entriesFromSnapshots(
          sourcePath = sample,
          sourceFile = sample.getFileName,
          sourceState = PluginFileState.Enabled,
          snapshots = snapshots,
          isEffective = _ => true
        ).collect { case VanillaMenuEntryIndexer.EntryState.Active(entry) => entry }

      assert(!entries.exists(_.parentId == Hex.u32(StandardSubmenuIds.PloppableCsLow)))
      assert(entries.exists(_.parentId == Hex.u32(StandardSubmenuIds.PloppableCsMedium)))
  }

  private def pluginFile(path: Path): PluginFile =
    PluginFile(
      path = path,
      relativePath = path.getFileName,
      kind = PluginFileKind.Dat,
      state = PluginFileState.Enabled,
      sizeBytes = Files.size(path),
      modifiedMillis = Files.getLastModifiedTime(path).toMillis
    )
end PluginVanillaPlacementSuite
