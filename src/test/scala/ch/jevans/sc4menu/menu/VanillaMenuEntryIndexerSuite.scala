package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfEntryRef, DbpfIndex, DbpfPackageIndex, DbpfPropertyValue, ExemplarPropertySnapshot, TgiIndex}
import ch.jevans.sc4menu.menu.{
  CatalogLotBindingIndex,
  EntryBlockedReason,
  PatchedItemKind,
  VanillaMenuEntryIndexer,
  VanillaMenuPlacementSource
}
import ch.jevans.sc4menu.model.{ExemplarTypes, Hex, ItemButtonClass, OccupantGroupIds, ResourceKind, Sc4SubmenuProperties, StandardSubmenuIds, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.Path

class VanillaMenuEntryIndexerSuite extends munit.FunSuite:
  test("collects effective vanilla placements from non-cohort exemplars") {
    val tgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val snapshot = exemplar(
      tgi,
      Map(
        Sc4SubmenuProperties.ItemSubmenu -> DbpfPropertyValue.Single(Hex.u32(TopLevelMenuIds.Rail))
      )
    )

    val result =
      VanillaMenuEntryIndexer.entriesFromSnapshots(
        sourcePath = Path.of("test.dat"),
        sourceFile = Path.of("Plugins/item.dat"),
        sourceState = PluginFileState.Enabled,
        snapshots = Vector(snapshot),
        isEffective = _ => true
      )

    val active = result.collect { case VanillaMenuEntryIndexer.EntryState.Active(entry) => entry }
    assertEquals(active.size, 1)
    assertEquals(active.head.parentId, Hex.u32(TopLevelMenuIds.Rail))
    assertEquals(active.head.placement.source, VanillaMenuPlacementSource.ItemSubmenu)
    assertEquals(active.head.itemKind, PatchedItemKind.Unknown)
    assertEquals(active.head.targetTgi, tgi)
  }

  test("classifies core tool catalog group entries as network menu items") {
    val tgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x00000020)
    val snapshot = exemplar(
      tgi,
      Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.MiscCatalog)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x8A3ED771"),
        Sc4SubmenuProperties.ItemButtonId -> DbpfPropertyValue.Single("0x8C329937"),
        Sc4SubmenuProperties.RoadToolCatalogGroup -> DbpfPropertyValue.Single("0x00000000")
      )
    )

    val result =
      VanillaMenuEntryIndexer.entriesFromSnapshots(
        sourcePath = Path.of("SimCity_1.dat"),
        sourceFile = Path.of("SimCity_1.dat"),
        sourceState = PluginFileState.Enabled,
        snapshots = Vector(snapshot),
        isEffective = _.entryTgi == tgi
      )

    val active = result.collect { case VanillaMenuEntryIndexer.EntryState.Active(entry) => entry }
    assertEquals(active.map(_.parentId), Vector(Hex.u32(TopLevelMenuIds.Road)))
    assertEquals(active.map(_.itemKind), Vector(PatchedItemKind.Network))
    assertEquals(active.map(_.sourcePropertyId), Vector(Sc4SubmenuProperties.RoadToolCatalogGroup))
  }

  test("classifies DLL implicit RCI submenu entries as building menu items") {
    val tgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val snapshot = exemplar(
      tgi,
      Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x7D8CD192"),
        Sc4SubmenuProperties.LotResourceKey -> DbpfPropertyValue.Single("0x7D8CD192"),
        Sc4SubmenuProperties.CapacitySatisfied -> DbpfPropertyValue.Multi(Vector("0x00004100", "0x00000030")),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(
          Vector(Hex.u32(OccupantGroupIds.Landmark), Hex.u32(OccupantGroupIds.IndustrialAgriculture))
        )
      )
    )

    val result =
      VanillaMenuEntryIndexer.entriesFromSnapshots(
        sourcePath = Path.of("farm.SC4Lot"),
        sourceFile = Path.of("farm.SC4Lot"),
        sourceState = PluginFileState.Enabled,
        snapshots = Vector(snapshot),
        isEffective = _ => true
      )

    val active = result.collect { case VanillaMenuEntryIndexer.EntryState.Active(entry) => entry }
    assertEquals(active.map(_.parentId), Vector(Hex.u32(StandardSubmenuIds.PloppableFarms)))
    assertEquals(active.map(_.itemKind), Vector(PatchedItemKind.Building))
    assertEquals(active.map(_.sourceLabel), Vector("implicit submenu category"))
  }

  test("tracks overwritten vanilla placements separately") {
    val tgi = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x44444444)
    val snapshot = exemplar(
      tgi,
      Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x1502"))
      )
    )

    val result =
      VanillaMenuEntryIndexer.entriesFromSnapshots(
        sourcePath = Path.of("test.dat"),
        sourceFile = Path.of("Plugins/old.dat"),
        sourceState = PluginFileState.Enabled,
        snapshots = Vector(snapshot),
        isEffective = _ => false
      )

    val overwritten = result.collect { case VanillaMenuEntryIndexer.EntryState.Overwritten(entry) => entry }
    assertEquals(overwritten.size, 1)
    assertEquals(overwritten.head.parentId, Hex.u32(TopLevelMenuIds.Fire))
    assertEquals(overwritten.head.itemKind, PatchedItemKind.Building)
  }

  test("derives building placement from inherited parent cohort properties") {
    val cohortTgi = TgiKey(TgiKey.CohortType, 0x11111111, 0x22222222)
    val buildingTgi = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x44444444)
    val cohort =
      ExemplarPropertySnapshot(
        entryTgi = cohortTgi,
        isCohort = true,
        parent = TgiKey(0, 0, 0),
        properties = Map(
          Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building))
        ),
        entryOrdinal = 0
      )
    val building =
      ExemplarPropertySnapshot(
        entryTgi = buildingTgi,
        isCohort = false,
        parent = cohortTgi,
        properties = Map(
          Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678"),
          Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x1500")),
          Sc4SubmenuProperties.LotResourceKey -> DbpfPropertyValue.Single("0x01000005")
        ),
        entryOrdinal = 1
      )
    val pkg = packageIndex(Path.of("core.dat"), Vector(cohortTgi -> ResourceKind.Cohort, buildingTgi -> ResourceKind.Exemplar))
    val index =
      VanillaMenuEntryIndexer().indexSnapshots(
        Vector(pkg -> Vector(cohort, building)),
        TgiIndex.fromPackages(Vector(pkg))
      )

    assertEquals(index.entries.map(_.parentId), Vector(Hex.u32(TopLevelMenuIds.Police)))
    assertEquals(index.entries.map(_.itemKind), Vector(PatchedItemKind.Building))
  }

  test("does not guess building placement when Exemplar Type is absent and not inherited") {
    val buildingTgi = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x44444445)
    val building =
      exemplar(
        buildingTgi,
        Map(
          Sc4SubmenuProperties.LotResourceKey -> DbpfPropertyValue.Single("0x01000005"),
          Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x14215EB1"),
          Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x1500"))
        )
      )
    val pkg = packageIndex(Path.of("core.dat"), buildingTgi)
    val index =
      VanillaMenuEntryIndexer().indexSnapshots(
        Vector(pkg -> Vector(building)),
        TgiIndex.fromPackages(Vector(pkg))
      )

    assertEquals(index.entries, Vector.empty)
  }

  test("keeps only the last duplicate TGI entry active within one package") {
    val tgi = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x44444444)
    val olderSnapshot = exemplar(
      tgi,
      Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x1508")),
        Sc4SubmenuProperties.LotResourceKey -> DbpfPropertyValue.Single("0x11111111"),
        Sc4SubmenuProperties.ExemplarName -> DbpfPropertyValue.Single("older")
      ),
      entryOrdinal = 10
    )
    val effectiveSnapshot = exemplar(
      tgi,
      Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x1508")),
        Sc4SubmenuProperties.LotResourceKey -> DbpfPropertyValue.Single("0x11111111"),
        Sc4SubmenuProperties.ExemplarName -> DbpfPropertyValue.Single("effective")
      ),
      entryOrdinal = 11
    )

    val index = VanillaMenuEntryIndexer.fromEntryStateResults(
      Vector(
        Right(
          VanillaMenuEntryIndexer.entriesFromSnapshots(
            sourcePath = Path.of("test.dat"),
            sourceFile = Path.of("SimCity_1.dat"),
            sourceState = PluginFileState.Enabled,
            snapshots = Vector(olderSnapshot, effectiveSnapshot),
            isEffective = _.entryOrdinal == 11
          )
        )
      )
    )

    assertEquals(index.entries.map(_.displayProperties(Sc4SubmenuProperties.ExemplarName).display), Vector("effective"))
    assertEquals(index.overwrittenEntries.map(_.displayProperties(Sc4SubmenuProperties.ExemplarName).display), Vector("older"))
  }

  test("partitions vanilla placements by target TGI") {
    val patchedTgi = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x44444444)
    val otherTgi = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x55555555)
    val patchedSnapshot = exemplar(
      patchedTgi,
      Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x1502")),
        Sc4SubmenuProperties.LotResourceKey -> DbpfPropertyValue.Single("0x11111111")
      )
    )
    val otherSnapshot = exemplar(
      otherTgi,
      Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x87654321"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x1502")),
        Sc4SubmenuProperties.LotResourceKey -> DbpfPropertyValue.Single("0x22222222")
      )
    )

    val index = VanillaMenuEntryIndexer.fromEntryStateResults(
      Vector(
        Right(
          VanillaMenuEntryIndexer.entriesFromSnapshots(
            sourcePath = Path.of("test.dat"),
            sourceFile = Path.of("Plugins/menu.dat"),
            sourceState = PluginFileState.Enabled,
            snapshots = Vector(patchedSnapshot, otherSnapshot),
            isEffective = _ => true
          )
        )
      )
    )

    assertEquals(index.matchingTargets(Set(patchedTgi)).entries.map(_.targetTgi), Vector(patchedTgi))
    assertEquals(index.withoutTargets(Set(patchedTgi)).entries.map(_.targetTgi), Vector(otherTgi))
  }

  test("reclassifies core entries overwritten by later plugin packages") {
    val tgi = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x44444444)
    val corePath = Path.of("SimCity_1.dat")
    val pluginPath = Path.of("Plugins/override.dat")
    val snapshot = exemplar(
      tgi,
      Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x1508"))
      )
    )
    val coreIndex = VanillaMenuEntryIndexer.fromEntryStateResults(
      Vector(
        Right(
          VanillaMenuEntryIndexer.entriesFromSnapshots(
            sourcePath = corePath,
            sourceFile = corePath,
            sourceState = PluginFileState.Enabled,
            snapshots = Vector(snapshot),
            isEffective = _ => true
          )
        )
      )
    )
    val tgiIndex =
      TgiIndex.fromPackages(
        Vector(
          packageIndex(corePath, tgi),
          packageIndex(pluginPath, tgi)
        )
      )

    val reclassified = coreIndex.reclassify(tgiIndex)

    assertEquals(reclassified.entries, Vector.empty)
    assertEquals(reclassified.overwrittenEntries.map(_.targetTgi), Vector(tgi))
    assertEquals(reclassified.blockedEntries, Vector.empty)
  }

  test("classifies effective building entries blocked by replacement lot bindings") {
    val blockedTgi = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0x03100000)
    val replacementTgi = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0x640875ee)
    val lotResourceKey = 0xa9dd1e4c
    val blockedBuilding = buildingEntry(blockedTgi, lotResourceKey)
    val replacementBuilding =
      buildingEntry(
        replacementTgi,
        lotResourceKey,
        extra = Map(Sc4SubmenuProperties.BuildingSubmenus -> DbpfPropertyValue.Multi(Vector("0x00000000")))
      )
    val replacementLot = lotEntry(lotResourceKey, replacementTgi.iid)
    val lotBindingIndex = CatalogLotBindingIndex.fromEffectiveSnapshots(Vector(replacementLot))

    val result =
      VanillaMenuEntryIndexer.entriesFromSnapshots(
        sourcePath = Path.of("test.dat"),
        sourceFile = Path.of("Plugins/cam.dat"),
        sourceState = PluginFileState.Enabled,
        snapshots = Vector(blockedBuilding, replacementBuilding, replacementLot),
        isEffective = _ => true,
        lotBindingIndex = lotBindingIndex
      )

    val active = result.collect { case VanillaMenuEntryIndexer.EntryState.Active(entry) => entry }
    val blocked = result.collect { case VanillaMenuEntryIndexer.EntryState.Blocked(entry) => entry }
    assertEquals(active.map(_.targetTgi), Vector(replacementTgi))
    assertEquals(active.map(_.placement.source), Vector(VanillaMenuPlacementSource.OccupantGroups))
    assertEquals(blocked.map(_.targetTgi), Vector(blockedTgi))
  }

  test("classifies building entries without Lot Resource Key as blocked") {
    val targetTgi = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0x298f0000)
    val snapshot =
      buildingEntryWithoutLotResourceKey(
        targetTgi,
        extra = Map(Sc4SubmenuProperties.UserVisible -> DbpfPropertyValue.Single("false"))
      )

    val result =
      VanillaMenuEntryIndexer.entriesFromSnapshots(
        sourcePath = Path.of("cam-blocker.dat"),
        sourceFile = Path.of("Plugins/CAM_Maxis_Buildings_Blocker.dat"),
        sourceState = PluginFileState.Enabled,
        snapshots = Vector(snapshot),
        isEffective = _ => true,
        lotBindingIndex = CatalogLotBindingIndex.Empty
      )

    val blocked = result.collect { case VanillaMenuEntryIndexer.EntryState.Blocked(entry) => entry }
    assertEquals(blocked.map(_.targetTgi), Vector(targetTgi))
    assertEquals(blocked.flatMap(_.userVisible), Vector(false))
    assertEquals(blocked.flatMap(_.blockedReason), Vector(EntryBlockedReason.MissingLotResourceKey))
  }

  test("keeps Conditional Building false building submenu replacements active when a lot key exists") {
    val targetTgi = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0x8ed460e1)
    val lotResourceKey = 0x2a635ae0
    val snapshot =
      buildingEntry(
        targetTgi,
        lotResourceKey = lotResourceKey,
        extra = Map(
          Sc4SubmenuProperties.UserVisible -> DbpfPropertyValue.Single("false"),
          Sc4SubmenuProperties.BuildingSubmenus -> DbpfPropertyValue.Single(Hex.u32(0xce21dbeb))
        )
      )

    val result =
      VanillaMenuEntryIndexer.entriesFromSnapshots(
        sourcePath = Path.of("cam-replacement.dat"),
        sourceFile = Path.of("Plugins/CAM_Park_Buildings.dat"),
        sourceState = PluginFileState.Enabled,
        snapshots = Vector(snapshot),
        isEffective = _ => true,
        lotBindingIndex = CatalogLotBindingIndex.Unresolved
      )

    val active = result.collect { case VanillaMenuEntryIndexer.EntryState.Active(entry) => entry }
    assertEquals(active.map(_.targetTgi), Vector(targetTgi))
    assertEquals(active.map(_.placement.source), Vector(VanillaMenuPlacementSource.BuildingSubmenus))
    assertEquals(active.flatMap(_.userVisible), Vector(false))
    assertEquals(result.collect { case VanillaMenuEntryIndexer.EntryState.Blocked(entry) => entry }, Vector.empty)
  }

  test("keeps lot-binding conflicts blocked even for Conditional Building false building submenu replacements") {
    val targetTgi = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0x8ed460e1)
    val otherTgi = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0x298f0000)
    val lotResourceKey = 0x2a635ae0
    val snapshot =
      buildingEntry(
        targetTgi,
        lotResourceKey = lotResourceKey,
        extra = Map(
          Sc4SubmenuProperties.UserVisible -> DbpfPropertyValue.Single("false"),
          Sc4SubmenuProperties.BuildingSubmenus -> DbpfPropertyValue.Single(Hex.u32(0xce21dbeb))
        )
      )
    val lotBindingIndex =
      CatalogLotBindingIndex(
        buildingIidsByLotResourceKey = Map(lotResourceKey -> Set(otherTgi.iid)),
        lotSizesByLotResourceKey = Map.empty
      )

    val result =
      VanillaMenuEntryIndexer.entriesFromSnapshots(
        sourcePath = Path.of("cam-replacement.dat"),
        sourceFile = Path.of("Plugins/CAM_Park_Buildings.dat"),
        sourceState = PluginFileState.Enabled,
        snapshots = Vector(snapshot),
        isEffective = _ => true,
        lotBindingIndex = lotBindingIndex
      )

    val blocked = result.collect { case VanillaMenuEntryIndexer.EntryState.Blocked(entry) => entry }
    assertEquals(blocked.map(_.targetTgi), Vector(targetTgi))
    assertEquals(blocked.flatMap(_.blockedReason), Vector(EntryBlockedReason.EffectiveLotBinding))
  }

  test("does not block plugin building entries when lot object ids are not building exemplar ids") {
    val targetTgi = TgiKey(TgiKey.ExemplarType, 0x93466df9, 0x53ff4e29)
    val lotResourceKey = 0x53ff4e29
    val building = buildingEntry(targetTgi, lotResourceKey)
    val lot = lotEntry(lotResourceKey, 0x940152e6)
    val path = Path.of("Plugins/brei.SC4Lot")
    val pkg = packageIndex(path, Vector(targetTgi -> ResourceKind.Exemplar, lot.entryTgi -> ResourceKind.Exemplar))
    val snapshots = Vector(pkg -> Vector(building, lot))
    val tgiIndex = TgiIndex.fromPackages(Vector(pkg))
    val lotBindingIndex = CatalogLotBindingIndex.fromSnapshots(snapshots, tgiIndex)

    val result = VanillaMenuEntryIndexer().indexSnapshots(snapshots, tgiIndex, lotBindingIndex)

    assertEquals(result.entries.map(_.targetTgi), Vector(targetTgi))
    assertEquals(result.blockedEntries, Vector.empty)
  }

  test("keeps later same-lot catalog aliases active") {
    val lotResourceKey = 0x34fa184f
    val busTgi = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0x34fa184f)
    val waterTransitTgi = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0xe4b460f9)
    val busBuilding =
      buildingEntry(
        busTgi,
        lotResourceKey,
        extra = Map(
          Sc4SubmenuProperties.ItemName -> DbpfPropertyValue.Single("Seaport Bus Stop"),
          Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x00001301", "0x0000130A"))
        )
      )
    val waterTransitAlias =
      buildingEntry(
        waterTransitTgi,
        lotResourceKey,
        extra = Map(
          Sc4SubmenuProperties.ItemName -> DbpfPropertyValue.Single("Seaport Bus Stop"),
          Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector(Hex.u32(OccupantGroupIds.WaterTransit)))
        )
      )
    val lot = lotEntry(lotResourceKey, busTgi.iid).copy(entryOrdinal = 1)
    val busPackage = packageIndex(Path.of("Plugins/PEG-CDK3-SP_Dock-BusStop.dat"), Vector(busTgi -> ResourceKind.Exemplar, lot.entryTgi -> ResourceKind.Exemplar))
    val waterTransitPackage = packageIndex(Path.of("Plugins/PEG-CDK3-SP_Dock-BusStop_WT-IconDupe.dat"), waterTransitTgi)
    val snapshots = Vector(busPackage -> Vector(busBuilding, lot), waterTransitPackage -> Vector(waterTransitAlias))
    val tgiIndex = TgiIndex.fromPackages(Vector(busPackage, waterTransitPackage))
    val lotBindingIndex = CatalogLotBindingIndex.fromSnapshots(snapshots, tgiIndex)

    val result = VanillaMenuEntryIndexer().indexSnapshots(snapshots, tgiIndex, lotBindingIndex)

    assertEquals(result.blockedEntries, Vector.empty)
    assert(result.entries.exists(entry => entry.targetTgi == busTgi && entry.parentId == Hex.u32(StandardSubmenuIds.Bus)))
    assert(result.entries.exists(entry => entry.targetTgi == waterTransitTgi && entry.parentId == Hex.u32(TopLevelMenuIds.WaterTransit)))
  }

  test("classifies building entries with stripped effective lot resources as blocked") {
    val targetTgi = TgiKey(TgiKey.ExemplarType, 0x8a3858d8, 0x032b0000)
    val lotResourceKey = 0x2a4946fb
    val building = buildingEntry(targetTgi, lotResourceKey)
    val invalidatedLot =
      exemplar(
        TgiKey(TgiKey.ExemplarType, 0xa8fbd372, lotResourceKey),
        Map(
          Sc4SubmenuProperties.ExemplarName -> DbpfPropertyValue.Single("Rw3x4_OperaHouse_032B-invalidated-for-MZ")
        )
      )
    val lotBindingIndex = CatalogLotBindingIndex.fromEffectiveSnapshots(Vector(invalidatedLot))

    val result =
      VanillaMenuEntryIndexer.entriesFromSnapshots(
        sourcePath = Path.of("SimCity_1.dat"),
        sourceFile = Path.of("SimCity_1.dat"),
        sourceState = PluginFileState.Enabled,
        snapshots = Vector(building, invalidatedLot),
        isEffective = _ => true,
        lotBindingIndex = lotBindingIndex
      )

    assertEquals(result.collect { case VanillaMenuEntryIndexer.EntryState.Active(entry) => entry }, Vector.empty)
    val blocked = result.collect { case VanillaMenuEntryIndexer.EntryState.Blocked(entry) => entry }
    assertEquals(blocked.map(_.targetTgi), Vector(targetTgi))
    assertEquals(blocked.flatMap(_.blockedReason), Vector(EntryBlockedReason.InvalidLotResource))
  }

  test("keeps building entries active when effective lot has size but no parsed building object") {
    val targetTgi = TgiKey(TgiKey.ExemplarType, 0x8a3858d8, 0x03360000)
    val lotResourceKey = 0x8a553317
    val building = buildingEntry(targetTgi, lotResourceKey)
    val sizedLot = lotEntryWithoutBuildingBinding(lotResourceKey)
    val lotBindingIndex = CatalogLotBindingIndex.fromEffectiveSnapshots(Vector(sizedLot))

    val result =
      VanillaMenuEntryIndexer.entriesFromSnapshots(
        sourcePath = Path.of("cam-rewards.dat"),
        sourceFile = Path.of("Plugins/CAM_Rewards_Building.dat"),
        sourceState = PluginFileState.Enabled,
        snapshots = Vector(building, sizedLot),
        isEffective = _ => true,
        lotBindingIndex = lotBindingIndex
      )

    assertEquals(result.collect { case VanillaMenuEntryIndexer.EntryState.Active(entry) => entry }.map(_.targetTgi), Vector(targetTgi))
    assertEquals(result.collect { case VanillaMenuEntryIndexer.EntryState.Blocked(entry) => entry }, Vector.empty)
  }

  test("classifies building entries with a zero Lot Resource Key as blocked") {
    val tgi = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0x5412a34c)
    val snapshot = buildingEntry(tgi, 0)

    val result =
      VanillaMenuEntryIndexer.entriesFromSnapshots(
        sourcePath = Path.of("test.dat"),
        sourceFile = Path.of("Plugins/pc-hotels.dat"),
        sourceState = PluginFileState.Enabled,
        snapshots = Vector(snapshot),
        isEffective = _ => true,
        lotBindingIndex = CatalogLotBindingIndex.Empty
      )

    assertEquals(result.collect { case VanillaMenuEntryIndexer.EntryState.Active(entry) => entry }, Vector.empty)
    assertEquals(result.collect { case VanillaMenuEntryIndexer.EntryState.Blocked(entry) => entry }.map(_.targetTgi), Vector(tgi))
  }

  test("keeps buildings active when lot bindings are unresolved") {
    val tgi = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0x5412a34c)
    val snapshot = buildingEntry(tgi, 0)

    val result =
      VanillaMenuEntryIndexer.entriesFromSnapshots(
        sourcePath = Path.of("test.dat"),
        sourceFile = Path.of("Plugins/pc-hotels.dat"),
        sourceState = PluginFileState.Enabled,
        snapshots = Vector(snapshot),
        isEffective = _ => true,
        lotBindingIndex = CatalogLotBindingIndex.Unresolved
      )

    assertEquals(result.collect { case VanillaMenuEntryIndexer.EntryState.Active(entry) => entry }.map(_.targetTgi), Vector(tgi))
    assertEquals(result.collect { case VanillaMenuEntryIndexer.EntryState.Blocked(entry) => entry }, Vector.empty)
  }

  test("reclassifies effective entries as blocked when a combined lot index redirects their lot") {
    val tgi = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0x03100000)
    val replacementTgi = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0x640875ee)
    val lotResourceKey = 0xa9dd1e4c
    val corePath = Path.of("SimCity_1.dat")
    val snapshot = buildingEntry(tgi, lotResourceKey)
    val coreIndex = VanillaMenuEntryIndexer.fromEntryStateResults(
      Vector(
        Right(
          VanillaMenuEntryIndexer.entriesFromSnapshots(
            sourcePath = corePath,
            sourceFile = corePath,
            sourceState = PluginFileState.Enabled,
            snapshots = Vector(snapshot),
            isEffective = _ => true
          )
        )
      )
    )
    val tgiIndex = TgiIndex.fromPackages(Vector(packageIndex(corePath, tgi)))
    val lotBindingIndex = CatalogLotBindingIndex.fromEffectiveSnapshots(Vector(lotEntry(lotResourceKey, replacementTgi.iid)))

    val reclassified = coreIndex.reclassify(tgiIndex, lotBindingIndex)

    assertEquals(reclassified.entries, Vector.empty)
    assertEquals(reclassified.overwrittenEntries, Vector.empty)
    assertEquals(reclassified.blockedEntries.map(_.targetTgi), Vector(tgi))
  }

  test("classifies vanilla Item Submenu entries from Item Button Class") {
    val tgi = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x55555555)
    val snapshot = exemplar(
      tgi,
      Map(
        Sc4SubmenuProperties.ItemSubmenu -> DbpfPropertyValue.Single(Hex.u32(TopLevelMenuIds.Flora)),
        Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single(Hex.u32(ItemButtonClass.FloraItemInSubmenu.id))
      )
    )

    val result =
      VanillaMenuEntryIndexer.entriesFromSnapshots(
        sourcePath = Path.of("test.dat"),
        sourceFile = Path.of("Plugins/flora.dat"),
        sourceState = PluginFileState.Enabled,
        snapshots = Vector(snapshot),
        isEffective = _ => true
      )

    val active = result.collect { case VanillaMenuEntryIndexer.EntryState.Active(entry) => entry }
    assertEquals(active.map(_.itemKind), Vector(PatchedItemKind.Flora))
  }

  test("classifies visible flora catalog entries as top-level Flora items without button class") {
    val tgi = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x073d48e5)
    val snapshot = exemplar(
      tgi,
      Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Flora)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x073D48E5"),
        Sc4SubmenuProperties.ItemButtonId -> DbpfPropertyValue.Single("0x073D48E5"),
        Sc4SubmenuProperties.FloraClusterType -> DbpfPropertyValue.Single("0x073D48E6")
      )
    )

    val result =
      VanillaMenuEntryIndexer.entriesFromSnapshots(
        sourcePath = Path.of("PEG-MTP_MM7-ForestLogging_MOD_103.dat"),
        sourceFile = Path.of("Plugins/180-flora/PEG-MTP_MM7-ForestLogging_MOD_103.dat"),
        sourceState = PluginFileState.Enabled,
        snapshots = Vector(snapshot),
        isEffective = _ => true
      )

    val active = result.collect { case VanillaMenuEntryIndexer.EntryState.Active(entry) => entry }
    assertEquals(active.map(_.parentId), Vector(Hex.u32(TopLevelMenuIds.Flora)))
    assertEquals(active.map(_.itemKind), Vector(PatchedItemKind.Flora))
    assertEquals(active.map(_.placement.source), Vector(VanillaMenuPlacementSource.FloraCatalog))
    assertEquals(active.map(_.sourcePropertyId), Vector(Sc4SubmenuProperties.ExemplarType))
    assertEquals(active.map(_.sourceLabel), Vector("vanilla flora catalog"))
  }

  test("classifies direct DLL Item Submenu Parent entries from Item Button Class") {
    val tgi = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x55555555)
    val snapshot = exemplar(
      tgi,
      Map(
        Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single(Hex.u32(TopLevelMenuIds.Flora)),
        Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single(Hex.u32(ItemButtonClass.FloraItemInSubmenu.id))
      )
    )

    val result =
      VanillaMenuEntryIndexer.entriesFromSnapshots(
        sourcePath = Path.of("test.dat"),
        sourceFile = Path.of("Plugins/flora.dat"),
        sourceState = PluginFileState.Enabled,
        snapshots = Vector(snapshot),
        isEffective = _ => true
      )

    val active = result.collect { case VanillaMenuEntryIndexer.EntryState.Active(entry) => entry }
    assertEquals(active.map(_.itemKind), Vector(PatchedItemKind.Flora))
    assertEquals(active.map(_.placement.source), Vector(VanillaMenuPlacementSource.ItemSubmenuParentId))
    assertEquals(active.map(_.sourcePropertyId), Vector(Sc4SubmenuProperties.ItemSubmenuParentId))
  }

  test("classifies direct DLL network Item Submenu Parent entries from Item Button Class") {
    val tgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x6a47a130)
    val snapshot = exemplar(
      tgi,
      Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.MiscCatalog)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x6A47A130"),
        Sc4SubmenuProperties.ItemButtonId -> DbpfPropertyValue.Single("0x6A47A130"),
        Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single(Hex.u32(TopLevelMenuIds.Rail)),
        Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single(Hex.u32(ItemButtonClass.NetworkItemInSubmenu.id))
      )
    )

    val result =
      VanillaMenuEntryIndexer.entriesFromSnapshots(
        sourcePath = Path.of("network.dat"),
        sourceFile = Path.of("Plugins/network.dat"),
        sourceState = PluginFileState.Enabled,
        snapshots = Vector(snapshot),
        isEffective = _ => true
      )

    val active = result.collect { case VanillaMenuEntryIndexer.EntryState.Active(entry) => entry }
    assertEquals(active.map(_.parentId), Vector(Hex.u32(TopLevelMenuIds.Rail)))
    assertEquals(active.map(_.itemKind), Vector(PatchedItemKind.Network))
    assertEquals(active.map(_.placement.source), Vector(VanillaMenuPlacementSource.ItemSubmenuParentId))
  }

  test("ignores direct DLL Item Submenu Parent placeholders without a playable Item Button Class") {
    val placeholderTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x6e967dff)
    val snapshot = exemplar(
      placeholderTgi,
      Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.MiscCatalog)),
        Sc4SubmenuProperties.ExemplarName -> DbpfPropertyValue.Single("submenu-placeholder"),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x6E967DFF"),
        Sc4SubmenuProperties.ItemButtonId -> DbpfPropertyValue.Single("0x6E967DFF"),
        Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single(Hex.u32(TopLevelMenuIds.Rail)),
        Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000000")
      )
    )

    val result =
      VanillaMenuEntryIndexer.entriesFromSnapshots(
        sourcePath = Path.of("submenu-essentials.dat"),
        sourceFile = Path.of("Plugins/150-mods/memo.submenus-dll/submenus/submenu-essentials.dat"),
        sourceState = PluginFileState.Enabled,
        snapshots = Vector(snapshot),
        isEffective = _ => true
      )

    assertEquals(result, Vector.empty)
  }

  test("ignores cohorts and submenu button exemplars") {
    val cohort = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      isCohort = true,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ItemSubmenu -> DbpfPropertyValue.Single(Hex.u32(TopLevelMenuIds.Park))
      )
    )
    val submenuButton = exemplar(
      TgiKey(TgiKey.ExemplarType, 0x55555555, 0x66666666),
      Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.MiscCatalog)),
        Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000001"),
        Sc4SubmenuProperties.ItemButtonId -> DbpfPropertyValue.Single("0x66666666"),
        Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single(Hex.u32(TopLevelMenuIds.Park)),
        Sc4SubmenuProperties.ItemSubmenu -> DbpfPropertyValue.Single(Hex.u32(TopLevelMenuIds.Park))
      )
    )

    val result =
      VanillaMenuEntryIndexer.entriesFromSnapshots(
        sourcePath = Path.of("test.dat"),
        sourceFile = Path.of("Plugins/menu.dat"),
        sourceState = PluginFileState.Enabled,
        snapshots = Vector(cohort, submenuButton),
        isEffective = _ => true
      )

    assertEquals(result, Vector.empty)
  }

  private def exemplar(
      tgi: TgiKey,
      properties: Map[Int, DbpfPropertyValue],
      entryOrdinal: Int = 0
  ): ExemplarPropertySnapshot =
    ExemplarPropertySnapshot(
      entryTgi = tgi,
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = properties,
      entryOrdinal = entryOrdinal
    )

  private def buildingEntry(
      tgi: TgiKey,
      lotResourceKey: Int,
      extra: Map[Int, DbpfPropertyValue] = Map.empty
  ): ExemplarPropertySnapshot =
    exemplar(
      tgi,
      Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x1502")),
        Sc4SubmenuProperties.LotResourceKey -> DbpfPropertyValue.Multi(Vector(Hex.u32(lotResourceKey)))
      ) ++ extra
    )

  private def buildingEntryWithoutLotResourceKey(
      tgi: TgiKey,
      extra: Map[Int, DbpfPropertyValue] = Map.empty
  ): ExemplarPropertySnapshot =
    exemplar(
      tgi,
      Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x1502"))
      ) ++ extra
    )

  private def lotEntry(lotResourceKey: Int, buildingIid: Int): ExemplarPropertySnapshot =
    exemplar(
      TgiKey(TgiKey.ExemplarType, 0xa8fbd372, lotResourceKey),
      Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.LotConfiguration)),
        0x88edc90e -> DbpfPropertyValue.Multi(
          Vector(
            "0x00000000",
            "0x00000000",
            "0x00000002",
            "0x00060CCC",
            "0x00000000",
            "0x0012536E",
            "0x00000CCC",
            "0x000B536E",
            "0x000C0CCC",
            "0x0019536E",
            "0x00000000",
            "0x49DD81FA",
            Hex.u32(buildingIid)
          )
        )
      )
    )

  private def lotEntryWithoutBuildingBinding(lotResourceKey: Int): ExemplarPropertySnapshot =
    exemplar(
      TgiKey(TgiKey.ExemplarType, 0xa8fbd372, lotResourceKey),
      Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.LotConfiguration)),
        Sc4SubmenuProperties.LotConfigSize -> DbpfPropertyValue.Multi(Vector("3", "4"))
      )
    )

  private def packageIndex(path: Path, tgi: TgiKey): DbpfPackageIndex =
    packageIndex(path, Vector(tgi -> ResourceKind.Exemplar))

  private def packageIndex(path: Path, entries: Vector[(TgiKey, ResourceKind)]): DbpfPackageIndex =
    DbpfPackageIndex(
      PluginFile(path, path, PluginFileKind.Dat, PluginFileState.Enabled, sizeBytes = 1L, modifiedMillis = 1L),
      DbpfIndex(entries.map { case (tgi, kind) => DbpfEntryRef(tgi, kind, tgi.display) })
    )
end VanillaMenuEntryIndexerSuite
