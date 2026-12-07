package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfPropertyValue, ExemplarPropertySnapshot}
import ch.jevans.sc4menu.menu.{VanillaMenuPlacementSource, VanillaMenuRules}
import ch.jevans.sc4menu.model.{
  BudgetItemDepartments,
  ExemplarTypes,
  Hex,
  OccupantGroupIds,
  Sc4SubmenuProperties,
  StandardSubmenuIds,
  TgiKey,
  TopLevelMenuIds
}

class VanillaMenuRulesSuite extends munit.FunSuite:
  test("maps known building occupant groups to vanilla top-level menus") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x1502", "0x1006"))
      )
    )

    val placements = VanillaMenuRules.occupantGroupPlacements(snapshot)

    assertEquals(placements.map(_.menuId).toSet, Set(Hex.u32(TopLevelMenuIds.Fire), Hex.u32(TopLevelMenuIds.Park)))
    assert(placements.forall(_.source == VanillaMenuPlacementSource.OccupantGroups))
  }

  test("ignores lot exemplars when deriving building menu placement from occupant groups") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.LotConfiguration)),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x1502"))
      )
    )

    assertEquals(VanillaMenuRules.occupantGroupPlacements(snapshot), Vector.empty)
  }

  test("ignores building occupant groups without a catalog icon") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x1502"))
      )
    )

    assertEquals(VanillaMenuRules.occupantGroupPlacements(snapshot), Vector.empty)
  }

  test("ignores building occupant groups with an explicit zero catalog icon") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x00000000"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x1502"))
      )
    )

    assertEquals(VanillaMenuRules.occupantGroupPlacements(snapshot), Vector.empty)
  }

  test("keeps Item Submenu as an explicit vanilla catalog placement") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ItemSubmenu -> DbpfPropertyValue.Single("0x00000029")
      )
    )

    val placements = VanillaMenuRules.itemSubmenuPlacements(snapshot)

    assertEquals(placements.map(_.menuId), Vector(Hex.u32(TopLevelMenuIds.Rail)))
    assertEquals(placements.head.source, VanillaMenuPlacementSource.ItemSubmenu)
  }

  test("uses building submenu placement instead of occupant group fallback in DLL-aware view") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x1502")),
        Sc4SubmenuProperties.BuildingSubmenus -> DbpfPropertyValue.Multi(Vector("0x0825D627"))
      )
    )

    val placements = VanillaMenuRules.placements(snapshot)

    assertEquals(placements.map(_.menuId), Vector("0x0825D627"))
    assertEquals(placements.map(_.source), Vector(VanillaMenuPlacementSource.BuildingSubmenus))
  }

  test("keeps reward buildings in Rewards when an implicit submenu is not excluded") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(
          Vector(
            Hex.u32(OccupantGroupIds.Reward),
            Hex.u32(OccupantGroupIds.Health),
            Hex.u32(OccupantGroupIds.Hospital),
            Hex.u32(OccupantGroupIds.Clinic)
          )
        )
      )
    )

    val placements = VanillaMenuRules.placements(snapshot)

    assertEquals(placements.map(_.menuId), Vector(Hex.u32(StandardSubmenuIds.HealthSmall), Hex.u32(TopLevelMenuIds.Reward)))
    assertEquals(placements.map(_.source), Vector(VanillaMenuPlacementSource.ImplicitSubmenuCategory, VanillaMenuPlacementSource.OccupantGroups))
  }

  test("keeps native Water occupant group placement beside implicit RCI ploppable submenu") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(
          Vector(
            Hex.u32(OccupantGroupIds.Landmark),
            Hex.u32(OccupantGroupIds.CsHigh),
            "0x00001401"
          )
        ),
        Sc4SubmenuProperties.CapacitySatisfied -> DbpfPropertyValue.Multi(Vector("0x00003130", "0x00000008"))
      )
    )

    val placements = VanillaMenuRules.placements(snapshot)

    assertEquals(placements.map(_.menuId), Vector(Hex.u32(StandardSubmenuIds.PloppableCsHigh), Hex.u32(TopLevelMenuIds.Water)))
    assertEquals(placements.map(_.source), Vector(VanillaMenuPlacementSource.ImplicitSubmenuCategory, VanillaMenuPlacementSource.OccupantGroups))
  }

  test("keeps conditional government rewards in top-level Rewards") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector(Hex.u32(OccupantGroupIds.Reward))),
        Sc4SubmenuProperties.BudgetItemDepartment -> DbpfPropertyValue.Single(Hex.u32(BudgetItemDepartments.GovernmentBuildings)),
        Sc4SubmenuProperties.ConditionalBuilding -> DbpfPropertyValue.Single("0x00000001")
      )
    )

    val placements = VanillaMenuRules.placements(snapshot)

    assertEquals(placements.map(_.menuId), Vector(Hex.u32(StandardSubmenuIds.Government), Hex.u32(TopLevelMenuIds.Reward)))
    assertEquals(placements.map(_.source), Vector(VanillaMenuPlacementSource.ImplicitSubmenuCategory, VanillaMenuPlacementSource.OccupantGroups))
  }

  test("omits nonconditional government rewards from the top-level Rewards copy") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector(Hex.u32(OccupantGroupIds.Reward))),
        Sc4SubmenuProperties.BudgetItemDepartment -> DbpfPropertyValue.Single(Hex.u32(BudgetItemDepartments.GovernmentBuildings))
      )
    )

    val placements = VanillaMenuRules.placements(snapshot)

    assertEquals(placements.map(_.menuId), Vector(Hex.u32(StandardSubmenuIds.Government)))
    assertEquals(placements.map(_.source), Vector(VanillaMenuPlacementSource.ImplicitSubmenuCategory))
  }

  test("does not add a reward copy when direct Building Submenus controls placement") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector(Hex.u32(OccupantGroupIds.Reward))),
        Sc4SubmenuProperties.BuildingSubmenus -> DbpfPropertyValue.Multi(Vector(Hex.u32(StandardSubmenuIds.Government))),
        Sc4SubmenuProperties.ConditionalBuilding -> DbpfPropertyValue.Single("0x00000001")
      )
    )

    val placements = VanillaMenuRules.placements(snapshot)

    assertEquals(placements.map(_.menuId), Vector(Hex.u32(StandardSubmenuIds.Government)))
    assertEquals(placements.map(_.source), Vector(VanillaMenuPlacementSource.BuildingSubmenus))
  }

  test("zero building submenu id falls back to occupant groups") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x1502")),
        Sc4SubmenuProperties.BuildingSubmenus -> DbpfPropertyValue.Multi(Vector("0x00000000"))
      )
    )

    val placements = VanillaMenuRules.placements(snapshot)

    assertEquals(placements.map(_.menuId), Vector(Hex.u32(TopLevelMenuIds.Fire)))
    assertEquals(placements.map(_.source), Vector(VanillaMenuPlacementSource.OccupantGroups))
  }

  test("maps core network tool catalog groups to their SC4 menu families") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.MiscCatalog)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x8C329937"),
        Sc4SubmenuProperties.ItemButtonId -> DbpfPropertyValue.Single("0x8C329937"),
        Sc4SubmenuProperties.RoadToolCatalogGroup -> DbpfPropertyValue.Single("0x00000000")
      )
    )

    val placements = VanillaMenuRules.placements(snapshot)

    assertEquals(placements.map(_.menuId), Vector(Hex.u32(TopLevelMenuIds.Road)))
    assertEquals(placements.map(_.source), Vector(VanillaMenuPlacementSource.ToolCatalogGroup))
    assertEquals(placements.flatMap(_.sourcePropertyId), Vector(Sc4SubmenuProperties.RoadToolCatalogGroup))
  }

  test("maps visible flora catalog exemplars to the top-level Flora menu") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Flora)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x073D48E5"),
        Sc4SubmenuProperties.ItemButtonId -> DbpfPropertyValue.Single("0x073D48E5")
      )
    )

    val placements = VanillaMenuRules.placements(snapshot)

    assertEquals(placements.map(_.menuId), Vector(Hex.u32(TopLevelMenuIds.Flora)))
    assertEquals(placements.map(_.source), Vector(VanillaMenuPlacementSource.FloraCatalog))
    assertEquals(placements.flatMap(_.sourcePropertyId), Vector(Sc4SubmenuProperties.ExemplarType))
  }

  test("ignores non-visible flora cycle members for top-level Flora placement") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Flora)),
        Sc4SubmenuProperties.FloraClusterType -> DbpfPropertyValue.Single("0x073D48E6")
      )
    )

    assertEquals(VanillaMenuRules.floraCatalogPlacements(snapshot), Vector.empty)
  }

  test("ignores incomplete misc catalog exemplars when mapping tool groups") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.MiscCatalog)),
        Sc4SubmenuProperties.RailToolCatalogGroup -> DbpfPropertyValue.Single("0x00000000")
      )
    )

    assertEquals(VanillaMenuRules.toolCatalogGroupPlacements(snapshot), Vector.empty)
  }

  test("maps DLL implicit ploppable farm categories to the standard farms submenu") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x7D8CD192"),
        Sc4SubmenuProperties.CapacitySatisfied -> DbpfPropertyValue.Multi(Vector("0x00004100", "0x00000030")),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(
          Vector(Hex.u32(OccupantGroupIds.Landmark), Hex.u32(OccupantGroupIds.IndustrialAgriculture))
        )
      )
    )

    val placements = VanillaMenuRules.placements(snapshot)

    assertEquals(placements.map(_.menuId), Vector(Hex.u32(StandardSubmenuIds.PloppableFarms)))
    assertEquals(placements.map(_.source), Vector(VanillaMenuPlacementSource.ImplicitSubmenuCategory))
    assert(placements.head.sourceValue.contains("Agriculture"))
  }

  test("does not map DLL implicit RCI ploppables from Capacity Satisfied when the RCI occupant group is missing") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x53FF4E29"),
        Sc4SubmenuProperties.CapacitySatisfied -> DbpfPropertyValue.Multi(Vector("0x00003110", "0x0000004B")),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(
          Vector(Hex.u32(OccupantGroupIds.Landmark), "0x00001920", "0x00001935")
        )
      )
    )

    val placements = VanillaMenuRules.placements(snapshot)

    assertEquals(placements.map(_.menuId), Vector(Hex.u32(TopLevelMenuIds.Landmark)))
    assertEquals(placements.map(_.source), Vector(VanillaMenuPlacementSource.OccupantGroups))
  }

  test("uses RCI occupant group rather than Capacity Satisfied type for implicit RCI submenu") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x53A4A269"),
        Sc4SubmenuProperties.CapacitySatisfied -> DbpfPropertyValue.Multi(
          Vector("0x00003110", "0x00000384", "0x00003120", "0x0000015E")
        ),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(
          Vector(Hex.u32(OccupantGroupIds.Landmark), Hex.u32(OccupantGroupIds.CsMedium))
        )
      )
    )

    val placements = VanillaMenuRules.placements(snapshot)

    assertEquals(placements.map(_.menuId), Vector(Hex.u32(StandardSubmenuIds.PloppableCsMedium)))
    assertEquals(placements.map(_.source), Vector(VanillaMenuPlacementSource.ImplicitSubmenuCategory))
  }

  test("does not implicitly categorize RCI buildings without capacity satisfied") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x7D8CD192"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(
          Vector(Hex.u32(OccupantGroupIds.Landmark), Hex.u32(OccupantGroupIds.IndustrialAgriculture))
        )
      )
    )

    val placements = VanillaMenuRules.placements(snapshot)

    assertEquals(placements.map(_.menuId), Vector(Hex.u32(TopLevelMenuIds.Landmark)))
    assertEquals(placements.map(_.source), Vector(VanillaMenuPlacementSource.OccupantGroups))
  }

  private def railBuilding(occupantGroups: Int*): ExemplarPropertySnapshot =
    ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678"),
        Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(occupantGroups.map(Hex.u32).toVector)
      )
    )

  test("maps plain rail buildings to the DLL implicit Yards submenu") {
    val placements = VanillaMenuRules.placements(railBuilding(OccupantGroupIds.Rail))

    assertEquals(placements.map(_.menuId), Vector(Hex.u32(StandardSubmenuIds.RailYards)))
    assertEquals(placements.map(_.source), Vector(VanillaMenuPlacementSource.ImplicitSubmenuCategory))
  }

  test("excludes bus, subway and light rail buildings from the DLL implicit Yards submenu") {
    for transitGroup <- Seq(OccupantGroupIds.Bus, OccupantGroupIds.Subway, OccupantGroupIds.LightRail) do
      val placements = VanillaMenuRules.placements(railBuilding(OccupantGroupIds.Rail, transitGroup))

      assert(
        !placements.exists(_.menuId == Hex.u32(StandardSubmenuIds.RailYards)),
        s"occupant group ${Hex.u32(transitGroup)} must not land in Yards: $placements"
      )
      assert(
        placements.exists(_.menuId == Hex.u32(TopLevelMenuIds.Rail)),
        s"occupant group ${Hex.u32(transitGroup)} should fall back to top-level Rail: $placements"
      )
  }

  test("keeps top-level Rail beside the Bus submenu for rail and bus transit buildings") {
    val placements = VanillaMenuRules.placements(
      railBuilding(OccupantGroupIds.Rail, OccupantGroupIds.MiscTransit, OccupantGroupIds.Bus)
    )

    assertEquals(
      placements.map(_.menuId),
      Vector(Hex.u32(StandardSubmenuIds.Bus), Hex.u32(TopLevelMenuIds.Rail))
    )
  }
end VanillaMenuRulesSuite
