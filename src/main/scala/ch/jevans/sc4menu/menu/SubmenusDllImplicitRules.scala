package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{ExemplarProperties, ExemplarPropertySnapshot}
import ch.jevans.sc4menu.model.{
  BudgetItemDepartments,
  ExemplarTypes,
  Hex,
  OccupantGroupIds,
  PowerPlantTypes,
  QueryExemplarGuids,
  Sc4SubmenuProperties,
  StandardSubmenuIds
}

private object SubmenusDllImplicitRules:
  private final case class Rule(
      submenuId: Int,
      sourcePropertyId: Int,
      reason: String,
      matches: SnapshotState => Boolean
  )

  private final case class SnapshotState(snapshot: ExemplarPropertySnapshot, occupantGroups: Set[Int]):
    def hasOg(id: Int): Boolean =
      occupantGroups.contains(id)

    def hasProperty(propertyId: Int): Boolean =
      snapshot.hasProperty(propertyId)

    def hasU32Value(propertyId: Int, value: Int): Boolean =
      ExemplarProperties.u32Values(snapshot, propertyId).contains(value)

    def heightBelowOrEqual(value: Double): Boolean =
      ExemplarProperties.values(snapshot, Sc4SubmenuProperties.OccupantSize)
        .lift(1)
        .flatMap(_.toDoubleOption)
        .exists(_ <= value)

    def patientCapacityGreaterThan(value: Int): Boolean =
      ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.HospitalPatientCapacity)
        .exists(_ > value)

  def placements(snapshot: ExemplarPropertySnapshot): Vector[VanillaMenuPlacement] =
    if !isBuildingCatalogEntry(snapshot) then Vector.empty
    else
      val state =
        SnapshotState(
          snapshot,
          ExemplarProperties.u32Values(snapshot, Sc4SubmenuProperties.OccupantGroups).toSet
        )
      Rules.flatMap { rule =>
        Option.when(rule.matches(state)) {
          val menuId = Hex.u32(rule.submenuId)
          VanillaMenuPlacement(
            menuId = menuId,
            menuLabel = StandardSubmenuIds.LabelByHex.getOrElse(menuId, menuId),
            source = VanillaMenuPlacementSource.ImplicitSubmenuCategory,
            sourceValue = rule.reason,
            sourcePropertyId = Some(rule.sourcePropertyId)
          )
        }
      }.distinct

  private val Rules: Vector[Rule] =
    Vector(
      rciPloppable(StandardSubmenuIds.PloppableRLow, OccupantGroupIds.RLow, "Landmark + R$ + Capacity Satisfied"),
      rciPloppable(StandardSubmenuIds.PloppableRMedium, OccupantGroupIds.RMedium, "Landmark + R$$ + Capacity Satisfied"),
      rciPloppable(StandardSubmenuIds.PloppableRHigh, OccupantGroupIds.RHigh, "Landmark + R$$$ + Capacity Satisfied"),
      rciPloppable(StandardSubmenuIds.PloppableCsLow, OccupantGroupIds.CsLow, "Landmark + CS$ + Capacity Satisfied"),
      rciPloppable(StandardSubmenuIds.PloppableCsMedium, OccupantGroupIds.CsMedium, "Landmark + CS$$ + Capacity Satisfied"),
      rciPloppable(StandardSubmenuIds.PloppableCsHigh, OccupantGroupIds.CsHigh, "Landmark + CS$$$ + Capacity Satisfied"),
      rciPloppable(StandardSubmenuIds.PloppableCoMedium, OccupantGroupIds.CoMedium, "Landmark + CO$$ + Capacity Satisfied"),
      rciPloppable(StandardSubmenuIds.PloppableCoHigh, OccupantGroupIds.CoHigh, "Landmark + CO$$$ + Capacity Satisfied"),
      rciPloppable(
        StandardSubmenuIds.PloppableFarms,
        OccupantGroupIds.IndustrialAgriculture,
        "Landmark + Agriculture + Capacity Satisfied"
      ),
      rciPloppable(
        StandardSubmenuIds.PloppableDirtyIndustry,
        OccupantGroupIds.IndustrialDirty,
        "Landmark + Dirty Industry + Capacity Satisfied"
      ),
      rciPloppable(
        StandardSubmenuIds.PloppableManufacturingIndustry,
        OccupantGroupIds.IndustrialManufacturing,
        "Landmark + Manufacturing Industry + Capacity Satisfied"
      ),
      rciPloppable(
        StandardSubmenuIds.PloppableHighTechIndustry,
        OccupantGroupIds.IndustrialHighTech,
        "Landmark + High-Tech Industry + Capacity Satisfied"
      ),
      ogRule(StandardSubmenuIds.FreightRailStations, "Rail + Freight Rail") { state =>
        state.hasOg(OccupantGroupIds.Rail) &&
          state.hasOg(OccupantGroupIds.FreightRail) &&
          !state.hasOg(OccupantGroupIds.Airport) &&
          !state.hasOg(OccupantGroupIds.Seaport)
      },
      ogRule(StandardSubmenuIds.PassengerRail, "Rail + Passenger Rail") { state =>
        state.hasOg(OccupantGroupIds.Rail) &&
          state.hasOg(OccupantGroupIds.PassengerRail) &&
          !state.hasOg(OccupantGroupIds.Monorail) &&
          !state.hasOg(OccupantGroupIds.BteHybridRailway) &&
          !state.hasOg(OccupantGroupIds.Airport) &&
          !state.hasOg(OccupantGroupIds.Seaport) &&
          !state.hasOg(OccupantGroupIds.LightRail)
      },
      ogRule(StandardSubmenuIds.Monorail, "Rail + Monorail") { state =>
        state.hasOg(OccupantGroupIds.Rail) &&
          state.hasOg(OccupantGroupIds.Monorail) &&
          !state.hasOg(OccupantGroupIds.PassengerRail) &&
          !state.hasOg(OccupantGroupIds.BteHybridRailway) &&
          !state.hasOg(OccupantGroupIds.Airport) &&
          !state.hasOg(OccupantGroupIds.Seaport) &&
          !state.hasOg(OccupantGroupIds.LightRail)
      },
      ogRule(StandardSubmenuIds.HybridRailway, "Rail + hybrid railway") { state =>
        state.hasOg(OccupantGroupIds.Rail) &&
          ((state.hasOg(OccupantGroupIds.Monorail) && state.hasOg(OccupantGroupIds.PassengerRail)) ||
            state.hasOg(OccupantGroupIds.BteHybridRailway)) &&
          !state.hasOg(OccupantGroupIds.Airport) &&
          !state.hasOg(OccupantGroupIds.Seaport) &&
          !state.hasOg(OccupantGroupIds.LightRail)
      },
      ogRule(StandardSubmenuIds.RailYards, "Rail yard or spur") { state =>
        state.hasOg(OccupantGroupIds.Rail) &&
          !state.hasOg(OccupantGroupIds.PassengerRail) &&
          !state.hasOg(OccupantGroupIds.FreightRail) &&
          !state.hasOg(OccupantGroupIds.Monorail) &&
          !state.hasOg(OccupantGroupIds.Airport) &&
          !state.hasOg(OccupantGroupIds.Seaport) &&
          // Submenus DLL 2.1.2 (upstream commit 854c864) excludes these transit groups from Yards.
          !state.hasOg(OccupantGroupIds.Bus) &&
          !state.hasOg(OccupantGroupIds.Subway) &&
          !state.hasOg(OccupantGroupIds.LightRail)
      },
      ogRule(StandardSubmenuIds.Bus, "Misc Transit + Bus") { state =>
        state.hasOg(OccupantGroupIds.MiscTransit) &&
          state.hasOg(OccupantGroupIds.Bus) &&
          !state.hasOg(OccupantGroupIds.Subway) &&
          !state.hasOg(OccupantGroupIds.LightRail) &&
          !state.hasOg(OccupantGroupIds.PassengerRail) &&
          !state.hasOg(OccupantGroupIds.Monorail) &&
          !state.hasOg(OccupantGroupIds.Airport) &&
          !state.hasOg(OccupantGroupIds.Seaport)
      },
      ogRule(StandardSubmenuIds.Subway, "Misc Transit + Subway") { state =>
        state.hasOg(OccupantGroupIds.MiscTransit) &&
          state.hasOg(OccupantGroupIds.Subway) &&
          !state.hasOg(OccupantGroupIds.LightRail) &&
          !state.hasOg(OccupantGroupIds.PassengerRail) &&
          !state.hasOg(OccupantGroupIds.Monorail) &&
          !state.hasOg(OccupantGroupIds.Airport) &&
          !state.hasOg(OccupantGroupIds.Seaport) &&
          !state.hasProperty(Sc4SubmenuProperties.CapacitySatisfied)
      },
      ogRule(StandardSubmenuIds.ElRail, "Misc Transit + elevated rail") { state =>
        state.hasOg(OccupantGroupIds.MiscTransit) &&
          state.hasOg(OccupantGroupIds.LightRail) &&
          !state.heightBelowOrEqual(15.5) &&
          !state.hasOg(OccupantGroupIds.BteGlr) &&
          !state.hasOg(OccupantGroupIds.PassengerRail) &&
          !state.hasOg(OccupantGroupIds.Monorail) &&
          !state.hasOg(OccupantGroupIds.Airport) &&
          !state.hasOg(OccupantGroupIds.Seaport)
      },
      ogRule(StandardSubmenuIds.Glr, "Misc Transit + GLR") { state =>
        state.hasOg(OccupantGroupIds.MiscTransit) &&
          ((state.hasOg(OccupantGroupIds.LightRail) && state.heightBelowOrEqual(15.5)) ||
            state.hasOg(OccupantGroupIds.BteGlr)) &&
          !state.hasOg(OccupantGroupIds.PassengerRail) &&
          !state.hasOg(OccupantGroupIds.Monorail) &&
          !state.hasOg(OccupantGroupIds.Airport) &&
          !state.hasOg(OccupantGroupIds.Seaport)
      },
      ogRule(StandardSubmenuIds.MultiModalStations, "Multi-modal rail/transit station") { state =>
        (state.hasOg(OccupantGroupIds.Rail) || state.hasOg(OccupantGroupIds.MiscTransit)) &&
          state.hasOg(OccupantGroupIds.LightRail) &&
          (state.hasOg(OccupantGroupIds.PassengerRail) || state.hasOg(OccupantGroupIds.Monorail)) &&
          !state.hasOg(OccupantGroupIds.Airport) &&
          !state.hasOg(OccupantGroupIds.Seaport)
      },
      ogRule(StandardSubmenuIds.SeaportsAndFerries, "Water Transit + ferry/seaport") { state =>
        state.hasOg(OccupantGroupIds.WaterTransit) &&
          (state.hasOg(OccupantGroupIds.PassengerFerry) ||
            state.hasOg(OccupantGroupIds.CarFerry) ||
            state.hasOg(OccupantGroupIds.Seaport)) &&
          !state.hasOg(OccupantGroupIds.Airport)
      },
      ogRule(StandardSubmenuIds.Canals, "Water Transit/Park + canal/waterway") { state =>
        (state.hasOg(OccupantGroupIds.WaterTransit) || state.hasOg(OccupantGroupIds.Park)) &&
          (state.hasOg(OccupantGroupIds.BteInlandWaterways) ||
            state.hasOg(OccupantGroupIds.SgWaterway))
      },
      ogRule(StandardSubmenuIds.Waterfront, "Water Transit + waterfront") { state =>
        state.hasOg(OccupantGroupIds.WaterTransit) &&
          state.hasOg(OccupantGroupIds.BteWaterfront) &&
          !state.hasOg(OccupantGroupIds.BteInlandWaterways) &&
          !state.hasOg(OccupantGroupIds.SgWaterway) &&
          !(state.hasOg(OccupantGroupIds.PassengerFerry) ||
            state.hasOg(OccupantGroupIds.CarFerry) ||
            state.hasOg(OccupantGroupIds.Seaport))
      },
      powerRule(StandardSubmenuIds.DirtyEnergy, "dirty power plant") { state =>
        state.hasOg(OccupantGroupIds.Power) &&
          Set(PowerPlantTypes.Coal, PowerPlantTypes.NaturalGas, PowerPlantTypes.Oil, PowerPlantTypes.Waste)
            .exists(state.hasU32Value(Sc4SubmenuProperties.PowerPlantType, _))
      },
      powerRule(StandardSubmenuIds.CleanEnergy, "clean power plant") { state =>
        state.hasOg(OccupantGroupIds.Power) &&
          Set(PowerPlantTypes.Hydrogen, PowerPlantTypes.Nuclear, PowerPlantTypes.Solar, PowerPlantTypes.Wind)
            .exists(state.hasU32Value(Sc4SubmenuProperties.PowerPlantType, _))
      },
      powerRule(StandardSubmenuIds.MiscPowerUtilities, "miscellaneous power utility") { state =>
        state.hasOg(OccupantGroupIds.Power) &&
          (!state.hasProperty(Sc4SubmenuProperties.PowerPlantType) ||
            state.hasU32Value(Sc4SubmenuProperties.PowerPlantType, PowerPlantTypes.Auxiliary))
      },
      ogRule(StandardSubmenuIds.PoliceSmall, "small police") { state =>
        state.hasOg(OccupantGroupIds.Police) &&
          (state.hasOg(OccupantGroupIds.PoliceSmall) || state.hasOg(OccupantGroupIds.PoliceKiosk)) &&
          !state.hasOg(OccupantGroupIds.PoliceBig) &&
          !state.hasOg(OccupantGroupIds.PoliceDeluxe)
      },
      ogRule(StandardSubmenuIds.PoliceLarge, "large police") { state =>
        state.hasOg(OccupantGroupIds.Police) &&
          state.hasOg(OccupantGroupIds.PoliceBig) &&
          !state.hasOg(OccupantGroupIds.PoliceDeluxe)
      },
      ogRule(StandardSubmenuIds.PoliceDeluxe, "deluxe police") { state =>
        state.hasOg(OccupantGroupIds.Police) && state.hasOg(OccupantGroupIds.PoliceDeluxe)
      },
      ogRule(StandardSubmenuIds.ElementarySchools, "elementary school") { state =>
        state.hasOg(OccupantGroupIds.School) && state.hasOg(OccupantGroupIds.SchoolElementary)
      },
      ogRule(StandardSubmenuIds.HighSchools, "high/private school") { state =>
        state.hasOg(OccupantGroupIds.School) &&
          (state.hasOg(OccupantGroupIds.SchoolHigh) || state.hasOg(OccupantGroupIds.SchoolPrivate))
      },
      ogRule(StandardSubmenuIds.HigherEducation, "college or university")(_.hasOg(OccupantGroupIds.College)),
      ogRule(StandardSubmenuIds.LibrariesAndMuseums, "library or museum") { state =>
        state.hasOg(OccupantGroupIds.Library) || state.hasOg(OccupantGroupIds.Museum)
      },
      ogRule(StandardSubmenuIds.HealthSmall, "small health") { state =>
        state.hasOg(OccupantGroupIds.Health) &&
          state.hasOg(OccupantGroupIds.Hospital) &&
          !state.hasOg(OccupantGroupIds.HealthOther) &&
          (state.hasOg(OccupantGroupIds.Clinic) ||
            (!state.hasOg(OccupantGroupIds.HealthLarge) && !state.hasOg(OccupantGroupIds.AmbulanceMaker)))
      },
      ogRule(StandardSubmenuIds.HealthMedium, "medium health") { state =>
        state.hasOg(OccupantGroupIds.Health) &&
          state.hasOg(OccupantGroupIds.Hospital) &&
          !state.hasOg(OccupantGroupIds.HealthOther) &&
          !(state.hasOg(OccupantGroupIds.Clinic) ||
            (!state.hasOg(OccupantGroupIds.HealthLarge) && !state.hasOg(OccupantGroupIds.AmbulanceMaker))) &&
          !state.patientCapacityGreaterThan(20000)
      },
      Rule(
        StandardSubmenuIds.HealthLarge,
        Sc4SubmenuProperties.HospitalPatientCapacity,
        "large health",
        state =>
          state.hasOg(OccupantGroupIds.Health) &&
            ((state.hasOg(OccupantGroupIds.HealthOther) &&
              state.hasU32Value(Sc4SubmenuProperties.BudgetItemDepartment, BudgetItemDepartments.HealthCoverage)) ||
              state.patientCapacityGreaterThan(20000))
      ),
      Rule(
        StandardSubmenuIds.Government,
        Sc4SubmenuProperties.BudgetItemDepartment,
        "government, mayor, or bureaucracy",
        state =>
          state.hasU32Value(Sc4SubmenuProperties.BudgetItemDepartment, BudgetItemDepartments.GovernmentBuildings) ||
            state.hasOg(OccupantGroupIds.MayorHouse) ||
            state.hasOg(OccupantGroupIds.Bureaucracy) ||
            state.hasOg(OccupantGroupIds.ConventionCrowd) ||
            state.hasOg(OccupantGroupIds.StockExchange) ||
            (state.hasOg(OccupantGroupIds.Courthouse) && !state.hasOg(OccupantGroupIds.Landmark))
      ),
      ogRule(StandardSubmenuIds.Religion, "church, cemetery, or religious lot") { state =>
        state.hasOg(OccupantGroupIds.Worship) ||
          state.hasOg(OccupantGroupIds.Cemetery) ||
          state.hasOg(OccupantGroupIds.BteReligious)
      },
      Rule(
        StandardSubmenuIds.Entertainment,
        Sc4SubmenuProperties.OccupantGroups,
        "entertainment landmark",
        state =>
          state.hasOg(OccupantGroupIds.Stadium) ||
            state.hasOg(OccupantGroupIds.Opera) ||
            state.hasOg(OccupantGroupIds.NiteClub) ||
            state.hasOg(OccupantGroupIds.Zoo) ||
            state.hasOg(OccupantGroupIds.StateFair) ||
            state.hasOg(OccupantGroupIds.Casino) ||
            state.hasOg(OccupantGroupIds.TvStation) ||
            state.hasU32Value(Sc4SubmenuProperties.QueryExemplarGuid, QueryExemplarGuids.RadioStation) ||
            state.hasOg(OccupantGroupIds.SgEntertainment) ||
            state.hasOg(OccupantGroupIds.BteCommEntertainment)
      )
    )

  private def rciPloppable(submenuId: Int, occupantGroup: Int, reason: String): Rule =
    ogRule(submenuId, reason) { state =>
      state.hasOg(OccupantGroupIds.Landmark) &&
        state.hasOg(occupantGroup) &&
        state.hasProperty(Sc4SubmenuProperties.CapacitySatisfied)
    }

  private def ogRule(submenuId: Int, reason: String)(matches: SnapshotState => Boolean): Rule =
    Rule(submenuId, Sc4SubmenuProperties.OccupantGroups, reason, matches)

  private def powerRule(submenuId: Int, reason: String)(matches: SnapshotState => Boolean): Rule =
    Rule(submenuId, Sc4SubmenuProperties.PowerPlantType, reason, matches)

  private def isBuildingCatalogEntry(snapshot: ExemplarPropertySnapshot): Boolean =
    ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ExemplarType).contains(ExemplarTypes.Building) &&
      ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ItemIcon).exists(_ != 0)
