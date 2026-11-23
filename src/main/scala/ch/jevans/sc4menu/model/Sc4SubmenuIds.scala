package ch.jevans.sc4menu.model

object Sc4SubmenuProperties:
  val ExemplarType: Int = 0x00000010
  val ExemplarName: Int = 0x00000020
  val ExemplarId: Int = 0x00000021
  val OccupantGroups: Int = 0xaa1dd396
  val ExemplarPatchTargets: Int = 0x0062e78a
  val BuildingSubmenus: Int = 0xaa1dd399
  val ItemName: Int = 0x899afbad
  val ItemDescription: Int = 0x8a2602a9
  val ItemIcon: Int = 0x8a2602b8
  val ItemOrder: Int = 0x8a2602b9
  val ItemSubmenu: Int = 0x8a2602ba
  val ItemButtonId: Int = 0x8a2602bb
  val ItemSubmenuParentId: Int = 0x8a2602ca
  val ItemButtonClass: Int = 0x8a2602cc
  val UserVisibleNameKey: Int = 0x8a416a99
  val ItemDescriptionKey: Int = 0xca416ab5
  val LotResourceKey: Int = 0xea260589
  // Submenus DLL names this "Conditional Building"; the older local name is kept as an alias.
  val ConditionalBuilding: Int = 0xea3209f8
  val UserVisible: Int = ConditionalBuilding
  val FloraClusterType: Int = 0x2a0348ba
  val CapacitySatisfied: Int = 0x27812834
  val GrowthStage: Int = 0x27812837
  val BudgetItemDepartment: Int = 0xea54d283
  val OccupantSize: Int = 0x27812810
  val Worth: Int = 0x8a1c3e72
  val PlopCost: Int = 0x49cac341
  val PowerPlantType: Int = 0x27812853
  val HospitalPatientCapacity: Int = 0x69220415
  val QueryExemplarGuid: Int = 0x2a499f85
  val RoadToolCatalogGroup: Int = 0x00004000
  val RailToolCatalogGroup: Int = 0x00004001
  val MiscTransitToolCatalogGroup: Int = 0x00004002
  val PowerToolCatalogGroup: Int = 0x00004003
  val WaterToolCatalogGroup: Int = 0x00004004
  val HighwayToolCatalogGroup: Int = 0x00004005
  val ToolCatalogGroups: Map[Int, Int] =
    Map(
      RoadToolCatalogGroup -> TopLevelMenuIds.Road,
      RailToolCatalogGroup -> TopLevelMenuIds.Rail,
      MiscTransitToolCatalogGroup -> TopLevelMenuIds.MiscTransit,
      PowerToolCatalogGroup -> TopLevelMenuIds.Power,
      WaterToolCatalogGroup -> TopLevelMenuIds.Water,
      HighwayToolCatalogGroup -> TopLevelMenuIds.Highway
    )
  val LotConfigSize: Int = 0x88edc790
  val LotObjectPropertyFirst: Int = 0x88edc900
  val LotObjectPropertyLast: Int = 0x88edc9ff
  val LotObjectProperties: Set[Int] = (LotObjectPropertyFirst to LotObjectPropertyLast).toSet

object ExemplarTypes:
  val Building: Int = 0x00000002
  val Flora: Int = 0x0000000f
  val LotConfiguration: Int = 0x00000010
  val MiscCatalog: Int = 0x00000028

object OccupantGroupIds:
  val Rail: Int = 0x00001300
  val Bus: Int = 0x00001301
  val Subway: Int = 0x00001302
  val LightRail: Int = 0x00001303
  val PassengerRail: Int = 0x00001305
  val FreightRail: Int = 0x00001306
  val Monorail: Int = 0x00001307
  val CarFerry: Int = 0x00001308
  val PassengerFerry: Int = 0x00001309
  val MiscTransit: Int = 0x0000130a
  val Airport: Int = 0x00001508
  val Seaport: Int = 0x00001509
  val WaterTransit: Int = 0x00001519
  val BteGlr: Int = 0xb5c00df9
  val BteHybridRailway: Int = 0xb5c00dfa
  val BteWaterfront: Int = 0xb5c00dd6
  val BteInlandWaterways: Int = 0xb5c00dd8
  val SgWaterway: Int = 0xb5c00185
  val Power: Int = 0x00001400
  val Police: Int = 0x00001500
  val Jail: Int = 0x00001501
  val PoliceBig: Int = 0x0000150d
  val PoliceSmall: Int = 0x0000150e
  val PoliceDeluxe: Int = 0x00001515
  val PoliceKiosk: Int = 0x00001516
  val School: Int = 0x00001503
  val College: Int = 0x00001504
  val Library: Int = 0x00001505
  val Museum: Int = 0x00001506
  val SchoolElementary: Int = 0x0000150f
  val SchoolHigh: Int = 0x00001510
  val SchoolPrivate: Int = 0x00001514
  val Health: Int = 0x00001507
  val Clinic: Int = 0x00001512
  val Hospital: Int = 0x00001513
  val HealthLarge: Int = 0x0000151a
  val HealthOther: Int = 0x0000151c
  val AmbulanceMaker: Int = 0x00001904
  val Landmark: Int = 0x0000150a
  val RLow: Int = 0x00011010
  val RMedium: Int = 0x00011020
  val RHigh: Int = 0x00011030
  val CsLow: Int = 0x00013110
  val CsMedium: Int = 0x00013120
  val CsHigh: Int = 0x00013130
  val CoMedium: Int = 0x00013320
  val CoHigh: Int = 0x00013330
  val IndustrialAgriculture: Int = 0x00014100
  val IndustrialDirty: Int = 0x00014200
  val IndustrialManufacturing: Int = 0x00014300
  val IndustrialHighTech: Int = 0x00014400
  val Reward: Int = 0x0000150b
  val MayorHouse: Int = 0x00001938
  val Courthouse: Int = 0x00001511
  val Bureaucracy: Int = 0x00001905
  val StockExchange: Int = 0x00001913
  val ConventionCrowd: Int = 0x00001921
  val Worship: Int = 0x00001907
  val Cemetery: Int = 0x00001700
  val BteReligious: Int = 0xb5c00ddf
  val Stadium: Int = 0x00001906
  val NiteClub: Int = 0x00001908
  val Opera: Int = 0x00001909
  val TvStation: Int = 0x00001910
  val Zoo: Int = 0x00001702
  val StateFair: Int = 0x00001925
  val Casino: Int = 0x00001940
  val SgEntertainment: Int = 0xb5c00157
  val BteCommEntertainment: Int = 0xb5c00a0a
  val Park: Int = 0x00001006

object PowerPlantTypes:
  val Coal: Int = 1
  val Hydrogen: Int = 2
  val NaturalGas: Int = 3
  val Nuclear: Int = 5
  val Oil: Int = 6
  val Solar: Int = 7
  val Waste: Int = 8
  val Wind: Int = 9
  val Auxiliary: Int = 0x0a

object BudgetItemDepartments:
  val HealthCoverage: Int = 0xaa538cb3
  val GovernmentBuildings: Int = 0xea59717a

object QueryExemplarGuids:
  val RadioStation: Int = 0x0a8b9c43

object StandardSubmenuIds:
  val PloppableRLow: Int = 0x93dadfe9
  val PloppableRMedium: Int = 0x984e5034
  val PloppableRHigh: Int = 0x9f83f133
  val PloppableCsLow: Int = 0x11bf1ca9
  val PloppableCsMedium: Int = 0x24c43253
  val PloppableCsHigh: Int = 0x9bdefe2b
  val PloppableCoMedium: Int = 0xa7ff7cf0
  val PloppableCoHigh: Int = 0xe27b7ef6
  val PloppableFarms: Int = 0xc220b7d8
  val PloppableDirtyIndustry: Int = 0x62d82695
  val PloppableManufacturingIndustry: Int = 0x68b3e5fd
  val PloppableHighTechIndustry: Int = 0x954e20fe
  val PassengerRail: Int = 0x35380c75
  val FreightRailStations: Int = 0x3557f0a1
  val RailYards: Int = 0x39ba25c7
  val HybridRailway: Int = 0x2b294cc2
  val Monorail: Int = 0x3a1d9854
  val Bus: Int = 0x1fdde184
  val Glr: Int = 0x26b51b28
  val ElRail: Int = 0x244f77e1
  val Subway: Int = 0x231a97d3
  val MultiModalStations: Int = 0x322c7959
  val SeaportsAndFerries: Int = 0x07047b22
  val Canals: Int = 0x03c6629c
  val Waterfront: Int = 0x84d42cd6
  val DirtyEnergy: Int = 0x4b465151
  val CleanEnergy: Int = 0xcde0316b
  val MiscPowerUtilities: Int = 0xd013f32d
  val PoliceSmall: Int = 0x65d88585
  val PoliceLarge: Int = 0x7d6dc8bc
  val PoliceDeluxe: Int = 0x8157ca0e
  val ElementarySchools: Int = 0x9fe5c428
  val HighSchools: Int = 0xa08063d0
  val HigherEducation: Int = 0xac706063
  val LibrariesAndMuseums: Int = 0xaedd9faa
  val HealthSmall: Int = 0xb1f7ac5b
  val HealthMedium: Int = 0xb7b594d6
  val HealthLarge: Int = 0xbc251b69
  val Government: Int = 0x9faf7a3b
  val Religion: Int = 0x26eb3057
  val Entertainment: Int = 0xbe9fda0c

  val Labels: Map[Int, String] =
    Map(
      PloppableRLow -> "Ploppable R$",
      PloppableRMedium -> "Ploppable R$$",
      PloppableRHigh -> "Ploppable R$$$",
      PloppableCsLow -> "Ploppable CS$",
      PloppableCsMedium -> "Ploppable CS$$",
      PloppableCsHigh -> "Ploppable CS$$$",
      PloppableCoMedium -> "Ploppable CO$$",
      PloppableCoHigh -> "Ploppable CO$$$",
      PloppableFarms -> "Ploppable Farms",
      PloppableDirtyIndustry -> "Ploppable Dirty Industry",
      PloppableManufacturingIndustry -> "Ploppable Manufacturing Industry",
      PloppableHighTechIndustry -> "Ploppable High-Tech Industry",
      PassengerRail -> "Passenger Rail",
      FreightRailStations -> "Freight Rail Stations",
      RailYards -> "Yards",
      HybridRailway -> "Hybrid Railway",
      Monorail -> "Monorail",
      Bus -> "Bus",
      Glr -> "GLR",
      ElRail -> "El-Rail",
      Subway -> "Subway",
      MultiModalStations -> "Multi-modal Stations",
      SeaportsAndFerries -> "Seaports and Ferry Terminals",
      Canals -> "Canals",
      Waterfront -> "Waterfront",
      DirtyEnergy -> "Dirty Energy",
      CleanEnergy -> "Clean Energy",
      MiscPowerUtilities -> "Miscellaneous Power Utilities",
      PoliceSmall -> "Small Police",
      PoliceLarge -> "Large Police",
      PoliceDeluxe -> "Deluxe Police",
      ElementarySchools -> "Elementary Schools",
      HighSchools -> "High Schools",
      HigherEducation -> "Higher Education",
      LibrariesAndMuseums -> "Libraries and Museums",
      HealthSmall -> "Small Health",
      HealthMedium -> "Medium Health",
      HealthLarge -> "Large Health",
      Government -> "Government",
      Religion -> "Churches and Cemeteries",
      Entertainment -> "Entertainment"
    )

  val LabelByHex: Map[String, String] =
    Labels.view.map { case (id, label) => Hex.u32(id) -> label }.toMap

enum ItemButtonClass(val id: Int):
  case SubmenuButton extends ItemButtonClass(1)
  case NetworkItemInSubmenu extends ItemButtonClass(2)
  case FloraItemInSubmenu extends ItemButtonClass(4)
  case BuildingUnhiddenInSubmenu extends ItemButtonClass(8)

object TopLevelMenuIds:
  val Flora: Int = 0x4a22ea06
  val Residential: Int = 0x29920899
  val Commercial: Int = 0xa998af42
  val Industrial: Int = 0xc998af00
  val Road: Int = 0x6999bf56
  val Highway: Int = 0x00000031
  val Rail: Int = 0x00000029
  val MiscTransit: Int = 0x299237bf
  val Airport: Int = 0xe99234b3
  val WaterTransit: Int = 0xa99234a6
  val Power: Int = 0x00000035
  val Water: Int = 0x00000039
  val Garbage: Int = 0x00000040
  val Police: Int = 0x00000037
  val Fire: Int = 0x00000038
  val Education: Int = 0x00000042
  val Health: Int = 0x89dd5405
  val Landmark: Int = 0x09930709
  val Reward: Int = 0x00000034
  val Park: Int = 0x00000003

  val Labels: Map[Int, String] =
    Map(
      Flora -> "Flora",
      Residential -> "Residential",
      Commercial -> "Commercial",
      Industrial -> "Industrial",
      Road -> "Road",
      Highway -> "Highway",
      Rail -> "Rail",
      MiscTransit -> "Misc Transit",
      Airport -> "Airport",
      WaterTransit -> "Water Transit",
      Power -> "Power",
      Water -> "Water",
      Garbage -> "Garbage",
      Police -> "Police",
      Fire -> "Fire",
      Education -> "Education",
      Health -> "Health",
      Landmark -> "Landmark",
      Reward -> "Reward",
      Park -> "Park"
    )

  val LabelByHex: Map[String, String] =
    Labels.view.map { case (id, label) => Hex.u32(id) -> label }.toMap

final case class CoreGameMenuGroup(label: String, topLevelMenuIds: Vector[Int]):
  def topLevelMenuHexIds: Vector[String] =
    topLevelMenuIds.map(Hex.u32)

object CoreGameMenuGroups:
  val LandscapeTools: CoreGameMenuGroup =
    CoreGameMenuGroup("Landscape Tools", Vector(TopLevelMenuIds.Flora))

  val ZoneTools: CoreGameMenuGroup =
    CoreGameMenuGroup(
      "Zone Tools",
      Vector(
        TopLevelMenuIds.Residential,
        TopLevelMenuIds.Commercial,
        TopLevelMenuIds.Industrial
      )
    )

  val TransportationTools: CoreGameMenuGroup =
    CoreGameMenuGroup(
      "Transportation Tools",
      Vector(
        TopLevelMenuIds.Road,
        TopLevelMenuIds.Highway,
        TopLevelMenuIds.Rail,
        TopLevelMenuIds.MiscTransit,
        TopLevelMenuIds.Airport,
        TopLevelMenuIds.WaterTransit
      )
    )

  val UtilitiesTools: CoreGameMenuGroup =
    CoreGameMenuGroup(
      "Utilities Tools",
      Vector(
        TopLevelMenuIds.Power,
        TopLevelMenuIds.Water,
        TopLevelMenuIds.Garbage
      )
    )

  val CivicTools: CoreGameMenuGroup =
    CoreGameMenuGroup(
      "Civic Tools",
      Vector(
        TopLevelMenuIds.Police,
        TopLevelMenuIds.Fire,
        TopLevelMenuIds.Education,
        TopLevelMenuIds.Health,
        TopLevelMenuIds.Landmark,
        TopLevelMenuIds.Reward,
        TopLevelMenuIds.Park
      )
    )

  val All: Vector[CoreGameMenuGroup] =
    Vector(LandscapeTools, ZoneTools, TransportationTools, UtilitiesTools, CivicTools)
