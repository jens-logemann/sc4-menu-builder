package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{ExemplarProperties, ExemplarPropertySnapshot}
import ch.jevans.sc4menu.model.{
  ExemplarTypes,
  Hex,
  OccupantGroupIds,
  Sc4SubmenuProperties,
  StandardSubmenuIds,
  TopLevelMenuIds
}

enum VanillaMenuPlacementSource:
  case OccupantGroups
  case ItemSubmenu
  case BuildingSubmenus
  case ItemSubmenuParentId
  case FloraCatalog
  case ToolCatalogGroup
  case ImplicitSubmenuCategory

final case class VanillaMenuPlacement(
    menuId: String,
    menuLabel: String,
    source: VanillaMenuPlacementSource,
    sourceValue: String,
    sourcePropertyId: Option[Int] = None
)

object VanillaMenuRules:
  val OccupantGroupToTopLevelMenu: Map[Int, Int] =
    Map(
      OccupantGroupIds.Rail -> TopLevelMenuIds.Rail,
      OccupantGroupIds.MiscTransit -> TopLevelMenuIds.MiscTransit,
      OccupantGroupIds.Airport -> TopLevelMenuIds.Airport,
      OccupantGroupIds.WaterTransit -> TopLevelMenuIds.WaterTransit,
      OccupantGroupIds.Power -> TopLevelMenuIds.Power,
      0x1401 -> TopLevelMenuIds.Water,
      0x1402 -> TopLevelMenuIds.Garbage,
      OccupantGroupIds.Police -> TopLevelMenuIds.Police,
      OccupantGroupIds.Jail -> TopLevelMenuIds.Police,
      0x1502 -> TopLevelMenuIds.Fire,
      OccupantGroupIds.School -> TopLevelMenuIds.Education,
      OccupantGroupIds.College -> TopLevelMenuIds.Education,
      OccupantGroupIds.Library -> TopLevelMenuIds.Education,
      OccupantGroupIds.Museum -> TopLevelMenuIds.Education,
      OccupantGroupIds.Health -> TopLevelMenuIds.Health,
      OccupantGroupIds.Landmark -> TopLevelMenuIds.Landmark,
      OccupantGroupIds.Reward -> TopLevelMenuIds.Reward,
      OccupantGroupIds.Park -> TopLevelMenuIds.Park
    )

  val InterestingProperties: Set[Int] =
    Set(
      Sc4SubmenuProperties.OccupantGroups,
      Sc4SubmenuProperties.ItemSubmenu,
      Sc4SubmenuProperties.ItemButtonId,
      Sc4SubmenuProperties.ItemOrder,
      Sc4SubmenuProperties.ItemIcon,
      Sc4SubmenuProperties.ItemName,
      Sc4SubmenuProperties.ItemDescription,
      Sc4SubmenuProperties.UserVisibleNameKey,
      Sc4SubmenuProperties.ItemDescriptionKey,
      Sc4SubmenuProperties.UserVisible,
      Sc4SubmenuProperties.BuildingSubmenus,
      Sc4SubmenuProperties.ItemSubmenuParentId,
      Sc4SubmenuProperties.ItemButtonClass,
      Sc4SubmenuProperties.CapacitySatisfied,
      Sc4SubmenuProperties.BudgetItemDepartment,
      Sc4SubmenuProperties.OccupantSize,
      Sc4SubmenuProperties.PowerPlantType,
      Sc4SubmenuProperties.HospitalPatientCapacity,
      Sc4SubmenuProperties.QueryExemplarGuid
    ) ++ Sc4SubmenuProperties.ToolCatalogGroups.keySet

  def placements(snapshot: ExemplarPropertySnapshot): Vector[VanillaMenuPlacement] =
    val dllPlacements = buildingSubmenuPlacements(snapshot) ++ itemSubmenuParentPlacements(snapshot)
    if dllPlacements.nonEmpty then dllPlacements
    else
      val explicitPlacements = itemSubmenuPlacements(snapshot)
      if explicitPlacements.nonEmpty then explicitPlacements
      else
        val implicitPlacements = toolCatalogGroupPlacements(snapshot) ++ implicitSubmenuCategoryPlacements(snapshot)
        if implicitPlacements.nonEmpty then implicitPlacements ++ implicitTopLevelOccupantGroupPlacements(snapshot, implicitPlacements)
        else
          val floraPlacements = floraCatalogPlacements(snapshot)
          if floraPlacements.nonEmpty then floraPlacements
          else occupantGroupPlacements(snapshot)

  def buildingSubmenuPlacements(snapshot: ExemplarPropertySnapshot): Vector[VanillaMenuPlacement] =
    if !isBuildingCatalogEntry(snapshot) then Vector.empty
    else
      menuValues(snapshot, Sc4SubmenuProperties.BuildingSubmenus)
        .map { rawValue =>
          val menuId = ExemplarProperties.parseU32(rawValue).map(Hex.u32).getOrElse(rawValue)
          VanillaMenuPlacement(
            menuId = menuId,
            menuLabel = TopLevelMenuIds.LabelByHex.getOrElse(menuId, menuId),
            source = VanillaMenuPlacementSource.BuildingSubmenus,
            sourceValue = rawValue,
            sourcePropertyId = Some(Sc4SubmenuProperties.BuildingSubmenus)
          )
        }
        .distinct

  def occupantGroupPlacements(snapshot: ExemplarPropertySnapshot): Vector[VanillaMenuPlacement] =
    if !isBuildingCatalogEntry(snapshot) then Vector.empty
    else
      ExemplarProperties.values(snapshot, Sc4SubmenuProperties.OccupantGroups)
        .flatMap(value => ExemplarProperties.parseU32(value).map(group => value -> group))
        .flatMap { case (rawValue, group) =>
          OccupantGroupToTopLevelMenu.get(group).map { menuId =>
            val menuIdHex = Hex.u32(menuId)
            VanillaMenuPlacement(
              menuId = menuIdHex,
              menuLabel = TopLevelMenuIds.LabelByHex.getOrElse(menuIdHex, menuIdHex),
              source = VanillaMenuPlacementSource.OccupantGroups,
              sourceValue = rawValue,
              sourcePropertyId = Some(Sc4SubmenuProperties.OccupantGroups)
            )
          }
        }
        .distinct

  def isBuildingExemplar(snapshot: ExemplarPropertySnapshot): Boolean =
    ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ExemplarType)
      .contains(ExemplarTypes.Building)

  def isBuildingCatalogEntry(snapshot: ExemplarPropertySnapshot): Boolean =
    isBuildingExemplar(snapshot) && hasNonZeroItemIcon(snapshot)

  def itemSubmenuPlacements(snapshot: ExemplarPropertySnapshot): Vector[VanillaMenuPlacement] =
    ExemplarProperties.values(snapshot, Sc4SubmenuProperties.ItemSubmenu)
      .map { rawValue =>
        val menuId = ExemplarProperties.parseU32(rawValue).map(Hex.u32).getOrElse(rawValue)
        VanillaMenuPlacement(
          menuId = menuId,
          menuLabel = TopLevelMenuIds.LabelByHex.getOrElse(menuId, menuId),
          source = VanillaMenuPlacementSource.ItemSubmenu,
          sourceValue = rawValue,
          sourcePropertyId = Some(Sc4SubmenuProperties.ItemSubmenu)
        )
      }
      .distinct

  def toolCatalogGroupPlacements(snapshot: ExemplarPropertySnapshot): Vector[VanillaMenuPlacement] =
    if !isToolCatalogEntry(snapshot) then Vector.empty
    else
      Sc4SubmenuProperties.ToolCatalogGroups.toVector.flatMap { case (propertyId, menuId) =>
        Option.when(snapshot.hasProperty(propertyId)) {
          val menuIdHex = Hex.u32(menuId)
          VanillaMenuPlacement(
            menuId = menuIdHex,
            menuLabel = TopLevelMenuIds.LabelByHex.getOrElse(menuIdHex, menuIdHex),
            source = VanillaMenuPlacementSource.ToolCatalogGroup,
            sourceValue = Hex.u32(propertyId),
            sourcePropertyId = Some(propertyId)
          )
        }
      }.distinct

  def floraCatalogPlacements(snapshot: ExemplarPropertySnapshot): Vector[VanillaMenuPlacement] =
    if !isFloraCatalogEntry(snapshot) then Vector.empty
    else
      val menuIdHex = Hex.u32(TopLevelMenuIds.Flora)
      Vector(
        VanillaMenuPlacement(
          menuId = menuIdHex,
          menuLabel = TopLevelMenuIds.LabelByHex.getOrElse(menuIdHex, menuIdHex),
          source = VanillaMenuPlacementSource.FloraCatalog,
          sourceValue = Hex.u32(ExemplarTypes.Flora),
          sourcePropertyId = Some(Sc4SubmenuProperties.ExemplarType)
        )
      )

  def implicitSubmenuCategoryPlacements(snapshot: ExemplarPropertySnapshot): Vector[VanillaMenuPlacement] =
    SubmenusDllImplicitRules.placements(snapshot)

  def itemSubmenuParentPlacements(snapshot: ExemplarPropertySnapshot): Vector[VanillaMenuPlacement] =
    menuValues(snapshot, Sc4SubmenuProperties.ItemSubmenuParentId)
      .map { rawValue =>
        val menuId = ExemplarProperties.parseU32(rawValue).map(Hex.u32).getOrElse(rawValue)
        VanillaMenuPlacement(
          menuId = menuId,
          menuLabel = TopLevelMenuIds.LabelByHex.getOrElse(menuId, menuId),
          source = VanillaMenuPlacementSource.ItemSubmenuParentId,
          sourceValue = rawValue,
          sourcePropertyId = Some(Sc4SubmenuProperties.ItemSubmenuParentId)
        )
      }
      .distinct

  private val RciPloppableSubmenus: Set[String] =
    Set(
      StandardSubmenuIds.PloppableRLow,
      StandardSubmenuIds.PloppableRMedium,
      StandardSubmenuIds.PloppableRHigh,
      StandardSubmenuIds.PloppableCsLow,
      StandardSubmenuIds.PloppableCsMedium,
      StandardSubmenuIds.PloppableCsHigh,
      StandardSubmenuIds.PloppableCoMedium,
      StandardSubmenuIds.PloppableCoHigh,
      StandardSubmenuIds.PloppableFarms,
      StandardSubmenuIds.PloppableDirtyIndustry,
      StandardSubmenuIds.PloppableManufacturingIndustry,
      StandardSubmenuIds.PloppableHighTechIndustry
    ).map(Hex.u32)

  private val RailSubmenus: Set[String] =
    Set(
      StandardSubmenuIds.FreightRailStations,
      StandardSubmenuIds.PassengerRail,
      StandardSubmenuIds.Monorail,
      StandardSubmenuIds.HybridRailway,
      StandardSubmenuIds.MultiModalStations,
      StandardSubmenuIds.RailYards
    ).map(Hex.u32)

  private val MiscTransitSubmenus: Set[String] =
    Set(
      StandardSubmenuIds.Bus,
      StandardSubmenuIds.Subway,
      StandardSubmenuIds.ElRail,
      StandardSubmenuIds.Glr,
      StandardSubmenuIds.MultiModalStations
    ).map(Hex.u32)

  private val WaterTransitSubmenus: Set[String] =
    Set(StandardSubmenuIds.SeaportsAndFerries, StandardSubmenuIds.Canals, StandardSubmenuIds.Waterfront).map(Hex.u32)

  private val PowerSubmenus: Set[String] =
    Set(StandardSubmenuIds.DirtyEnergy, StandardSubmenuIds.CleanEnergy, StandardSubmenuIds.MiscPowerUtilities).map(Hex.u32)

  private val PoliceSubmenus: Set[String] =
    Set(StandardSubmenuIds.PoliceSmall, StandardSubmenuIds.PoliceLarge, StandardSubmenuIds.PoliceDeluxe).map(Hex.u32)

  private val EducationSubmenus: Set[String] =
    Set(
      StandardSubmenuIds.ElementarySchools,
      StandardSubmenuIds.HighSchools,
      StandardSubmenuIds.HigherEducation,
      StandardSubmenuIds.LibrariesAndMuseums
    ).map(Hex.u32)

  private val HealthSubmenus: Set[String] =
    Set(StandardSubmenuIds.HealthSmall, StandardSubmenuIds.HealthMedium, StandardSubmenuIds.HealthLarge).map(Hex.u32)

  private val GovernmentReligionEntertainmentSubmenus: Set[String] =
    Set(StandardSubmenuIds.Government, StandardSubmenuIds.Religion, StandardSubmenuIds.Entertainment).map(Hex.u32)

  private val ParkExcludedSubmenus: Set[String] =
    Set(StandardSubmenuIds.Canals, StandardSubmenuIds.Religion, StandardSubmenuIds.Entertainment).map(Hex.u32)

  private def implicitTopLevelOccupantGroupPlacements(
      snapshot: ExemplarPropertySnapshot,
      implicitPlacements: Vector[VanillaMenuPlacement]
  ): Vector[VanillaMenuPlacement] =
    if !isBuildingCatalogEntry(snapshot) then Vector.empty
    else
      val implicitMenuIds = implicitPlacements.map(_.menuId).toSet
      occupantGroupPlacements(snapshot).filter(topLevelPlacementRetained(snapshot, implicitMenuIds))

  private def topLevelPlacementRetained(
      snapshot: ExemplarPropertySnapshot,
      implicitMenuIds: Set[String]
  )(placement: VanillaMenuPlacement): Boolean =
    val retainedIfNoImplicitChild = (children: Set[String]) => !implicitMenuIds.exists(children.contains)
    placement.menuId match
      case menuId if menuId == Hex.u32(TopLevelMenuIds.Rail) =>
        retainedIfNoImplicitChild(RailSubmenus)
      case menuId if menuId == Hex.u32(TopLevelMenuIds.MiscTransit) =>
        retainedIfNoImplicitChild(MiscTransitSubmenus)
      case menuId if menuId == Hex.u32(TopLevelMenuIds.WaterTransit) =>
        retainedIfNoImplicitChild(WaterTransitSubmenus)
      case menuId if menuId == Hex.u32(TopLevelMenuIds.Power) =>
        retainedIfNoImplicitChild(PowerSubmenus)
      case menuId if menuId == Hex.u32(TopLevelMenuIds.Police) =>
        retainedIfNoImplicitChild(PoliceSubmenus)
      case menuId if menuId == Hex.u32(TopLevelMenuIds.Education) =>
        retainedIfNoImplicitChild(EducationSubmenus)
      case menuId if menuId == Hex.u32(TopLevelMenuIds.Health) =>
        retainedIfNoImplicitChild(HealthSubmenus)
      case menuId if menuId == Hex.u32(TopLevelMenuIds.Landmark) =>
        retainedIfNoImplicitChild(RciPloppableSubmenus ++ GovernmentReligionEntertainmentSubmenus)
      case menuId if menuId == Hex.u32(TopLevelMenuIds.Reward) =>
        ExemplarProperties.firstBoolean(snapshot, Sc4SubmenuProperties.ConditionalBuilding).contains(true) ||
          retainedIfNoImplicitChild(GovernmentReligionEntertainmentSubmenus)
      case menuId if menuId == Hex.u32(TopLevelMenuIds.Park) =>
        retainedIfNoImplicitChild(ParkExcludedSubmenus)
      case _ =>
        true

  def isToolCatalogEntry(snapshot: ExemplarPropertySnapshot): Boolean =
    ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ExemplarType).contains(ExemplarTypes.MiscCatalog) &&
      hasNonZeroItemIcon(snapshot) &&
      ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ItemButtonId).exists(_ != 0)

  def isFloraCatalogEntry(snapshot: ExemplarPropertySnapshot): Boolean =
    ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ExemplarType).contains(ExemplarTypes.Flora) &&
      hasNonZeroItemIcon(snapshot) &&
      ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ItemButtonId).exists(_ != 0)

  private def menuValues(snapshot: ExemplarPropertySnapshot, propertyId: Int): Vector[String] =
    ExemplarProperties.values(snapshot, propertyId)
      .filter(value => ExemplarProperties.parseU32(value).forall(_ != 0))

  private def hasNonZeroItemIcon(snapshot: ExemplarPropertySnapshot): Boolean =
    ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ItemIcon)
      .exists(_ != 0)
