package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.model.{CoreGameMenuGroups, Hex, TgiKey, TopLevelMenuIds}

// Resource identities only; artwork is read from the user's installed core DATs.
final case class CoreMenuIconDescriptor(entryTgi: TgiKey, relativePath: String)

object CoreMenuIconCatalog:
  val GroupIconDescriptors: Vector[(String, CoreMenuIconDescriptor)] =
    Vector(
      CoreGameMenuGroups.LandscapeTools.label -> groupDescriptor("groups/landscape-tools.png", 0x14215e21),
      CoreGameMenuGroups.ZoneTools.label -> groupDescriptor("groups/zone-tools.png", 0x14215e22),
      CoreGameMenuGroups.TransportationTools.label -> groupDescriptor("groups/transportation-tools.png", 0x14215e23),
      CoreGameMenuGroups.UtilitiesTools.label -> groupDescriptor("groups/utilities-tools.png", 0x14215e24),
      CoreGameMenuGroups.CivicTools.label -> groupDescriptor("groups/civic-tools.png", 0x14215e25)
    )

  val ParentIconDescriptors: Vector[(String, CoreMenuIconDescriptor)] =
    Vector(
      TopLevelMenuIds.Flora -> parentDescriptor(0x8a9ab9f3),
      TopLevelMenuIds.Residential -> parentDescriptor(0x14215ec7),
      TopLevelMenuIds.Commercial -> parentDescriptor(0x14215ec1),
      TopLevelMenuIds.Industrial -> parentDescriptor(0x14215ec3),
      TopLevelMenuIds.Road -> parentDescriptor(0x8a3ed771),
      TopLevelMenuIds.Highway -> parentDescriptor(0x6a3ed75e),
      TopLevelMenuIds.Rail -> parentDescriptor(0x2a3ed76a),
      TopLevelMenuIds.MiscTransit -> parentDescriptor(0x8a3ed77b),
      TopLevelMenuIds.Airport -> parentDescriptor(0x4a3d6e6b),
      TopLevelMenuIds.WaterTransit -> parentDescriptor(0xcc291902),
      TopLevelMenuIds.Power -> parentDescriptor(0xaa3ed794),
      TopLevelMenuIds.Water -> parentDescriptor(0xaa3ed789),
      TopLevelMenuIds.Garbage -> parentDescriptor(0x14215eb9),
      TopLevelMenuIds.Police -> parentDescriptor(0x6a35b1e8),
      TopLevelMenuIds.Fire -> parentDescriptor(0xca35b679),
      TopLevelMenuIds.Landmark -> parentDescriptor(0x4a8b79c2),
      TopLevelMenuIds.Reward -> parentDescriptor(0xeab7ea76),
      TopLevelMenuIds.Park -> parentDescriptor(0x14215ec6)
    ).map { case (parentId, descriptor) => Hex.u32(parentId) -> descriptor }

  private def groupDescriptor(relativePath: String, instanceId: Int): CoreMenuIconDescriptor =
    CoreMenuIconDescriptor(
      entryTgi = TgiKey(TgiKey.PngType, 0x00000001, instanceId),
      relativePath = relativePath
    )

  private def parentDescriptor(instanceId: Int): CoreMenuIconDescriptor =
    CoreMenuIconDescriptor(
      entryTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, instanceId),
      relativePath = s"parents/${Hex.u32(instanceId)}.png"
    )
