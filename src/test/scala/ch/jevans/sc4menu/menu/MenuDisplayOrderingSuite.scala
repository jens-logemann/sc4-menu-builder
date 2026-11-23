package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.menu.{
  LocatedSubmenuButton,
  MenuDisplayOrdering,
  MenuEntrySourceOrder,
  NativeBuildingOrdering,
  NativeFloraOrdering,
  PatchedItemKind,
  SubmenuButtonDefinition
}
import ch.jevans.sc4menu.model.{Hex, TgiKey}

import java.nio.file.Path

class MenuDisplayOrderingSuite extends munit.FunSuite:
  test("sorts catalog entries by Item Order before target TGI") {
    val earlyOrder = TgiKey(TgiKey.ExemplarType, 0x00000002, 0x000000ff)
    val laterOrderLowIid = TgiKey(TgiKey.ExemplarType, 0x00000002, 0x00000001)

    val sorted =
      Vector(laterOrderLowIid -> "Later", earlyOrder -> "Early")
        .sortBy { case (tgi, label) => MenuDisplayOrdering.entrySortKey(Some(if label == "Early" then 1 else 2), tgi, label) }

    assertEquals(sorted.head._1, earlyOrder)
  }

  test("sorts Item Order as a signed 32-bit value") {
    val ffOrder = java.lang.Integer.parseUnsignedInt("FF000000", 16)
    val earlyHighBitOrder = TgiKey(TgiKey.ExemplarType, 0x00000002, 0x000000ff)
    val zeroOrder = TgiKey(TgiKey.ExemplarType, 0x00000002, 0x00000001)

    val sorted =
      Vector(zeroOrder -> Some(0), earlyHighBitOrder -> Some(ffOrder))
        .sortBy { case (tgi, order) => MenuDisplayOrdering.entrySortKey(order, tgi, tgi.display) }

    assertEquals(sorted.head._1, earlyHighBitOrder)
  }

  test("treats missing Item Order as native default 1000 and uses unsigned instance IDs as fallback") {
    val explicitBeforeDefault = TgiKey(TgiKey.ExemplarType, 0x00000001, 0x00000002)
    val missingHighSignedIid = TgiKey(TgiKey.ExemplarType, 0x00000001, 0xffffffff)
    val missingLowIid = TgiKey(TgiKey.ExemplarType, 0x00000001, 0x00000001)
    val explicitAfterDefault = TgiKey(TgiKey.ExemplarType, 0x00000001, 0x00000003)

    val sorted =
      Vector(
        missingHighSignedIid -> None,
        explicitAfterDefault -> Some(1001),
        explicitBeforeDefault -> Some(999),
        missingLowIid -> None
      ).sortBy { case (tgi, order) => MenuDisplayOrdering.entrySortKey(order, tgi, tgi.display) }
        .map(_._1)

    assertEquals(sorted, Vector(explicitBeforeDefault, missingLowIid, missingHighSignedIid, explicitAfterDefault))
  }

  test("sorts building entries by native packed Item Order and Plop Cost") {
    val lowCostLateLoad = TgiKey(TgiKey.ExemplarType, 0x73156766, 0x00000001)
    val highCostEarlyLoad = TgiKey(TgiKey.ExemplarType, 0x73156766, 0x00000002)
    val laterOrderLowestCost = TgiKey(TgiKey.ExemplarType, 0x73156766, 0x00000003)

    val sorted =
      Vector(
        (laterOrderLowestCost, "Item order wins first", Some(2), Some(1L), Some(1 -> 0)),
        (highCostEarlyLoad, "Cost 500", Some(1), Some(500L), Some(1 -> 0)),
        (lowCostLateLoad, "Cost 100", Some(1), Some(100L), Some(99 -> 0))
      ).sortBy { case (tgi, label, order, plopCost, sourceLoadOrder) =>
        MenuDisplayOrdering.entrySortKey(
          PatchedItemKind.Building,
          order,
          plopCost,
          sourceLoadOrder,
          None,
          tgi,
          label
        )
      }

    assertEquals(sorted.map(_._2), Vector("Cost 100", "Cost 500", "Item order wins first"))
  }

  test("treats missing building Item Order and Plop Cost as native zero defaults") {
    val missing = TgiKey(TgiKey.ExemplarType, 0x73156766, 0x00000001)
    val explicitCatalogDefault = TgiKey(TgiKey.ExemplarType, 0x73156766, 0x00000002)

    val sorted =
      Vector(
        (explicitCatalogDefault, "Explicit order one", Some(1), Some(0L)),
        (missing, "Missing native building defaults", None, None)
      ).sortBy { case (tgi, label, order, plopCost) =>
        MenuDisplayOrdering.entrySortKey(PatchedItemKind.Building, order, plopCost, tgi, label)
      }

    assertEquals(sorted.map(_._2), Vector("Missing native building defaults", "Explicit order one"))
  }

  test("missing Flora order sorts at zero between explicit signed neighboring orders") {
    val rows = Vector("Positive" -> Some(1), "Missing" -> None, "Negative" -> Some(-1))
    val sorted = rows.zipWithIndex.sortBy { case ((label, order), index) =>
      MenuDisplayOrdering.entrySortKey(PatchedItemKind.Flora, order, None,
        TgiKey(TgiKey.ExemplarType, 1, index), label)
    }
    assertEquals(sorted.map(_._1._1), Vector("Negative", "Missing", "Positive"))
  }

  test("missing Flora order shares the explicit zero native tie key") {
    val target = TgiKey(TgiKey.ExemplarType, 1, 2)
    def key(order: Option[Int]) = MenuDisplayOrdering.entrySortKey(
      PatchedItemKind.Flora, order, None, Some(2 -> 3), None, Some(4L), target, "Same"
    )
    assertEquals(key(None), key(Some(0)))
    assertEquals(MenuDisplayOrdering.entrySortKey(PatchedItemKind.Network, None, None, target, "Same")._1, 1000L)
  }

  test("uses native zero Item Order display default for Flora") {
    assertEquals(MenuDisplayOrdering.itemOrderDisplayDefault(PatchedItemKind.Flora), 0L)
  }

  test("uses the native building hash bucket as a tie-breaker for equal building sort values") {
    val nativeOrdering = NativeBuildingOrdering(buildingCount = 9264, bucketCount = 12289)
    val rows =
      Vector(
        ("Domino's", "D65A9309"),
        ("Subway", "B65A1F4D"),
        ("Little Chef Diner", "75FBE679"),
        ("Taco Johns", "B65A1DFE")
      )

    val sorted =
      rows.sortBy { case (label, iid) =>
        val key = building(iid)
        MenuDisplayOrdering.entrySortKey(
          PatchedItemKind.Building,
          Some(0),
          Some(500L),
          Some(0 -> 0),
          None,
          nativeOrdering.orderKey(PatchedItemKind.Building, key),
          key,
          label
        )
      }.map(_._1)

    assertEquals(sorted, Vector("Taco Johns", "Subway", "Little Chef Diner", "Domino's"))
  }

  test("uses the executable prime capacity table for native building ordering") {
    assertEquals(NativeBuildingOrdering.bucketCountForBuildingCount(0), 193)
    assertEquals(NativeBuildingOrdering.bucketCountForBuildingCount(100), 193)
    assertEquals(NativeBuildingOrdering.bucketCountForBuildingCount(193), 193)
    assertEquals(NativeBuildingOrdering.bucketCountForBuildingCount(194), 389)
    assertEquals(NativeBuildingOrdering.bucketCountForBuildingCount(6151), 6151)
    assertEquals(NativeBuildingOrdering.bucketCountForBuildingCount(6152), 12289)
  }

  test("matches the observed commercial ploppable order for equal cost-1000 building entries") {
    val nativeOrdering = NativeBuildingOrdering(buildingCount = 9264, bucketCount = 12289)
    val rows =
      Vector(
        ("Rick's Cafe", "56E49A4E"),
        ("Studio Diner", "75FBADC0"),
        ("Kroger", "F63075AA"),
        ("Dillards", "F49BA2C1"),
        ("Deli", "766C89B0"),
        ("Monroe Place", "93898C55")
      )

    val sorted =
      rows.sortBy { case (label, iid) =>
        val key = building(iid)
        MenuDisplayOrdering.entrySortKey(
          PatchedItemKind.Building,
          Some(0),
          Some(1000L),
          Some(0 -> 0),
          None,
          nativeOrdering.orderKey(PatchedItemKind.Building, key),
          key,
          label
        )
      }.map(_._1)

    assertEquals(sorted, Vector("Deli", "Kroger", "Studio Diner", "Monroe Place", "Dillards", "Rick's Cafe"))
  }

  test("keeps Flora source package order before native source-bucket order for equal Item Order") {
    val poplarsLowerIid = flora("AF447700")
    val aldersHigherIid = flora("AF447720")
    val order = Some(java.lang.Integer.parseUnsignedInt("FFFFFFA0", 16))
    val nativeOrdering =
      NativeFloraOrdering(
        Map(
          poplarsLowerIid -> 0L,
          aldersHigherIid -> 1L
        )
      )

    val sorted =
      Vector(
        (poplarsLowerIid, "Poplars evergreen", Some(20 -> 0)),
        (aldersHigherIid, "Alders evergreen", Some(10 -> 0))
      ).sortBy { case (tgi, label, sourceLoadOrder) =>
        MenuDisplayOrdering.entrySortKey(
          PatchedItemKind.Flora,
          order,
          None,
          sourceLoadOrder,
          None,
          nativeOrdering.orderKey(PatchedItemKind.Flora, tgi),
          tgi,
          label
        )
      }

    assertEquals(sorted.map(_._2), Vector("Alders evergreen", "Poplars evergreen"))
  }

  test("uses native Flora source-bucket order instead of raw DBPF entry ordinal within one source") {
    val nativeOrdering =
      NativeFloraOrdering(
        Map(
          flora("5F83000C") -> 0L,
          flora("5F83000E") -> 1L,
          flora("5F830011") -> 2L,
          flora("5F830014") -> 3L,
          flora("5F83001B") -> 4L,
          flora("5F83001E") -> 5L,
          flora("5F830021") -> 6L
        )
      )
    val rows =
      Vector(
        ("SimFox Large Plane Trees", "5F830021", 0),
        ("SimFox Big Round Tree", "5F83001E", 150),
        ("SimFox Ceder", "5F83000E", 154),
        ("SimFox Eucalyptus", "5F830011", 158),
        ("SimFox Small Mapple Tree", "5F83001B", 162),
        ("SimFox Willow Trees", "5F83000C", 166),
        ("SimFox Willow Tree #4", "5F830014", 172)
      )

    val sorted =
      rows.sortBy { case (label, iid, entryOrdinal) =>
        val key = flora(iid)
        MenuDisplayOrdering.entrySortKey(
          PatchedItemKind.Flora,
          Some(0),
          None,
          Some(20 -> entryOrdinal),
          None,
          nativeOrdering.orderKey(PatchedItemKind.Flora, key),
          key,
          label
        )
      }.map(_._1)

    assertEquals(
      sorted,
      Vector(
        "SimFox Willow Trees",
        "SimFox Ceder",
        "SimFox Eucalyptus",
        "SimFox Willow Tree #4",
        "SimFox Small Mapple Tree",
        "SimFox Big Round Tree",
        "SimFox Large Plane Trees"
      )
    )
  }

  test("uses target load order before target TGI for catalog entry ties") {
    val poplarsLowerIid = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf447700)
    val aldersHigherIid = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf447720)
    val order = Some(java.lang.Integer.parseUnsignedInt("FFFFFFA0", 16))

    val sorted =
      Vector(
        (poplarsLowerIid, "Poplars evergreen", Some(20 -> 0)),
        (aldersHigherIid, "Alders evergreen", Some(10 -> 0))
      ).sortBy { case (tgi, label, sourceLoadOrder) =>
        MenuDisplayOrdering.entrySortKey(order, sourceLoadOrder, None, tgi, label)
      }

    assertEquals(sorted.map(_._2), Vector("Alders evergreen", "Poplars evergreen"))
  }

  test("keeps source entry order before target TGI for unresolved same-package catalog ties") {
    val earlyOrdinalHighIid = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x5f830021)
    val lateOrdinalLowIid = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x5f83000c)
    val order = Some(0)

    val sorted =
      Vector(
        (lateOrdinalLowIid, "Lower target TGI", Some(10 -> 2)),
        (earlyOrdinalHighIid, "Earlier source row", Some(10 -> 1))
      ).sortBy { case (tgi, label, sourceLoadOrder) =>
        MenuDisplayOrdering.entrySortKey(order, sourceLoadOrder, None, tgi, label)
      }

    assertEquals(sorted.map(_._2), Vector("Earlier source row", "Lower target TGI"))
  }

  test("uses patch source order only after target load order for equal Item Order") {
    val targetLoadsFirst = TgiKey(TgiKey.ExemplarType, 0x73156766, 0x00000002)
    val patchLoadsFirst = TgiKey(TgiKey.ExemplarType, 0x73156766, 0x00000001)
    val order = Some(1)
    val latePatch = MenuEntrySourceOrder(10, 0, 0, 0)
    val earlyPatch = MenuEntrySourceOrder(1, 0, 0, 0)

    val sorted =
      Vector(
        (patchLoadsFirst, "Patch order first", Some(20 -> 0), earlyPatch),
        (targetLoadsFirst, "Target load first", Some(10 -> 0), latePatch)
      ).sortBy { case (tgi, label, sourceLoadOrder, patchSourceOrder) =>
        MenuDisplayOrdering.entrySortKey(order, sourceLoadOrder, Some(patchSourceOrder), tgi, label)
      }

    assertEquals(sorted.map(_._2), Vector("Target load first", "Patch order first"))
  }

  test("uses patch source order when target load order is unavailable") {
    val latePatchTarget = TgiKey(TgiKey.ExemplarType, 0x73156766, 0x00000001)
    val earlyPatchTarget = TgiKey(TgiKey.ExemplarType, 0x73156766, 0x00000002)
    val order = Some(1)
    val latePatch = MenuEntrySourceOrder(10, 0, 0, 0)
    val earlyPatch = MenuEntrySourceOrder(1, 0, 0, 0)

    val sorted =
      Vector(
        (latePatchTarget, "Late patch", latePatch),
        (earlyPatchTarget, "Early patch", earlyPatch)
      ).sortBy { case (tgi, label, patchSourceOrder) =>
        MenuDisplayOrdering.entrySortKey(order, None, Some(patchSourceOrder), tgi, label)
      }

    assertEquals(sorted.map(_._2), Vector("Early patch", "Late patch"))
  }

  test("uses path order before button ID for submenu buttons with identical Item Order") {
    val industrial =
      button(
        id = "0xB13F4873",
        path = "899-submenus/sebamarynissen.sc4-submenu-collection/buttons/industrial-scenes_0xb13f4873.dat",
        itemOrder = 0
      )
    val forestry =
      button(
        id = "0x7D5438B3",
        path = "899-submenus/z_Synthetic Submenus/buttons/button-forrestry-scenes.dat",
        itemOrder = 0
      )

    val sorted = Vector(forestry, industrial).sortBy(MenuDisplayOrdering.buttonSortKey)

    assertEquals(sorted.map(_.definition.buttonId.get), Vector("0xB13F4873", "0x7D5438B3"))
  }

  private def button(id: String, path: String, itemOrder: Int): LocatedSubmenuButton =
    LocatedSubmenuButton(
      SubmenuButtonDefinition(
        entryTgi = TgiKey(TgiKey.ExemplarType, 0, 0),
        buttonId = Some(id),
        parentId = Some("0x4A22EA06"),
        buttonClass = Some("0x00000001"),
        order = Some(Hex.u32(itemOrder)),
        icon = None,
        nameKey = None,
        descriptionKey = None
      ),
      Path.of(path)
    )

  private def building(iidHex: String): TgiKey =
    TgiKey(TgiKey.ExemplarType, 0x73156766, java.lang.Integer.parseUnsignedInt(iidHex, 16))

  private def flora(iidHex: String): TgiKey =
    TgiKey(TgiKey.ExemplarType, 0xe83e0437, java.lang.Integer.parseUnsignedInt(iidHex, 16))
end MenuDisplayOrderingSuite
