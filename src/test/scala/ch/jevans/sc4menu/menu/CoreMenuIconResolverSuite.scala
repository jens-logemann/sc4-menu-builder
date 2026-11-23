package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.testing.LocalTestPaths

import ch.jevans.sc4menu.dbpf.DbpfPackageIndexer
import ch.jevans.sc4menu.menu.CoreMenuIconResolver
import ch.jevans.sc4menu.model.{CoreGameMenuGroups, Hex, ResourceKind, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.scan.CoreGameScanner

import java.io.ByteArrayInputStream
import java.nio.file.Files
import javax.imageio.ImageIO

class CoreMenuIconResolverSuite extends munit.FunSuite:
  test("resolves core menu icons from local SimCity DATs when available") {
    val gameData = LocalTestPaths.gameDataFolder

    if !Files.exists(gameData) then
      println(s"Skipping local SC4 core-menu icon integration test; missing $gameData")
    else
      val coreFiles = CoreGameScanner().scan(Some(gameData)).files
      val coreIndex = DbpfPackageIndexer(parallelism = 2).index(coreFiles, includeDisabled = true)
      val icons = CoreMenuIconResolver.resolve(coreIndex.packages)

      val fire = icons.parentIcon(Hex.u32(TopLevelMenuIds.Fire))
      assert(fire.nonEmpty, "Expected a visible catalog icon for the Fire top-level menu.")
      assertEquals(fire.get.kind, ResourceKind.PngImage)
      assert(
        Option(ImageIO.read(ByteArrayInputStream(fire.get.bytes))).nonEmpty,
        "Expected the resolved Fire icon bytes to be readable as PNG image data."
      )

      assert(
        icons.parentIcon(Hex.u32(TopLevelMenuIds.Road)).nonEmpty,
        "Expected the Road top-level menu icon via the core Misc Catalog icon reference."
      )
      Vector(TopLevelMenuIds.Airport, TopLevelMenuIds.WaterTransit, TopLevelMenuIds.Landmark).foreach { id =>
        assert(
          icons.parentIcon(Hex.u32(id)).nonEmpty,
          s"Expected a resolved or representative core icon for ${TopLevelMenuIds.Labels(id)}."
        )
      }
      CoreGameMenuGroups.All.foreach { group =>
        assert(icons.groupIcon(group.label).nonEmpty, s"Expected a representative icon for ${group.label}.")
      }
      assertCoreGroupIcon(icons, CoreGameMenuGroups.LandscapeTools.label, 0x14215e21)
      assertCoreGroupIcon(icons, CoreGameMenuGroups.ZoneTools.label, 0x14215e22)
      assertCoreGroupIcon(icons, CoreGameMenuGroups.TransportationTools.label, 0x14215e23)
      assertCoreGroupIcon(icons, CoreGameMenuGroups.UtilitiesTools.label, 0x14215e24)
      assertCoreGroupIcon(icons, CoreGameMenuGroups.CivicTools.label, 0x14215e25)
  }

  private def assertCoreGroupIcon(
      icons: ch.jevans.sc4menu.menu.CoreMenuIconResolution,
      label: String,
      instanceId: Int
  ): Unit =
    val icon = icons.groupIcon(label)
    assert(icon.nonEmpty, s"Expected an exact core UI icon for $label.")
    assertEquals(icon.get.entryTgi, TgiKey(TgiKey.PngType, 0x00000001, instanceId))
end CoreMenuIconResolverSuite
