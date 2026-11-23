package ch.jevans.sc4menu.scan

import ch.jevans.sc4menu.scan.PluginLoadOrder

import java.nio.file.Path

class PluginLoadOrderSuite extends munit.FunSuite:
  test("orders submenu patch sources like the observed SC4 Windows runtime") {
    val paths = Vector(
      "899-submenus/z_zz_sc4-menu-builder-order-probe/sc4-menu-builder-order-probe.dat",
      "899-submenus/z_Synthetic Submenus/patches/submenu-simfox.treepack-vol02.dat",
      "899-submenus/zz_sc4-menu-builder/sc4-menu-builder-patches.dat",
      "899-submenus/sebamarynissen.sc4-submenu-collection/patches/simfox.treepack-vol02.dat"
    ).map(Path.of(_))

    assertEquals(
      paths.sortBy(PluginLoadOrder.sortKey).map(_.toString),
      Vector(
        "899-submenus/sebamarynissen.sc4-submenu-collection/patches/simfox.treepack-vol02.dat",
        "899-submenus/zz_sc4-menu-builder/sc4-menu-builder-patches.dat",
        "899-submenus/z_Synthetic Submenus/patches/submenu-simfox.treepack-vol02.dat",
        "899-submenus/z_zz_sc4-menu-builder-order-probe/sc4-menu-builder-order-probe.dat"
      )
    )
  }

  test("matches paths case-insensitively without using load-order punctuation weights for identity") {
    assert(PluginLoadOrder.samePath(Path.of("899-submenus/Z_Synthetic/a.dat"), Path.of("899-submenus/z_synthetic/a.dat")))
    assert(!PluginLoadOrder.samePath(Path.of("899-submenus/z_synthetic/a.dat"), Path.of("899-submenus/zsynthetic/a.dat")))
  }
end PluginLoadOrderSuite
