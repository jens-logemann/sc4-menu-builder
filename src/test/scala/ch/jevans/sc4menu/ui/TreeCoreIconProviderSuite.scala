package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.menu.CoreMenuIconResolution
import ch.jevans.sc4menu.model.{CoreGameMenuGroups, Hex, ResourceKind, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.testing.CoreMenuIconFixture

class TreeCoreIconProviderSuite extends munit.FunSuite:
  test("provisional tree has no game icons until background startup publishes a snapshot") {
    assert(TreeCoreIconProvider.parentIcon(Hex.u32(TopLevelMenuIds.Fire), None).isEmpty)
    assert(TreeCoreIconProvider.groupIcon(CoreGameMenuGroups.ZoneTools.label, None, _ => None).isEmpty)
  }

  test("tree icons and tooltips render locally extracted snapshot images") {
    val bytes = CoreMenuIconFixture.png()
    val image = ImageResourceSnapshot(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0xca35b679), ResourceKind.PngImage, bytes.length, Some(176), Some(44), bytes)
    val icons = Some(CoreMenuIconResolution(Map(Hex.u32(TopLevelMenuIds.Fire) -> image), Map(CoreGameMenuGroups.ZoneTools.label -> image), Vector.empty))
    assert(TreeCoreIconProvider.parentIcon(Hex.u32(TopLevelMenuIds.Fire), icons).nonEmpty)
    assert(TreeCoreIconProvider.groupIcon(CoreGameMenuGroups.ZoneTools.label, icons, _ => None).nonEmpty)
    assert(TreeCoreIconProvider.parentIcon(Hex.u32(TopLevelMenuIds.Fire), icons, 64, 64).nonEmpty)
  }

  test("a missing group image can use a representative parent icon") {
    val icon = new javax.swing.ImageIcon(CoreMenuIconFixture.png())
    assertEquals(TreeCoreIconProvider.groupIcon(CoreGameMenuGroups.ZoneTools.label, None, _ => Some(icon)), Some(icon))
  }
