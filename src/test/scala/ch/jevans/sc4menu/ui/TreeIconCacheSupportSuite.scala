package ch.jevans.sc4menu.ui

import javax.swing.ImageIcon

class TreeIconCacheSupportSuite extends munit.FunSuite:
  test("does not cache transient missing icons before snapshot resources are available") {
    val key = "parent:0x00000038"
    val (afterMiss, first) = TreeIconCacheSupport.getOrResolve(Map.empty[String, javax.swing.Icon], key)(None)

    assertEquals(first, None)
    assert(afterMiss.isEmpty)

    val icon = ImageIcon()
    val (afterHit, second) = TreeIconCacheSupport.getOrResolve(afterMiss, key)(Some(icon))

    assertEquals(second, Some(icon))
    assertEquals(afterHit.get(key), Some(icon))
  }
end TreeIconCacheSupportSuite
