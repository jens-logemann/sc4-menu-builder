package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.resource.{ButtonOverlayAsset, ButtonOverlayAssetKind}
import ch.jevans.sc4menu.ui.MenuButtonOverlayPreference

import java.nio.file.Path

class MenuButtonOverlayPreferenceSuite extends munit.FunSuite:
  test("uses the remembered overlay when available") {
    val selected = MenuButtonOverlayPreference.preferredMask(
      masks("Tab 01 Overlay", "Menu 01 Overlay"),
      Some("Menu 01 Overlay")
    )

    assertEquals(selected.map(_.label), Some("Menu 01 Overlay"))
  }

  test("falls back to Tab 01 Overlay for stale remembered overlays") {
    val selected = MenuButtonOverlayPreference.preferredMask(
      masks("Tab 01 Overlay", "Menu 01 Overlay"),
      Some("Missing Overlay")
    )

    assertEquals(selected.map(_.label), Some("Tab 01 Overlay"))
  }

  test("keeps explicit no overlay") {
    val selected = MenuButtonOverlayPreference.preferredMask(
      masks("Tab 01 Overlay"),
      None
    )

    assertEquals(selected, None)
  }

  private def masks(labels: String*): Vector[ButtonOverlayAsset] =
    labels.toVector.map { label =>
      ButtonOverlayAsset(
        label = label,
        path = Path.of(s"/tmp/$label.png"),
        kind = ButtonOverlayAssetKind.Mask,
        pngBytes = Vector.empty
      )
    }
end MenuButtonOverlayPreferenceSuite
