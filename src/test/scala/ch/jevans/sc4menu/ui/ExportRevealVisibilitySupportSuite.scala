package ch.jevans.sc4menu.ui

class ExportRevealVisibilitySupportSuite extends munit.FunSuite:
  test("allTargetsVisible preserves filters only when every requested target is visible") {
    val visibleRows = Vector("Small Fire Station", "Large Fire Station")

    assert(
      ExportRevealVisibilitySupport.allTargetsVisible(Vector("Small Fire Station"), visibleRows)(_ == _)
    )
    assert(
      !ExportRevealVisibilitySupport.allTargetsVisible(Vector("Small Fire Station", "Hidden Fire Station"), visibleRows)(_ == _)
    )
  }

  test("allTargetsVisible rejects empty reveal requests") {
    assert(
      !ExportRevealVisibilitySupport.allTargetsVisible(Vector.empty[String], Vector("Visible"))(_ == _)
    )
  }

  test("resolveAllTargets returns every resolved target or none for partial visibility") {
    val lookup = Map("button-a" -> 1, "button-b" -> 2)

    assertEquals(
      ExportRevealVisibilitySupport.resolveAllTargets(Vector("button-a", "button-b"))(lookup.get),
      Some(Vector(1, 2))
    )
    assertEquals(
      ExportRevealVisibilitySupport.resolveAllTargets(Vector("button-a", "hidden-button"))(lookup.get),
      None
    )
  }

  test("commonSelectablePreferredId uses the first shared selectable preferred parent") {
    val selectable = Set("target-menu", "source-menu")
    val targets =
      Vector(
        Vector("hidden-menu", "target-menu", "source-menu"),
        Vector("target-menu", "source-menu")
      )

    assertEquals(
      ExportRevealVisibilitySupport.commonSelectablePreferredId(targets)(ids => ids, selectable.contains),
      Some("target-menu")
    )
  }

  test("commonSelectablePreferredId rejects mismatched or unselectable parent sets") {
    assertEquals(
      ExportRevealVisibilitySupport.commonSelectablePreferredId(Vector(Vector("a"), Vector("b")))(ids => ids, _ => true),
      None
    )
    assertEquals(
      ExportRevealVisibilitySupport.commonSelectablePreferredId(Vector(Vector("a"), Vector("a")))(ids => ids, _ => false),
      None
    )
  }
