package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.ui.{RichDetailsDocument, RichDetailsHtml, RichDetailsPane}

import java.awt.{Dimension, Point}
import java.nio.file.Path
import java.util.Locale
import javax.swing.{JScrollPane, SwingUtilities}

class RichDetailsPaneSuite extends munit.FunSuite:
  test("renders file-like fact values as revealable links") {
    val document =
      RichDetailsDocument.fromText(
        "Entry\n\nSource File: shops/shop.dat\nTarget exemplar TGI: 0x6534284A-0x00000000-0x00000001",
        value => Option.when(value == "shops/shop.dat")(Path.of("/synthetic/SC4/Plugins/shops/shop.dat"))
      )

    val html = RichDetailsHtml.render(document)

    assert(html.contains("Source File"))
    assert(html.contains("href=\"file:///synthetic/SC4/Plugins/shops/shop.dat\""))
    assert(!html.contains("""href="file:/0x6534284A"""))
  }

  test("renders file-like bullet values as revealable links") {
    val document =
      RichDetailsDocument.fromText(
        "Existing source patch files:\n- 899-submenus/patches/menu.dat",
        value => Option.when(value.endsWith("menu.dat"))(Path.of("/synthetic/SC4/Plugins").resolve(value))
      )

    val html = RichDetailsHtml.render(document)

    assert(html.contains("899-submenus/&#8203;patches/&#8203;menu.dat"))
    assert(html.contains("href=\"file:///synthetic/SC4/Plugins/899-submenus/patches/menu.dat\""))
  }

  test("renders nested file bullets as separate revealable links") {
    val document =
      RichDetailsDocument.fromText(
        "Duplicates:\n- duplicate 0x35380C75\n  - 150-mods/passenger-rail-submenu.dat\n  - 899-submenus/passenger-rail_0x35380c75.dat",
        value => Option.when(value.endsWith(".dat"))(Path.of("/synthetic/SC4/Plugins").resolve(value))
      )

    val html = RichDetailsHtml.render(document)

    assertEquals("href=\"file:".r.findAllMatchIn(html).length, 2)
    assert(html.contains("style=\"margin-left: 18px;\""))
    assert(html.contains("href=\"file:///synthetic/SC4/Plugins/150-mods/passenger-rail-submenu.dat\""))
    assert(html.contains("href=\"file:///synthetic/SC4/Plugins/899-submenus/passenger-rail_0x35380c75.dat\""))
    assertEquals(
      document.plainText,
      Vector(
        "Duplicates:",
        "- duplicate 0x35380C75",
        "  - 150-mods/passenger-rail-submenu.dat",
        "  - 899-submenus/passenger-rail_0x35380c75.dat"
      ).mkString(System.lineSeparator())
    )
  }

  test("does not link prose bullets that merely contain a slash") {
    var requested = Vector.empty[String]
    val document =
      RichDetailsDocument.fromText(
        "Available repairs:\n- Rebuild Output replaces the generated DAT from tracked changes and removes old generated cohorts/resources.",
        value =>
          requested :+= value
          Some(Path.of("/tmp/not-a-real-detail-path"))
      )

    val html = RichDetailsHtml.render(document)

    assertEquals(requested, Vector.empty)
    assert(!html.contains("""href="file:"""))
    assert(html.contains("cohorts/&#8203;resources"))
  }

  test("renders absolute directory bullets as revealable links") {
    val absolute = Path.of("/synthetic/SC4 Plugins/899-submenus")
    val document =
      RichDetailsDocument.fromText(
        s"Generated output files:\n- $absolute",
        value => Option.when(value == absolute.toString)(absolute)
      )

    val html = RichDetailsHtml.render(document)

    assert(html.contains("Generated output files"))
    assert(html.contains("href=\"file:///synthetic/SC4%20Plugins/899-submenus\""))
  }

  test("plain text round-trip preserves fact and bullet wording") {
    val document =
      RichDetailsDocument.fromText("Entry\n\nSource file: shops/shop.dat\n- warning")

    assertEquals(
      document.plainText,
      Vector("Entry", "", "Source file: shops/shop.dat", "- warning").mkString(System.lineSeparator())
    )
  }

  test("groups consecutive facts into one aligned table") {
    val document =
      RichDetailsDocument.fromText("Entry\nMenu: Parks\nKind: Building\n\nTechnical identifiers\nTarget exemplar TGI: 0x1")

    val html = RichDetailsHtml.render(document)

    assertEquals("<table".r.findAllMatchIn(html).length, 2)
    assert(html.indexOf("Menu") < html.indexOf("Kind"))
    assert(html.indexOf("Technical identifiers") < html.indexOf("Target exemplar TGI"))
  }

  test("renders localized DBPF export write result as rich details") {
    val message =
      I18n.textFor(
        Locale.ENGLISH,
        "exportWrite.result.wrote",
        Path.of("C:/Users/Example/Documents/SimCity 4/Plugins/899-submenus/zz_sc4-menu-builder/sc4-menu-builder-patches.dat"),
        22,
        136,
        112,
        16,
        2,
        3,
        ""
      )
    val html = RichDetailsHtml.render(RichDetailsDocument.fromText(message))

    assert(html.contains("Wrote DBPF patch package"))
    assert(html.contains("Menu assignments"))
    assert(html.contains("Buttons"))
    assert(html.contains("Aliases"))
    assert(html.contains("Display resources"))
    assert(html.contains("Patch targets"))
    assert(html.contains("Cohorts"))
    val labels = Vector("Menu assignments", "Buttons", "Aliases", "Display resources", "Patch targets", "Cohorts")
    labels.sliding(2).foreach { pair =>
      assert(html.indexOf(pair.head) < html.indexOf(pair(1)), clue(pair.mkString(" before ")))
    }
    assert(html.contains("<table"))
    assert(!html.contains("<textarea"))
  }

  test("renders DBPF export result explanation as HTML tooltip") {
    val previous = I18n.languageTag
    try
      I18n.setLanguageTag("en")
      val tooltip = ch.jevans.sc4menu.ui.ExportWriteResultDetailsText.tooltip()

      assert(tooltip.startsWith("<html>"))
      assert(tooltip.contains("DBPF Export Summary"))
      assert(tooltip.contains("Menu assignments"))
      assert(tooltip.contains("Cohorts"))
      assert(!tooltip.contains("!exportWrite.result.tooltip"))
    finally I18n.setLanguageTag(previous)
  }

  test("preserves viewport position when replacing details in a scroll pane") {
    val pane = onEdt(RichDetailsPane())
    val scroll = onEdt {
      val value = JScrollPane(pane)
      value.setSize(Dimension(320, 120))
      value
    }
    onEdt {
      pane.setPlainText(longDetails("Before"))
      scroll.doLayout()
    }
    flushEdt()
    val before = onEdt {
      scroll.getViewport.setViewPosition(Point(0, 160))
      scroll.getViewport.getViewPosition.y
    }

    onEdt {
      pane.setPlainText(longDetails("After"))
      scroll.doLayout()
    }
    flushEdt()

    assertEquals(onEdt(scroll.getViewport.getViewPosition.y), before)
  }

  private def longDetails(prefix: String): String =
    (Vector(prefix, "") ++ (1 to 80).map(index => s"$prefix detail line $index")).mkString(System.lineSeparator())

  private def flushEdt(): Unit =
    onEdt(())

  private def onEdt[A](action: => A): A =
    if SwingUtilities.isEventDispatchThread then action
    else
      var result: Either[Throwable, A] = Left(IllegalStateException("EDT action did not run"))
      SwingUtilities.invokeAndWait(() =>
        result =
          try Right(action)
          catch case error: Throwable => Left(error)
      )
      result match
        case Right(value) => value
        case Left(error)  => throw error
end RichDetailsPaneSuite
