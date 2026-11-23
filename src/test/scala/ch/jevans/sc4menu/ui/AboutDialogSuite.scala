package ch.jevans.sc4menu.ui

class AboutDialogSuite extends munit.FunSuite:
  test("renders app version, dependencies, references, and local data safety text") {
    val html = AboutDialog.html()

    assert(html.contains("SC4 Menu Builder"))
    assert(html.contains("0.1.0-alpha.1"))
    assert(html.contains("scdbpf"))
    assert(html.contains("https://github.com/memo33/scdbpf"))
    assert(html.contains("FlatLaf"))
    assert(html.contains("memo33 Submenus DLL"))
    assert(html.contains("Scoty Submenus &amp; Icons Collection"))
    assert(html.contains("https://community.simtropolis.com/files/file/36825-scoty-submenus-icons-collection/"))
    assert(html.contains("Canonical submenu tree and menu-button icon source."))
    assert(html.contains("Source and Transparency"))
    assert(html.contains("The source is intended to be published"))
    assert(html.contains("Development has been substantially AI-assisted"))
    assert(html.contains("Original plugin, core-game, canonical-tree, and mounted game files are inspected but not modified."))
  }

  test("renders the bundled high-resolution app icon in the header") {
    val header = AboutDialog.headerHtml()

    assert(header.contains("<img"))
    assert(header.contains("sc4-menu-builder-128.png"))
    assert(header.contains("""width="56""""))
    assert(header.contains("""height="56""""))
    assert(header.contains("SC4 Menu Builder"))
  }
end AboutDialogSuite
