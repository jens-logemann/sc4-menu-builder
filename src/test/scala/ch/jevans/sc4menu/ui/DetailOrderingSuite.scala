package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{LocatedSubmenuButton, PatchedItemKind, SubmenuButtonDefinition, VanillaMenuEntry, VanillaMenuPlacement, VanillaMenuPlacementSource}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.scan.PluginFileState
import ch.jevans.sc4menu.ui.{DetailFacts, EntryDetailsText, EntryTableRow}

import java.nio.file.Path

class DetailOrderingSuite extends munit.FunSuite:
  test("entry tooltip facts keep user location and source before technical identifiers") {
    val labels = DetailFacts.entryTooltipFacts(entryRow).map(_._1)

    assertEquals(
      labels,
      Vector("Menu", "Source File", "Placement Source", "Location Review", "Install Status", "Override Status", "Kind", "Item Order", "Technical ID")
    )
  }

  test("entry details place file locations before catalog and technical sections") {
    val overrideLine = I18n.text("details.fact.overwrittenBy", "Plugins/late-shop.dat")
    val details = EntryDetailsText.render(entryRow, Vector(I18n.text("details.fact.sourceFile", "Plugins/shop.dat")), Vector(overrideLine))

    assert(details.indexOf(I18n.text("details.fact.displayDescription", "A shop.")) < details.indexOf(I18n.text("details.section.locationAndSource")))
    assert(details.indexOf(I18n.text("details.fact.menu", "CS$ Ploppables")) < details.indexOf(I18n.text("details.fact.sourceFile", "Plugins/shop.dat")))
    assert(details.indexOf(I18n.text("details.fact.sourceFile", "Plugins/shop.dat")) < details.indexOf(overrideLine))
    assert(details.indexOf(overrideLine) < details.indexOf(s"${System.lineSeparator()}Catalog${System.lineSeparator()}"))
    assert(details.indexOf(s"${System.lineSeparator()}${I18n.text("details.section.catalog")}${System.lineSeparator()}") < details.indexOf(I18n.text("details.fact.catalogItemKind", "Building")))
    assert(details.indexOf(I18n.text("details.section.displayResources")) < details.indexOf(I18n.text("details.section.technicalIdentifiers")))
    assert(details.indexOf(I18n.text("details.section.technicalIdentifiers")) < details.indexOf("Target Exemplar TGI"))
  }

  test("entry details place vanilla overwrite facts directly after source file") {
    val sourceFile = I18n.text("details.fact.sourceFile", "Plugins/shop.dat")
    val overrideLine = I18n.text("details.fact.overrides", "Plugins/old-shop.dat")
    val details =
      EntryDetailsText.render(
        entryRow.copy(vanillaEntry = Some(vanillaEntry)),
        Vector(sourceFile),
        Vector(overrideLine)
      )

    assert(!details.contains("Source DBPF"))
    assert(details.indexOf(sourceFile) < details.indexOf(overrideLine))
    assert(details.indexOf(overrideLine) < details.indexOf(I18n.text("details.fact.dbpfState", PluginFileState.Enabled)))
    assert(details.indexOf(overrideLine) < details.indexOf(I18n.text("details.fact.placementSource", "submenu patch")))
  }

  test("menu button tooltip facts mirror menu-button details order") {
    val labels = DetailFacts.menuButtonTooltipFacts(button, "Trees").map(_._1)

    assertEquals(
      labels,
      Vector("Parent", "Source File", "Item Order", "Button ID", "Technical ID")
    )
  }

  private def entryRow: EntryTableRow =
    EntryTableRow(
      entryLabel = "Shop",
      description = Some("A shop."),
      icon = None,
      itemOrder = Some(5),
      installed = Some(true),
      menuLabel = "CS$ Ploppables",
      parentId = "0x9007891E",
      targetTgi = TgiKey(TgiKey.ExemplarType, 0x12345678, 0x00000001),
      itemKind = PatchedItemKind.Building,
      kindLabel = "Building",
      sourceLabel = "submenu patch",
      sourcePath = Some(Path.of("Plugins/shop.dat")),
      exemplarSourcePath = Some(Path.of("Plugins/shop.dat")),
      overwritten = false,
      blocked = false,
      sourceLoadOrder = Some(0 -> 0),
      patchSourceOrder = None,
      nativeTieOrder = None,
      plopCost = Some(10L),
      worth = Some(5L),
      catalogLotSize = None,
      patchAssignment = None,
      vanillaEntry = None
    )

  private def button: LocatedSubmenuButton =
    LocatedSubmenuButton(
      SubmenuButtonDefinition(
        entryTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0xae352d86),
        buttonId = Some("0xAE352D86"),
        parentId = Some("0x4A22EA06"),
        buttonClass = Some("0x00000001"),
        order = Some("0xFFFFFFD0"),
        icon = None,
        nameKey = None,
        descriptionKey = None
      ),
      Path.of("899-submenus", "buttons.dat")
    )

  private def vanillaEntry: VanillaMenuEntry =
    VanillaMenuEntry(
      parentId = "0x9007891E",
      itemKind = PatchedItemKind.Building,
      placement = VanillaMenuPlacement(
        menuId = "0x9007891E",
        menuLabel = "CS$ Ploppables",
        source = VanillaMenuPlacementSource.BuildingSubmenus,
        sourceValue = "0x9007891E"
      ),
      targetTgi = TgiKey(TgiKey.ExemplarType, 0x12345678, 0x00000001),
      sourcePath = Path.of("Plugins/shop.dat"),
      sourceFile = Path.of("Plugins/shop.dat"),
      sourceState = PluginFileState.Enabled,
      sourcePropertyId = 0xAA1DD399,
      displayProperties = Map.empty,
      entryOrdinal = 0
    )
end DetailOrderingSuite
