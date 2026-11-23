package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{LocatedSubmenuButton, OrphanedMenuEntry, SubmenuButtonDefinition}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.ui.DiagnosticsFindingsText

import java.nio.file.Path

class DiagnosticsFindingsTextSuite extends munit.FunSuite:
  test("renders duplicate button files as nested path bullets with resolved menu label") {
    val early = button("0x35380C75", "150-mods/passenger-rail-submenu.dat", 0x35380c75)
    val late = button("0x35380C75", "899-submenus/passenger-rail_0x35380c75.dat", 0x35380c76)
    val lines =
      DiagnosticsFindingsText.duplicateLines(
        Vector("0x35380C75" -> Vector(early, late)),
        button => if button == late then "Passenger Rail" else "Old Passenger Rail"
      )

    assertEquals(
      lines,
      Vector(
        "- duplicate Passenger Rail (0x35380C75)",
        "  - 150-mods/passenger-rail-submenu.dat",
        "  - 899-submenus/passenger-rail_0x35380c75.dat"
      )
    )
    assert(!lines.mkString("\n").contains("; "))
  }

  test("renders orphan button files as nested path bullets with resolved menu label") {
    val orphan = button("0xDECAFBAD", "899-submenus/orphaned-water.dat", 0xdecafbad)
    val lines =
      DiagnosticsFindingsText.orphanLines(
        Vector(OrphanedMenuEntry(orphan, "0xDEADBEEF", Vector.empty)),
        _ => "Water Extras (0xDECAFBAD)"
      )

    assertEquals(
      lines,
      Vector(
        "- orphan Water Extras (0xDECAFBAD) missing parent 0xDEADBEEF",
        "  - 899-submenus/orphaned-water.dat"
      )
    )
  }

  private def button(id: String, path: String, iid: Int): LocatedSubmenuButton =
    LocatedSubmenuButton(
      SubmenuButtonDefinition(
        entryTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, iid),
        buttonId = Some(id),
        parentId = Some("0x00000001"),
        buttonClass = None,
        order = None,
        icon = None,
        nameKey = None,
        descriptionKey = None
      ),
      Path.of(path)
    )
end DiagnosticsFindingsTextSuite
