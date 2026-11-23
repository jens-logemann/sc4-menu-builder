package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.ui.DetailTextGuidance

class DetailTextGuidanceSuite extends munit.FunSuite:
  test("inserts guidance immediately after existing title") {
    val text = DetailTextGuidance.insertAfterTitle("Entry\n\nKind: Building", "Fallback", "Open the context menu.")
    val lines = text.split(System.lineSeparator()).toVector

    assertEquals(lines.take(3), Vector("Entry", "Open the context menu.", ""))
  }

  test("uses fallback title when details are empty") {
    val text = DetailTextGuidance.insertAfterTitle("", "Fallback", "Guidance.")

    assertEquals(text, s"Fallback${System.lineSeparator()}Guidance.")
  }

  test("empty diagnostics guidance includes useful actions") {
    assert(DetailTextGuidance.noPatchSourceSelected.contains(I18n.text("details.section.usefulActions")))
    assert(DetailTextGuidance.noPatchSourceSelected.contains(s"- ${I18n.text("details.empty.patchSource.action.search")}"))
    assert(DetailTextGuidance.noTargetReferenceSelected.contains(s"- ${I18n.text("details.empty.targetReference.action.refresh")}"))
    assert(DetailTextGuidance.noTargetReferenceSelected.contains("vanilla or implicit rows"))
    assert(DetailTextGuidance.menuNode("Landscape Tools", Some("0x1")).contains("Menu ID: 0x1"))
  }

  test("empty export guidance renders useful actions as bullet lines") {
    val lines = DetailTextGuidance.noExportRowSelected(Vector.empty)

    assertEquals(
      lines.take(6),
      Vector(
        I18n.text("details.empty.export.title"),
        I18n.text("details.empty.export.text"),
        "",
        I18n.text("details.section.usefulActions"),
        s"- ${I18n.text("details.empty.export.action.filters")}",
        s"- ${I18n.text("details.empty.export.action.context")}"
      )
    )
  }

  test("useful action formatting strips existing translated bullet markers") {
    val lines = DetailTextGuidance.usefulActions("- Already dashed.", "– Already en-dashed.", "— Already em-dashed.", "• Already bulleted.")

    assertEquals(
      lines,
      Vector(
        "",
        I18n.text("details.section.usefulActions"),
        "- Already dashed.",
        "- Already en-dashed.",
        "- Already em-dashed.",
        "- Already bulleted."
      )
    )
  }

  test("menu nodes without source facts omit empty location section") {
    val text = DetailTextGuidance.menuNode("Landscape Tools", None)

    assert(!text.contains("Location and source"))
    assert(!text.contains("Menu ID:"))
  }

  test("resource editor details can strip edit and move hints") {
    val details =
      Vector(
        "SimFox Trees",
        DetailTextGuidance.EditAndMoveHint,
        "",
        I18n.text("details.section.locationAndSource"),
        "Source file: buttons.dat"
      ).mkString(System.lineSeparator())

    val stripped = DetailTextGuidance.removeEditAndMoveHint(details)

    assert(!stripped.contains(DetailTextGuidance.EditAndMoveHint))
    assert(stripped.contains(I18n.text("details.section.locationAndSource")))
  }
end DetailTextGuidanceSuite
