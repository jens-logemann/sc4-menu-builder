package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.ui.GeneratedMenuButtonDetailsText

class GeneratedMenuButtonDetailsTextSuite extends munit.FunSuite:
  test("create-dialog details omit generic guidance and use bullet output details") {
    val text = GeneratedMenuButtonDetailsText.renderCreateDialog("Flora", 0x7d5438b3, -48)

    assert(!text.contains(I18n.text("generatedButton.details.guidance")))
    assert(text.contains(s"- ${I18n.text("generatedButton.details.output.miscCatalog")}"))
    assert(text.contains(s"- ${I18n.text("generatedButton.details.output.nameLtext")}"))
    assert(text.contains(s"- ${I18n.text("generatedButton.details.output.descriptionLtext")}"))
    assert(text.contains(s"- ${I18n.text("generatedButton.details.output.pngIcon")}"))
    assert(text.contains(I18n.text("generatedButton.details.generatedButtonId", I18n.text("generatedButton.details.generatedButtonId.pending"))))
    assert(!text.contains("{0}"))
  }

  test("general generated-button details keep create guidance") {
    val text = GeneratedMenuButtonDetailsText.render("Flora", 0x7d5438b3, -48)

    assert(text.contains(I18n.text("generatedButton.details.guidance")))
  }
end GeneratedMenuButtonDetailsTextSuite
