package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.{
  MenuEntryRef,
  MenuExportTargetKey,
  MenuExportWriteFailure,
  MenuExportWriteIssue,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.Sc4SubmenuProperties
import ch.jevans.sc4menu.ui.ExportWriteFailureDetailsText

class ExportWriteFailureDetailsTextSuite extends munit.FunSuite:
  test("multiple scalar submenu parent failures use names and practical guidance") {
    val previous = I18n.languageTag
    I18n.setLanguageTag("en")
    try
      val entry = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0xe83e0437, 0x19620270))
      val key = MenuExportTargetKey.forEntry(entry, Sc4SubmenuProperties.ItemSubmenuParentId)
      val text = ExportWriteFailureDetailsText.render(
        MenuExportWriteFailure(
          Vector(MenuExportWriteIssue.MultipleItemSubmenuParentsUnsupported(key, Vector("0x9DFA56BB", "0xC3E7E858")))
        ),
        entryLabel = _ => "Palm trees.",
        parentLabel = {
          case "0x9DFA56BB" => "Trees (0x9DFA56BB)"
          case "0xC3E7E858" => "mmp Evergreen Trees (0xC3E7E858)"
          case other        => other
        }
      )

      assert(text.contains("Some Flora entries cannot be copied to multiple submenus"))
      assert(text.contains("Palm trees."))
      assert(text.contains("Trees"))
      assert(text.contains("mmp Evergreen Trees"))
      assert(text.contains("Remove one of the copy assignments"))
      assert(text.contains("Create Alias Here"))
      assert(text.contains("Technical details"))
      assert(text.contains("Item Submenu Parent ID"))
      assert(!text.contains("0x6534284A"))
      assert(!text.contains("0x9DFA56BB"))
      assert(!text.contains("0xC3E7E858"))
    finally I18n.setLanguageTag(previous)
  }

  test("multiple scalar submenu parent failures explain the alias repair button when available") {
    val previous = I18n.languageTag
    I18n.setLanguageTag("en")
    try
      val entry = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0xe83e0437, 0x19620270))
      val key = MenuExportTargetKey.forEntry(entry, Sc4SubmenuProperties.ItemSubmenuParentId)
      val text = ExportWriteFailureDetailsText.render(
        MenuExportWriteFailure(
          Vector(MenuExportWriteIssue.MultipleItemSubmenuParentsUnsupported(key, Vector("0x9DFA56BB", "0xC3E7E858")))
        ),
        entryLabel = _ => "Palm trees.",
        parentLabel = {
          case "0x9DFA56BB" => "Trees (0x9DFA56BB)"
          case "0xC3E7E858" => "mmp Evergreen Trees (0xC3E7E858)"
          case other        => other
        },
        repairAvailable = true
      )

      assert(text.contains("Choose Create Aliases"))
      assert(text.contains("generated alias entries"))
      assert(text.contains("continue to the DBPF file chooser"))
    finally I18n.setLanguageTag(previous)
  }
end ExportWriteFailureDetailsTextSuite
