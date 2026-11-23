package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.{
  MenuEditDraft,
  MenuEntryRef,
  MenuExportTargetKey,
  MenuExportTargetPlan,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.Sc4SubmenuProperties
import ch.jevans.sc4menu.ui.ExportPreviewIntentResolver

class ExportPreviewIntentResolverSuite extends munit.FunSuite:
  test("building submenu targets keep matching building draft entries with button classes") {
    val target = PatchTargetReference(0x12345678, 0x9abcdef0)
    val draftEntry = MenuEntryRef(PatchedItemKind.Building, target, buttonClass = Some(1))
    val exportEntry = MenuEntryRef(PatchedItemKind.Building, target, buttonClass = None)
    val draft = MenuEditDraft(ch.jevans.sc4menu.menu.MenuAssignmentIndex.Empty)
      .move("0x00000001", "0x00000002", draftEntry)
    val planTarget = MenuExportTargetPlan(
      key = MenuExportTargetKey(exportEntry, Sc4SubmenuProperties.BuildingSubmenus),
      baseParents = Vector("0x00000001"),
      desiredParents = Vector("0x00000002"),
      sourcePatchFiles = Vector.empty,
      baseItemOrder = None,
      orderHints = Vector.empty,
      relationshipTouched = true
    )

    val labels = ExportPreviewIntentResolver.fromDraft(draft).labelsFor(planTarget)

    assertEquals(labels, Vector(I18n.text("export.intent.move")))
  }

  test("unknown source properties keep exact raw entry matching") {
    val target = PatchTargetReference(0x11111111, 0x22222222)
    val entry = MenuEntryRef(PatchedItemKind.Flora, target, buttonClass = Some(4))
    val draft = MenuEditDraft(ch.jevans.sc4menu.menu.MenuAssignmentIndex.Empty)
      .copyTo("0x00000002", entry)
    val planTarget = MenuExportTargetPlan(
      key = MenuExportTargetKey(entry, sourcePropertyId = 0x7fffffff),
      baseParents = Vector.empty,
      desiredParents = Vector("0x00000002"),
      sourcePatchFiles = Vector.empty,
      baseItemOrder = None,
      orderHints = Vector.empty,
      relationshipTouched = true
    )

    val labels = ExportPreviewIntentResolver.fromDraft(draft).labelsFor(planTarget)

    assertEquals(labels, Vector(I18n.text("export.intent.copy")))
  }
