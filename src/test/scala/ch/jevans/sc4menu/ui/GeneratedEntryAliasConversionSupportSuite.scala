package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{
  MenuEntryRef,
  MenuExportTargetKey,
  MenuExportTargetPlan,
  PatchedItemKind,
  PatchTargetReference
}
import ch.jevans.sc4menu.managed.{ManagedChangeKind, ManagedChangeScope}
import ch.jevans.sc4menu.model.Sc4SubmenuProperties
import ch.jevans.sc4menu.ui.{ExportPreviewRow, GeneratedEntryAliasConversionSupport}

class GeneratedEntryAliasConversionSupportSuite extends munit.FunSuite:
  private val firstEntry = entry(0x19620270)
  private val secondEntry = entry(0x19620286)
  private val source = "0x9DFA56BB"
  private val firstTarget = "0xC3E7E858"
  private val secondTarget = "0xCA188B41"

  test("aliases every added parent when an original parent remains preserved") {
    val row = previewRow(firstEntry, baseParents = Vector(source), desiredParents = Vector(source, firstTarget))

    assertEquals(GeneratedEntryAliasConversionSupport.aliasParentIds(row), Vector(firstTarget))
  }

  test("keeps the first added parent real when no original parent remains") {
    val row = previewRow(firstEntry, baseParents = Vector.empty, desiredParents = Vector(firstTarget, secondTarget))

    assertEquals(GeneratedEntryAliasConversionSupport.aliasParentIds(row), Vector(secondTarget))
  }

  test("keeps the first added parent real when the original parent is being removed") {
    val row = previewRow(firstEntry, baseParents = Vector(source), desiredParents = Vector(firstTarget, secondTarget))

    assertEquals(GeneratedEntryAliasConversionSupport.aliasParentIds(row), Vector(secondTarget))
  }

  test("copy removal scopes target only alias parents and group entries by menu") {
    val rows = Vector(
      previewRow(firstEntry, baseParents = Vector.empty, desiredParents = Vector(firstTarget, secondTarget)),
      previewRow(secondEntry, baseParents = Vector.empty, desiredParents = Vector(firstTarget, secondTarget))
    )

    val scopes = GeneratedEntryAliasConversionSupport.copyRemovalScopes(rows)

    assertEquals(scopes.map(_.scope), Vector(ManagedChangeScope.Menu(secondTarget, Set(firstEntry, secondEntry))))
    assert(scopes.forall(_.kinds == Set(ManagedChangeKind.Copy)))
  }

  private def previewRow(entry: MenuEntryRef, baseParents: Vector[String], desiredParents: Vector[String]): ExportPreviewRow =
    ExportPreviewRow(
      target = MenuExportTargetPlan(
        key = MenuExportTargetKey.forEntry(entry, Sc4SubmenuProperties.ItemSubmenuParentId),
        baseParents = baseParents,
        desiredParents = desiredParents,
        sourcePatchFiles = Vector.empty,
        baseItemOrder = None,
        orderHints = Vector.empty,
        relationshipTouched = true
      ),
      entryLabel = entry.target.exemplarTgi.display,
      unmanagedMenus = Vector.empty,
      currentMenus = Vector.empty,
      plannedMenus = Vector.empty,
      addedMenus = Vector.empty,
      removedMenus = Vector.empty,
      preservedMenus = Vector.empty,
      orderHints = Vector.empty,
      issueLabels = Vector.empty,
      intentLabels = Vector.empty
    )

  private def entry(instanceId: Int): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0xE83E0437, instanceId), Some(4))
end GeneratedEntryAliasConversionSupportSuite
