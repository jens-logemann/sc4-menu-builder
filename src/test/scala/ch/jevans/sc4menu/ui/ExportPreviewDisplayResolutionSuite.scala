package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{
  EntryDisplay,
  EntryDisplayKey,
  EntryDisplayResolution,
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuEntryRef,
  MenuExportPlan,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.resource.DisplayResourceBinding
import ch.jevans.sc4menu.ui.ExportPreviewDisplayResolution

import java.nio.file.Files

class ExportPreviewDisplayResolutionSuite extends munit.FunSuite:
  test("does not cache TGI fallback labels as resolved export labels") {
    val entry = buildingEntry()
    val plan = MenuExportPlan.fromDraft(MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))
    val resolution = ExportPreviewDisplayResolution.fromDisplays(plan, EntryDisplayResolution(Map.empty, Vector.empty))

    assertEquals(resolution.labelFor(entry), None)
    assertEquals(resolution.signature, ExportPreviewDisplayResolution.signature(plan))
  }

  test("stores real resolved names for export labels") {
    val entry = buildingEntry()
    val plan = MenuExportPlan.fromDraft(MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))
    val display = EntryDisplay(
      key = EntryDisplayKey(entry.itemKind, entry.targetTgi),
      name = Some("Small Fire Station"),
      description = None,
      icon = None,
      itemOrder = None,
      plopCost = None,
      worth = None,
      catalogLotSize = None,
      sourcePath = None,
      sourceLoadOrder = None,
      binding = DisplayResourceBinding(entry.targetTgi),
      blocked = false,
      installed = true
    )
    val resolution = ExportPreviewDisplayResolution.fromDisplays(plan, EntryDisplayResolution(Map(display.key -> display), Vector.empty))

    assertEquals(resolution.labelFor(entry), Some("Small Fire Station"))
  }

  test("MainWindow export preview display resolution does not call shared pluginAnalysis") {
    val text = Files.readString(java.nio.file.Path.of("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"))
    val start = text.indexOf("  private def ensureExportPreviewDisplayResolution(")
    assert(start >= 0, "ensureExportPreviewDisplayResolution method was not found")
    val end = text.indexOf("  private def selectedTreeParentId", start)
    assert(end > start, "ensureExportPreviewDisplayResolution method boundary was not found")
    val body = text.substring(start, end)

    assert(
      !body.contains("pluginAnalysis("),
      s"export preview label resolution must not use the shared display-analysis cache path:\n$body"
    )
    assert(body.contains("loadImplicitExportPluginAnalysisFromGraphCache"))
    assert(body.contains("EntryDisplayResolveOptions.NamesOnly"))
    assert(body.contains("publishPartial"))
    assert(body.contains("yieldToForegroundWork"))
  }

  private def buildingEntry(): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222))
end ExportPreviewDisplayResolutionSuite
