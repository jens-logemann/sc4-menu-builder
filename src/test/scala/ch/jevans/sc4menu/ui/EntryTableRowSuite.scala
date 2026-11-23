package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedDisplayResourceEdit
import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.menu.{EntryDisplay, EntryDisplayKey, MenuAssignmentIndex, MenuEntryAssignment, MenuEntryOrderPatch, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.model.{ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}
import ch.jevans.sc4menu.ui.{EntryEffectiveItemOrder, EntryLocationReviewState, EntryResourceEditSupport, EntryTableRow}

import java.nio.file.Path

class EntryTableRowSuite extends munit.FunSuite:
  test("source label cleanup removes stale draft order tags before adding draft source state") {
    assertEquals(
      EntryTableRow.stripDraftOrderTag("vanilla occupant group (draft order)"),
      "vanilla occupant group"
    )
    assertEquals(
      EntryTableRow.stripDraftOrderTag("submenu patch (blocked, draft order)"),
      "submenu patch (blocked)"
    )
    assertEquals(
      EntryTableRow.stripDraftOrderTag("submenu patch (draft order, blocked)"),
      "submenu patch (blocked)"
    )
  }

  test("source label tags append inside existing parentheses") {
    assertEquals(
      EntryTableRow.appendSourceTag("submenu patch", "stale output"),
      "submenu patch (stale output)"
    )
    assertEquals(
      EntryTableRow.appendSourceTag("submenu patch (blocked)", "stale output"),
      "submenu patch (blocked, stale output)"
    )
  }

  test("uses scanned Item Order patch as the effective table order") {
    val byron = TgiKey(TgiKey.ExemplarType, 0x12345678, 0x00000001)
    val oliver = TgiKey(TgiKey.ExemplarType, 0x12345678, 0x00000002)
    val index = MenuAssignmentIndex(
      assignments = Vector.empty,
      invalidAssignments = Vector.empty,
      orderPatches = Vector(orderPatch(byron, 9))
    )

    val rows =
      Vector(
        row("Oliver Place", oliver, Some(10), index),
        row("Byron Building", byron, Some(20), index)
      ).sortBy(_.menuSortKey)

    assertEquals(rows.map(_.entryLabel), Vector("Byron Building", "Oliver Place"))
    assertEquals(rows.head.itemOrder, Some(9))
  }

  test("only explicit submenu assignment rows can be removed") {
    val target = TgiKey(TgiKey.ExemplarType, 0x12345678, 0x00000001)
    val vanilla = row("Implicit", target, Some(10), MenuAssignmentIndex.Empty)
    val explicit = vanilla.copy(patchAssignment = Some(assignment("0x9007891E", target)))
    val readOnlyExplicit = explicit.copy(menuEditable = false)

    assertEquals(vanilla.canRemoveExplicitMenuAssignment, false)
    assertEquals(explicit.canRemoveExplicitMenuAssignment, true)
    assertEquals(readOnlyExplicit.canRemoveExplicitMenuAssignment, false)
  }

  test("managed display-resource edits alter visible table labels without replacing raw row values") {
    val target = TgiKey(TgiKey.ExemplarType, 0x12345678, 0x00000001)
    val base = row("Original Name", target, Some(10), MenuAssignmentIndex.Empty)
    val edit =
      ManagedDisplayResourceEdit(
        "change-1",
        DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target, Some("Original Name")),
        DisplayResourceBinding(target),
        Vector(
          DisplayResourceEdit.Text(DisplayTextField.Name, "Edited Name"),
          DisplayResourceEdit.Text(DisplayTextField.Description, "Edited Description")
        )
      )
    val edited = base.copy(displayResourceEdit = Some(edit), locationReviewState = EntryLocationReviewState.Reviewed)

    assertEquals(edited.entryLabel, "Original Name")
    assertEquals(edited.displayLabel, "Edited Name")
    assertEquals(edited.displayDescription, Some("Edited Description"))
    assertEquals(edited.sourceLabelForDisplay, "submenu patch (reviewed, display name, display description)")
    assert(edited.searchText.contains("edited name"))
    assert(edited.searchText.contains("display edit"))
  }

  test("tooltip facts use the same user-first order as details") {
    val target = TgiKey(TgiKey.ExemplarType, 0x12345678, 0x00000001)
    val html = row("Original Name", target, Some(10), MenuAssignmentIndex.Empty).copy(
      description = Some("Helpful description."),
      sourcePath = Some(Path.of("Plugins/shop.dat"))
    ).tooltipHtml

    assert(html.indexOf("Menu") < html.indexOf("Source File"))
    assert(html.indexOf("Source File") < html.indexOf("Placement Source"))
    assert(html.indexOf("Placement Source") < html.indexOf("Kind"))
    assert(html.indexOf("Item Order") < html.indexOf("Technical ID"))
  }

  test("fresh display data can hydrate a stale row before editing") {
    val target = TgiKey(TgiKey.ExemplarType, 0x12345678, 0x00000001)
    val icon = ImageResourceSnapshot(
      TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x00000002),
      ResourceKind.PngImage,
      byteSize = 4,
      width = Some(44),
      height = Some(44)
    )
    val stale = row("0x6534284A-0x12345678-0x00000001", target, Some(10), MenuAssignmentIndex.Empty)
    val hydrated = stale.withDisplay(
      EntryDisplay(
        key = EntryDisplayKey(PatchedItemKind.Building, target),
        name = Some("Small Fire Station"),
        description = Some("One click plants a station."),
        icon = Some(icon),
        itemOrder = Some(4),
        plopCost = Some(500L),
        worth = Some(100L),
        catalogLotSize = None,
        sourcePath = Some(Path.of("Plugins/station.dat")),
        sourceLoadOrder = Some(2 -> 3),
        binding = DisplayResourceBinding(target, iconInstanceId = Some(icon.entryTgi.iid)),
        blocked = false,
        installed = true
      )
    )

    assertEquals(hydrated.entryLabel, "Small Fire Station")
    assertEquals(hydrated.description, Some("One click plants a station."))
    assertEquals(hydrated.icon.map(_.entryTgi), Some(icon.entryTgi))
    assertEquals(EntryResourceEditSupport.subjectFor(hydrated).description, "One click plants a station.")
  }

  test("resource editor subject uses draft Item Order when present") {
    val target = TgiKey(TgiKey.ExemplarType, 0x12345678, 0x00000001)
    val base = row("Original Name", target, Some(10), MenuAssignmentIndex.Empty)
    val edited = base.copy(manualDraftOrderHint = Some(-96), manualDraftOrderChanged = true)

    assertEquals(
      EntryResourceEditSupport.subjectFor(edited).itemOrder.map(_.currentValue),
      Some(-96)
    )
  }

  private def row(label: String, targetTgi: TgiKey, sourceItemOrder: Option[Int], index: MenuAssignmentIndex): EntryTableRow =
    EntryTableRow(
      entryLabel = label,
      description = None,
      icon = None,
      itemOrder = EntryEffectiveItemOrder(targetTgi, sourceItemOrder, index),
      installed = Some(true),
      menuLabel = "JasonCW CS$",
      parentId = "0x9007891E",
      targetTgi = targetTgi,
      itemKind = PatchedItemKind.Building,
      kindLabel = "Building",
      sourceLabel = "submenu patch",
      overwritten = false,
      blocked = false,
      sourceLoadOrder = Some(0 -> 0),
      patchSourceOrder = None,
      nativeTieOrder = None,
      plopCost = Some(0L),
      worth = None,
      catalogLotSize = None,
      patchAssignment = None,
      vanillaEntry = None
    )

  private def orderPatch(targetTgi: TgiKey, order: Int): MenuEntryOrderPatch =
    MenuEntryOrderPatch(
      target = PatchTargetReference(targetTgi.gid, targetTgi.iid),
      order = order,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, order),
      patchFile = Path.of("generated.dat")
    )

  private def assignment(parentId: String, targetTgi: TgiKey): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = PatchedItemKind.Building,
      buttonClass = None,
      target = PatchTargetReference(targetTgi.gid, targetTgi.iid),
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      patchFile = Path.of("generated.dat"),
      sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
    )
end EntryTableRowSuite
