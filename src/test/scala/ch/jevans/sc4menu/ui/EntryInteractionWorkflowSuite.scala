package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.{
  DraftAssignmentState,
  DraftChangeImpact,
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuEntryAssignment,
  MenuEntryRef,
  MenuExportPlan,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.ui.{
  DraftAnalysisInvalidation,
  EntryTableDragSelectionSupport,
  EntryTableRow,
  EntryTransferEntry,
  EntryTransferMode,
  EntryTransferPayload,
  EntryPasteSupport,
  ExportPreviewIntentResolver,
  ExportPreviewModel,
  MainWindowMutationDelta,
  MainWindowRefreshRequest,
  MenuEntryUiKeys,
  TableSelectionPreserver,
  TableViewportPreserver
}

import java.awt.Point
import java.awt.event.{InputEvent, MouseAdapter, MouseEvent}
import java.nio.file.Path
import javax.swing.{JComponent, JTable, JViewport, SwingUtilities, TransferHandler}
import javax.swing.table.DefaultTableModel

class EntryInteractionWorkflowSuite extends munit.FunSuite:
  private val sourceParent = "0xAAAA0001"
  private val targetParent = "0xBBBB0002"

  override def beforeEach(context: BeforeEach): Unit =
    I18n.setLanguageTag("en")

  test("multi-selected entry drag moves all selected rows and produces a scoped export preview") {
    val entries = (0 until 6).map(buildingEntry).toVector
    val rows = entries.zipWithIndex.map { case (entry, index) =>
      row(sourceParent, entry, s"Entry $index", itemOrder = Some(index))
    }
    val table = tableWithRows(rows.map(_.entryLabel))
    val viewport = JViewport()
    viewport.setView(table)
    viewport.setViewPosition(Point(0, table.getRowHeight * 5))
    installSyntheticDefaultSelection(table)
    val transfer = RecordingEntryTransferHandler(rows, EntryTransferMode.Move)
    table.setTransferHandler(transfer)
    EntryTableDragSelectionSupport.install(table)
    table.setRowSelectionInterval(1, 3)

    val sourceKeysBefore = MenuEntryUiKeys.rowKeys(rows)
    val viewportState = TableViewportPreserver.capture(table, sourceKeysBefore).get
    val selectionState = TableSelectionPreserver.capture(table, sourceKeysBefore).get

    table.dispatchEvent(mouseEvent(table, MouseEvent.MOUSE_PRESSED, row = 2, x = 8))
    table.dispatchEvent(mouseEvent(table, MouseEvent.MOUSE_DRAGGED, row = 2, x = 18, button = MouseEvent.NOBUTTON))
    drainEventQueue()

    val payload = transfer.payload.getOrElse(fail("Expected a drag payload"))
    assertEquals(payload.entries.map(_.entry), entries.slice(1, 4))
    assertEquals(table.getSelectedRows.toVector, Vector(1, 2, 3))

    val before = MenuEditDraft(assignmentIndex(rows.map(r => assignment(sourceParent, MenuEntryUiKeys.entryRef(r)))*))
    val workflow = workflowFor(targetParent, payload, before, treeFiltersActive = false)

    assertEquals(workflow.effectiveEntries.map(_.entry), entries.slice(1, 4))
    assertEquals(workflow.after.visibleAssignmentsForParent(sourceParent).map(_.entry), Vector(entries(0), entries(4), entries(5)))
    assertEquals(workflow.after.visibleAssignmentsForParent(targetParent).map(_.entry), entries.slice(1, 4))
    assertEquals(
      workflow.after.hiddenAssignmentsForScope(Some(sourceParent)).map(assignment => assignment.entry -> assignment.state),
      entries.slice(1, 4).map(_ -> DraftAssignmentState.Moved)
    )

    assertEquals(workflow.impact.parentIds, Set(sourceParent, targetParent))
    assertEquals(workflow.impact.entries, entries.slice(1, 4).toSet)
    assertEquals(
      workflow.invalidation,
      Some(DraftAnalysisInvalidation.Partial(Set(Some(sourceParent), Some(targetParent))))
    )
    assert(workflow.refresh.refreshEntries)
    assert(!workflow.refresh.refreshTree)
    assert(workflow.refresh.refreshExportPreview)
    assert(workflow.refresh.updateAnalyzeTargets)
    assert(!workflow.refresh.renderEntriesOnTreeSelection)

    assertEquals(workflow.preview.stats.changedTargets, 3)
    assertEquals(workflow.preview.stats.addedAssignments, 3)
    assertEquals(workflow.preview.stats.removedAssignments, 3)
    assertEquals(workflow.preview.rows.map(_.entryLabel), Vector("Entry 1", "Entry 2", "Entry 3"))
    assertEquals(workflow.preview.rows.map(_.changeLabel).distinct, Vector("Move"))
    assertEquals(workflow.preview.rows.map(_.currentMenuLabel).distinct, Vector("Source Menu"))
    assertEquals(workflow.preview.rows.map(_.plannedMenuLabel).distinct, Vector("Target Menu"))

    val sourceRowsAfter = Vector(rows(0), rows(4), rows(5))
    val sourceKeysAfter = MenuEntryUiKeys.rowKeys(sourceRowsAfter)
    assert(TableViewportPreserver.canResolve(viewportState, sourceKeysAfter))
    assert(TableSelectionPreserver.canResolve(selectionState, sourceKeysAfter))
    setTableRows(table, sourceRowsAfter.map(_.entryLabel))
    TableSelectionPreserver.restoreNow(table, selectionState, sourceKeysAfter)
    assertEquals(table.getSelectedRow, 2)
  }

  test("copy workflow preserves the source menu while adding the target menu") {
    val entries = Vector(buildingEntry(10), buildingEntry(11))
    val rows = entries.zipWithIndex.map { case (entry, index) =>
      row(sourceParent, entry, s"Copied Entry ${index + 1}")
    }
    val before = MenuEditDraft(assignmentIndex(rows.map(r => assignment(sourceParent, MenuEntryUiKeys.entryRef(r)))*))
    val payload =
      EntryTransferPayload(
        rows.map(row => EntryTransferEntry(row.parentId, MenuEntryUiKeys.entryRef(row), row.entryLabel, Some(row))),
        EntryTransferMode.Copy
      )

    val workflow = workflowFor(targetParent, payload, before, treeFiltersActive = true)

    assertEquals(workflow.after.visibleAssignmentsForParent(sourceParent).map(_.entry), entries)
    assertEquals(workflow.after.visibleAssignmentsForParent(targetParent).map(_.entry), entries)
    assertEquals(workflow.after.hiddenAssignmentsForScope(Some(sourceParent)), Vector.empty)
    assertEquals(workflow.after.operations.size, 4)
    assertEquals(workflow.preview.stats.changedTargets, 2)
    assertEquals(workflow.preview.stats.addedAssignments, 2)
    assertEquals(workflow.preview.stats.removedAssignments, 0)
    assertEquals(workflow.preview.rows.map(_.changeLabel).distinct, Vector("Copy"))
    assertEquals(workflow.preview.rows.map(_.currentMenuLabel).distinct, Vector("Source Menu"))
    assertEquals(workflow.preview.rows.map(_.plannedMenuLabel).distinct, Vector("Source Menu, Target Menu"))
    assert(workflow.refresh.refreshTree)
    assertEquals(
      workflow.invalidation,
      Some(DraftAnalysisInvalidation.Partial(Set(Some(sourceParent), Some(targetParent))))
    )
  }

  private def workflowFor(
      targetParentId: String,
      payload: EntryTransferPayload,
      before: MenuEditDraft,
      treeFiltersActive: Boolean
  ): WorkflowResult =
    val effectiveEntries = EntryPasteSupport.effectiveEntries(targetParentId, payload, before, insertIndex = None)
    val after = EntryPasteSupport.applyMembership(before, targetParentId, payload.copy(entries = effectiveEntries), effectiveEntries)
    val appendedOperations =
      if after.operations.startsWith(before.operations) then after.operations.drop(before.operations.size)
      else Vector.empty
    val impact = DraftChangeImpact.combine(appendedOperations)
    val delta = MainWindowMutationDelta.fromDraftImpact(impact)
    val invalidation = Option.when(delta.affectsEntryAnalysis)(DraftAnalysisInvalidation.forDraftChange(before, after, impact))
    val refresh =
      MainWindowRefreshRequest.draftChanged(
        "Entries changed",
        delta,
        treeFiltersActive = treeFiltersActive,
        analysisInvalidation = invalidation
      )
    val plan = MenuExportPlan.fromDraft(after)
    val intentResolver = ExportPreviewIntentResolver.fromDraft(after)
    val preview =
      ExportPreviewModel.fromPlan(
        plan,
        entry => labelFor(entry),
        parentLabel,
        intentResolver.labelsFor
      )
    WorkflowResult(effectiveEntries, after, impact, invalidation, refresh, preview)

  private final case class WorkflowResult(
      effectiveEntries: Vector[EntryTransferEntry],
      after: MenuEditDraft,
      impact: DraftChangeImpact,
      invalidation: Option[DraftAnalysisInvalidation],
      refresh: MainWindowRefreshRequest,
      preview: ExportPreviewModel
  )

  private def tableWithRows(labels: Vector[String]): JTable =
    val table = JTable(DefaultTableModel(labels.map(label => Array[AnyRef](label)).toArray, Array[AnyRef]("Entry")))
    table.setSize(320, labels.size * table.getRowHeight)
    table.getMouseListeners.foreach(table.removeMouseListener)
    table.getMouseMotionListeners.foreach(table.removeMouseMotionListener)
    table

  private def drainEventQueue(): Unit =
    SwingUtilities.invokeAndWait(() => ())

  private def setTableRows(table: JTable, labels: Vector[String]): Unit =
    table.setModel(DefaultTableModel(labels.map(label => Array[AnyRef](label)).toArray, Array[AnyRef]("Entry")))

  private def installSyntheticDefaultSelection(table: JTable): Unit =
    table.addMouseListener(new MouseAdapter:
      override def mousePressed(event: MouseEvent): Unit =
        val row = table.rowAtPoint(event.getPoint)
        if row >= 0 then table.setRowSelectionInterval(row, row)
    )

  private def mouseEvent(
      table: JTable,
      eventType: Int,
      row: Int,
      x: Int,
      button: Int = MouseEvent.BUTTON1
  ): MouseEvent =
    new MouseEvent(
      table,
      eventType,
      System.currentTimeMillis(),
      InputEvent.BUTTON1_DOWN_MASK,
      x,
      row * table.getRowHeight + table.getRowHeight / 2,
      1,
      false,
      button
    )

  private final class RecordingEntryTransferHandler(rows: Vector[EntryTableRow], mode: EntryTransferMode) extends TransferHandler:
    var payload: Option[EntryTransferPayload] = None

    override def exportAsDrag(component: JComponent, event: InputEvent, action: Int): Unit =
      val table = component.asInstanceOf[JTable]
      val entries =
        table.getSelectedRows.toVector
          .flatMap(viewRow => Option.when(viewRow >= 0)(table.convertRowIndexToModel(viewRow)))
          .flatMap(rows.lift)
          .map(row => EntryTransferEntry(row.parentId, MenuEntryUiKeys.entryRef(row), row.entryLabel, Some(row)))
      payload = Some(EntryTransferPayload(entries, mode))

  private def row(parentId: String, entry: MenuEntryRef, label: String, itemOrder: Option[Int] = None): EntryTableRow =
    EntryTableRow(
      entryLabel = label,
      description = None,
      icon = None,
      itemOrder = itemOrder,
      installed = Some(true),
      menuLabel = parentLabel(parentId),
      parentId = parentId,
      targetTgi = entry.targetTgi,
      itemKind = entry.itemKind,
      kindLabel = "Building",
      sourceLabel = "submenu patch",
      overwritten = false,
      blocked = false,
      sourceLoadOrder = None,
      patchSourceOrder = None,
      nativeTieOrder = None,
      plopCost = None,
      worth = None,
      catalogLotSize = None,
      patchAssignment = Some(assignment(parentId, entry)),
      vanillaEntry = None
    )

  private def assignmentIndex(assignments: MenuEntryAssignment*): MenuAssignmentIndex =
    MenuAssignmentIndex(assignments.toVector, Vector.empty)

  private def assignment(parentId: String, entry: MenuEntryRef): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = entry.itemKind,
      buttonClass = entry.buttonClass,
      target = entry.target,
      patchTgi = TgiKey(TgiKey.CohortType, 0x12345678, 0x00000001),
      patchFile = Path.of("source.dat"),
      sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
    )

  private def buildingEntry(index: Int): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11110000 + index, 0x22220000 + index), Some(8))

  private def labelFor(entry: MenuEntryRef): String =
    f"Entry ${entry.target.exemplarTgi.iid - 0x22220000}%d"

  private def parentLabel(parentId: String): String =
    parentId match
      case `sourceParent` => "Source Menu"
      case `targetParent` => "Target Menu"
      case other          => other
end EntryInteractionWorkflowSuite
