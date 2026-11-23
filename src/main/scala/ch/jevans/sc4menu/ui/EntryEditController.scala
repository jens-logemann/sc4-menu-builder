package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{ManagedChangeKind, ManagedChangeRemoval, ManagedChangeRemovalPreview, ManagedChangeScope, ManagedMenuOperation}
import ch.jevans.sc4menu.menu.{LocatedSubmenuButton, MenuButtonRef, MenuEntryRef}
import ch.jevans.sc4menu.resource.DisplayResourceTarget

import java.awt.datatransfer.{Clipboard, Transferable}
import java.awt.event.{InputEvent, KeyEvent, MouseAdapter, MouseEvent}
import java.awt.image.BufferedImage
import java.awt.{GraphicsEnvironment, Point}
import javax.swing.*
import javax.swing.TransferHandler.TransferSupport
import javax.swing.tree.TreePath

final class EntryEditController(
    entryTable: JTable,
    tree: JTree,
    statusLabel: JLabel,
    displayedRows: () => Vector[EntryTableRow],
    batchMoveCandidates: (EntryTableRow, String) => Vector[EntryBatchMoveCandidateGroup],
    prepareTreePopupRows: (Option[String], Option[TreePath]) => MenuScopeRowsPreparation,
    entryRef: EntryTableRow => MenuEntryRef,
    currentEntryParent: () => Option[String],
    filterEntriesBySelectedNode: () => Boolean,
    selectedTreeParentId: () => Option[String],
    parentIdForTreePath: TreePath => Option[String],
    buttonForTreePath: TreePath => Option[LocatedSubmenuButton],
    canUndo: () => Boolean,
    canRedo: () => Boolean,
    undoDraft: () => Unit,
    redoDraft: () => Unit,
    pasteEntriesTo: (String, EntryTransferPayload, Option[Int], Boolean => Unit) => Boolean,
    removeEntries: Vector[EntryTableRow] => Unit,
    canCreateEntryAlias: EntryTableRow => Boolean,
    createEntryAlias: EntryTableRow => Unit,
    canSortCurrentMenuAlphabetically: () => Boolean,
    sortCurrentMenuAlphabetically: () => Unit,
    canOpenSourceFolder: EntryTableRow => Boolean,
    openSourceFolder: EntryTableRow => Unit,
    showContainingMenu: (EntryTableRow, EntryMenuLocation) => Unit,
    editDisplayResources: EntryTableRow => Unit,
    selectedTreeButton: () => Option[LocatedSubmenuButton],
    canOpenButtonSourceFolder: LocatedSubmenuButton => Boolean,
    openButtonSourceFolder: LocatedSubmenuButton => Unit,
    editMenuButton: LocatedSubmenuButton => Unit,
    createMenuButton: String => Unit,
    buttonResourceTarget: LocatedSubmenuButton => DisplayResourceTarget,
    buttonLabel: LocatedSubmenuButton => String,
    canMoveMenuButton: (LocatedSubmenuButton, String) => Either[String, Unit],
    moveMenuButton: (LocatedSubmenuButton, String, MenuButtonDropPosition) => Unit,
    previewManagedChangeRemoval: ManagedChangeRemoval => ManagedChangeRemovalPreview,
    removeManagedChanges: (ManagedChangeRemoval, String) => Unit,
    removeCreatedMenuButton: (MenuButtonRef, String) => Unit,
    markLocationReviewed: Vector[EntryTableRow] => Unit,
    markLocationReviewTargets: Vector[(String, MenuEntryRef)] => Unit,
    clearLocationReview: Vector[EntryTableRow] => Unit,
    cancelPendingPaste: () => Unit = () => (),
    onEntryContextMenuRequested: () => Unit = () => (),
    isTreePopupHostCurrent: () => Boolean = () => true,
    showTreePopup: (JPopupMenu, JTree, Int, Int) => Unit = (menu, host, x, y) => menu.show(host, x, y)
):
  private val treePopupRows = TreePopupRowsController(error =>
    java.util.logging.Logger.getLogger(classOf[EntryEditController].getName)
      .log(java.util.logging.Level.WARNING, "Could not prepare tree context menu", error))
  private val clipboardState = EntryClipboardState()
  private def entryClipboard: Option[EntryTransferPayload] = clipboardState.current
  private def entryClipboard_=(value: Option[EntryTransferPayload]): Unit = clipboardState.current = value
  private var menuButtonClipboard: Option[MenuButtonTransferPayload] = None
  private var dragInProgress = false
  private var preEntryDragTreeSelectionPath: Option[TreePath] = None
  private var preEntryDragTreeViewport: Option[TreeViewportState] = None

  def hasDragInProgress: Boolean =
    dragInProgress

  def clearClipboard(): Unit =
    cancelPendingTreePopup()
    cancelPendingPaste()
    entryClipboard = None
    menuButtonClipboard = None

  def cancelPendingTreePopup(): Unit = treePopupRows.cancel()

  def selectedRows: Vector[EntryTableRow] =
    entryTable.getSelectedRows.toVector.flatMap { viewRow =>
      val modelRow = entryTable.convertRowIndexToModel(viewRow)
      displayedRows().lift(modelRow)
    }

  def installEntryActions(): Unit =
    entryTable.setDragEnabled(false)
    entryTable.setDropMode(DropMode.INSERT_ROWS)
    entryTable.setTransferHandler(entryTableTransferHandler())
    EntryTableDragSelectionSupport.install(entryTable)
    installEntryContextMenu()
    bindEditingAction(entryTable, KeyEvent.VK_C, menuShortcutMask, "copy-entries") {
      copySelectedEntries(cut = false)
    }
    bindEditingAction(entryTable, KeyEvent.VK_X, menuShortcutMask, "cut-entries") {
      copySelectedEntries(cut = true)
    }
    bindEditingAction(entryTable, KeyEvent.VK_V, menuShortcutMask, "paste-entries") {
      pasteClipboardToCurrentMenu()
    }
    bindEditingAction(entryTable, KeyEvent.VK_DELETE, 0, "remove-entries") {
      removeSelectedEntries()
    }
    bindEditingAction(entryTable, KeyEvent.VK_BACK_SPACE, 0, "remove-entries-backspace") {
      removeSelectedEntries()
    }
    bindEditingAction(entryTable, KeyEvent.VK_R, menuShortcutMask | InputEvent.SHIFT_DOWN_MASK, "mark-entry-location-reviewed") {
      markSelectedLocationsReviewed()
    }
    bindEditingAction(entryTable, KeyEvent.VK_Z, menuShortcutMask, "undo-entry-draft") {
      undoDraft()
    }
    bindEditingAction(entryTable, KeyEvent.VK_Y, menuShortcutMask, "redo-entry-draft") {
      redoDraft()
    }
    bindEditingAction(entryTable, KeyEvent.VK_Z, menuShortcutMask | InputEvent.SHIFT_DOWN_MASK, "redo-entry-draft-standard") {
      redoDraft()
    }
    bindEditingAction(entryTable, KeyEvent.VK_ESCAPE, 0, "cancel-entry-drag") {
      cancelDragIfActive()
    }

  def installTreeActions(): Unit =
    if !GraphicsEnvironment.isHeadless then tree.setDragEnabled(true)
    tree.setDropMode(DropMode.ON_OR_INSERT)
    tree.setTransferHandler(treeTransferHandler())
    installTreeContextMenu()
    bindEditingAction(tree, KeyEvent.VK_X, menuShortcutMask, "cut-menu-button") {
      cutSelectedMenuButton()
    }
    bindEditingAction(tree, KeyEvent.VK_V, menuShortcutMask, "paste-entries-to-tree") {
      pasteClipboardToTreeSelection()
    }
    bindEditingAction(tree, KeyEvent.VK_Z, menuShortcutMask, "undo-tree-draft") {
      undoDraft()
    }
    bindEditingAction(tree, KeyEvent.VK_Y, menuShortcutMask, "redo-tree-draft") {
      redoDraft()
    }
    bindEditingAction(tree, KeyEvent.VK_Z, menuShortcutMask | InputEvent.SHIFT_DOWN_MASK, "redo-tree-draft-standard") {
      redoDraft()
    }
    bindEditingAction(tree, KeyEvent.VK_ESCAPE, 0, "cancel-tree-drag") {
      cancelDragIfActive()
    }

  private def selectedEditableRows: Vector[EntryTableRow] =
    selectedRows.filter(_.menuEditable)

  private def copySelectedEntries(cut: Boolean): Unit =
    val mode = if cut then EntryTransferMode.Move else EntryTransferMode.Copy
    selectedEntryPayload(mode) match
      case Some(payload) =>
        entryClipboard = Some(payload)
        statusLabel.setText(I18n.text("entryEdit.status.clipboard", entryClipboardVerb(mode), entryCountText(payload.entries.size)))
      case None if selectedRows.isEmpty =>
        statusLabel.setText(I18n.text("entryEdit.status.noEntriesSelected"))
      case None =>
        ()

  private def selectedEntryPayload(mode: EntryTransferMode): Option[EntryTransferPayload] =
    val selected = selectedRows
    val editableRows = selected.filter(_.menuEditable)
    if selected.nonEmpty && editableRows.isEmpty then
      statusLabel.setText(selected.head.menuEditBlockReason.getOrElse(I18n.text("entryEdit.status.selectedEntriesReadOnly")))
    else if editableRows.size < selected.size then
      statusLabel.setText(I18n.text("entryEdit.status.ignoredRows", entryCountText(selected.size - editableRows.size, singularKey = "entryEdit.count.readOnlyEntry", pluralKey = "entryEdit.count.readOnlyEntries")))
    val entries = editableRows.map(entryTransferEntry).distinctBy(entry => (entry.parentId, entry.entry))
    Option.when(entries.nonEmpty)(EntryTransferPayload(entries, mode))

  private def exportEntryClipboard(clipboard: Clipboard, mode: EntryTransferMode): Unit =
    selectedEntryPayload(mode) match
      case Some(payload) =>
        entryClipboard = Some(payload)
        clipboard.setContents(EntryTransferable(payload), null)
        statusLabel.setText(I18n.text("entryEdit.status.clipboard", entryClipboardVerb(mode), entryCountText(payload.entries.size)))
      case None if selectedRows.isEmpty =>
        statusLabel.setText(I18n.text("entryEdit.status.noEntriesSelected"))
      case None =>
        ()

  private def pasteClipboardToCurrentMenu(): Unit =
    if !filterEntriesBySelectedNode() then
      statusLabel.setText(I18n.text("entryEdit.status.enableSelectedNodeFilter"))
      return
    currentEntryParent() match
      case Some(parentId) =>
        EntryEditTargetRules.canAcceptEntries(parentId) match
          case Left(message) =>
            statusLabel.setText(message)
          case Right(()) =>
            entryClipboard match
              case Some(payload) => pastePayload(parentId, payload, None)
              case None          => statusLabel.setText(I18n.text("entryEdit.status.noClipboardEntries"))
      case None           => statusLabel.setText(I18n.text("entryEdit.status.selectMenuBeforePaste"))

  private def pasteClipboardToTreeSelection(): Unit =
    menuButtonClipboard match
      case Some(_) => pasteMenuButtonToTreeTarget(None)
      case None    => pasteEntryClipboardToTreeTarget(None)

  private def pasteEntryClipboardToTreeTarget(targetPath: Option[TreePath]): Unit =
    (treeParentIdForContext(targetPath), entryClipboard) match
      case (Some(parentId), Some(payload)) =>
        EntryEditTargetRules.canAcceptEntries(parentId) match
          case Left(message) => statusLabel.setText(message)
          case Right(())    => pastePayload(parentId, payload, None)
      case (None, _)                       => statusLabel.setText(I18n.text("entryEdit.status.selectTargetMenuBeforePaste"))
      case (_, None)                       => statusLabel.setText(I18n.text("entryEdit.status.noClipboardEntries"))

  private def cutSelectedMenuButton(): Unit =
    cutMenuButton(None)

  private def cutMenuButton(targetPath: Option[TreePath]): Unit =
    selectedMenuButtonPayload(targetPath) match
      case Some(payload) =>
        menuButtonClipboard = Some(payload)
        statusLabel.setText(
          I18n.text(
            "entryEdit.status.clipboard",
            I18n.text("entryEdit.clipboard.cut"),
            I18n.text("entryEdit.count.menuButton", 1)
          )
        )
      case None =>
        statusLabel.setText(I18n.text("entryEdit.status.selectMenuButtonBeforeCut"))

  private def pasteMenuButtonToTreeTarget(targetPath: Option[TreePath]): Unit =
    (treeParentIdForContext(targetPath), menuButtonClipboard) match
      case (Some(parentId), Some(payload)) =>
        canMoveMenuButton(payload.button, parentId) match
          case Left(message) =>
            statusLabel.setText(message)
          case Right(()) =>
            moveMenuButton(payload.button, parentId, MenuButtonDropPosition.OntoParent)
            menuButtonClipboard = None
      case (None, _) =>
        statusLabel.setText(I18n.text("entryEdit.status.selectTargetMenuButtonBeforePaste"))
      case (_, None) =>
        statusLabel.setText(I18n.text("entryEdit.status.noClipboardMenuButton"))

  private def selectedMenuButtonPayload(targetPath: Option[TreePath]): Option[MenuButtonTransferPayload] =
    treeButtonForContext(targetPath).map(button => MenuButtonTransferPayload(button, MenuButtonRef.from(button), buttonLabel(button)))

  private def treeParentIdForContext(targetPath: Option[TreePath]): Option[String] =
    targetPath.flatMap(parentIdForTreePath).orElse(selectedTreeParentId())

  private def treeButtonForContext(targetPath: Option[TreePath]): Option[LocatedSubmenuButton] =
    targetPath.flatMap(buttonForTreePath).orElse(selectedTreeButton())

  private def removeSelectedEntries(): Unit =
    val selected = selectedRows
    EntryRowRemovalSupport.actionForRows(selected, entryRef) match
      case EntryRowRemovalSupport.RemovalAction.RemoveFromMenu =>
        removeEntries(selected)
      case EntryRowRemovalSupport.RemovalAction.RemoveManagedDraft(removal) =>
        if previewManagedChangeRemoval(removal).matchingChanges > 0 then
          removeManagedChanges(removal, managedRemovalScopeLabel(selected))
        else statusLabel.setText(I18n.text("entryEdit.status.noExplicitAssignmentsToRemove"))
      case EntryRowRemovalSupport.RemovalAction.Unavailable =>
        if selected.isEmpty then ()
        else
          statusLabel.setText(
            selected
              .find(row => !EntryRowRemovalSupport.canRemoveFromMenu(row))
              .flatMap(_.menuEditBlockReason)
              .getOrElse(I18n.text("entryEdit.status.noExplicitAssignmentsToRemove"))
          )

  private def markSelectedLocationsReviewed(): Unit =
    val selected = selectedRows
    if selected.isEmpty then statusLabel.setText(I18n.text("entryEdit.status.noEntriesSelected"))
    else markLocationReviewed(selected)

  private def markDisplayedLocationsReviewed(): Unit =
    val rows = displayedRows()
    if rows.isEmpty then statusLabel.setText(I18n.text("entryEdit.status.noEntriesVisible"))
    else markLocationReviewed(rows)

  private def pastePayload(parentId: String, payload: EntryTransferPayload, insertIndex: Option[Int]): Boolean =
    clipboardState.paste(payload)(complete => pasteEntriesTo(parentId, payload, insertIndex, complete))

  private def cancelDragIfActive(): Unit =
    if dragInProgress then
      restorePreEntryDragTreeSelection()
      dragInProgress = false
      statusLabel.setText(I18n.text("entryEdit.status.dragCancelled"))

  private def restorePreEntryDragTreeSelection(): Unit =
    preEntryDragTreeSelectionPath.foreach(tree.setSelectionPath)
    preEntryDragTreeViewport.foreach(TreeViewportPreserver.restoreNow(tree, _))
    preEntryDragTreeSelectionPath = None
    preEntryDragTreeViewport = None

  private def installEntryContextMenu(): Unit =
    UiDialogSupport.bindContextMenuKey(entryTable)(showEntryKeyboardContextMenu())
    entryTable.addMouseListener(new MouseAdapter:
      override def mousePressed(event: MouseEvent): Unit = showPopup(event)
      override def mouseReleased(event: MouseEvent): Unit = showPopup(event)
      override def mouseClicked(event: MouseEvent): Unit =
        if event.getClickCount == 2 && SwingUtilities.isLeftMouseButton(event) then
          rowAt(event) match
            case Some(row) if EntryResourceEditSupport.canEdit(row) =>
              editDisplayResources(row)
            case Some(row) =>
              statusLabel.setText(EntryResourceEditSupport.editBlockReason(row).getOrElse(I18n.text("entryEdit.status.selectedEntryReadOnly")))
            case None =>
              ()

      private def showPopup(event: MouseEvent): Unit =
        if event.isPopupTrigger then
          onEntryContextMenuRequested()
          val row = entryTable.rowAtPoint(event.getPoint)
          if row >= 0 && !entryTable.isRowSelected(row) then entryTable.setRowSelectionInterval(row, row)
          entryContextMenu().show(entryTable, event.getX, event.getY)
    )

  private def showEntryKeyboardContextMenu(): Unit =
    onEntryContextMenuRequested()
    val row =
      entryTable.getSelectedRow match
        case selected if selected >= 0 => selected
        case _ if entryTable.getRowCount > 0 =>
          entryTable.setRowSelectionInterval(0, 0)
          0
        case _ => -1
    val rect =
      if row >= 0 then entryTable.getCellRect(row, 0, true)
      else java.awt.Rectangle(8, 8, 1, 1)
    entryContextMenu().show(entryTable, rect.x + 24, rect.y + rect.height / 2)

  private def rowAt(event: MouseEvent): Option[EntryTableRow] =
    val viewRow = entryTable.rowAtPoint(event.getPoint)
    if viewRow < 0 then None
    else
      if !entryTable.isRowSelected(viewRow) then entryTable.setRowSelectionInterval(viewRow, viewRow)
      val modelRow = entryTable.convertRowIndexToModel(viewRow)
      displayedRows().lift(modelRow)

  private def installTreeContextMenu(): Unit =
    UiDialogSupport.bindContextMenuKey(tree)(showTreeKeyboardContextMenu())
    tree.addMouseListener(new MouseAdapter:
      override def mousePressed(event: MouseEvent): Unit = showPopup(event)
      override def mouseReleased(event: MouseEvent): Unit = showPopup(event)
      override def mouseClicked(event: MouseEvent): Unit =
        MenuTreeInteractionSupport.doubleClickEditPath(tree, event).foreach { path =>
          tree.setSelectionPath(path)
          selectedTreeButton() match
            case Some(button) if ButtonResourceEditSupport.canEdit(button) =>
              editMenuButton(button)
            case Some(button) =>
              statusLabel.setText(ButtonResourceEditSupport.editBlockReason(button).getOrElse(I18n.text("entryEdit.status.selectedButtonReadOnly")))
            case None =>
              ()
        }

      private def showPopup(event: MouseEvent): Unit =
        MenuTreeInteractionSupport.popupTargetPath(tree, event).foreach { targetPath =>
          showTreeContextMenu(Some(targetPath), event.getX, event.getY, mouseAnchor = true)
        }
    )

  private def showTreeKeyboardContextMenu(): Unit =
    val row =
      tree.getSelectionRows match
        case rows if rows != null && rows.nonEmpty => rows.head
        case _ if tree.getRowCount > 0 =>
          tree.setSelectionRow(0)
          0
        case _ => -1
    val rect =
      if row >= 0 then Option(tree.getRowBounds(row)).getOrElse(java.awt.Rectangle(8, 8, 1, 1))
      else java.awt.Rectangle(8, 8, 1, 1)
    val targetPath = if row >= 0 then Option(tree.getPathForRow(row)) else None
    showTreeContextMenu(targetPath, rect.x + 24, rect.y + rect.height / 2)

  private[ui] def showTreeContextMenu(targetPath: Option[TreePath], x: Int, y: Int, mouseAnchor: Boolean = false): Unit =
    val model = tree.getModel
    val parent = treeParentIdForContext(targetPath)
    val preparation = prepareTreePopupRows(parent, targetPath)
    treePopupRows.request(preparation, () =>
      isTreePopupHostCurrent() && (tree.getModel eq model) &&
        targetPath.forall(tree.getRowForPath(_) >= 0) && treeParentIdForContext(targetPath) == parent &&
        (!mouseAnchor || Option(tree.getPathForLocation(x, y)) == targetPath)
    ) { result =>
      val anchor = if mouseAnchor then None else targetPath.flatMap(path => Option(tree.getPathBounds(path)))
      val showX = anchor.map(_.x + 24).getOrElse(x)
      val showY = anchor.map(bounds => bounds.y + bounds.height / 2).getOrElse(y)
      showTreePopup(treeContextMenu(targetPath, result.rows, result.reviewTargets), tree, showX, showY)
    }

  private[ui] def entryContextMenu(): JPopupMenu =
    cancelPendingTreePopup()
    val menu = JPopupMenu()
    val selected = selectedRows
    val hasSelection = selected.exists(_.menuEditable)
    val canPaste =
      entryClipboard.nonEmpty &&
        filterEntriesBySelectedNode() &&
        currentEntryParent().exists(EntryEditTargetRules.acceptsEntries)
    addMenuGroup(
      menu,
      Vector(
        UiShortcuts.menuItem(
          I18n.text("entryEdit.action.cut"),
          Some(UiShortcuts.cut),
          hasSelection,
          Some(HtmlTooltips.simple(I18n.text("entryEdit.action.cut.title"), I18n.text("entryEdit.action.cut.tooltip")))
        )(copySelectedEntries(cut = true)),
        UiShortcuts.menuItem(
          I18n.text("entryEdit.action.copy"),
          Some(UiShortcuts.copy),
          hasSelection,
          Some(HtmlTooltips.simple(I18n.text("entryEdit.action.copy.title"), I18n.text("entryEdit.action.copy.tooltip")))
        )(copySelectedEntries(cut = false)),
        UiShortcuts.menuItem(
          I18n.text("entryEdit.action.createAliasHere"),
          None,
          selected.size == 1 && canCreateEntryAlias(selected.head),
          Some(HtmlTooltips.simple(I18n.text("entryEdit.action.createAliasHere.title"), I18n.text("entryEdit.action.createAliasHere.tooltip")))
        )(selected.headOption.foreach(createEntryAlias)),
        UiShortcuts.menuItem(
          I18n.text("entryEdit.action.paste"),
          Some(UiShortcuts.paste),
          canPaste,
          Some(HtmlTooltips.simple(I18n.text("entryEdit.action.paste.title"), I18n.text("entryEdit.action.paste.tooltip")))
        )(pasteClipboardToCurrentMenu())
      ) ++ batchMoveItems(selected).getOrElse(Vector.empty)
    )
    addMenuGroup(menu, removeEntryMenuItems(selected))
    addMenuGroup(menu, editEntryMenuItems(selected))
    addMenuGroup(menu, TableSelectionActions.nonEmptyMenuItems(entryTable))
    addMenuGroup(menu, openEntryMenuItems(selected))
    reviewItems(selected).foreach(addMenuGroup(menu, _))
    if canSortCurrentMenuAlphabetically() then
      addMenuGroup(
        menu,
        Vector(UiShortcuts.menuItem(
          I18n.text("entryEdit.action.sortAlphabetically"),
          None,
          enabled = true,
          Some(HtmlTooltips.simple(I18n.text("entryEdit.action.sortAlphabetically.title"), I18n.text("entryEdit.action.sortAlphabetically.tooltip")))
        )(sortCurrentMenuAlphabetically()))
      )
    addMenuGroup(
      menu,
      Vector(
        UiShortcuts.menuItem(
          I18n.text("entryEdit.action.undo"),
          Some(UiShortcuts.undo),
          canUndo(),
          Some(HtmlTooltips.simple(I18n.text("entryEdit.action.undo.title"), I18n.text("entryEdit.action.undo.tooltip")))
        )(undoDraft()),
        UiShortcuts.menuItem(
          I18n.text("entryEdit.action.redo"),
          Some(UiShortcuts.redo),
          canRedo(),
          Some(HtmlTooltips.simple(I18n.text("entryEdit.action.redo.title"), I18n.text("entryEdit.action.redo.tooltip")))
        )(redoDraft())
      )
    )
    menu

  private def removeEntryMenuItems(selected: Vector[EntryTableRow]): Vector[JMenuItem] =
    Vector(
      Option.when(selected.nonEmpty && selected.forall(EntryRowRemovalSupport.canRemoveFromMenu))(UiShortcuts.menuItem(
        I18n.text("entryEdit.action.remove"),
        Some(UiShortcuts.delete),
        enabled = true,
        Some(HtmlTooltips.simple(I18n.text("entryEdit.action.removeExplicit.title"), I18n.text("entryEdit.action.removeExplicit.tooltip")))
      )(removeSelectedEntries())),
      selectedRowsRemovalScope(selected).flatMap { case (scope, scopeLabel) =>
        removalScopeMenu(
          if selected.size == 1 then I18n.text("entryEdit.action.removeManagedChanges.entry")
          else I18n.text("entryEdit.action.removeManagedChanges.selectedEntries"),
          scope,
          scopeLabel
        )
      }
    ).flatten

  private def editEntryMenuItems(selected: Vector[EntryTableRow]): Vector[JMenuItem] =
    selected.headOption.toVector.flatMap { row =>
      Option.when(selected.size == 1 && EntryResourceEditSupport.canEdit(row)) {
        UiShortcuts.menuItem(
          I18n.text("entryEdit.action.editDisplayResources"),
          None,
          enabled = true,
          Some(HtmlTooltips.simple(I18n.text("entryEdit.action.editDisplayResources.title"), I18n.text("entryEdit.action.editDisplayResources.tooltip.entry")))
        )(editDisplayResources(row))
      }
    }

  private def openEntryMenuItems(selected: Vector[EntryTableRow]): Vector[JMenuItem] =
    selected.headOption.toVector.flatMap { row =>
      if selected.size == 1 then
        showContainingMenuItems(row) ++ openSourceFolderItem(row, I18n.text("entryEdit.action.openSourceFolder.tooltip.entry")).toVector
      else openSourceFoldersMenu(selected).toVector
    }

  private def showContainingMenuItems(row: EntryTableRow): Vector[JMenuItem] =
    val locations = containingMenuLocations(row).filter(_.selectable)
    locations match
      case Vector() =>
        Vector.empty
      case Vector(location) =>
        Vector(UiShortcuts.menuItem(
          I18n.text("entryEdit.action.showContainingMenu"),
          None,
          enabled = true,
          Some(HtmlTooltips.simple(I18n.text("entryEdit.action.showContainingMenu.title"), I18n.text("entryEdit.action.showContainingMenu.tooltip.single", location.menuPath)))
        )(showContainingMenu(row, location)))
      case many =>
        val directItems =
          many.take(12).map { location =>
            UiShortcuts.menuItem(
              I18n.text("entryEdit.action.showContainingMenuIn", location.menuPath),
              None,
              enabled = true,
              Some(HtmlTooltips.simple(I18n.text("entryEdit.action.showContainingMenu.title"), location.menuPath))
            )(showContainingMenu(row, location))
          }
        if many.size <= 12 then directItems
        else
          val overflow = JMenuItem(I18n.text("common.moreRows", many.size - 12))
          overflow.setEnabled(false)
          directItems :+ overflow

  private def containingMenuLocations(row: EntryTableRow): Vector[EntryMenuLocation] =
    val relationshipLocations =
      row.menuRelationship.menuLocations
        .filter(_.parentId.nonEmpty)
        .distinctBy(_.parentId)
    if relationshipLocations.nonEmpty then relationshipLocations
    else if row.parentId.nonEmpty then Vector(EntryMenuLocation(row.parentId, row.menuLabel))
    else Vector.empty

  private def openSourceFolderItem(row: EntryTableRow, tooltipText: String): Option[JMenuItem] =
    Option.when(canOpenSourceFolder(row)) {
      UiShortcuts.menuItem(
        I18n.text("entryEdit.action.openSourceFolder"),
        None,
        enabled = true,
        Some(HtmlTooltips.simple(I18n.text("entryEdit.action.openSourceFolder.title"), tooltipText))
      )(openSourceFolder(row))
    }

  private def reviewItems(rows: Vector[EntryTableRow]): Option[Vector[JMenuItem]] =
    val selectedNeedsReview = rows.filter(_.locationReviewState == EntryLocationReviewState.NeedsReview)
    val selectedReviewed = rows.filter(_.locationReviewState == EntryLocationReviewState.Reviewed)
    val visibleNeedsReview = displayedRows().filter(_.locationReviewState == EntryLocationReviewState.NeedsReview)
    val items =
      Vector(
        Option.when(selectedNeedsReview.nonEmpty) {
          val label =
            if selectedNeedsReview.size == 1 then I18n.text("entryEdit.action.markLocationReviewed")
            else I18n.text("entryEdit.action.markLocationsReviewed", selectedNeedsReview.size)
          UiShortcuts.menuItem(
            label,
            Some(UiShortcuts.markReviewed),
            enabled = true,
            tooltip = Some(HtmlTooltips.simple(
              I18n.text("entryEdit.action.markReviewed.title"),
              I18n.text("entryEdit.action.markReviewed.tooltip")
            ))
          )(markLocationReviewed(selectedNeedsReview))
        },
        Option.when(selectedReviewed.nonEmpty) {
          val label =
            if selectedReviewed.size == 1 then I18n.text("entryEdit.action.clearLocationReview")
            else I18n.text("entryEdit.action.clearLocationReviews", selectedReviewed.size)
          UiShortcuts.menuItem(
            label,
            None,
            enabled = true,
            tooltip = Some(HtmlTooltips.simple(
              I18n.text("entryEdit.action.clearReview.title"),
              I18n.text("entryEdit.action.clearReview.tooltip")
            ))
          )(clearLocationReview(selectedReviewed))
        },
        Option.when(visibleNeedsReview.nonEmpty && visibleNeedsReview.size != selectedNeedsReview.size) {
          UiShortcuts.menuItem(
            I18n.text("entryEdit.action.markAllVisibleLocationsReviewed", visibleNeedsReview.size),
            None,
            enabled = true,
            tooltip = Some(HtmlTooltips.simple(
              I18n.text("entryEdit.action.markVisibleRowsReviewed.title"),
              I18n.text("entryEdit.action.markVisibleRowsReviewed.tooltip")
            ))
          )(markDisplayedLocationsReviewed())
        }
      ).flatten
    Option.when(items.nonEmpty)(items)

  private def openSourceFoldersMenu(rows: Vector[EntryTableRow]): Option[JMenuItem] =
    val openable =
      rows
        .filter(canOpenSourceFolder)
        .distinctBy(row => row.exemplarSourcePath.orElse(row.sourcePath).map(_.normalize()))
    openable match
      case Vector() =>
        None
      case Vector(row) =>
        openSourceFolderItem(row, I18n.text("entryEdit.action.openSourceFolder.tooltip.selectedEntry"))
      case many =>
        val menu = JMenu(I18n.text("entryEdit.action.openSourceFolders", many.size))
        menu.setToolTipText(HtmlTooltips.simple(I18n.text("entryEdit.action.openSourceFolders.title"), I18n.text("entryEdit.action.openSourceFolders.tooltip")))
        many.take(12).foreach { row =>
          val label = row.exemplarSourcePath.orElse(row.sourcePath).map(_.getFileName.toString).getOrElse(row.entryLabel)
          menu.add(UiShortcuts.menuItem(
            label,
            None,
            enabled = true,
            Some(HtmlTooltips.simple(I18n.text("entryEdit.action.openSourceFolder.title"), row.exemplarSourcePath.orElse(row.sourcePath).map(_.toString).getOrElse(row.entryLabel)))
          )(openSourceFolder(row)))
        }
        if many.size > 12 then
          val overflow = JMenuItem(I18n.text("common.moreRows", many.size - 12))
          overflow.setEnabled(false)
          menu.add(overflow)
        Some(menu)

  private def batchMoveItems(rows: Vector[EntryTableRow]): Option[Vector[JMenuItem]] =
    rows match
      case Vector(anchor) if anchor.sourceGroupingPath.nonEmpty =>
        currentEntryParent().filter(EntryEditTargetRules.acceptsEntries).flatMap { targetParentId =>
          val items =
            batchMoveCandidates(anchor, targetParentId).map { group =>
              val label = EntryEditController.batchMoveLabel(group.scope)
              UiShortcuts.menuItem(
                label,
                None,
                enabled = true,
                tooltip = Some(
                  HtmlTooltips.simple(
                    label,
                    EntryEditController.batchMoveTooltip(group.scope)
                  )
                )
              ) {
                val payload = EntryTransferPayload(group.candidates.map(_.toTransferEntry), EntryTransferMode.Move)
                pastePayload(targetParentId, payload, None)
              }
            }
          Option.when(items.nonEmpty)(items)
        }
      case _ =>
        None

  private[ui] def treeContextMenu(targetPath: Option[TreePath], menuRows: Vector[EntryTableRow] = Vector.empty,
      reviewTargets: Vector[(String, MenuEntryRef)] = Vector.empty): JPopupMenu =
    val menu = JPopupMenu()
    val contextParentId = treeParentIdForContext(targetPath)
    val pasteTarget =
      if EntryEditTargetRules.shouldShowTreePasteAction(contextParentId) then contextParentId else None
    val canPaste = pasteTarget.nonEmpty && entryClipboard.nonEmpty
    val menuButtonPasteTarget =
      contextParentId.filter(parentId =>
        EntryEditTargetRules.acceptsMenuButtons(parentId) &&
          menuButtonClipboard.exists(payload => canMoveMenuButton(payload.button, parentId).isRight)
      )
    val selectedButton = treeButtonForContext(targetPath)
    val cutMenuButtonItem =
      selectedButton.map(_ =>
        UiShortcuts.menuItem(
          I18n.text("entryEdit.action.cutMenuButton"),
          Some(UiShortcuts.cut),
          enabled = true,
          Some(HtmlTooltips.simple(I18n.text("entryEdit.action.cutMenuButton.title"), I18n.text("entryEdit.action.cutMenuButton.tooltip")))
        )(cutMenuButton(targetPath))
      )
    addMenuGroup(
      menu,
      Vector(
        cutMenuButtonItem,
        menuButtonPasteTarget.map(_ =>
          UiShortcuts.menuItem(
            I18n.text("entryEdit.action.pasteMenuButtonHere"),
            Some(UiShortcuts.paste),
            enabled = true,
            Some(HtmlTooltips.simple(I18n.text("entryEdit.action.pasteMenuButtonHere.title"), I18n.text("entryEdit.action.pasteMenuButtonHere.tooltip")))
          )(pasteMenuButtonToTreeTarget(targetPath))
        ),
        pasteTarget.map(_ =>
          UiShortcuts.menuItem(
            I18n.text("entryEdit.action.pasteEntriesHere"),
            Some(UiShortcuts.paste),
            canPaste,
            Some(HtmlTooltips.simple(I18n.text("entryEdit.action.pasteEntriesHere.title"), I18n.text("entryEdit.action.pasteEntriesHere.tooltip")))
          )(pasteEntryClipboardToTreeTarget(targetPath))
        )
      ).flatten
    )
    contextParentId.filter(EntryEditTargetRules.acceptsMenuButtons).foreach { parentId =>
      addMenuGroup(
        menu,
        Vector(UiShortcuts.menuItem(
          I18n.text("entryEdit.action.createSubmenuButtonHere"),
          None,
          enabled = true,
          Some(HtmlTooltips.simple(I18n.text("entryEdit.action.createSubmenuButton.title"), I18n.text("entryEdit.action.createSubmenuButton.tooltip")))
        )(createMenuButton(parentId)))
      )
    }
    addMenuGroup(menu, editAndOpenTreeMenuItems(selectedButton, contextParentId, menuRows))
    addMenuGroup(menu, reviewTreeMenuItems(reviewTargets))
    addMenuGroup(
      menu,
      Vector(
        UiShortcuts.menuItem(
          I18n.text("entryEdit.action.undo"),
          Some(UiShortcuts.undo),
          canUndo(),
          Some(HtmlTooltips.simple(I18n.text("entryEdit.action.undo.title"), I18n.text("entryEdit.action.undo.tooltip")))
        )(undoDraft()),
        UiShortcuts.menuItem(
          I18n.text("entryEdit.action.redo"),
          Some(UiShortcuts.redo),
          canRedo(),
          Some(HtmlTooltips.simple(I18n.text("entryEdit.action.redo.title"), I18n.text("entryEdit.action.redo.tooltip")))
        )(redoDraft())
      )
    )
    menu

  private def reviewTreeMenuItems(reviewTargets: Vector[(String, MenuEntryRef)]): Vector[JMenuItem] =
    val targets = reviewTargets.distinct
    Option.when(targets.nonEmpty) {
      UiShortcuts.menuItem(
        I18n.text("entryEdit.action.markSubtreeLocationsReviewed", targets.size),
        Some(UiShortcuts.markReviewed),
        enabled = true,
        tooltip = Some(HtmlTooltips.simple(
          I18n.text("entryEdit.action.markSubtreeLocationsReviewed.title"),
          I18n.text("entryEdit.action.markSubtreeLocationsReviewed.tooltip")
        ))
      )(markLocationReviewTargets(targets))
    }.toVector

  private def editAndOpenTreeMenuItems(
      selectedButton: Option[LocatedSubmenuButton],
      selectedParentId: Option[String],
      menuRows: Vector[EntryTableRow]
  ): Vector[JMenuItem] =
    val buttonItems = selectedButton.toVector.flatMap { button =>
      val buttonRef = MenuButtonRef.from(button)
      val label = buttonLabel(button)
      Vector(
        Some(UiShortcuts.menuItem(
          I18n.text("entryEdit.action.editMenuButton"),
          None,
          ButtonResourceEditSupport.canEdit(button),
          Some(HtmlTooltips.simple(I18n.text("entryEdit.action.editMenuButton.title"), I18n.text("entryEdit.action.editMenuButton.tooltip")))
        )(editMenuButton(button))),
        Option.when(canOpenButtonSourceFolder(button)) {
          UiShortcuts.menuItem(
            I18n.text("entryEdit.action.openButtonSourceFolder"),
            None,
            enabled = true,
            Some(HtmlTooltips.simple(I18n.text("entryEdit.action.openButtonSourceFolder.title"), I18n.text("entryEdit.action.openButtonSourceFolder.tooltip")))
          )(openButtonSourceFolder(button))
        },
        buttonRemovalScopeMenu(
          I18n.text("entryEdit.action.removeManagedChanges.button"),
          buttonRef,
          label
        )
      ).flatten
    }
    val menuItems = selectedParentId.toVector.flatMap { parentId =>
      removalScopeMenu(
        I18n.text("entryEdit.action.removeManagedChanges.menu"),
        ManagedChangeScope.Menu(parentId, menuRows.map(entryRef).toSet),
        I18n.text("entryEdit.scope.selectedMenu")
      ).toVector
    }
    buttonItems ++ menuItems

  private def addMenuGroup(menu: JPopupMenu, items: Vector[JMenuItem]): Unit =
    if items.nonEmpty then
      if menu.getComponentCount > 0 then menu.addSeparator()
      items.foreach(menu.add)

  private def removalScopeMenu(label: String, scope: ManagedChangeScope, scopeLabel: String): Option[JMenuItem] =
    ManagedChangeUi.removalScopeMenu(label, scope, scopeLabel, previewManagedChangeRemoval, removeManagedChanges)

  private def buttonRemovalScopeMenu(label: String, buttonRef: MenuButtonRef, buttonLabel: String): Option[JMenuItem] =
    ManagedChangeUi.removalScopeMenuWithOptionHandler(
      label,
      ManagedChangeScope.MenuButton(buttonRef),
      I18n.text("entryEdit.scope.selectedButton"),
      previewManagedChangeRemoval,
      (option, scopeLabel) =>
        if option.removal.kinds.contains(ManagedChangeKind.ButtonCreate) && isManagedCreatedButton(buttonRef) then
          removeCreatedMenuButton(buttonRef, buttonLabel)
        else removeManagedChanges(option.removal, scopeLabel)
    )

  private def isManagedCreatedButton(buttonRef: MenuButtonRef): Boolean =
    previewManagedChangeRemoval(
      ManagedChangeRemoval(ManagedChangeScope.MenuButton(buttonRef), Set(ManagedChangeKind.ButtonCreate))
    ).matchingChanges > 0

  private def selectedRowsRemovalScope(rows: Vector[EntryTableRow]): Option[(ManagedChangeScope, String)] =
    val entries = distinctEntryRefs(rows.map(entryRef))
    if entries.isEmpty then None
    else
      val parentIds = rows.map(_.parentId).distinct
      val scope =
        if parentIds.size == 1 then ManagedChangeScope.Menu(parentIds.head, entries.toSet)
        else if entries.size == 1 then ManagedChangeScope.Entry(entries.head)
        else ManagedChangeScope.Entries(entries.toSet)
      val label =
        rows match
          case Vector(row) => row.entryLabel
          case _           => I18n.text("entryEdit.scope.selectedEntries", rows.size)
      Some(scope -> label)

  private def managedRemovalScopeLabel(rows: Vector[EntryTableRow]): String =
    rows match
      case Vector(row) => row.entryLabel
      case _           => I18n.text("entryEdit.scope.selectedEntries", rows.size)

  private def distinctEntryRefs(entries: Vector[MenuEntryRef]): Vector[MenuEntryRef] =
    entries.foldLeft(Vector.empty[MenuEntryRef]) { (distinct, entry) =>
      if distinct.exists(ManagedMenuOperation.sameEntry(_, entry)) then distinct else distinct :+ entry
    }

  private def entryTableTransferHandler(): TransferHandler =
    new TransferHandler:
      override def getSourceActions(component: JComponent): Int =
        TransferHandler.COPY_OR_MOVE

      override def exportToClipboard(component: JComponent, clipboard: Clipboard, action: Int): Unit =
        exportEntryClipboard(clipboard, EntryTransferMode.fromClipboardAction(action))

      override def createTransferable(component: JComponent): Transferable =
        val payload = selectedEntryPayload(EntryTransferMode.Move)
          .getOrElse(EntryTransferPayload(Vector.empty, EntryTransferMode.Move))
        if payload.entries.nonEmpty then
          dragInProgress = true
          preEntryDragTreeSelectionPath = Option(tree.getSelectionPath)
          preEntryDragTreeViewport = TreeViewportPreserver.capture(tree)
          setDragImage(createEntryDragImage(payload))
          setDragImageOffset(Point(12, 12))
        EntryTransferable(payload)

      override def exportDone(source: JComponent, data: Transferable, action: Int): Unit =
        restorePreEntryDragTreeSelection()
        EntryTableDragSelectionSupport.clearActiveDragRows(entryTable)
        dragInProgress = false

      override def canImport(support: TransferSupport): Boolean =
        support.isDataFlavorSupported(EntryTransferPayload.Flavor) &&
          filterEntriesBySelectedNode() &&
          currentEntryParent().exists(EntryEditTargetRules.acceptsEntries)

      override def importData(support: TransferSupport): Boolean =
        if !canImport(support) then return false
        val payload = support.getTransferable.getTransferData(EntryTransferPayload.Flavor).asInstanceOf[EntryTransferPayload]
        val parentId = currentEntryParent().get
        val mode = EntryTransferMode.fromDropAction(support.getDropAction)
        val dropIndex =
          support.getDropLocation match
            case location: JTable.DropLocation =>
              val viewRow = location.getRow
              val modelRow =
                if viewRow < 0 then displayedRows().size
                else if viewRow >= entryTable.getRowCount then displayedRows().size
                else entryTable.convertRowIndexToModel(viewRow)
              Some(modelRow)
            case _ => None
        pastePayload(parentId, payload.copy(mode = mode), dropIndex)

  private def treeTransferHandler(): TransferHandler =
    new TransferHandler:
      override def getSourceActions(component: JComponent): Int =
        TransferHandler.MOVE

      override def createTransferable(component: JComponent): Transferable =
        selectedTreeButton() match
          case Some(button) =>
            val payload = MenuButtonTransferPayload(button, MenuButtonRef.from(button), buttonLabel(button))
            dragInProgress = true
            setDragImage(createMenuButtonDragImage(payload))
            setDragImageOffset(Point(12, 12))
            MenuButtonTransferable(payload)
          case None =>
            null

      override def exportDone(source: JComponent, data: Transferable, action: Int): Unit =
        dragInProgress = false

      override def canImport(support: TransferSupport): Boolean =
        treeDropParentId(support).exists { parentId =>
          if support.isDataFlavorSupported(MenuButtonTransferPayload.Flavor) then
            val payload =
              support.getTransferable.getTransferData(MenuButtonTransferPayload.Flavor).asInstanceOf[MenuButtonTransferPayload]
            canMoveMenuButton(payload.button, parentId).isRight
          else
            support.isDataFlavorSupported(EntryTransferPayload.Flavor) &&
              EntryEditTargetRules.acceptsEntries(parentId)
        }

      override def importData(support: TransferSupport): Boolean =
        if !canImport(support) then return false
        val parentId = treeDropParentId(support).get
        if support.isDataFlavorSupported(MenuButtonTransferPayload.Flavor) then
          val payload = support.getTransferable.getTransferData(MenuButtonTransferPayload.Flavor).asInstanceOf[MenuButtonTransferPayload]
          moveMenuButton(payload.button, parentId, treeButtonDropPosition(support))
          true
        else
          val payload = support.getTransferable.getTransferData(EntryTransferPayload.Flavor).asInstanceOf[EntryTransferPayload]
          restorePreEntryDragTreeSelection()
          pastePayload(parentId, payload.copy(mode = EntryTransferMode.fromDropAction(support.getDropAction)), None)

  private def treeDropParentId(support: TransferSupport): Option[String] =
    support.getDropLocation match
      case location: JTree.DropLocation if location.getPath != null =>
        parentIdForTreePath(location.getPath)
      case _ =>
        None

  private def treeButtonDropPosition(support: TransferSupport): MenuButtonDropPosition =
    support.getDropLocation match
      case location: JTree.DropLocation if location.getChildIndex >= 0 =>
        treeChildButtonRef(location.getPath, location.getChildIndex) match
          case Some(button) => MenuButtonDropPosition.Before(button)
          case None         => MenuButtonDropPosition.EndOfParent
      case _ =>
        MenuButtonDropPosition.OntoParent

  private def treeChildButtonRef(path: TreePath, childIndex: Int): Option[MenuButtonRef] =
    path.getLastPathComponent match
      case node: javax.swing.tree.DefaultMutableTreeNode
          if childIndex >= 0 && childIndex < node.getChildCount =>
        node.getChildAt(childIndex) match
          case child: javax.swing.tree.DefaultMutableTreeNode =>
            child.getUserObject match
              case payload: MenuTreePayload => payload.button.map(MenuButtonRef.from)
              case _                        => None
          case _ => None
      case _ => None

  private def bindEditingAction(component: JComponent, keyCode: Int, modifiers: Int, name: String)(body: => Unit): Unit =
    component.getInputMap(JComponent.WHEN_ANCESTOR_OF_FOCUSED_COMPONENT).put(KeyStroke.getKeyStroke(keyCode, modifiers), name)
    component.getInputMap(JComponent.WHEN_FOCUSED).put(KeyStroke.getKeyStroke(keyCode, modifiers), name)
    component.getActionMap.put(
      name,
      new AbstractAction:
        override def actionPerformed(event: java.awt.event.ActionEvent): Unit = body
    )

  private def createEntryDragImage(payload: EntryTransferPayload): BufferedImage =
    val text =
      if payload.entries.size == 1 then payload.entries.head.label
      else entryCountText(payload.entries.size)
    dragImage(text)

  private def createMenuButtonDragImage(payload: MenuButtonTransferPayload): BufferedImage =
    dragImage(payload.label)

  private def dragImage(text: String): BufferedImage =
    val label = JLabel(text)
    label.setOpaque(true)
    label.setForeground(UIManager.getColor("Label.foreground"))
    label.setBackground(UIManager.getColor("Table.selectionBackground"))
    label.setBorder(BorderFactory.createEmptyBorder(6, 10, 6, 10))
    label.setSize(label.getPreferredSize)
    val image = BufferedImage(label.getWidth.max(1), label.getHeight.max(1), BufferedImage.TYPE_INT_ARGB)
    val graphics = image.createGraphics()
    label.paint(graphics)
    graphics.dispose()
    image

  private def entryTransferEntry(row: EntryTableRow): EntryTransferEntry =
    EntryTransferEntry(row.parentId, entryRef(row), row.entryLabel, Some(row))

  private def entryClipboardVerb(mode: EntryTransferMode): String =
    mode match
      case EntryTransferMode.Copy => I18n.text("entryEdit.clipboard.copied")
      case EntryTransferMode.Move => I18n.text("entryEdit.clipboard.cut")

  private def entryCountText(
      count: Int,
      singularKey: String = "entryEdit.count.entry",
      pluralKey: String = "entryEdit.count.entries"
  ): String =
    I18n.text(if count == 1 then singularKey else pluralKey, count)

  private def menuShortcutMask: Int =
    UiShortcuts.menuShortcutMask

object EntryEditController:
  private[ui] def batchMoveLabel(scope: EntryBatchMoveScope): String =
    I18n.text("entryEdit.action.batchMove.label", scope.label)

  private[ui] def batchMoveTooltip(scope: EntryBatchMoveScope): String =
    I18n.text("entryEdit.action.batchMove.tooltip", scope.label)
