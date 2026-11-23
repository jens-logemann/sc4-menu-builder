package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{ManagedChangeKind, ManagedChangeRemoval, ManagedChangeRemovalPreview, ManagedChangeScope}
import ch.jevans.sc4menu.menu.{DraftAssignmentState, DraftMenuAssignment, LocatedSubmenuButton, MenuEntryAssignment, MenuEntryRef, PatchedItemKind, PatchTargetReference, SubmenuButtonDefinition}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}

import java.awt.event.{ActionEvent, InputEvent, MouseEvent}
import java.awt.datatransfer.Clipboard
import java.nio.file.Path
import java.util.concurrent.{CountDownLatch, TimeUnit}
import javax.swing.tree.{DefaultMutableTreeNode, TreePath}
import javax.swing.{JComponent, JMenu, JMenuItem, JPopupMenu, JTable, JTree, SwingUtilities, TransferHandler}

class EntryEditControllerInteractionSuite extends munit.FunSuite:
  test("tree popup preparation preserves clicked menu membership without changing selection") {
    onEdt {
      val fixture = Fixture(Vector(explicitRow()))
      var requested: Option[String] = None
      var scope: Option[ManagedChangeScope] = None
      fixture.preparePopupRows = parent =>
        requested = Some(parent)
        MenuScopeRowsPreparation.ready(Vector(explicitRow()))
      fixture.previewRemoval = removal =>
        scope = Some(removal.scope)
        OneChange
      fixture.tree.setSelectionPath(fixture.targetPath)
      fixture.controller.showTreeContextMenu(Some(fixture.sourcePath), 12, 24)
      assertEquals(requested, Some(SourceParentId))
      assertEquals(fixture.shownPopups.size, 1)
      assertEquals(scope, Some(ManagedChangeScope.Menu(SourceParentId, Set(TestEntry))))
      assertEquals(fixture.tree.getSelectionPath, fixture.targetPath)
    }
  }

  test("asynchronous tree popup rejects changed model, mouse anchor and closed host; keyboard anchor follows current bounds") {
    for mode <- Vector("model", "mouse", "close", "keyboard") do
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val checked = CountDownLatch(1)
      var fixture: Fixture = null
      onEdt {
        fixture = Fixture(Vector(explicitRow()))
        fixture.preparePopupRows = _ => MenuScopeRowsPreparation(None, _ => {
          entered.countDown()
          release.await()
          MenuScopeRowsBuild(Vector(explicitRow()))
        }, () => true)
        fixture.hostCheck = () => { checked.countDown(); mode != "close" }
        val bounds = fixture.tree.getPathBounds(fixture.sourcePath)
        fixture.controller.showTreeContextMenu(Some(fixture.sourcePath), bounds.x + 1, bounds.y + 1, mouseAnchor = mode == "mouse")
      }
      assert(entered.await(5, TimeUnit.SECONDS))
      try
        onEdt {
          if mode == "model" then fixture.tree.setModel(JTree().getModel)
          else if mode == "mouse" || mode == "keyboard" then fixture.tree.setRowHeight(40)
        }
      finally release.countDown()
      assert(checked.await(5, TimeUnit.SECONDS))
      onEdt {
        if mode == "keyboard" then
          assertEquals(fixture.shownPopups.size, 1)
          val bounds = fixture.tree.getPathBounds(fixture.sourcePath)
          assertEquals(fixture.shownAnchor, Some((bounds.x + 24, bounds.y + bounds.height / 2)))
        else assertEquals(fixture.shownPopups.size, 0)
      }
  }

  test("entry action map preserves copy and cut modes and clears a pasted move") {
    onEdt {
      val fixture = Fixture(Vector(explicitRow()))
      fixture.installEntryActions()
      fixture.table.setRowSelectionInterval(0, 0)

      invokeAction(fixture.table, "copy-entries")
      invokeAction(fixture.table, "paste-entries")

      assertEquals(fixture.pasteCalls.size, 1)
      assertEquals(fixture.pasteCalls.head.parentId, TargetParentId)
      assertEquals(fixture.pasteCalls.head.payload.mode, EntryTransferMode.Copy)
      assertEquals(fixture.pasteCalls.head.payload.entries.map(_.entry), Vector(TestEntry))
      assertEquals(fixture.pasteCalls.head.insertIndex, None)

      invokeAction(fixture.table, "cut-entries")
      invokeAction(fixture.table, "paste-entries")
      invokeAction(fixture.table, "paste-entries")

      assertEquals(fixture.pasteCalls.size, 2)
      assertEquals(fixture.pasteCalls.last.payload.mode, EntryTransferMode.Move)
    }
  }

  test("delayed cut reserves repeated paste and retains clipboard after no-change or rejection") {
    onEdt {
      val f = Fixture(Vector(explicitRow()))
      f.installEntryActions()
      f.deferredPaste = true
      f.table.setRowSelectionInterval(0, 0)
      invokeAction(f.table, "cut-entries")
      invokeAction(f.table, "paste-entries")
      invokeAction(f.table, "paste-entries")
      assertEquals(f.pasteCalls.size, 1)
      f.pasteCompletions.head(false)
      invokeAction(f.table, "paste-entries")
      assertEquals(f.pasteCalls.size, 2)
      f.pasteCompletions.last(true)
      invokeAction(f.table, "paste-entries")
      assertEquals(f.pasteCalls.size, 2)
    }
  }

  test("completion cannot clear a newer structurally equal cut clipboard") {
    onEdt {
      val f = Fixture(Vector(explicitRow()))
      f.installEntryActions()
      f.deferredPaste = true
      f.table.setRowSelectionInterval(0, 0)
      invokeAction(f.table, "cut-entries")
      invokeAction(f.table, "paste-entries")
      invokeAction(f.table, "cut-entries")
      invokeAction(f.table, "paste-entries")
      invokeAction(f.table, "paste-entries")
      assertEquals(f.pasteCalls.size, 2)
      assertEquals(f.pasteCalls.head.payload, f.pasteCalls.last.payload)
      assert(!(f.pasteCalls.head.payload eq f.pasteCalls.last.payload))
      f.pasteCompletions.head(true)
      f.pasteCompletions.last(false)
      invokeAction(f.table, "paste-entries")
      assertEquals(f.pasteCalls.size, 3)
    }
  }

  test("copy pastes remain available while pending and clipboard reset cancels pending work") {
    onEdt {
      val f = Fixture(Vector(explicitRow()))
      f.installEntryActions()
      f.deferredPaste = true
      f.table.setRowSelectionInterval(0, 0)
      invokeAction(f.table, "copy-entries")
      invokeAction(f.table, "paste-entries")
      invokeAction(f.table, "paste-entries")
      assertEquals(f.pasteCalls.size, 2)
      f.controller.clearClipboard()
      assertEquals(f.pasteCancelCount, 1)
      assertEquals(f.pasteCompletions, Vector.empty)
      invokeAction(f.table, "paste-entries")
      assertEquals(f.pasteCalls.size, 2)
    }
  }

  test("entry popup copy and paste items dispatch through the same production callbacks") {
    onEdt {
      val fixture = Fixture(Vector(explicitRow()))
      fixture.installEntryActions()
      fixture.table.setRowSelectionInterval(0, 0)

      clickMenuItem(fixture.controller.entryContextMenu(), I18n.text("entryEdit.action.copy"))
      clickMenuItem(fixture.controller.entryContextMenu(), I18n.text("entryEdit.action.paste"))

      assertEquals(fixture.pasteCalls.map(_.payload.mode), Vector(EntryTransferMode.Copy))
      assertEquals(fixture.pasteCalls.head.parentId, TargetParentId)
    }
  }

  test("entry popup sort item dispatches the current-menu sort callback") {
    onEdt {
      val fixture = Fixture(Vector(explicitRow()))
      fixture.sortEnabled = true
      fixture.installEntryActions()

      clickMenuItem(
        fixture.controller.entryContextMenu(),
        I18n.text("entryEdit.action.sortAlphabetically")
      )

      assertEquals(fixture.sortCount, 1)
    }
  }

  test("installed entry transfer handler exports real payloads and applies import guards") {
    onEdt {
      val fixture = Fixture(Vector(explicitRow()))
      fixture.installEntryActions()
      fixture.table.setRowSelectionInterval(0, 0)
      val handler = fixture.table.getTransferHandler
      val clipboard = Clipboard("entry-controller-test")

      handler.exportToClipboard(fixture.table, clipboard, TransferHandler.COPY)

      val payload = clipboard.getContents(null).getTransferData(EntryTransferPayload.Flavor).asInstanceOf[EntryTransferPayload]
      assertEquals(payload.mode, EntryTransferMode.Copy)
      assertEquals(payload.entries.map(_.entry), Vector(TestEntry))
      assert(handler.canImport(TransferHandler.TransferSupport(fixture.table, EntryTransferable(payload))))

      fixture.filterBySelectedNode = false
      assert(!handler.canImport(TransferHandler.TransferSupport(fixture.table, EntryTransferable(payload))))
    }
  }

  test("Delete routes explicit relationships and managed copy changes differently") {
    onEdt {
      val explicitFixture = Fixture(Vector(explicitRow()))
      explicitFixture.installEntryActions()
      explicitFixture.table.setRowSelectionInterval(0, 0)

      invokeAction(explicitFixture.table, "remove-entries")

      assertEquals(explicitFixture.removedEntryRows.map(_.entryLabel), Vector("Test Entry"))
      assertEquals(explicitFixture.managedRemovalCalls, Vector.empty)

      val managedFixture = Fixture(Vector(managedCopyRow()))
      managedFixture.previewRemoval = removal =>
        if removal.kinds == Set(ManagedChangeKind.Copy) then OneChange else ManagedChangeRemovalPreview.Empty
      managedFixture.installEntryActions()
      managedFixture.table.setRowSelectionInterval(0, 0)

      invokeAction(managedFixture.table, "remove-entries")

      assertEquals(managedFixture.removedEntryRows, Vector.empty)
      assertEquals(managedFixture.managedRemovalCalls.size, 1)
      assertEquals(managedFixture.managedRemovalCalls.head._1.kinds, Set(ManagedChangeKind.Copy))
      assertEquals(
        managedFixture.managedRemovalCalls.head._1.scope,
        ManagedChangeScope.Menu(SourceParentId, Set(TestEntry))
      )
    }
  }

  test("table and tree undo and redo actions call their shared owners") {
    onEdt {
      val fixture = Fixture(Vector(explicitRow()))
      fixture.installEntryActions()
      fixture.installTreeActions()

      invokeAction(fixture.table, "undo-entry-draft")
      invokeAction(fixture.table, "redo-entry-draft")
      invokeAction(fixture.table, "redo-entry-draft-standard")
      invokeAction(fixture.tree, "undo-tree-draft")
      invokeAction(fixture.tree, "redo-tree-draft")
      invokeAction(fixture.tree, "redo-tree-draft-standard")

      assertEquals(fixture.undoCount, 2)
      assertEquals(fixture.redoCount, 4)
    }
  }

  test("entry and menu-button double clicks dispatch display editing") {
    onEdt {
      val fixture = Fixture(Vector(explicitRow()))
      fixture.installEntryActions()
      fixture.installTreeActions()
      fixture.table.setRowSelectionInterval(0, 0)

      fixture.table.dispatchEvent(doubleClick(fixture.table, x = 8, y = fixture.table.getRowHeight / 2))

      fixture.tree.expandPath(fixture.sourcePath)
      fixture.tree.setSelectionPath(fixture.buttonPath)
      val bounds = fixture.tree.getPathBounds(fixture.buttonPath)
      assert(bounds != null)
      fixture.tree.dispatchEvent(doubleClick(fixture.tree, bounds.x + 4, bounds.y + bounds.height / 2))

      assertEquals(fixture.editedEntries.map(_.entryLabel), Vector("Test Entry"))
      assertEquals(fixture.editedButtons, Vector(TestButton))
    }
  }

  test("tree cut and paste actions move the selected submenu button once") {
    onEdt {
      val fixture = Fixture(Vector(explicitRow()))
      fixture.installTreeActions()
      fixture.tree.setSelectionPath(fixture.buttonPath)

      invokeAction(fixture.tree, "cut-menu-button")
      fixture.tree.setSelectionPath(fixture.targetPath)
      invokeAction(fixture.tree, "paste-entries-to-tree")
      invokeAction(fixture.tree, "paste-entries-to-tree")

      assertEquals(
        fixture.buttonMoveCalls,
        Vector(ButtonMoveCall(TestButton, TargetParentId, MenuButtonDropPosition.OntoParent))
      )
    }
  }

  test("tree popup create edit and managed-created removal items dispatch production callbacks") {
    onEdt {
      val fixture = Fixture(Vector(explicitRow()))
      fixture.previewRemoval = removal =>
        removal.scope match
          case ManagedChangeScope.MenuButton(button) if button == TestButtonRef && removal.kinds == Set(ManagedChangeKind.ButtonCreate) =>
            OneChange
          case _ =>
            ManagedChangeRemovalPreview.Empty
      fixture.installTreeActions()

      clickMenuItem(
        fixture.controller.treeContextMenu(Some(fixture.targetPath)),
        I18n.text("entryEdit.action.createSubmenuButtonHere")
      )
      clickMenuItem(
        fixture.controller.treeContextMenu(Some(fixture.buttonPath)),
        I18n.text("entryEdit.action.editMenuButton")
      )
      val removalLabel = I18n.text(
        "managedChange.remove.option",
        I18n.text(
          "managedChange.removalLabel",
          ManagedChangeUi.kindMenuLabel(ManagedChangeKind.ButtonCreate),
          1
        )
      )
      clickMenuItem(fixture.controller.treeContextMenu(Some(fixture.buttonPath)), removalLabel)

      assertEquals(fixture.createdButtonParents, Vector(TargetParentId))
      assertEquals(fixture.editedButtons, Vector(TestButton))
      assertEquals(fixture.removedCreatedButtons, Vector(TestButtonRef -> "Test Button"))
      assertEquals(fixture.managedRemovalCalls, Vector.empty)
    }
  }

  test("tree popup removal for an existing button dispatches managed removal") {
    onEdt {
      val fixture = Fixture(Vector(explicitRow()))
      fixture.previewRemoval = removal =>
        removal.scope match
          case ManagedChangeScope.MenuButton(button) if button == TestButtonRef && removal.kinds == Set(ManagedChangeKind.ButtonMove) =>
            OneChange
          case _ =>
            ManagedChangeRemovalPreview.Empty
      fixture.installTreeActions()
      val removalLabel = I18n.text(
        "managedChange.remove.option",
        I18n.text(
          "managedChange.removalLabel",
          ManagedChangeUi.kindMenuLabel(ManagedChangeKind.ButtonMove),
          1
        )
      )

      clickMenuItem(fixture.controller.treeContextMenu(Some(fixture.buttonPath)), removalLabel)

      assertEquals(fixture.removedCreatedButtons, Vector.empty)
      assertEquals(fixture.managedRemovalCalls.size, 1)
      assertEquals(fixture.managedRemovalCalls.head._1.kinds, Set(ManagedChangeKind.ButtonMove))
      assertEquals(fixture.managedRemovalCalls.head._1.scope, ManagedChangeScope.MenuButton(TestButtonRef))
    }
  }

  private final case class PasteCall(parentId: String, payload: EntryTransferPayload, insertIndex: Option[Int])
  private final case class ButtonMoveCall(button: LocatedSubmenuButton, parentId: String, position: MenuButtonDropPosition)

  private final class Fixture(initialRows: Vector[EntryTableRow]):
    val tableModel = EntryTableModel()
    tableModel.setRows(initialRows)
    val table = JTable(tableModel)
    table.setSize(640, 240)

    private val rootNode = DefaultMutableTreeNode(MenuTreePayload.root)
    private val sourceNode = DefaultMutableTreeNode(MenuTreePayload.parent("Source", SourceParentId))
    private val buttonNode = DefaultMutableTreeNode(MenuTreePayload.button("Test Button", TestButton))
    private val targetNode = DefaultMutableTreeNode(MenuTreePayload.parent("Target", TargetParentId))
    sourceNode.add(buttonNode)
    rootNode.add(sourceNode)
    rootNode.add(targetNode)
    val tree = JTree(rootNode)
    tree.setSize(360, 320)
    tree.expandPath(treePath(rootNode))
    tree.expandPath(treePath(sourceNode))

    val sourcePath = treePath(sourceNode)
    val buttonPath = treePath(buttonNode)
    val targetPath = treePath(targetNode)

    val statusLabel = new javax.swing.JLabel()
    var filterBySelectedNode = true
    var currentParent: Option[String] = Some(TargetParentId)
    var pasteResult = true
    var deferredPaste = false
    var pasteCompletions = Vector.empty[Boolean => Unit]
    var pasteCancelCount = 0
    var pasteCalls = Vector.empty[PasteCall]
    var removedEntryRows = Vector.empty[EntryTableRow]
    var previewRemoval: ManagedChangeRemoval => ManagedChangeRemovalPreview = _ => ManagedChangeRemovalPreview.Empty
    var managedRemovalCalls = Vector.empty[(ManagedChangeRemoval, String)]
    var removedCreatedButtons = Vector.empty[(ch.jevans.sc4menu.menu.MenuButtonRef, String)]
    var createdButtonParents = Vector.empty[String]
    var editedEntries = Vector.empty[EntryTableRow]
    var editedButtons = Vector.empty[LocatedSubmenuButton]
    var buttonMoveCalls = Vector.empty[ButtonMoveCall]
    var undoCount = 0
    var redoCount = 0
    var sortEnabled = false
    var sortCount = 0
    var preparePopupRows: String => MenuScopeRowsPreparation = parent => MenuScopeRowsPreparation.ready(initialRows.filter(_.parentId == parent))
    var shownPopups = Vector.empty[JPopupMenu]
    var shownAnchor: Option[(Int, Int)] = None
    var hostCheck: () => Boolean = () => true

    val controller = EntryEditController(
      entryTable = table,
      tree = tree,
      statusLabel = statusLabel,
      displayedRows = () => initialRows,
      batchMoveCandidates = (_, _) => Vector.empty,
      prepareTreePopupRows = (parentId, _) => parentId.map(preparePopupRows).getOrElse(MenuScopeRowsPreparation.ready(Vector.empty)),
      entryRef = MenuEntryUiKeys.entryRef,
      currentEntryParent = () => currentParent,
      filterEntriesBySelectedNode = () => filterBySelectedNode,
      selectedTreeParentId = () => payloadFor(Option(tree.getSelectionPath)).flatMap(_.parentId),
      parentIdForTreePath = path => payloadFor(Some(path)).flatMap(_.parentId),
      buttonForTreePath = path => payloadFor(Some(path)).flatMap(_.button),
      canUndo = () => true,
      canRedo = () => true,
      undoDraft = () => undoCount += 1,
      redoDraft = () => redoCount += 1,
      pasteEntriesTo = (parentId, payload, insertIndex, complete) =>
        pasteCalls :+= PasteCall(parentId, payload, insertIndex)
        if deferredPaste then pasteCompletions :+= complete else complete(pasteResult)
        pasteResult,
      cancelPendingPaste = () =>
        pasteCancelCount += 1
        val pending = pasteCompletions
        pasteCompletions = Vector.empty
        pending.foreach(_(false)),
      removeEntries = rows => removedEntryRows ++= rows,
      canCreateEntryAlias = _ => false,
      createEntryAlias = _ => (),
      canSortCurrentMenuAlphabetically = () => sortEnabled,
      sortCurrentMenuAlphabetically = () => sortCount += 1,
      canOpenSourceFolder = _ => false,
      openSourceFolder = _ => (),
      showContainingMenu = (_, _) => (),
      editDisplayResources = row => editedEntries :+= row,
      selectedTreeButton = () => payloadFor(Option(tree.getSelectionPath)).flatMap(_.button),
      canOpenButtonSourceFolder = _ => false,
      openButtonSourceFolder = _ => (),
      editMenuButton = button => editedButtons :+= button,
      createMenuButton = parentId => createdButtonParents :+= parentId,
      buttonResourceTarget = button => ButtonResourceEditSupport.targetFor(button, "Test Button"),
      buttonLabel = _ => "Test Button",
      canMoveMenuButton = (_, _) => Right(()),
      moveMenuButton = (button, parentId, position) => buttonMoveCalls :+= ButtonMoveCall(button, parentId, position),
      previewManagedChangeRemoval = removal => previewRemoval(removal),
      removeManagedChanges = (removal, label) => managedRemovalCalls :+= (removal -> label),
      removeCreatedMenuButton = (button, label) => removedCreatedButtons :+= (button -> label),
      markLocationReviewed = _ => (),
      markLocationReviewTargets = _ => (),
      clearLocationReview = _ => (),
      isTreePopupHostCurrent = () => hostCheck(),
      showTreePopup = (popup, _, x, y) => {
        shownPopups :+= popup
        shownAnchor = Some((x, y))
      }
    )

    def installEntryActions(): Unit = controller.installEntryActions()
    def installTreeActions(): Unit = controller.installTreeActions()

    private def payloadFor(path: Option[TreePath]): Option[MenuTreePayload] =
      path.flatMap { selected =>
        selected.getLastPathComponent match
          case node: DefaultMutableTreeNode => node.getUserObject match
              case payload: MenuTreePayload => Some(payload)
              case _                        => None
          case _ => None
      }

  private def explicitRow(): EntryTableRow =
    baseRow(
      patchAssignment = Some(MenuEntryAssignment(
        parentId = SourceParentId,
        itemKind = TestEntry.itemKind,
        buttonClass = TestEntry.buttonClass,
        target = TestEntry.target,
        patchTgi = TgiKey(TgiKey.CohortType, 0x44444444, 0x55555555),
        patchFile = Path.of("synthetic-source.dat"),
        sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
      ))
    )

  private def managedCopyRow(): EntryTableRow =
    baseRow(
      patchAssignment = None,
      draftAssignment = Some(DraftMenuAssignment(SourceParentId, TestEntry, DraftAssignmentState.CopiedTarget, None))
    )

  private def baseRow(
      patchAssignment: Option[MenuEntryAssignment],
      draftAssignment: Option[DraftMenuAssignment] = None
  ): EntryTableRow =
    EntryTableRow(
      entryLabel = "Test Entry",
      description = None,
      icon = None,
      itemOrder = None,
      installed = Some(true),
      menuLabel = "Source",
      parentId = SourceParentId,
      targetTgi = TestEntry.targetTgi,
      itemKind = TestEntry.itemKind,
      kindLabel = "Building",
      sourceLabel = "synthetic submenu patch",
      overwritten = false,
      blocked = false,
      sourceLoadOrder = None,
      patchSourceOrder = None,
      nativeTieOrder = None,
      plopCost = None,
      worth = None,
      catalogLotSize = None,
      patchAssignment = patchAssignment,
      vanillaEntry = None,
      draftAssignment = draftAssignment
    )

  private def invokeAction(component: JComponent, name: String): Unit =
    val action = component.getActionMap.get(name)
    assert(action != null, s"Expected installed action '$name'")
    action.actionPerformed(ActionEvent(component, ActionEvent.ACTION_PERFORMED, name))

  private def clickMenuItem(menu: JPopupMenu, text: String): Unit =
    val item = menuItems(menu).find(_.getText == text)
    assert(item.nonEmpty, s"Expected menu item '$text'; found ${menuItems(menu).map(_.getText).mkString(", ")}")
    assert(item.get.isEnabled, s"Expected menu item '$text' to be enabled")
    item.get.doClick()

  private def menuItems(menu: JPopupMenu): Vector[JMenuItem] =
    menu.getComponents.toVector.flatMap {
      case nested: JMenu => nested.getMenuComponents.toVector.collect { case item: JMenuItem => item }
      case item: JMenuItem => Vector(item)
      case _ => Vector.empty
    }

  private def doubleClick(component: JComponent, x: Int, y: Int): MouseEvent =
    MouseEvent(
      component,
      MouseEvent.MOUSE_CLICKED,
      System.currentTimeMillis(),
      InputEvent.BUTTON1_DOWN_MASK,
      x,
      y,
      2,
      false,
      MouseEvent.BUTTON1
    )

  private def treePath(node: DefaultMutableTreeNode): TreePath =
    new TreePath(node.getPath.map(_.asInstanceOf[Object]))

  private def onEdt[A](action: => A): A =
    if SwingUtilities.isEventDispatchThread then action
    else
      var result: Either[Throwable, A] = Left(IllegalStateException("EDT action did not run"))
      SwingUtilities.invokeAndWait(() =>
        result =
          try Right(action)
          catch case error: Throwable => Left(error)
      )
      result match
        case Right(value) => value
        case Left(error)  => throw error

  private val SourceParentId = "0xAAAA0001"
  private val TargetParentId = "0xBBBB0002"
  private val TestEntry = MenuEntryRef(
    PatchedItemKind.Building,
    PatchTargetReference(0x11111111, 0x22222222),
    Some(8)
  )
  private val TestButton = LocatedSubmenuButton(
    SubmenuButtonDefinition(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x10000001),
      buttonId = Some("0x10000001"),
      parentId = Some(SourceParentId),
      buttonClass = None,
      order = None,
      icon = None,
      nameKey = None,
      descriptionKey = None
    ),
    Path.of("synthetic-button.dat")
  )
  private val TestButtonRef = ch.jevans.sc4menu.menu.MenuButtonRef.from(TestButton)
  private val OneChange = ManagedChangeRemovalPreview(matchingChanges = 1, removedChanges = 1, updatedChanges = 0)
end EntryEditControllerInteractionSuite
