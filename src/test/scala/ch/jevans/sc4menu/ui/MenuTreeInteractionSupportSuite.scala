package ch.jevans.sc4menu.ui

import java.awt.Rectangle
import java.awt.event.{ActionEvent, InputEvent, MouseEvent}
import javax.swing.{JComponent, JTree}
import javax.swing.tree.{DefaultMutableTreeNode, TreePath}

class MenuTreeInteractionSupportSuite extends munit.FunSuite:
  test("tree root setup keeps hidden-root top-level rows expandable") {
    val tree = JTree()

    MenuTreeInteractionSupport.configureTreeRoot(tree)

    assert(!tree.isRootVisible)
    assert(tree.getShowsRootHandles)
  }

  test("node-body click selects entries tab") {
    assert(MenuTreeInteractionSupport.shouldSelectEntriesTab(hasNodePath = true, isLeftMouseButton = true, isPopupTrigger = false))
    assert(!MenuTreeInteractionSupport.shouldSelectEntriesTab(hasNodePath = false, isLeftMouseButton = true, isPopupTrigger = false))
    assert(!MenuTreeInteractionSupport.shouldSelectEntriesTab(hasNodePath = true, isLeftMouseButton = false, isPopupTrigger = false))
    assert(!MenuTreeInteractionSupport.shouldSelectEntriesTab(hasNodePath = true, isLeftMouseButton = true, isPopupTrigger = true))
    assert(!MenuTreeInteractionSupport.shouldSelectEntriesTab(
      hasNodePath = true,
      isLeftMouseButton = true,
      isPopupTrigger = false,
      allowedByContext = false
    ))
  }

  test("node-body click transfers focus after mouse release") {
    assert(MenuTreeInteractionSupport.shouldTransferFocusAfterNodeClick(hasNodePath = true, isLeftMouseButton = true, isPopupTrigger = false))
    assert(!MenuTreeInteractionSupport.shouldTransferFocusAfterNodeClick(hasNodePath = false, isLeftMouseButton = true, isPopupTrigger = false))
    assert(!MenuTreeInteractionSupport.shouldTransferFocusAfterNodeClick(hasNodePath = true, isLeftMouseButton = false, isPopupTrigger = false))
    assert(!MenuTreeInteractionSupport.shouldTransferFocusAfterNodeClick(hasNodePath = true, isLeftMouseButton = true, isPopupTrigger = true))
    assert(!MenuTreeInteractionSupport.shouldTransferFocusAfterNodeClick(
      hasNodePath = true,
      isLeftMouseButton = true,
      isPopupTrigger = false,
      allowedByContext = false
    ))
  }

  test("disclosure handle is the strip immediately left of node bounds") {
    val nodeBounds = Rectangle(32, 8, 120, 20)

    assert(MenuTreeInteractionSupport.isDisclosureHandle(nodeBounds, x = 16, y = 14))
    assert(!MenuTreeInteractionSupport.isDisclosureHandle(nodeBounds, x = 40, y = 14))
    assert(!MenuTreeInteractionSupport.isDisclosureHandle(nodeBounds, x = 16, y = 40))
  }

  test("double-click edit ignores disclosure handle clicks") {
    assert(MenuTreeInteractionSupport.isDoubleClickEditCandidate(clickCount = 2, isLeftMouseButton = true, isDisclosureHandle = false))
    assert(!MenuTreeInteractionSupport.isDoubleClickEditCandidate(clickCount = 2, isLeftMouseButton = true, isDisclosureHandle = true))
    assert(!MenuTreeInteractionSupport.isDoubleClickEditCandidate(clickCount = 1, isLeftMouseButton = true, isDisclosureHandle = false))
  }

  test("popup target path does not change tree selection") {
    val root = DefaultMutableTreeNode("root")
    val first = DefaultMutableTreeNode("first")
    val second = DefaultMutableTreeNode("second")
    root.add(first)
    root.add(second)

    val selectedPath = TreePath(first.getPath)
    val targetPath = TreePath(second.getPath)
    val popupTree = new JTree(root):
      override def getPathForLocation(x: Int, y: Int): TreePath =
        if x == 42 && y == 17 then targetPath else null
    popupTree.setSelectionPath(selectedPath)

    val event = MouseEvent(
      popupTree,
      MouseEvent.MOUSE_RELEASED,
      0L,
      InputEvent.BUTTON3_DOWN_MASK,
      42,
      17,
      1,
      true,
      MouseEvent.BUTTON3
    )

    assertEquals(MenuTreeInteractionSupport.popupTargetPath(popupTree, event), Some(targetPath))
    assertEquals(popupTree.getSelectionPath, selectedPath)
  }

  test("tree select all redirects both shortcut maps and native tree action") {
    val tree = JTree()
    var selectAllCount = 0

    MenuTreeInteractionSupport.installSelectAllRedirect(tree)(() => selectAllCount += 1)

    MenuTreeInteractionSupport.treeSelectAllKeyStrokes.foreach { keyStroke =>
      val focusedAction = tree.getInputMap(JComponent.WHEN_FOCUSED).get(keyStroke)
      val ancestorAction = tree.getInputMap(JComponent.WHEN_ANCESTOR_OF_FOCUSED_COMPONENT).get(keyStroke)
      assert(focusedAction != null)
      assertEquals(ancestorAction, focusedAction)

      tree.getActionMap.get(focusedAction).actionPerformed(ActionEvent(tree, ActionEvent.ACTION_PERFORMED, "select-all"))
    }

    tree.getActionMap.get("selectAll").actionPerformed(ActionEvent(tree, ActionEvent.ACTION_PERFORMED, "select-all"))

    assertEquals(selectAllCount, MenuTreeInteractionSupport.treeSelectAllKeyStrokes.size + 1)
  }
end MenuTreeInteractionSupportSuite
