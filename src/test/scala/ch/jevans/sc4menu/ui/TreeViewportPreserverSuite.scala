package ch.jevans.sc4menu.ui

import java.awt.Point
import javax.swing.{JScrollPane, JTree, SwingUtilities}
import javax.swing.tree.{DefaultMutableTreeNode, TreePath}

class TreeViewportPreserverSuite extends munit.FunSuite:
  test("can defer tree viewport restoration until the anchor row is visible again") {
    val state = TreeViewportState(Point(0, 240), Some("root/id:0xAAAA0001"), 6)

    assert(!TreeViewportPreserver.canResolve(state, Vector("root/id:0xBBBB0002")))
    assert(TreeViewportPreserver.canResolve(state, Vector("root/id:0xBBBB0002", "root/id:0xAAAA0001")))
  }

  test("uses current viewport when a pending viewport cannot resolve after filtering") {
    val pending = TreeViewportState(Point(0, 480), Some("root/id:0xMISSING"), 0)
    val current = TreeViewportState(Point(0, 240), Some("root/id:0xVISIBLE"), 4)

    assertEquals(
      TreeViewportPreserver.chooseRestorable(Some(pending), Some(current), Vector("root/id:0xVISIBLE")),
      Some(current)
    )
  }

  test("uses parent IDs rather than mutable labels as stable tree viewport keys") {
    val firstPath = treePath("SimFox Trees", "0xAE352D86")
    val editedPath = treePath("SimFox Trees Deluxe", "0xAE352D86")

    assertEquals(TreeViewportPreserver.pathKey(firstPath), TreeViewportPreserver.pathKey(editedPath))
    assert(TreeViewportPreserver.pathKey(firstPath).contains("id:0XAE352D86"))
  }

  test("schedules restored selection path scrolling after model updates settle") {
    val root = DefaultMutableTreeNode(MenuTreePayload.root)
    val node = DefaultMutableTreeNode(MenuTreePayload.parent("SimFox Trees", "0xAE352D86"))
    root.add(node)
    val path = TreePath(Array[AnyRef](root, node))
    val tree = RecordingTree(root)

    TreeViewportPreserver.scrollPathToVisibleLater(tree, path)
    flushEdt()
    flushEdt()

    assertEquals(tree.scrolledPaths, Vector(path, path))
  }

  test("can top-align a restored selection path in the viewport") {
    val root = DefaultMutableTreeNode(MenuTreePayload.root)
    val targetId = "0xAE352D86"
    var targetPath: TreePath = null
    (0 until 30).foreach { index =>
      val id = if index == 20 then targetId else f"0x${index + 1}%08X"
      val node = DefaultMutableTreeNode(MenuTreePayload.parent(s"Node $index", id))
      root.add(node)
      if id == targetId then targetPath = TreePath(Array[AnyRef](root, node))
    }
    val tree = JTree(root)
    tree.setRootVisible(true)
    tree.setRowHeight(20)
    tree.expandPath(TreePath(Array[AnyRef](root)))
    val scrollPane = JScrollPane(tree)
    scrollPane.setSize(240, 120)
    scrollPane.doLayout()
    tree.setSize(tree.getPreferredSize)

    TreeViewportPreserver.scrollPathToTopLater(tree, targetPath)
    flushEdt()
    flushEdt()
    flushEdt()

    assertEquals(scrollPane.getViewport.getViewPosition.y, tree.getPathBounds(targetPath).y)
  }

  test("runs completion callback after deferred top alignment settles") {
    val root = DefaultMutableTreeNode(MenuTreePayload.root)
    val target = DefaultMutableTreeNode(MenuTreePayload.parent("SimFox Trees", "0xAE352D86"))
    root.add(target)
    val path = TreePath(Array[AnyRef](root, target))
    val tree = JTree(root)
    tree.setRootVisible(true)
    tree.expandPath(TreePath(Array[AnyRef](root)))
    val scrollPane = JScrollPane(tree)
    scrollPane.setSize(240, 120)
    scrollPane.doLayout()
    tree.setSize(tree.getPreferredSize)
    var completed = false

    TreeViewportPreserver.scrollPathToTopLater(tree, path, () => completed = true)
    flushEdt()
    flushEdt()
    flushEdt()

    assert(completed)
  }

  test("can restore viewport immediately before a follow-up refresh captures it") {
    val root = DefaultMutableTreeNode(MenuTreePayload.root)
    val anchorId = "0xAE352D86"
    (0 until 40).foreach { index =>
      val id = if index == 18 then anchorId else f"0x${index + 1}%08X"
      root.add(DefaultMutableTreeNode(MenuTreePayload.parent(s"Node $index", id)))
    }
    val tree = JTree(root)
    tree.setRootVisible(true)
    tree.setRowHeight(20)
    tree.expandPath(TreePath(Array[AnyRef](root)))
    val scrollPane = JScrollPane(tree)
    scrollPane.setSize(240, 120)
    scrollPane.doLayout()
    tree.setSize(tree.getPreferredSize)
    val anchorPath = (0 until tree.getRowCount)
      .map(tree.getPathForRow)
      .find(TreeViewportPreserver.pathKey(_).contains(anchorId.toUpperCase(java.util.Locale.ROOT)))
      .getOrElse(fail("expected anchor path"))
    val state = TreeViewportState(Point(0, 0), Some(TreeViewportPreserver.pathKey(anchorPath)), 4)
    scrollPane.getViewport.setViewPosition(Point(0, 420))

    TreeViewportPreserver.restoreNow(tree, state)

    assertEquals(scrollPane.getViewport.getViewPosition.y, tree.getPathBounds(anchorPath).y + 4)
  }

  private def treePath(label: String, parentId: String): TreePath =
    val root = DefaultMutableTreeNode(MenuTreePayload.root)
    val node = DefaultMutableTreeNode(MenuTreePayload.parent(label, parentId))
    root.add(node)
    TreePath(Array[AnyRef](root, node))

  private def flushEdt(): Unit =
    SwingUtilities.invokeAndWait(() => ())

  private final class RecordingTree(root: DefaultMutableTreeNode) extends JTree(root):
    var scrolledPaths: Vector[TreePath] = Vector.empty

    override def scrollPathToVisible(path: TreePath): Unit =
      scrolledPaths = scrolledPaths :+ path
end TreeViewportPreserverSuite
