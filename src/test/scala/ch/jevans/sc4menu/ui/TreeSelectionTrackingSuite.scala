package ch.jevans.sc4menu.ui

import java.awt.event.{KeyEvent, MouseEvent}
import javax.swing.{JTree, SwingUtilities}
import javax.swing.tree.{DefaultMutableTreeNode, TreePath}

class TreeSelectionTrackingSuite extends munit.FunSuite:
  private def onEdt(body: => Unit): Unit = SwingUtilities.invokeAndWait(() => body)

  private class Fixture:
    val root = DefaultMutableTreeNode("root")
    val first = DefaultMutableTreeNode("first")
    val second = DefaultMutableTreeNode("second")
    first.add(DefaultMutableTreeNode("child"))
    root.add(first)
    root.add(second)
    val firstPath = TreePath(first.getPath.map(node => node: AnyRef))
    val secondPath = TreePath(second.getPath.map(node => node: AnyRef))
    val tree = new JTree(root):
      override def getPathForLocation(x: Int, y: Int): TreePath =
        if x == 1 then firstPath else if x == 2 then secondPath else null
    val intent = TreeSelectionUserIntent()
    var selections = Vector.empty[(TreePath, Boolean)]
    var replays = Vector.empty[(TreePath, Boolean)]
    var expansions = 0
    val previousMouseListeners = tree.getMouseListeners.toSet
    MenuTreeInteractionSupport.installSelectionTracking(
      tree, intent,
      path => selections :+= path -> intent.consumeSelectionEvent(),
      path => replays :+= path -> intent.consumeSelectionEvent(),
      () => expansions += 1
    )
    val mouseListeners = tree.getMouseListeners.filterNot(previousMouseListeners.contains)
    def mouse(id: Int, x: Int = 1, popup: Boolean = false, button: Int = MouseEvent.BUTTON1): Unit =
      val event = MouseEvent(tree, id, 0L, 0, x, 1, 1, popup, button)
      mouseListeners
        .foreach(listener => if id == MouseEvent.MOUSE_PRESSED then listener.mousePressed(event) else listener.mouseReleased(event))
    def key(code: Int): Unit =
      val event = KeyEvent(tree, KeyEvent.KEY_PRESSED, 0L, 0, code, KeyEvent.CHAR_UNDEFINED)
      tree.getKeyListeners.foreach(_.keyPressed(event))

  test("changed selection consumes mouse intent without replay on release") { onEdt {
    val f = Fixture()
    f.mouse(MouseEvent.MOUSE_PRESSED)
    f.tree.setSelectionPath(f.firstPath)
    f.mouse(MouseEvent.MOUSE_RELEASED)
    assertEquals(f.selections, Vector(f.firstPath -> true))
    assertEquals(f.replays, Vector.empty)
  }}

  test("unchanged selected row replays once and update consumes intent") { onEdt {
    val f = Fixture()
    f.tree.setSelectionPath(f.firstPath)
    f.selections = Vector.empty
    f.mouse(MouseEvent.MOUSE_PRESSED)
    f.mouse(MouseEvent.MOUSE_RELEASED)
    f.mouse(MouseEvent.MOUSE_RELEASED)
    assertEquals(f.replays, Vector(f.firstPath -> true))
    assertEquals(f.selections, Vector.empty)
  }}

  test("popup right click and different release do not replay selected row") { onEdt {
    val f = Fixture()
    f.tree.setSelectionPath(f.firstPath)
    f.mouse(MouseEvent.MOUSE_PRESSED, popup = true)
    f.mouse(MouseEvent.MOUSE_RELEASED, popup = true)
    f.mouse(MouseEvent.MOUSE_PRESSED, button = MouseEvent.BUTTON3)
    f.mouse(MouseEvent.MOUSE_RELEASED, button = MouseEvent.BUTTON3)
    f.mouse(MouseEvent.MOUSE_PRESSED)
    f.mouse(MouseEvent.MOUSE_RELEASED, x = 2)
    assertEquals(f.replays, Vector.empty)
    assert(!f.intent.consumeSelectionEvent())
  }}

  test("navigation keys mark selection while other keys and programmatic changes do not") { onEdt {
    val f = Fixture()
    val navigation = Vector(KeyEvent.VK_UP, KeyEvent.VK_DOWN, KeyEvent.VK_LEFT, KeyEvent.VK_RIGHT,
      KeyEvent.VK_HOME, KeyEvent.VK_END, KeyEvent.VK_PAGE_UP, KeyEvent.VK_PAGE_DOWN, KeyEvent.VK_ENTER, KeyEvent.VK_SPACE)
    navigation.zipWithIndex.foreach { (key, index) =>
      f.key(key)
      f.tree.setSelectionPath(if index % 2 == 0 then f.firstPath else f.secondPath)
      assert(f.selections.last._2)
    }
    f.key(KeyEvent.VK_A)
    f.tree.setSelectionPath(f.firstPath)
    assert(!f.selections.last._2)
    f.tree.setSelectionPath(f.secondPath)
    assert(!f.selections.last._2)
  }}

  test("real expansion and collapse each persist once") { onEdt {
    val f = Fixture()
    f.tree.expandPath(f.firstPath)
    f.tree.collapsePath(f.firstPath)
    assertEquals(f.expansions, 2)
  }}
