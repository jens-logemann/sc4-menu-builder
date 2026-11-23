package ch.jevans.sc4menu.ui

import java.awt.Rectangle
import java.awt.event.{ActionEvent, InputEvent, KeyAdapter, KeyEvent, MouseAdapter, MouseEvent}
import javax.swing.{AbstractAction, JComponent, JTabbedPane, JTree, KeyStroke, SwingUtilities}
import javax.swing.event.{TreeExpansionEvent, TreeExpansionListener}
import javax.swing.tree.TreePath

object MenuTreeInteractionSupport:
  private val DisclosureHandleWidth = 24
  private val SelectAllRedirectAction = "select-all-active-main-table-from-tree"
  private val SwingTreeSelectAllAction = "selectAll"

  def configureTreeRoot(tree: JTree): Unit =
    tree.setRootVisible(false)
    tree.setShowsRootHandles(true)

  def installSelectionTracking(
      tree: JTree,
      intent: TreeSelectionUserIntent,
      onSelection: TreePath => Unit,
      onUnchangedSelection: TreePath => Unit,
      onExpansionChanged: () => Unit
  ): Unit =
    def pathAt(event: MouseEvent): Option[TreePath] =
      Option(tree.getPathForLocation(event.getX, event.getY))

    tree.addMouseListener(new MouseAdapter:
      override def mousePressed(event: MouseEvent): Unit =
        if SwingUtilities.isLeftMouseButton(event) && !event.isPopupTrigger then
          intent.markMousePress(pathAt(event))

      override def mouseReleased(event: MouseEvent): Unit =
        if SwingUtilities.isLeftMouseButton(event) && !event.isPopupTrigger then
          intent.consumeUnchangedMouseSelection(pathAt(event), Option(tree.getSelectionPath))
            .foreach(onUnchangedSelection)
    )
    tree.addKeyListener(new KeyAdapter:
      override def keyPressed(event: KeyEvent): Unit =
        if isTreeNavigationKey(event.getKeyCode) then intent.markKeyboardNavigation()
    )
    tree.addTreeSelectionListener(event => onSelection(event.getPath))
    tree.addTreeExpansionListener(new TreeExpansionListener:
      override def treeExpanded(event: TreeExpansionEvent): Unit = onExpansionChanged()
      override def treeCollapsed(event: TreeExpansionEvent): Unit = onExpansionChanged()
    )

  private def isTreeNavigationKey(keyCode: Int): Boolean =
    keyCode match
      case KeyEvent.VK_UP | KeyEvent.VK_DOWN | KeyEvent.VK_LEFT | KeyEvent.VK_RIGHT |
          KeyEvent.VK_HOME | KeyEvent.VK_END | KeyEvent.VK_PAGE_UP | KeyEvent.VK_PAGE_DOWN |
          KeyEvent.VK_ENTER | KeyEvent.VK_SPACE => true
      case _ => false

  def install(
      tree: JTree,
      tabs: JTabbedPane,
      entriesTabIndex: Int,
      allowEntriesTabSelection: () => Boolean = () => true,
      afterNodeClick: () => Unit = () => ()
  ): Unit =
    tree.setToggleClickCount(0)
    tree.addMouseListener(new MouseAdapter:
      override def mousePressed(event: MouseEvent): Unit =
        selectEntriesTabForClick(tree, tabs, entriesTabIndex, event, allowEntriesTabSelection)

      override def mouseReleased(event: MouseEvent): Unit =
        transferFocusAfterNodeClick(tree, event, allowEntriesTabSelection, afterNodeClick)
    )

  def installSelectAllRedirect(tree: JTree)(selectAll: () => Unit): Unit =
    val action = new AbstractAction:
      override def actionPerformed(event: ActionEvent): Unit =
        selectAll()
    treeSelectAllKeyStrokes.foreach { keyStroke =>
      tree.getInputMap(JComponent.WHEN_FOCUSED).put(keyStroke, SelectAllRedirectAction)
      tree.getInputMap(JComponent.WHEN_ANCESTOR_OF_FOCUSED_COMPONENT).put(keyStroke, SelectAllRedirectAction)
    }
    tree.getActionMap.put(SelectAllRedirectAction, action)
    tree.getActionMap.put(SwingTreeSelectAllAction, action)

  def doubleClickEditPath(tree: JTree, event: MouseEvent): Option[TreePath] =
    if isDoubleClickEditCandidate(event.getClickCount, SwingUtilities.isLeftMouseButton(event), isDisclosureHandle(tree, event)) then
      Option(tree.getPathForLocation(event.getX, event.getY))
    else None

  def popupTargetPath(tree: JTree, event: MouseEvent): Option[TreePath] =
    if event.isPopupTrigger then Option(tree.getPathForLocation(event.getX, event.getY))
    else None

  private[ui] def shouldSelectEntriesTab(tree: JTree, event: MouseEvent): Boolean =
    shouldSelectEntriesTab(
      hasNodePath = tree.getPathForLocation(event.getX, event.getY) != null,
      isLeftMouseButton = SwingUtilities.isLeftMouseButton(event),
      isPopupTrigger = event.isPopupTrigger
    )

  private[ui] def shouldSelectEntriesTab(
      hasNodePath: Boolean,
      isLeftMouseButton: Boolean,
      isPopupTrigger: Boolean,
      allowedByContext: Boolean = true
  ): Boolean =
    allowedByContext && isLeftMouseButton && !isPopupTrigger && hasNodePath

  private[ui] def shouldTransferFocusAfterNodeClick(
      hasNodePath: Boolean,
      isLeftMouseButton: Boolean,
      isPopupTrigger: Boolean,
      allowedByContext: Boolean = true
  ): Boolean =
    shouldSelectEntriesTab(hasNodePath, isLeftMouseButton, isPopupTrigger, allowedByContext)

  private[ui] def selectEntriesTabForClick(
      tree: JTree,
      tabs: JTabbedPane,
      entriesTabIndex: Int,
      event: MouseEvent,
      allowEntriesTabSelection: () => Boolean = () => true
  ): Boolean =
    if shouldSelectEntriesTab(tree, event) && allowEntriesTabSelection() then
      tabs.setSelectedIndex(entriesTabIndex)
      true
    else false

  private[ui] def transferFocusAfterNodeClick(
      tree: JTree,
      event: MouseEvent,
      allowEntriesTabSelection: () => Boolean,
      afterNodeClick: () => Unit
  ): Boolean =
    if shouldTransferFocusAfterNodeClick(
        hasNodePath = tree.getPathForLocation(event.getX, event.getY) != null,
        isLeftMouseButton = SwingUtilities.isLeftMouseButton(event),
        isPopupTrigger = event.isPopupTrigger,
        allowedByContext = allowEntriesTabSelection()
      )
    then
      SwingUtilities.invokeLater(() => afterNodeClick())
      true
    else false

  private[ui] def isDisclosureHandle(tree: JTree, event: MouseEvent): Boolean =
    disclosureBounds(tree, event).exists(_.contains(event.getPoint))

  private[ui] def isDisclosureHandle(pathBounds: Rectangle, x: Int, y: Int): Boolean =
    disclosureBounds(pathBounds).exists(_.contains(x, y))

  private[ui] def isDoubleClickEditCandidate(clickCount: Int, isLeftMouseButton: Boolean, isDisclosureHandle: Boolean): Boolean =
    clickCount == 2 && isLeftMouseButton && !isDisclosureHandle

  private[ui] def treeSelectAllKeyStrokes: Vector[KeyStroke] =
    val platformShortcut = UiShortcuts.selectAll.keyStroke
    val ctrlShortcut = KeyStroke.getKeyStroke(KeyEvent.VK_A, InputEvent.CTRL_DOWN_MASK)
    if platformShortcut == ctrlShortcut then Vector(platformShortcut) else Vector(platformShortcut, ctrlShortcut)

  private def disclosureBounds(tree: JTree, event: MouseEvent): Option[Rectangle] =
    val row = tree.getClosestRowForLocation(event.getX, event.getY)
    if row < 0 then None
    else
      Option(tree.getPathForRow(row)).flatMap(path => Option(tree.getPathBounds(path))).flatMap { bounds =>
        if event.getY < bounds.y || event.getY >= bounds.y + bounds.height then None
        else disclosureBounds(bounds)
      }

  private def disclosureBounds(pathBounds: Rectangle): Option[Rectangle] =
    val right = pathBounds.x
    if right <= 0 then None
    else
      val left = math.max(0, right - DisclosureHandleWidth)
      Some(Rectangle(left, pathBounds.y, right - left, pathBounds.height))
end MenuTreeInteractionSupport
