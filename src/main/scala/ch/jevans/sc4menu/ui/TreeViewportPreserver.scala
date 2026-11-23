package ch.jevans.sc4menu.ui

import java.awt.Point
import javax.swing.{JTree, JViewport, SwingUtilities}
import javax.swing.tree.{DefaultMutableTreeNode, TreePath}

final case class TreeViewportState(
    fallbackPosition: Point,
    anchorKey: Option[String],
    anchorOffsetY: Int
)

object TreeViewportPreserver:
  def canResolve(state: TreeViewportState, rowKeys: IndexedSeq[String]): Boolean =
    state.anchorKey.forall(rowKeys.contains)

  def chooseRestorable(
      pending: Option[TreeViewportState],
      current: Option[TreeViewportState],
      rowKeys: IndexedSeq[String]
  ): Option[TreeViewportState] =
    pending
      .filter(canResolve(_, rowKeys))
      .orElse(current.filter(canResolve(_, rowKeys)))

  def capture(tree: JTree): Option[TreeViewportState] =
    tree.getParent match
      case viewport: JViewport =>
        val position = viewport.getViewPosition
        val keys = rowKeys(tree)
        val row = tree.getClosestRowForLocation(0, position.y)
        val anchorKey = keys.lift(row)
        val offset =
          Option.when(row >= 0 && row < tree.getRowCount)(tree.getRowBounds(row))
            .map(bounds => position.y - bounds.y)
            .getOrElse(0)
        Some(TreeViewportState(Point(position), anchorKey, offset.max(0)))
      case _ =>
        None

  def restoreLater(tree: JTree, state: Option[TreeViewportState]): Unit =
    state.foreach { value =>
      SwingUtilities.invokeLater(() =>
        restoreNow(tree, value)
        SwingUtilities.invokeLater(() => restoreNow(tree, value))
      )
    }

  def restoreNow(tree: JTree, state: TreeViewportState): Unit =
    tree.getParent match
      case viewport: JViewport =>
        val keys = rowKeys(tree)
        val y =
          state.anchorKey
            .flatMap(key => keys.indexOf(key) match
              case -1    => None
              case index => Option(tree.getRowBounds(index)).map(_.y + state.anchorOffsetY)
            )
            .getOrElse(state.fallbackPosition.y)
        viewport.setViewPosition(Point(state.fallbackPosition.x, y.max(0)))
      case _ =>
        ()

  def scrollPathToVisibleLater(tree: JTree, path: TreePath): Unit =
    def scrollNow(): Unit =
      tree.scrollPathToVisible(path)

    SwingUtilities.invokeLater(() =>
      scrollNow()
      SwingUtilities.invokeLater(() => scrollNow())
    )

  def scrollPathToTopLater(tree: JTree, path: TreePath, onComplete: () => Unit = () => ()): Unit =
    def scrollNow(): Unit =
      tree.getParent match
        case viewport: JViewport =>
          Option(tree.getPathBounds(path)) match
            case Some(bounds) =>
              val viewHeight = tree.getHeight.max(tree.getPreferredSize.height)
              val maxY = (viewHeight - viewport.getExtentSize.height).max(0)
              viewport.setViewPosition(Point(viewport.getViewPosition.x, bounds.y.min(maxY).max(0)))
            case None =>
              tree.scrollPathToVisible(path)
        case _ =>
          tree.scrollPathToVisible(path)

    SwingUtilities.invokeLater(() =>
      scrollNow()
      SwingUtilities.invokeLater(() =>
        scrollNow()
        SwingUtilities.invokeLater(() =>
          scrollNow()
          onComplete()
        )
      )
    )

  def rowKeys(tree: JTree): Vector[String] =
    (0 until tree.getRowCount).flatMap(row => Option(tree.getPathForRow(row)).map(pathKey)).toVector

  private[ui] def pathKey(path: TreePath): String =
    path.getPath.map(componentKey).mkString("/")

  private def componentKey(component: Any): String =
    component match
      case node: DefaultMutableTreeNode =>
        node.getUserObject match
          case payload: MenuTreePayload =>
            payload.parentId
              .map(id => s"id:${id.toUpperCase(java.util.Locale.ROOT)}")
              .orElse(payload.button.map(button => s"tgi:${button.definition.entryTgi.display}"))
              .getOrElse(s"label:${payload.label}")
          case other =>
            s"label:${String.valueOf(other)}"
      case other =>
        s"label:${String.valueOf(other)}"
