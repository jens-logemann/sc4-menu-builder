package ch.jevans.sc4menu.ui

import javax.swing.JTree
import javax.swing.tree.{DefaultMutableTreeNode, TreePath}

object TreeExpansionSupport:
  def expandedParentIds(tree: JTree): Set[String] =
    parentPaths(tree).collect {
      case (parentId, path) if tree.isExpanded(path) => parentId
    }.toSet

  def parentIds(tree: JTree): Set[String] =
    parentPaths(tree).map(_._1).toSet

  def mergeVisibleExpansion(
      previousExpandedParentIds: Option[Set[String]],
      currentParentIds: Set[String],
      expandedParentIds: Set[String]
  ): Set[String] =
    val preservedHiddenParentIds =
      previousExpandedParentIds.getOrElse(Set.empty) -- currentParentIds
    preservedHiddenParentIds ++ expandedParentIds

  def restoreExpandedParentIds(tree: JTree, expandedParentIds: Set[String]): Unit =
    rootPath(tree).foreach(tree.expandPath)
    val paths = parentPaths(tree)
    paths
      .sortBy(_._2.getPathCount)
      .foreach { case (parentId, path) =>
        if expandedParentIds.contains(parentId) then tree.expandPath(path)
      }
    paths
      .sortBy(-_._2.getPathCount)
      .foreach { case (parentId, path) =>
        if !expandedParentIds.contains(parentId) then tree.collapsePath(path)
      }

  def expandAll(tree: JTree): Unit =
    rootPath(tree).foreach(tree.expandPath)
    parentPaths(tree)
      .sortBy(_._2.getPathCount)
      .foreach { case (_, path) => tree.expandPath(path) }

  private def rootPath(tree: JTree): Option[TreePath] =
    tree.getModel.getRoot match
      case root: DefaultMutableTreeNode => Some(TreePath(root))
      case _                            => None

  private[ui] def parentPaths(tree: JTree): Vector[(String, TreePath)] =
    tree.getModel.getRoot match
      case root: DefaultMutableTreeNode =>
        val rootPath = TreePath(root)
        collectParentPaths(root, rootPath)
      case _ =>
        Vector.empty

  private def collectParentPaths(node: DefaultMutableTreeNode, path: TreePath): Vector[(String, TreePath)] =
    val current =
      if node.getChildCount == 0 then Vector.empty
      else node.getUserObject match
        case payload: MenuTreePayload => expansionId(payload).map(_ -> path).toVector
        case _                        => Vector.empty
    val children = Vector.newBuilder[(String, TreePath)]
    val enumeration = node.children()
    while enumeration.hasMoreElements do
      enumeration.nextElement() match
        case child: DefaultMutableTreeNode =>
          children ++= collectParentPaths(child, path.pathByAddingChild(child))
        case _ =>
    current ++ children.result()

  private def expansionId(payload: MenuTreePayload): Option[String] =
    payload.expansionId.orElse(payload.parentId)
end TreeExpansionSupport
