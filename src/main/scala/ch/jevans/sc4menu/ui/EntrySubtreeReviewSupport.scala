package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.MenuEntryRef

import javax.swing.tree.{DefaultMutableTreeNode, TreePath}

private[ui] object EntrySubtreeReviewSupport:
  def subtreeParentIds(path: TreePath): Vector[String] =
    path.getLastPathComponent match
      case node: DefaultMutableTreeNode => subtreeParentIds(node)
      case _                            => Vector.empty

  def subtreeParentIds(rootParentId: String, childParentIds: String => Iterable[String]): Vector[String] =
    val ids = Vector.newBuilder[String]
    def visit(parentId: String, seen: Set[String]): Set[String] =
      if seen.contains(parentId) then seen
      else
        ids += parentId
        childParentIds(parentId).foldLeft(seen + parentId) { (nextSeen, childId) =>
          visit(childId, nextSeen)
        }
    visit(rootParentId, Set.empty)
    ids.result()

  def unreviewedRows(
      path: TreePath,
      menuScopeRows: String => Vector[EntryTableRow],
      entryRef: EntryTableRow => MenuEntryRef
  ): Vector[EntryTableRow] =
    unreviewedRows(subtreeParentIds(path), menuScopeRows, entryRef)

  def unreviewedRows(
      parentIds: Iterable[String],
      menuScopeRows: String => Vector[EntryTableRow],
      entryRef: EntryTableRow => MenuEntryRef
  ): Vector[EntryTableRow] =
    val rows = Vector.newBuilder[EntryTableRow]
    var seen = Set.empty[(String, MenuEntryRef)]
    parentIds.foreach { parentId =>
      menuScopeRows(parentId)
        .filter(_.locationReviewState == EntryLocationReviewState.NeedsReview)
        .foreach { row =>
          val key = row.parentId -> entryRef(row)
          if !seen.contains(key) then
            seen += key
            rows += row
        }
    }
    rows.result()

  def unreviewedTargets(
      parentIds: Iterable[String],
      menuScopeTargets: String => Iterable[MenuEntryRef],
      isReviewed: (String, MenuEntryRef) => Boolean
  ): Vector[(String, MenuEntryRef)] =
    val targets = Vector.newBuilder[(String, MenuEntryRef)]
    var seen = Set.empty[(String, MenuEntryRef)]
    parentIds.foreach { parentId =>
      menuScopeTargets(parentId).foreach { entry =>
        val key = parentId -> entry
        if !seen.contains(key) && !isReviewed(parentId, entry) then
          seen += key
          targets += key
      }
    }
    targets.result()

  private def subtreeParentIds(root: DefaultMutableTreeNode): Vector[String] =
    val ids = Vector.newBuilder[String]
    def visit(node: DefaultMutableTreeNode): Unit =
      node.getUserObject match
        case payload: MenuTreePayload =>
          payload.parentId.foreach(ids += _)
        case _ =>
          ()
      val children = node.children()
      while children.hasMoreElements do
        children.nextElement() match
          case child: DefaultMutableTreeNode => visit(child)
          case _                             => ()
    visit(root)
    ids.result().distinct
