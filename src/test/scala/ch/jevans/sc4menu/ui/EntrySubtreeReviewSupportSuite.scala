package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{MenuEntryRef, PatchTargetReference, PatchedItemKind}

import javax.swing.tree.{DefaultMutableTreeNode, TreePath}

class EntrySubtreeReviewSupportSuite extends munit.FunSuite:
  test("collects selected tree parent and descendant parent ids") {
    val root = node(MenuTreePayload.parent("Flora", "flora"))
    val trees = node(MenuTreePayload.parent("Trees", "trees"))
    val rocks = node(MenuTreePayload.parent("Rocks", "rocks"))
    val child = node(MenuTreePayload.parent("SimFox Trees", "simfox"))
    root.add(trees)
    root.add(rocks)
    trees.add(child)

    val ids = EntrySubtreeReviewSupport.subtreeParentIds(path(trees))

    assertEquals(ids, Vector("trees", "simfox"))
  }

  test("collects model-backed descendant parent ids hidden from the visible tree") {
    val ids = EntrySubtreeReviewSupport.subtreeParentIds(
      "parks",
      parentId =>
        parentId match
          case "parks"     => Vector("sports", "plazas")
          case "sports"    => Vector("tennis")
          case "tennis"    => Vector("sports")
          case "plazas"    => Vector.empty
          case _           => Vector.empty
    )

    assertEquals(ids, Vector("parks", "sports", "tennis", "plazas"))
  }

  test("returns distinct unreviewed rows for all menus in a subtree") {
    val root = node(MenuTreePayload.parent("Flora", "flora"))
    val trees = node(MenuTreePayload.parent("Trees", "trees"))
    root.add(trees)
    val first = entry(1)
    val second = entry(2)
    val reviewed = entry(3)
    val byMenu = Map(
      "flora" -> Vector(row("flora", first), row("flora", first), row("flora", reviewed, EntryLocationReviewState.Reviewed)),
      "trees" -> Vector(row("trees", first), row("trees", second))
    )

    val rows = EntrySubtreeReviewSupport.unreviewedRows(
      path(root),
      parentId => byMenu.getOrElse(parentId, Vector.empty),
      entryRef
    )

    assertEquals(rows.map(row => row.parentId -> entryRef(row)), Vector(
      "flora" -> first,
      "trees" -> first,
      "trees" -> second
    ))
  }

  test("returns unreviewed rows from model-backed child menus even when the tree path has no child nodes") {
    val parent = "0x6534284A-0x2A3858E4-0x4AC3A07F"
    val child = "child-menu"
    val first = entry(10)
    val second = entry(11)
    val byMenu = Map(
      parent -> Vector.empty,
      child -> Vector(
        row(child, first),
        row(child, second, EntryLocationReviewState.Reviewed)
      )
    )

    val rows = EntrySubtreeReviewSupport.unreviewedRows(
      EntrySubtreeReviewSupport.subtreeParentIds(parent, id => if id == parent then Vector(child) else Vector.empty),
      parentId => byMenu.getOrElse(parentId, Vector.empty),
      entryRef
    )

    assertEquals(rows.map(row => row.parentId -> entryRef(row)), Vector(child -> first))
  }

  test("returns unreviewed targets without requiring materialized entry rows") {
    val parent = "parks"
    val child = "sports"
    val reviewedChild = "tennis"
    val explicit = entry(20)
    val implicitEntry = entry(21)
    val reviewed = entry(22)
    val targetsByMenu = Map(
      parent -> Vector(explicit),
      child -> Vector(implicitEntry, implicitEntry),
      reviewedChild -> Vector(reviewed)
    )

    val targets = EntrySubtreeReviewSupport.unreviewedTargets(
      EntrySubtreeReviewSupport.subtreeParentIds(
        parent,
        id =>
          id match
            case "parks"  => Vector("sports", "tennis")
            case "sports" => Vector.empty
            case "tennis" => Vector.empty
            case _        => Vector.empty
      ),
      parentId => targetsByMenu.getOrElse(parentId, Vector.empty),
      (parentId, entry) => parentId == reviewedChild && entry == reviewed
    )

    assertEquals(targets, Vector(parent -> explicit, child -> implicitEntry))
  }

  private def node(payload: MenuTreePayload): DefaultMutableTreeNode =
    DefaultMutableTreeNode(payload)

  private def path(node: DefaultMutableTreeNode): TreePath =
    TreePath(node.getPath.asInstanceOf[Array[AnyRef]])

  private def row(
      parentId: String,
      entry: MenuEntryRef,
      reviewState: EntryLocationReviewState = EntryLocationReviewState.NeedsReview
  ): EntryTableRow =
    EntryTableRow(
      entryLabel = entry.targetTgi.display,
      description = None,
      icon = None,
      itemOrder = None,
      installed = Some(true),
      menuLabel = parentId,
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
      patchAssignment = None,
      vanillaEntry = None,
      locationReviewState = reviewState
    )

  private def entry(index: Int): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11110000 + index, 0x22220000 + index), Some(8))

  private def entryRef(row: EntryTableRow): MenuEntryRef =
    MenuEntryRef(row.itemKind, PatchTargetReference(row.targetTgi.gid, row.targetTgi.iid), Some(8))
end EntrySubtreeReviewSupportSuite
