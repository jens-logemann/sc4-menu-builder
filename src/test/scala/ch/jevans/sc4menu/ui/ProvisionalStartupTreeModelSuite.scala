package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.{MenuTreePayload, ProvisionalStartupTreeModel, SearchTextQuery, TreeSearchMatch}

import javax.swing.tree.DefaultMutableTreeNode

class ProvisionalStartupTreeModelSuite extends munit.FunSuite:
  test("renders the static SC4 menu shell before snapshot data is available") {
    val result = ProvisionalStartupTreeModel.build(SearchTextQuery.Empty)

    assertEquals(result.totalCount, 25)
    assertEquals(result.visibleCount, 25)
    assertEquals(childLabels(result.root), Vector(
      "Landscape Tools",
      "Zone Tools",
      "Transportation Tools",
      "Utilities Tools",
      "Civic Tools"
    ))
    val zoneTools = child(result.root, 1)
    assertEquals(childLabels(zoneTools), Vector("Residential", "Commercial", "Industrial"))
  }

  test("filters the provisional shell using the same direct and descendant search hints as the full tree") {
    val result = ProvisionalStartupTreeModel.build(SearchTextQuery.fromUserInput("fire"))

    assertEquals(result.totalCount, 25)
    assertEquals(result.visibleCount, 2)
    assertEquals(childLabels(result.root), Vector("Civic Tools"))
    val civicTools = child(result.root, 0)
    assertEquals(payload(civicTools).searchMatch, TreeSearchMatch.Descendant)
    assertEquals(childLabels(civicTools), Vector("Fire"))
    assertEquals(payload(child(civicTools, 0)).searchMatch, TreeSearchMatch.Direct)
  }

  test("filters the provisional shell with multi-word unordered search tokens") {
    val result = ProvisionalStartupTreeModel.build(SearchTextQuery.fromUserInput("tools landscape"))

    assertEquals(childLabels(result.root), Vector("Landscape Tools"))
    assertEquals(payload(child(result.root, 0)).searchMatch, TreeSearchMatch.Direct)
  }

  private def childLabels(node: DefaultMutableTreeNode): Vector[String] =
    (0 until node.getChildCount).map(index => payload(child(node, index)).label).toVector

  private def child(node: DefaultMutableTreeNode, index: Int): DefaultMutableTreeNode =
    node.getChildAt(index).asInstanceOf[DefaultMutableTreeNode]

  private def payload(node: DefaultMutableTreeNode): MenuTreePayload =
    node.getUserObject.asInstanceOf[MenuTreePayload]
end ProvisionalStartupTreeModelSuite
