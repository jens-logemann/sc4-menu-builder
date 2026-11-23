package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.{MenuTreePayload, TreeExpansionSupport}

import javax.swing.JTree
import javax.swing.tree.{DefaultMutableTreeNode, TreePath}

class TreeExpansionSupportSuite extends munit.FunSuite:
  test("restores expanded parent IDs without depending on labels") {
    val fixture = treeFixture()

    TreeExpansionSupport.restoreExpandedParentIds(fixture.tree, Set("0xAAAA0001"))

    assert(fixture.tree.isExpanded(fixture.pathA))
    assert(!fixture.tree.isExpanded(fixture.pathAChild))
    assert(!fixture.tree.isExpanded(fixture.pathB))
    assertEquals(TreeExpansionSupport.expandedParentIds(fixture.tree), Set("0xAAAA0001"))
  }

  test("expands every parent when no saved preference exists") {
    val fixture = treeFixture()

    TreeExpansionSupport.expandAll(fixture.tree)

    assertEquals(TreeExpansionSupport.expandedParentIds(fixture.tree), Set("0xAAAA0001"))
  }

  test("exposes expandable parent IDs in the current model for hidden-state preservation") {
    val fixture = treeFixture()

    assertEquals(TreeExpansionSupport.parentIds(fixture.tree), Set("0xAAAA0001"))
  }

  test("restores synthetic expansion keys without making them menu parent IDs") {
    val root = DefaultMutableTreeNode(MenuTreePayload.root)
    val orphanGroup =
      DefaultMutableTreeNode(MenuTreePayload.group("Orphaned (1)", expansionId = Some(MenuTreePayload.OrphanedExpansionId)))
    val orphanChild = DefaultMutableTreeNode(MenuTreePayload.parent("Lost Button", "0xDEADBEEF"))
    orphanGroup.add(orphanChild)
    root.add(orphanGroup)
    val tree = JTree(root)
    tree.setRootVisible(false)
    val orphanPath = TreePath(Array[AnyRef](root, orphanGroup))

    TreeExpansionSupport.restoreExpandedParentIds(tree, Set(MenuTreePayload.OrphanedExpansionId))

    assert(tree.isExpanded(orphanPath))
    assertEquals(TreeExpansionSupport.expandedParentIds(tree), Set(MenuTreePayload.OrphanedExpansionId))
    assertEquals(TreeExpansionSupport.parentIds(tree), Set(MenuTreePayload.OrphanedExpansionId))
  }

  test("preserves previously saved expansion IDs hidden by the current tree model") {
    val merged = TreeExpansionSupport.mergeVisibleExpansion(
      previousExpandedParentIds = Some(Set("0xHIDDEN001", "0xVISIBLE01", "0xOLDVISIBLE")),
      currentParentIds = Set("0xVISIBLE01", "0xOLDVISIBLE"),
      expandedParentIds = Set("0xVISIBLE01")
    )

    assertEquals(merged, Set("0xHIDDEN001", "0xVISIBLE01"))
  }

  private def treeFixture(): TreeFixture =
    val root = DefaultMutableTreeNode(MenuTreePayload.root)
    val a = DefaultMutableTreeNode(MenuTreePayload.parent("Edited Label", "0xAAAA0001"))
    val aChild = DefaultMutableTreeNode(MenuTreePayload.parent("Child", "0xAAAA0002"))
    val b = DefaultMutableTreeNode(MenuTreePayload.parent("Other", "0xBBBB0001"))
    a.add(aChild)
    root.add(a)
    root.add(b)
    val tree = JTree(root)
    tree.setRootVisible(false)
    TreeFixture(
      tree = tree,
      pathA = TreePath(Array[AnyRef](root, a)),
      pathAChild = TreePath(Array[AnyRef](root, a, aChild)),
      pathB = TreePath(Array[AnyRef](root, b))
    )

  private final case class TreeFixture(
      tree: JTree,
      pathA: TreePath,
      pathAChild: TreePath,
      pathB: TreePath
  )
end TreeExpansionSupportSuite
