package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.model.{CoreGameMenuGroups, TopLevelMenuIds}

import javax.swing.tree.DefaultMutableTreeNode

object ProvisionalStartupTreeModel:
  final case class Result(
      root: DefaultMutableTreeNode,
      visibleCount: Int,
      totalCount: Int
  )

  def build(query: SearchTextQuery): Result =
    val root = DefaultMutableTreeNode(MenuTreePayload.root)
    var visibleCount = 0
    var totalCount = 0

    CoreGameMenuGroups.All.foreach { group =>
      val directMatch = MenuTreeSearch.queryMatches(group.label, None, query)
      val groupNode = DefaultMutableTreeNode(MenuTreePayload.group(group.label))
      var groupVisibleCount = 0
      var groupHasSearchMatch = directMatch
      var groupTotalCount = 1

      group.topLevelMenuHexIds.foreach { parentId =>
        val label = TopLevelMenuIds.LabelByHex.getOrElse(parentId, parentId)
        val childDirectMatch = MenuTreeSearch.queryMatches(label, Some(parentId), query)
        groupHasSearchMatch = groupHasSearchMatch || childDirectMatch
        groupTotalCount += 1
        if MenuTreeSearch.allowsNode(
            query,
            childDirectMatch,
            hasDescendantMatch = false,
            ancestorSearchMatched = directMatch
          )
        then
          groupNode.add(
            DefaultMutableTreeNode(
              MenuTreePayload.parent(
                label,
                parentId,
                MenuTreeSearch.matchFor(query, childDirectMatch, hasDescendantMatch = false)
              )
            )
          )
          groupVisibleCount += 1
      }

      val groupVisible =
        MenuTreeSearch.allowsNode(
          query,
          directMatch,
          groupHasSearchMatch && !directMatch,
          ancestorSearchMatched = false
        ) && (query.isEmpty || directMatch || groupNode.getChildCount > 0)
      if groupVisible then
        groupNode.setUserObject(
          MenuTreePayload.group(
            group.label,
            MenuTreeSearch.matchFor(query, directMatch, groupHasSearchMatch && !directMatch)
          )
        )
        root.add(groupNode)
        visibleCount += groupVisibleCount + 1
      totalCount += groupTotalCount
    }

    Result(root, visibleCount, totalCount)
