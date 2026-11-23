package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.TreeFilterPreferences
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.{LocatedSubmenuButton, MenuTreeEntrySummary, MenuTreeFilter}
import ch.jevans.sc4menu.model.{CoreGameMenuGroups, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

import java.util.concurrent.CancellationException
import javax.swing.tree.DefaultMutableTreeNode

object MenuTreeModelBuilder:
  final case class Input(
      value: MenuBuilderSnapshot,
      filters: TreeFilterPreferences,
      entrySummary: Option[MenuTreeEntrySummary],
      query: SearchTextQuery,
      buttonLabels: Map[TgiKey, String],
      buttonChildrenByParentId: Map[String, Vector[LocatedSubmenuButton]] = Map.empty,
      buttonStates: Map[TgiKey, MenuTreeButtonState] = Map.empty,
      pinnedParentIds: Set[String] = Set.empty,
      managedParentIds: Set[String] = Set.empty,
      canonicalParentIds: Set[String] = Set.empty,
      contentParentIds: Option[Set[String]] = None,
      isCancelled: () => Boolean = () => false
  )

  final case class Result(
      root: DefaultMutableTreeNode,
      visibleCount: Int,
      totalCount: Int
  )

  def build(input: Input): Result =
    cancelIfRequested(input)
    val root = DefaultMutableTreeNode(MenuTreePayload.root)
    var visibleCount = 0
    var totalCount = 0

    CoreGameMenuGroups.All.foreach { group =>
      cancelIfRequested(input)
      val directMatch = MenuTreeSearch.queryMatches(group.label, None, input.query)
      val groupNode = DefaultMutableTreeNode(MenuTreePayload.group(group.label))
      var groupVisibleCount = 0
      var groupTotalCount = 1
      var groupHasSearchMatch = directMatch
      group.topLevelMenuHexIds.foreach { parentId =>
        cancelIfRequested(input)
        val label = TopLevelMenuIds.LabelByHex.getOrElse(parentId, parentId)
        val child = buildParentNode(
          input,
          label,
          parentId,
          sourceButton = None,
          Set(parentId),
          ancestorSearchMatched = directMatch
        )
        groupTotalCount += child.totalCount
        groupHasSearchMatch = groupHasSearchMatch || child.hasSearchMatch
        if child.visible then
          groupNode.add(child.node)
          groupVisibleCount += child.visibleCount
      }
      val groupVisible =
        groupNode.getChildCount > 0 ||
          (!isFiltering(input) &&
            MenuTreeSearch.allowsNode(input.query, directMatch, groupHasSearchMatch, ancestorSearchMatched = false))
      if groupVisible then
        groupNode.setUserObject(
          MenuTreePayload.group(
            group.label,
            MenuTreeSearch.matchFor(input.query, directMatch, groupHasSearchMatch && !directMatch)
          )
        )
        root.add(groupNode)
        visibleCount += groupVisibleCount + 1
      totalCount += groupTotalCount
    }

    val orphanBuilds =
      input.value.topology.orphanEntries.map { orphan =>
        cancelIfRequested(input)
        val label = buttonLabel(input, orphan.button)
        val parentId = orphan.button.id
        val directMatch = MenuTreeSearch.queryMatches(label, parentId, input.query)
        val entryVisible = orphanVisible(input, parentId)
        val visible =
          entryVisible &&
            MenuTreeSearch.allowsNode(input.query, directMatch, hasDescendantMatch = false, ancestorSearchMatched = false)
        TreeNodeBuild(
          node = DefaultMutableTreeNode(
            MenuTreePayload.button(
              label,
              orphan.button,
              MenuTreeSearch.matchFor(input.query, directMatch, hasDescendantMatch = false),
              input.buttonStates.get(orphan.button.definition.entryTgi)
            )
          ),
          visible = visible,
          hasSearchMatch = directMatch,
          visibleCount = if visible then 1 else 0,
          totalCount = 1
        )
      }
    val visibleOrphans = orphanBuilds.filter(_.visible)
    val orphanTotal = orphanBuilds.map(_.totalCount).sum
    val orphanLabel = I18n.text("tree.orphaned")
    val orphanDirectMatch = MenuTreeSearch.queryMatches(orphanLabel, None, input.query)
    val orphanHasSearchMatch = orphanDirectMatch || orphanBuilds.exists(_.hasSearchMatch)
    if visibleOrphans.nonEmpty ||
        (!isFiltering(input) &&
          input.value.topology.orphanEntries.nonEmpty &&
            MenuTreeSearch.allowsNode(input.query, orphanDirectMatch, orphanHasSearchMatch, ancestorSearchMatched = false))
    then
      val orphanNode =
        DefaultMutableTreeNode(
          MenuTreePayload.group(
            I18n.text("tree.orphaned.count", visibleOrphans.size),
            MenuTreeSearch.matchFor(input.query, orphanDirectMatch, orphanHasSearchMatch && !orphanDirectMatch),
            expansionId = Some(MenuTreePayload.OrphanedExpansionId)
          )
        )
      visibleOrphans.foreach(build => orphanNode.add(build.node))
      root.add(orphanNode)
      visibleCount += visibleOrphans.map(_.visibleCount).sum + 1
    totalCount += orphanTotal + Option.when(input.value.topology.orphanEntries.nonEmpty)(1).getOrElse(0)

    Result(root, visibleCount, totalCount)

  private def orphanVisible(input: Input, parentId: Option[String]): Boolean =
    input.contentParentIds match
      case Some(parentIds) => parentId.exists(parentIds.contains)
      case None            => true

  private def buildParentNode(
      input: Input,
      label: String,
      parentId: String,
      sourceButton: Option[LocatedSubmenuButton],
      visited: Set[String],
      ancestorSearchMatched: Boolean
  ): TreeNodeBuild =
    cancelIfRequested(input)
    val directMatch = MenuTreeSearch.queryMatches(label, Some(parentId), input.query)
    val node =
      DefaultMutableTreeNode(
        treeNodePayload(
          label,
          parentId,
          sourceButton,
          TreeSearchMatch.None,
          sourceButton.flatMap(button => input.buttonStates.get(button.definition.entryTgi))
        )
      )
    var childVisibleCount = 0
    var childTotalCount = 0
    var hasDescendantMatch = false
    for button <- childrenOf(input, parentId) do
      cancelIfRequested(input)
      val label = buttonLabel(input, button)
      val child =
        button.id match
          case Some(childParentId) if !visited.contains(childParentId) =>
            buildParentNode(
              input,
              label,
              childParentId,
              sourceButton = Some(button),
              visited + childParentId,
              ancestorSearchMatched = ancestorSearchMatched || directMatch
            )
          case Some(childParentId) =>
            val childDirectMatch = MenuTreeSearch.queryMatches(label, Some(childParentId), input.query)
            val visible =
              keepTreeParent(input, childParentId, hasVisibleChildren = false) &&
                MenuTreeSearch.allowsNode(
                  input.query,
                  childDirectMatch,
                  hasDescendantMatch = false,
                  ancestorSearchMatched = ancestorSearchMatched || directMatch
                )
            TreeNodeBuild(
              node = DefaultMutableTreeNode(
                MenuTreePayload.button(
                  label,
                  button,
                  MenuTreeSearch.matchFor(input.query, childDirectMatch, hasDescendantMatch = false),
                  input.buttonStates.get(button.definition.entryTgi)
                )
              ),
              visible = visible,
              hasSearchMatch = childDirectMatch,
              visibleCount = if visible then 1 else 0,
              totalCount = 1
            )
          case None =>
            val childDirectMatch = MenuTreeSearch.queryMatches(label, None, input.query)
            val visible =
              !isFiltering(input) &&
                MenuTreeSearch.allowsNode(
                  input.query,
                  childDirectMatch,
                  hasDescendantMatch = false,
                  ancestorSearchMatched = ancestorSearchMatched || directMatch
                )
            TreeNodeBuild(
              node = DefaultMutableTreeNode(
                MenuTreePayload.button(
                  label,
                  button,
                  MenuTreeSearch.matchFor(input.query, childDirectMatch, hasDescendantMatch = false),
                  input.buttonStates.get(button.definition.entryTgi)
                )
              ),
              visible = visible,
              hasSearchMatch = childDirectMatch,
              visibleCount = if visible then 1 else 0,
              totalCount = 1
            )
      childTotalCount += child.totalCount
      hasDescendantMatch = hasDescendantMatch || child.hasSearchMatch
      if child.visible then
        node.add(child.node)
        childVisibleCount += child.visibleCount
    val entryVisible = keepTreeParent(input, parentId, node.getChildCount > 0)
    val searchVisible = MenuTreeSearch.allowsNode(input.query, directMatch, hasDescendantMatch, ancestorSearchMatched)
    val visible = entryVisible && searchVisible
    node.setUserObject(
      treeNodePayload(
        label,
        parentId,
        sourceButton,
        MenuTreeSearch.matchFor(input.query, directMatch, hasDescendantMatch),
        sourceButton.flatMap(button => input.buttonStates.get(button.definition.entryTgi))
      )
    )
    TreeNodeBuild(
      node = node,
      visible = visible,
      hasSearchMatch = directMatch || hasDescendantMatch,
      visibleCount = if visible then childVisibleCount + 1 else 0,
      totalCount = childTotalCount + 1
    )

  private def buttonLabel(input: Input, button: LocatedSubmenuButton): String =
    input.buttonLabels.getOrElse(button.definition.entryTgi, button.definition.displayId)

  private def childrenOf(input: Input, parentId: String): Vector[LocatedSubmenuButton] =
    input.buttonChildrenByParentId.getOrElse(parentId, input.value.topology.childrenOf(parentId))

  private def treeNodePayload(
      label: String,
      parentId: String,
      sourceButton: Option[LocatedSubmenuButton],
      searchMatch: TreeSearchMatch,
      buttonState: Option[MenuTreeButtonState]
  ): MenuTreePayload =
    sourceButton match
      case Some(button) => MenuTreePayload.button(label, button, searchMatch, buttonState)
      case None         => MenuTreePayload.parent(label, parentId, searchMatch)

  private def keepTreeParent(input: Input, parentId: String, hasVisibleChildren: Boolean): Boolean =
    input.contentParentIds match
      case Some(parentIds) => hasVisibleChildren || parentIds.contains(parentId)
      case None if input.filters.showCanonicalOnly =>
        hasVisibleChildren ||
          input.canonicalParentIds.contains(parentId) ||
          (input.filters.showMenusWithInstalledEntries && input.entrySummary.exists(_.countsFor(parentId).hasInstalledEntries))
      case None if input.filters.showManagedOnly =>
        hasVisibleChildren || input.managedParentIds.contains(parentId)
      case None =>
        input.pinnedParentIds.contains(parentId) ||
          MenuTreeFilter.keepParent(parentId, hasVisibleChildren, input.filters, input.entrySummary)

  private def isFiltering(input: Input): Boolean =
    input.contentParentIds.nonEmpty || MenuTreeFilter.isFiltering(input.filters)

  private def cancelIfRequested(input: Input): Unit =
    if input.isCancelled() then throw new CancellationException("Menu tree model build cancelled")

  private final case class TreeNodeBuild(
      node: DefaultMutableTreeNode,
      visible: Boolean,
      hasSearchMatch: Boolean,
      visibleCount: Int,
      totalCount: Int
  )
