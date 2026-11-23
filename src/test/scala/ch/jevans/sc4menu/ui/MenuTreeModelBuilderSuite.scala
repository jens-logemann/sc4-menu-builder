package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{PluginDirectoryCacheStats, PluginExemplarMetadataCacheStats}
import ch.jevans.sc4menu.config.{AppConfig, TreeFilterPreferences}
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, TgiIndex}
import ch.jevans.sc4menu.menu.{
  ButtonIconResolution,
  ButtonResourceResolution,
  CoreMenuIconResolution,
  LocatedSubmenuButton,
  MenuAssignmentIndex,
  MenuButtonDraftIndex,
  MenuButtonRef,
  MenuEditDraft,
  MenuEntryRef,
  MenuTreeEntryCounts,
  MenuTreeEntrySummary,
  MenuTopology,
  OrphanedMenuEntry,
  PatchTargetReference,
  PatchedItemKind,
  SubmenuButtonDefinition
}
import ch.jevans.sc4menu.model.{Hex, ItemButtonClass, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.scan.PluginScanResult
import ch.jevans.sc4menu.ui.{CanonicalMenuScope, ManagedTreeFilterScope, MenuTreeModelBuilder, MenuTreePayload, SearchTextQuery}
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginMenuMetadataAnalysis, PluginMenuMetadataSource}

import java.nio.file.Path
import javax.swing.tree.DefaultMutableTreeNode
import scala.concurrent.duration.Duration

class MenuTreeModelBuilderSuite extends munit.FunSuite:
  test("keeps pinned empty submenu buttons visible when empty-node filters are enabled") {
    val button = submenuButton(0x0f00ba11, Hex.u32(TopLevelMenuIds.Flora))
    val input = MenuTreeModelBuilder.Input(
      value = snapshot(),
      filters = TreeFilterPreferences(hideNodesWithoutEntries = true, hideNodesWithoutInstalledEntries = true),
      entrySummary = Some(ch.jevans.sc4menu.menu.MenuTreeEntrySummary.Empty),
      query = SearchTextQuery.Empty,
      buttonLabels = Map(button.definition.entryTgi -> "Fresh Button"),
      buttonChildrenByParentId = Map(Hex.u32(TopLevelMenuIds.Flora) -> Vector(button)),
      pinnedParentIds = Set(button.id.get)
    )

    val unpinned = MenuTreeModelBuilder.build(input.copy(pinnedParentIds = Set.empty))
    val pinned = MenuTreeModelBuilder.build(input)

    assert(!parentIds(unpinned.root).contains(button.id.get))
    assert(parentIds(pinned.root).contains(button.id.get))
  }

  test("managed-only tree filter keeps managed nodes and their parents") {
    val managed = submenuButton(0x0f00ba11, Hex.u32(TopLevelMenuIds.Flora))
    val unmanaged = submenuButton(0x0f00ba12, Hex.u32(TopLevelMenuIds.Flora))
    val result = MenuTreeModelBuilder.build(
      MenuTreeModelBuilder.Input(
        value = snapshot(),
        filters = TreeFilterPreferences(
          hideNodesWithoutEntries = false,
          hideNodesWithoutInstalledEntries = false,
          showManagedOnly = true
        ),
        entrySummary = Some(ch.jevans.sc4menu.menu.MenuTreeEntrySummary.Empty),
        query = SearchTextQuery.Empty,
        buttonLabels = Map(
          managed.definition.entryTgi -> "Managed Button",
          unmanaged.definition.entryTgi -> "Plain Button"
        ),
        buttonChildrenByParentId = Map(Hex.u32(TopLevelMenuIds.Flora) -> Vector(managed, unmanaged)),
        managedParentIds = managed.id.toSet
      )
    )
    val ids = parentIds(result.root)

    assert(ids.contains(Hex.u32(TopLevelMenuIds.Flora)))
    assert(ids.contains(managed.id.get))
    assert(!ids.contains(unmanaged.id.get))
  }

  test("canonical tree filter keeps canonical nodes and their parents") {
    val canonical = submenuButton(0x0f00ba21, Hex.u32(TopLevelMenuIds.Flora))
    val nonCanonical = submenuButton(0x0f00ba22, Hex.u32(TopLevelMenuIds.Flora))
    val result = MenuTreeModelBuilder.build(
      MenuTreeModelBuilder.Input(
        value = snapshot(),
        filters = TreeFilterPreferences(
          hideNodesWithoutEntries = false,
          hideNodesWithoutInstalledEntries = false,
          showCanonicalOnly = true
        ),
        entrySummary = Some(ch.jevans.sc4menu.menu.MenuTreeEntrySummary.Empty),
        query = SearchTextQuery.Empty,
        buttonLabels = Map(
          canonical.definition.entryTgi -> "Canonical Button",
          nonCanonical.definition.entryTgi -> "Plain Button"
        ),
        buttonChildrenByParentId = Map(Hex.u32(TopLevelMenuIds.Flora) -> Vector(canonical, nonCanonical)),
        canonicalParentIds = Set(Hex.u32(TopLevelMenuIds.Flora), canonical.id.get)
      )
    )
    val ids = parentIds(result.root)

    assert(ids.contains(Hex.u32(TopLevelMenuIds.Flora)))
    assert(ids.contains(canonical.id.get))
    assert(!ids.contains(nonCanonical.id.get))
  }

  test("canonical tree filter can also keep non-canonical menus with installed entries") {
    val canonical = submenuButton(0x0f00ba23, Hex.u32(TopLevelMenuIds.Flora))
    val installed = submenuButton(0x0f00ba24, Hex.u32(TopLevelMenuIds.Flora))
    val notInstalled = submenuButton(0x0f00ba25, Hex.u32(TopLevelMenuIds.Flora))
    val result = MenuTreeModelBuilder.build(
      MenuTreeModelBuilder.Input(
        value = snapshot(),
        filters = TreeFilterPreferences(
          hideNodesWithoutEntries = false,
          hideNodesWithoutInstalledEntries = false,
          showCanonicalOnly = true,
          showMenusWithInstalledEntries = true
        ),
        entrySummary = Some(
          MenuTreeEntrySummary(
            Map(
              installed.id.get -> MenuTreeEntryCounts(totalEntries = 3, installedEntries = 2),
              notInstalled.id.get -> MenuTreeEntryCounts(totalEntries = 4, installedEntries = 0)
            )
          )
        ),
        query = SearchTextQuery.Empty,
        buttonLabels = Map(
          canonical.definition.entryTgi -> "Canonical Button",
          installed.definition.entryTgi -> "Installed Button",
          notInstalled.definition.entryTgi -> "Not Installed Button"
        ),
        buttonChildrenByParentId = Map(Hex.u32(TopLevelMenuIds.Flora) -> Vector(canonical, installed, notInstalled)),
        canonicalParentIds = Set(Hex.u32(TopLevelMenuIds.Flora), canonical.id.get)
      )
    )
    val ids = parentIds(result.root)

    assert(ids.contains(canonical.id.get))
    assert(ids.contains(installed.id.get))
    assert(!ids.contains(notInstalled.id.get))
  }

  test("canonical tree filter keeps managed moved buttons before installed-entry counts reload") {
    val flora = Hex.u32(TopLevelMenuIds.Flora)
    val source = submenuButton(0x0f00ca01, flora)
    val target = submenuButton(0x0f00ca02, flora)
    val canonicalSibling = submenuButton(0x0f00ca03, flora)
    val moved = submenuButton(0x0f00ca04, source.id.get)
    val topology = topologyFor(Vector(source, target, canonicalSibling, moved))
    val draft =
      MenuEditDraft(MenuAssignmentIndex.Empty)
        .moveButton(source.id.get, target.id.get, MenuButtonRef.from(moved))
    val buttonDraft = MenuButtonDraftIndex.fromDraft(topology, draft)
    val managedParentIds =
      ManagedTreeFilterScope.parentIds(
        draft,
        generatedButtons = Vector.empty,
        childrenByParentId = buttonDraft.childrenByParentId,
        buttonStates = Map.empty
      )
    val result = MenuTreeModelBuilder.build(
      MenuTreeModelBuilder.Input(
        value = snapshot(topology = topology),
        filters = TreeFilterPreferences(
          hideNodesWithoutEntries = false,
          hideNodesWithoutInstalledEntries = false,
          showCanonicalOnly = true,
          showMenusWithInstalledEntries = true
        ),
        entrySummary = Some(MenuTreeEntrySummary.Empty),
        query = SearchTextQuery.Empty,
        buttonLabels = Map(
          source.definition.entryTgi -> "Source",
          target.definition.entryTgi -> "Target",
          canonicalSibling.definition.entryTgi -> "Canonical Sibling",
          moved.definition.entryTgi -> "Moved"
        ),
        buttonChildrenByParentId = buttonDraft.childrenByParentId,
        managedParentIds = managedParentIds,
        canonicalParentIds = Set(flora, canonicalSibling.id.get) ++ managedParentIds
      )
    )
    val ids = parentIds(result.root)

    assert(managedParentIds.contains(moved.id.get))
    assert(ids.contains(target.id.get))
    assert(ids.contains(moved.id.get))
    assert(ids.contains(canonicalSibling.id.get))
  }

  test("default canonical filter keeps pending managed move source and target menus") {
    val flora = Hex.u32(TopLevelMenuIds.Flora)
    val source = submenuButton(0x0f00da01, flora)
    val target = submenuButton(0x0f00da02, flora)
    val topology = topologyFor(Vector(source, target))
    val entry = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0xe83e0437, 0x19620270), Some(ItemButtonClass.FloraItemInSubmenu.id))
    val draft =
      MenuEditDraft(MenuAssignmentIndex.Empty)
        .move(source.id.get, target.id.get, entry)
    val buttonDraft = MenuButtonDraftIndex.fromDraft(topology, draft)
    val broadManagedParentIds =
      ManagedTreeFilterScope.parentIds(
        draft,
        generatedButtons = Vector.empty,
        childrenByParentId = buttonDraft.childrenByParentId,
        buttonStates = Map.empty
      )
    val defaultManagedParentIds =
      ManagedTreeFilterScope.defaultVisibleParentIds(
        draft,
        generatedButtons = Vector.empty,
        childrenByParentId = buttonDraft.childrenByParentId,
        buttonStates = Map.empty
      )
    val value = snapshot(topology = topology)
    val result = MenuTreeModelBuilder.build(
      MenuTreeModelBuilder.Input(
        value = value,
        filters = TreeFilterPreferences.Default,
        entrySummary = Some(
          MenuTreeEntrySummary(
            Map(
              source.id.get -> MenuTreeEntryCounts(totalEntries = 1, installedEntries = 1),
              target.id.get -> MenuTreeEntryCounts(totalEntries = 1, installedEntries = 1)
            )
          )
        ),
        query = SearchTextQuery.Empty,
        buttonLabels = Map(source.definition.entryTgi -> "Source", target.definition.entryTgi -> "Target"),
        buttonChildrenByParentId = buttonDraft.childrenByParentId,
        managedParentIds = broadManagedParentIds,
        canonicalParentIds = CanonicalMenuScope.parentIds(value, defaultManagedParentIds)
      )
    )
    val ids = parentIds(result.root)

    assert(broadManagedParentIds.contains(source.id.get))
    assert(defaultManagedParentIds.contains(target.id.get))
    assert(!defaultManagedParentIds.contains(source.id.get))
    assert(ids.contains(source.id.get))
    assert(ids.contains(target.id.get))
  }

  test("default canonical filter does not keep unchanged siblings from a button reorder") {
    val highway = Hex.u32(TopLevelMenuIds.Highway)
    val unchangedFirst = submenuButton(0x80a1be83, highway)
    val changed = submenuButton(0x83e040bb, highway)
    val unchangedSecond = submenuButton(0xf2c9007c, highway)
    val topology = topologyFor(Vector(unchangedFirst, changed, unchangedSecond))
    val draft =
      MenuEditDraft(MenuAssignmentIndex.Empty)
        .reorderButtons(
          highway,
          Vector(unchangedFirst, changed, unchangedSecond).map(MenuButtonRef.from),
          changedButtons = Set(MenuButtonRef.from(changed)),
          orderValues = Vector(20481, -61184, 20484)
        )
    val buttonDraft = MenuButtonDraftIndex.fromDraft(topology, draft)
    val broadManagedParentIds =
      ManagedTreeFilterScope.parentIds(
        draft,
        generatedButtons = Vector.empty,
        childrenByParentId = buttonDraft.childrenByParentId,
        buttonStates = Map.empty
      )
    val defaultManagedParentIds =
      ManagedTreeFilterScope.defaultVisibleParentIds(
        draft,
        generatedButtons = Vector.empty,
        childrenByParentId = buttonDraft.childrenByParentId,
        buttonStates = Map.empty
      )
    val value = snapshot(topology = topology)
    val result = MenuTreeModelBuilder.build(
      MenuTreeModelBuilder.Input(
        value = value,
        filters = TreeFilterPreferences.Default,
        entrySummary = Some(MenuTreeEntrySummary.Empty),
        query = SearchTextQuery.Empty,
        buttonLabels = Map(
          unchangedFirst.definition.entryTgi -> "Unchanged Sound Barriers",
          changed.definition.entryTgi -> "Changed Highway Button",
          unchangedSecond.definition.entryTgi -> "Unchanged Lights"
        ),
        buttonChildrenByParentId = buttonDraft.childrenByParentId,
        managedParentIds = broadManagedParentIds,
        canonicalParentIds = CanonicalMenuScope.parentIds(value, defaultManagedParentIds)
      )
    )
    val ids = parentIds(result.root)

    assert(broadManagedParentIds.contains(highway))
    assert(broadManagedParentIds.contains(changed.id.get))
    assert(!broadManagedParentIds.contains(unchangedFirst.id.get))
    assert(!broadManagedParentIds.contains(unchangedSecond.id.get))
    assert(ids.contains(highway))
    assert(ids.contains(changed.id.get))
    assert(!ids.contains(unchangedFirst.id.get))
    assert(!ids.contains(unchangedSecond.id.get))
  }

  test("default canonical filter keeps orphaned submenu buttons inspectable") {
    val orphan = submenuButton(0x0f00beef, "0xDEADBEEF")
    val topology =
      MenuTopology(
        buttons = Vector(orphan),
        childrenByParentId = Map.empty,
        duplicateButtonIds = Map.empty,
        orphanEntries = Vector(OrphanedMenuEntry(orphan, "0xDEADBEEF", Vector.empty)),
        availableParents = Vector.empty
      )
    val result = MenuTreeModelBuilder.build(
      MenuTreeModelBuilder.Input(
        value = snapshot(topology = topology),
        filters = TreeFilterPreferences.Default,
        entrySummary = Some(MenuTreeEntrySummary.Empty),
        query = SearchTextQuery.Empty,
        buttonLabels = Map(orphan.definition.entryTgi -> "Lost Button")
      )
    )
    val ids = parentIds(result.root)
    val orphanGroup = findNode(result.root) {
      case payload: MenuTreePayload => payload.expansionId.contains(MenuTreePayload.OrphanedExpansionId)
      case _                        => false
    }

    assert(ids.contains(orphan.id.get))
    assertEquals(orphanGroup.map(_.getChildCount), Some(1))
    assert(orphanGroup.exists(!_.isLeaf))
  }

  test("content parent filter keeps matching nodes and their parents") {
    val matching = submenuButton(0x0f00ba41, Hex.u32(TopLevelMenuIds.Flora))
    val unrelated = submenuButton(0x0f00ba42, Hex.u32(TopLevelMenuIds.Flora))
    val result = MenuTreeModelBuilder.build(
      MenuTreeModelBuilder.Input(
        value = snapshot(),
        filters = TreeFilterPreferences.Default,
        entrySummary = None,
        query = SearchTextQuery.Empty,
        buttonLabels = Map(
          matching.definition.entryTgi -> "Matching Button",
          unrelated.definition.entryTgi -> "Unrelated Button"
        ),
        buttonChildrenByParentId = Map(Hex.u32(TopLevelMenuIds.Flora) -> Vector(matching, unrelated)),
        contentParentIds = Some(matching.id.toSet)
      )
    )
    val ids = parentIds(result.root)

    assert(ids.contains(Hex.u32(TopLevelMenuIds.Flora)))
    assert(ids.contains(matching.id.get))
    assert(!ids.contains(unrelated.id.get))
  }

  test("canonical menu scope includes core, standard DLL, and managed parent IDs") {
    val standardDllButton = submenuButton(0x0f00ba31, Hex.u32(TopLevelMenuIds.Flora)).copy(
      relativePath = Path.of("150-mods/memo.submenus-dll.2.1.0.sc4pac/submenus.dat")
    )
    val userButton = submenuButton(0x0f00ba32, Hex.u32(TopLevelMenuIds.Flora)).copy(
      relativePath = Path.of("899-submenus/user/tree.dat")
    )
    val value =
      snapshot(
        topology = MenuTopology(
          buttons = Vector(standardDllButton, userButton),
          childrenByParentId = Map.empty,
          duplicateButtonIds = Map.empty,
          orphanEntries = Vector.empty,
          availableParents = Vector.empty
        )
      )
    val ids = CanonicalMenuScope.parentIds(value, managedParentIds = userButton.id.toSet)

    assert(ids.contains(Hex.u32(TopLevelMenuIds.Flora)))
    assert(ids.contains(standardDllButton.id.get))
    assert(ids.contains(userButton.id.get))
  }

  private def parentIds(root: DefaultMutableTreeNode): Set[String] =
    def loop(node: DefaultMutableTreeNode): Set[String] =
      val current =
        node.getUserObject match
          case payload: MenuTreePayload => payload.parentId.toSet
          case _                        => Set.empty[String]
      current ++ (0 until node.getChildCount).flatMap(index => loop(node.getChildAt(index).asInstanceOf[DefaultMutableTreeNode]))
    loop(root)

  private def findNode(root: DefaultMutableTreeNode)(matches: Any => Boolean): Option[DefaultMutableTreeNode] =
    if matches(root.getUserObject) then Some(root)
    else
      var index = 0
      while index < root.getChildCount do
        findNode(root.getChildAt(index).asInstanceOf[DefaultMutableTreeNode])(matches) match
          case found @ Some(_) => return found
          case None            => ()
        index += 1
      None

  private def submenuButton(id: Int, parentId: String): LocatedSubmenuButton =
    LocatedSubmenuButton(
      SubmenuButtonDefinition(
        entryTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, id),
        buttonId = Some(Hex.u32(id)),
        parentId = Some(parentId),
        buttonClass = Some(Hex.u32(ItemButtonClass.SubmenuButton.id)),
        order = Some(Hex.u32(0)),
        icon = Some(Hex.u32(id)),
        nameKey = None,
        descriptionKey = None
      ),
      Path.of("899-submenus/zz_sc4-menu-builder/sc4-menu-builder-patches.dat")
    )

  private def topologyFor(buttons: Vector[LocatedSubmenuButton]): MenuTopology =
    val children =
      buttons
        .flatMap(button => button.parentId.map(_ -> button))
        .groupBy(_._1)
        .view
        .mapValues(_.map(_._2))
        .toMap
    MenuTopology(
      buttons = buttons,
      childrenByParentId = children,
      duplicateButtonIds = Map.empty,
      orphanEntries = Vector.empty,
      availableParents = Vector.empty
    )

  private def snapshot(
      topology: MenuTopology = MenuTopology(Vector.empty, Map.empty, Map.empty, Vector.empty, Vector.empty),
  ): MenuBuilderSnapshot =
    val emptyIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty)
    val emptyScan = PluginScanResult(Vector.empty, Vector.empty)
    val metadata = PluginMenuMetadataAnalysis(
      pluginIndex = emptyIndex,
      pluginTgiIndex = TgiIndex.Empty,
      packageSnapshots = Vector.empty,
      menuPackageIndex = emptyIndex,
      menuTgiIndex = TgiIndex.Empty,
      submenuFacts = Vector.empty,
      floraCycleIndex = ch.jevans.sc4menu.menu.FloraCycleIndex.Empty,
      directoryStats = PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
      exemplarStats = PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0),
      diagnostics = Vector.empty,
      elapsed = Duration.Zero
    )
    MenuBuilderSnapshot(
      config = AppConfig.Default,
      coreGameScan = emptyScan,
      localeScan = emptyScan,
      coreMenuIconIndex = emptyIndex,
      coreMenuIcons = CoreMenuIconResolution(Map.empty, Map.empty, Vector.empty),
      pluginsScan = emptyScan,
      menuMetadataSource = PluginMenuMetadataSource.eager(metadata),
      submenuIndex = emptyIndex,
      submenuTgiIndex = TgiIndex.Empty,
      submenuFacts = Vector.empty,
      buttonTexts = ButtonResourceResolution(Vector.empty, Vector.empty),
      buttonIcons = ButtonIconResolution(Vector.empty, Vector.empty),
      assignmentIndex = MenuAssignmentIndex.Empty,
      canonicalTree = None,
      topology = topology,
      elapsed = Duration.Zero
    )
end MenuTreeModelBuilderSuite
