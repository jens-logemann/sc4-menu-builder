package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.menu.{
  CoreMenuIconResolution,
  EntryDisplay,
  EntryDisplayKey,
  EntryDisplayResolution,
  FloraCycleIndex,
  LocatedSubmenuButton,
  MenuTopology,
  NativeBuildingOrdering,
  NativeFloraOrdering,
  PatchAssignment,
  PatchTargetReference,
  PatchTargetResolution,
  PatchedItemKind,
  ResolvedPatchTarget,
  SubmenuButtonDefinition
}
import ch.jevans.sc4menu.model.{CoreGameMenuGroups, Hex, ResourceKind, Sc4SubmenuProperties, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.resource.DisplayResourceBinding
import ch.jevans.sc4menu.ui.{
  EntryTableRow,
  IconBuilderSource,
  IconBuilderSourceContext,
  IconBuilderSourceFilter,
  IconBuilderSourceFilterPreference,
  IconBuilderSourceFilterState,
  IconBuilderSourceIndex,
  IconBuilderSourceRefresh,
  IconBuilderSourceCatalog,
  IconBuilderSourceKind,
  TargetAnalysisResult
}

import java.nio.file.Path
import scala.concurrent.duration.Duration

class IconBuilderSourceSuite extends munit.FunSuite:
  test("entry icon sources use resolved display icons and skip unresolved rows") {
    val icon = image(1, bytes = Array[Byte](1, 2, 3))
    val rows =
      Vector(
        row("Shop", icon = Some(icon)),
        row("No Icon", icon = None),
        row("Empty Icon", icon = Some(image(2, bytes = Array.emptyByteArray)))
      )

    val sources = IconBuilderSource.fromRows(rows)

    assertEquals(sources.map(_.label), Vector("Shop"))
    assertEquals(sources.head.detail, "Menu entry · Commercial · Building")
    assertEquals(sources.head.icon, icon)
    assertEquals(sources.head.kind, IconBuilderSourceKind.Entry)
    assertEquals(sources.head.menuIds, Set("0x12345678"))
  }

  test("entry icon sources deduplicate repeated menu rows for the same entry icon") {
    val icon = image(1, bytes = Array[Byte](1, 2, 3))
    val duplicate = row("Shop", icon = Some(icon))

    val sources = IconBuilderSource.fromRows(Vector(duplicate, duplicate.copy(menuLabel = "Other Menu")))

    assertEquals(sources.size, 1)
  }

  test("same-menu icon sources deduplicate resolved rows and unresolved display sources") {
    val menuId = "0x34E40B3D"
    val target = TgiKey(TgiKey.ExemplarType, 0xAD4BA465, 0x0FA34506)
    val icon = image(91)
    val entryRow =
      row("SimGoober Lidl", icon = Some(icon), sourcePath = Some(Path.of("mods", "simgoober", "lidl.dat")))
        .copy(parentId = menuId, targetTgi = target)
    val displayKey = EntryDisplayKey(PatchedItemKind.Building, target)
    val analysis =
      TargetAnalysisResult(
        parentId = Some(menuId),
        resolution = PatchTargetResolution(
          Vector(
            ResolvedPatchTarget(
              patchTgi = TgiKey(TgiKey.CohortType, 0x33333333, 0x44444444),
              assignment = PatchAssignment(menuId, PatchedItemKind.Building, None, Sc4SubmenuProperties.BuildingSubmenus),
              target = PatchTargetReference(target.gid, target.iid),
              overrideChain = None
            )
          ),
          Vector.empty
        ),
        entryDisplays = EntryDisplayResolution(
          Map(
            displayKey -> EntryDisplay(
              key = displayKey,
              name = None,
              description = None,
              icon = Some(icon),
              itemOrder = None,
              plopCost = None,
              worth = None,
              catalogLotSize = None,
              sourcePath = Some(Path.of("mods", "simgoober", "lidl.dat")),
              sourceLoadOrder = None,
              binding = DisplayResourceBinding(target),
              blocked = false,
              installed = true
            )
          ),
          Vector.empty
        ),
        vanillaEntries = ch.jevans.sc4menu.menu.VanillaMenuEntryIndex.Empty,
        suppressedVanillaEntries = ch.jevans.sc4menu.menu.VanillaMenuEntryIndex.Empty,
        floraCycleIndex = FloraCycleIndex.Empty,
        nativeBuildingOrdering = NativeBuildingOrdering(0, 0),
        nativeFloraOrdering = NativeFloraOrdering.Empty,
        diagnostics = Vector.empty,
        elapsed = Duration.Zero,
        message = "",
        complete = true
      )

    val sources =
      IconBuilderSourceCatalog.allSources(
        rows = Vector(entryRow),
        analyses = Vector(analysis),
        coreMenuIcons = CoreMenuIconResolution(Map.empty, Map.empty, Vector.empty),
        buttons = Vector.empty,
        childrenByParentId = Map.empty,
        buttonLabel = _ => "",
        buttonIcon = _ => None
      )
    val result =
      IconBuilderSourceIndex(sources)
        .filter("", IconBuilderSourceFilterState(Set(IconBuilderSourceFilter.EntriesInMenu)), IconBuilderSourceContext(menuId = Some(menuId)))

    assertEquals(result.totalSourceCount, 1)
    assertEquals(result.filterCounts.get(IconBuilderSourceFilter.EntriesInMenu), Some(1))
    assertEquals(result.sources.map(_.label), Vector("SimGoober Lidl"))
  }

  test("icon source search matches multiple words out of order") {
    val sources =
      Vector(
        IconBuilderSource(label = "SimGoober Lidl", detail = "Menu entry", icon = image(91)),
        IconBuilderSource(label = "SimGoober Aldi", detail = "Menu entry", icon = image(92))
      )
    val result =
      IconBuilderSourceIndex(sources)
        .filter("lidl simgoober", IconBuilderSourceFilterState(), IconBuilderSourceContext())

    assertEquals(result.sources.map(_.label), Vector("SimGoober Lidl"))
  }

  test("deduplicated icon sources retain menu memberships from later sources") {
    val icon = image(1, bytes = Array[Byte](1, 2, 3))
    val source =
      IconBuilderSource(
        label = "Shop",
        detail = "Menu entry",
        icon = icon,
        ownerTgi = Some(TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)),
        searchTerms = Vector("current"),
        kind = IconBuilderSourceKind.Entry,
        menuIds = Set("0x11111111"),
        sourcePath = Some(Path.of("mods", "shops", "shop.dat"))
      )

    val sources =
      IconBuilderSource.unique(
        Vector(source, source.copy(menuIds = Set("0x22222222"), searchTerms = Vector("global")))
      )

    assertEquals(sources.size, 1)
    assertEquals(sources.head.menuIds, Set("0x11111111", "0x22222222"))
    assert(sources.head.searchText.contains("global"))
  }

  test("deduplicated owned icon sources prefer resolved names over technical fallback labels") {
    val owner = TgiKey(TgiKey.ExemplarType, 0xAD4BA465, 0x0FA34506)
    val unresolved =
      IconBuilderSource(
        label = owner.display,
        detail = "Menu entry",
        icon = image(92),
        ownerTgi = Some(owner),
        kind = IconBuilderSourceKind.Entry,
        menuIds = Set("0x11111111")
      )
    val resolved =
      unresolved.copy(
        label = "SimGoober Lidl",
        menuIds = Set("0x22222222"),
        searchTerms = Vector("resolved")
      )

    val sources = IconBuilderSource.unique(Vector(unresolved, resolved))

    assertEquals(sources.size, 1)
    assertEquals(sources.head.label, "SimGoober Lidl")
    assertEquals(sources.head.menuIds, Set("0x11111111", "0x22222222"))
    assert(sources.head.searchText.contains("resolved"))
  }

  test("deduplicated icon sources retain source paths from later sources") {
    val icon = image(1, bytes = Array[Byte](1, 2, 3))
    val owner = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val source =
      IconBuilderSource(
        label = "Shop",
        detail = "Menu entry",
        icon = icon,
        ownerTgi = Some(owner),
        kind = IconBuilderSourceKind.Entry,
        sourcePath = Some(Path.of("mods", "shops", "shop.dat"))
      )

    val sources =
      IconBuilderSource.unique(
        Vector(source, source.copy(sourcePath = Some(Path.of("mods", "shops", "shop-resources.dat"))))
      )
    val index = IconBuilderSourceIndex(sources)

    assertEquals(sources.size, 1)
    assertEquals(sources.head.allSourcePaths, Set(Path.of("mods", "shops", "shop.dat"), Path.of("mods", "shops", "shop-resources.dat")))
    assertEquals(
      index
        .filter(
          "",
          IconBuilderSourceFilterState(Set(IconBuilderSourceFilter.SameDat)),
          IconBuilderSourceContext(sourcePath = Some(Path.of("mods", "shops", "shop-resources.dat")))
        )
        .sources
        .map(_.label),
      Vector("Shop")
    )
  }

  test("menu filters match button ids case-insensitively") {
    val source = IconBuilderSource(
      label = "Shop",
      detail = "Menu entry",
      icon = image(41),
      kind = IconBuilderSourceKind.Entry,
      menuIds = Set("0x34e40b3d")
    )
    val index = IconBuilderSourceIndex(Vector(source))

    assertEquals(
      index
        .filter("", IconBuilderSourceFilterState(Set(IconBuilderSourceFilter.EntriesInMenu)), IconBuilderSourceContext(menuId = Some("0x34E40B3D")))
        .sources
        .map(_.label),
      Vector("Shop")
    )
  }

  test("menu button icon source context uses the button's own submenu id") {
    val button = locatedButton(0x1001, buttonId = "0x90000001", parentId = "0x00000010")
    val context = IconBuilderSourceContext.forMenuButton(button)

    assertEquals(context.menuId, Some("0x90000001"))
    assertEquals(context.sourcePath, Some(Path.of("menus", "0x90000001.dat")))
  }

  test("tree icon sources include main groups, top-level menus, and submenu buttons") {
    val floraParentId = Hex.u32(TopLevelMenuIds.Flora)
    val button = locatedButton(0x1001, buttonId = "0x90000001", parentId = floraParentId)
    val topology =
      MenuTopology(
        buttons = Vector(button),
        childrenByParentId = Map(floraParentId -> Vector(button)),
        duplicateButtonIds = Map.empty,
        orphanEntries = Vector.empty,
        availableParents = Vector.empty
      )
    val coreIcons =
      CoreMenuIconResolution(
        parentIcons = Map(floraParentId -> image(11)),
        groupIcons = Map(CoreGameMenuGroups.LandscapeTools.label -> image(10)),
        diagnostics = Vector.empty
      )

    val sources =
      IconBuilderSourceCatalog.treeSources(
        coreMenuIcons = coreIcons,
        buttons = topology.buttons,
        childrenByParentId = topology.childrenByParentId,
        buttonLabel = _ => "Trees",
        buttonIcon = _ => Some(image(12))
      )

    assert(sources.exists(source => source.label == "Landscape Tools" && source.detail == "Main menu group"))
    assert(sources.exists(source => source.label == "Flora" && source.detail == "Top-level menu · Landscape Tools"))
    assert(sources.exists(source => source.label == "Trees" && source.detail == "Menu button · Landscape Tools > Flora"))
    assert(sources.forall(_.kind == IconBuilderSourceKind.MenuTree))
    assert(sources.exists(source => source.label == "Trees" && source.menuIds.contains(floraParentId)))
  }

  test("source index filters by menu, kind, directory, dat, and canonical source") {
    val menuId = "0x12345678"
    val entrySource =
      IconBuilderSource.fromRows(
        Vector(row("Shop", icon = Some(image(21)), sourcePath = Some(Path.of("mods", "shops", "shop.dat"))))
      ).head
    val otherEntrySameFolder = IconBuilderSource(
      label = "Other Shop",
      detail = "Menu entry · Other Menu · Building",
      icon = image(24),
      kind = IconBuilderSourceKind.Entry,
      menuIds = Set("0xBBBBBBBB"),
      sourcePath = Some(Path.of("mods", "shops", "other-shop.dat"))
    )
    val menuSource = IconBuilderSource(
      label = "Shop Menu",
      detail = "Menu button · Commercial",
      icon = image(22),
      kind = IconBuilderSourceKind.MenuTree,
      menuIds = Set(menuId),
      sourcePath = Some(Path.of("mods", "shops", "Scoty shop menu.dat")),
      canonicalSourceIcon = true
    )
    val unrelated = IconBuilderSource(
      label = "Park Menu",
      detail = "Menu button · Parks",
      icon = image(23),
      kind = IconBuilderSourceKind.MenuTree,
      menuIds = Set("0x99999999"),
      sourcePath = Some(Path.of("mods", "parks", "park.dat"))
    )
    val index = IconBuilderSourceIndex(Vector(entrySource, otherEntrySameFolder, menuSource, unrelated))
    val context = IconBuilderSourceContext(menuId = Some(menuId), sourcePath = Some(Path.of("mods", "shops", "shop.dat")))

    def labels(filters: IconBuilderSourceFilter*): Vector[String] =
      index.filter("", IconBuilderSourceFilterState(filters.toSet), context).sources.map(_.label)

    assertEquals(labels(IconBuilderSourceFilter.SameMenu), Vector("Shop", "Shop Menu"))
    assertEquals(labels(IconBuilderSourceFilter.EntriesInMenu), Vector("Shop"))
    assertEquals(labels(IconBuilderSourceFilter.Entry), Vector("Shop", "Other Shop"))
    assertEquals(labels(IconBuilderSourceFilter.MenuTree), Vector("Shop Menu", "Park Menu"))
    assertEquals(labels(IconBuilderSourceFilter.SameDirectory), Vector("Shop", "Other Shop", "Shop Menu"))
    assertEquals(labels(IconBuilderSourceFilter.SameDat), Vector("Shop"))
    assertEquals(labels(IconBuilderSourceFilter.CanonicalSource), Vector("Shop Menu"))
    assertEquals(
      IconBuilderSourceIndex(Vector(entrySource, otherEntrySameFolder, menuSource, unrelated))
        .filter(
          "",
          IconBuilderSourceFilterState(Set(IconBuilderSourceFilter.SelectedEntries)),
          context.copy(selectedEntryOwners = Set(entrySource.ownerTgi.get))
        )
        .sources
        .map(_.label),
      Vector("Shop")
    )
    assertEquals(index.filter("scoty", IconBuilderSourceFilterState(), context).sources.map(_.label), Vector("Shop Menu"))
  }

  test("entry icon picker can prefer this-menu sources only when the menu has entries") {
    val menuId = "0x12345678"
    val menuIcon =
      IconBuilderSource(
        label = "Shop Menu",
        detail = "Menu button · Commercial",
        icon = image(42),
        kind = IconBuilderSourceKind.MenuTree,
        menuIds = Set(menuId)
      )
    val entryIcon = row("Shop", icon = Some(image(43))).copy(parentId = menuId)
    val preference =
      IconBuilderSourceFilterPreference(
        filter = IconBuilderSourceFilter.SameMenu,
        whenFilterHasSources = IconBuilderSourceFilter.EntriesInMenu
      )
    val context = IconBuilderSourceContext(menuId = Some(menuId))

    val menuOnlyIndex = IconBuilderSourceIndex(Vector(menuIcon))
    assertEquals(
      menuOnlyIndex.applyPreferredDefaultFilter(IconBuilderSourceFilterState(), context, preference).activeFilters,
      Set.empty[IconBuilderSourceFilter]
    )

    val menuWithEntryIndex = IconBuilderSourceIndex(IconBuilderSource.fromRows(Vector(entryIcon)) :+ menuIcon)
    assertEquals(
      menuWithEntryIndex.applyPreferredDefaultFilter(IconBuilderSourceFilterState(), context, preference).activeFilters,
      Set(IconBuilderSourceFilter.SameMenu)
    )
    assertEquals(
      menuWithEntryIndex
        .applyPreferredDefaultFilter(
          IconBuilderSourceFilterState(Set(IconBuilderSourceFilter.SelectedEntries)),
          context.copy(defaultFilters = Set(IconBuilderSourceFilter.SelectedEntries)),
          preference
        )
        .activeFilters,
      Set(IconBuilderSourceFilter.SelectedEntries, IconBuilderSourceFilter.SameMenu)
    )
    assertEquals(
      menuWithEntryIndex
        .filter("", IconBuilderSourceFilterState(Set(IconBuilderSourceFilter.SameMenu)), context)
        .sources
        .map(_.label),
      Vector("Shop", "Shop Menu")
    )
  }

  test("new button icon default can differ from cleared icon filters") {
    val menuId = "0x12345678"
    val menuIcon =
      IconBuilderSource(
        label = "Shop Menu",
        detail = "Menu button · Commercial",
        icon = image(42),
        kind = IconBuilderSourceKind.MenuTree,
        menuIds = Set(menuId)
      )
    val entryIcon = row("Shop", icon = Some(image(43))).copy(parentId = menuId)
    val otherEntryIcon = row("Park", icon = Some(image(44))).copy(parentId = "0x87654321")
    val index = IconBuilderSourceIndex(IconBuilderSource.fromRows(Vector(entryIcon, otherEntryIcon)) :+ menuIcon)
    val context =
      IconBuilderSourceContext(
        menuId = Some(menuId),
        defaultFilters = Set(IconBuilderSourceFilter.SelectedEntries)
      )
    val preference =
      IconBuilderSourceFilterPreference(
        filter = IconBuilderSourceFilter.SameMenu,
        whenFilterHasSources = IconBuilderSourceFilter.EntriesInMenu
      )
    val resetState =
      index.applyPreferredDefaultFilter(
        IconBuilderSourceFilterState(context.defaultFilters),
        context,
        preference
      )
    val clearState = IconBuilderSourceFilterState()

    assertEquals(resetState.activeFilters, Set(IconBuilderSourceFilter.SelectedEntries, IconBuilderSourceFilter.SameMenu))
    assertEquals(
      index.filter("", resetState, context).sources.map(_.label),
      Vector("Shop", "Shop Menu")
    )
    assertEquals(
      index.filter("", clearState, context).sources.map(_.label),
      Vector("Shop", "Park", "Shop Menu")
    )
  }

  test("icon picker contextual defaults show parent menu and shown entry results without all global icons") {
    val parentMenuId = "0x12345678"
    val otherMenuId = "0x87654321"
    val parentEntry =
      row("Parent Menu Shop", icon = Some(image(45)))
        .copy(parentId = parentMenuId, targetTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x11110001))
    val shownAllEntriesResult =
      row("Shown Search Result", icon = Some(image(46)))
        .copy(parentId = otherMenuId, targetTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x11110002))
    val unrelated =
      row("Unrelated Global Entry", icon = Some(image(47)))
        .copy(parentId = otherMenuId, targetTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x11110003))
    val index = IconBuilderSourceIndex(IconBuilderSource.fromRows(Vector(parentEntry, shownAllEntriesResult, unrelated)))
    val context =
      IconBuilderSourceContext(
        menuId = Some(parentMenuId),
        selectedEntryOwners = Set(shownAllEntriesResult.targetTgi),
        defaultFilters = Set(IconBuilderSourceFilter.EntriesInMenu, IconBuilderSourceFilter.SelectedEntries)
      )

    val defaultState = IconBuilderSourceFilterState(context.defaultFilters)

    assertEquals(
      index.filter("", defaultState, context).sources.map(_.label),
      Vector("Parent Menu Shop", "Shown Search Result")
    )
    assertEquals(
      index.filter("", IconBuilderSourceFilterState(), context).sources.map(_.label),
      Vector("Parent Menu Shop", "Shown Search Result", "Unrelated Global Entry")
    )
  }

  test("same folder and DAT filters consider every retained source package path") {
    val editedPath = Path.of("mods", "shops", "edited.dat")
    val sameFolderPath = Path.of("mods", "shops", "neighbor.dat")
    val retainedPath = Path.of("mods", "shops", "retained-resource.dat")
    val otherPath = Path.of("mods", "parks", "park.dat")
    val edited = IconBuilderSource(
      label = "Edited",
      detail = "Menu entry",
      icon = image(51),
      kind = IconBuilderSourceKind.Entry,
      sourcePath = Some(editedPath)
    )
    val neighbor = IconBuilderSource(
      label = "Neighbor",
      detail = "Menu entry",
      icon = image(52),
      kind = IconBuilderSourceKind.Entry,
      sourcePath = Some(sameFolderPath)
    )
    val retained = IconBuilderSource(
      label = "Retained",
      detail = "Menu entry",
      icon = image(53),
      kind = IconBuilderSourceKind.Entry,
      sourcePaths = Set(retainedPath)
    )
    val other = IconBuilderSource(
      label = "Other",
      detail = "Menu entry",
      icon = image(54),
      kind = IconBuilderSourceKind.Entry,
      sourcePath = Some(otherPath)
    )
    val index = IconBuilderSourceIndex(Vector(edited, neighbor, retained, other))

    assertEquals(
      index
        .filter("", IconBuilderSourceFilterState(Set(IconBuilderSourceFilter.SameDirectory)), IconBuilderSourceContext(sourcePath = Some(editedPath)))
        .sources
        .map(_.label),
      Vector("Edited", "Neighbor", "Retained")
    )
    assertEquals(
      index
        .filter("", IconBuilderSourceFilterState(Set(IconBuilderSourceFilter.SameDat)), IconBuilderSourceContext(sourcePath = Some(retainedPath)))
        .sources
        .map(_.label),
      Vector("Retained")
    )
  }

  test("same folder filter treats sc4pac package folders as source containers") {
    val editedPath = Path.of("mods", "simgoober.retailers-set.1.0.0.sc4pac", "Lots", "A", "edited.dat")
    val samePackagePath = Path.of("mods", "simgoober.retailers-set.1.0.0.sc4pac", "Lots", "B", "neighbor.dat")
    val differentPackagePath = Path.of("mods", "simgoober.hotels-set.1.0.0.sc4pac", "Lots", "A", "hotel.dat")
    val sameLeafPath = Path.of("mods", "simgoober.retailers-set.1.0.0.sc4pac", "Lots", "A", "second.dat")
    val sources = Vector(
      iconSource("Edited", 61, editedPath),
      iconSource("Same Package", 62, samePackagePath),
      iconSource("Same Leaf", 63, sameLeafPath),
      iconSource("Different Package", 64, differentPackagePath)
    )
    val index = IconBuilderSourceIndex(sources)

    assertEquals(
      index
        .filter("", IconBuilderSourceFilterState(Set(IconBuilderSourceFilter.SameDirectory)), IconBuilderSourceContext(sourcePath = Some(editedPath)))
        .sources
        .map(_.label),
      Vector("Edited", "Same Package", "Same Leaf")
    )
  }

  test("same folder sc4pac source containers preserve absolute path roots") {
    val editedPath = Path.of("/synthetic/Plugins/simgoober.retailers-set.1.0.0.sc4pac/Lots/A/edited.dat")
    val samePackagePath = Path.of("/synthetic/Plugins/simgoober.retailers-set.1.0.0.sc4pac/Lots/B/neighbor.dat")
    val differentRootPath = Path.of("/Other/Plugins/simgoober.retailers-set.1.0.0.sc4pac/Lots/B/other.dat")
    val index = IconBuilderSourceIndex(
      Vector(
        iconSource("Edited", 65, editedPath),
        iconSource("Same Package", 66, samePackagePath),
        iconSource("Different Root", 67, differentRootPath)
      )
    )

    assertEquals(
      index
        .filter("", IconBuilderSourceFilterState(Set(IconBuilderSourceFilter.SameDirectory)), IconBuilderSourceContext(sourcePath = Some(editedPath)))
        .sources
        .map(_.label),
      Vector("Edited", "Same Package")
    )
  }

  test("icon source filters are not offered when they only match the edited source") {
    val editedOwner = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val editedPath = Path.of("mods", "shops", "edited.dat")
    val edited =
      iconSource("Edited", 71, editedPath).copy(ownerTgi = Some(editedOwner), menuIds = Set("0x12345678"))
    val index = IconBuilderSourceIndex(Vector(edited))
    val context =
      IconBuilderSourceContext(
        menuId = Some("0x12345678"),
        sourcePath = Some(editedPath),
        currentOwnerTgi = Some(editedOwner)
      )

    assertEquals(index.offeredFilterCounts(context), Map.empty)
    assertEquals(index.pruneState(IconBuilderSourceFilterState(Set(IconBuilderSourceFilter.SameDat)), context).activeFilters, Set.empty)
  }

  test("icon source filters stay offered when there is another matching source") {
    val editedOwner = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val neighborOwner = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x33333333)
    val editedPath = Path.of("mods", "simgoober.retailers-set.1.0.0.sc4pac", "Lots", "A", "edited.dat")
    val neighborPath = Path.of("mods", "simgoober.retailers-set.1.0.0.sc4pac", "Lots", "B", "neighbor.dat")
    val sources =
      Vector(
        iconSource("Edited", 72, editedPath).copy(ownerTgi = Some(editedOwner)),
        iconSource("Neighbor", 73, neighborPath).copy(ownerTgi = Some(neighborOwner))
      )
    val index = IconBuilderSourceIndex(sources)
    val context = IconBuilderSourceContext(sourcePath = Some(editedPath), currentOwnerTgi = Some(editedOwner))

    assertEquals(index.offeredFilterCounts(context).get(IconBuilderSourceFilter.SameDirectory), Some(2))
    assertEquals(
      index
        .filter("", IconBuilderSourceFilterState(Set(IconBuilderSourceFilter.SameDirectory)), context)
        .sources
        .map(_.label),
      Vector("Edited", "Neighbor")
    )
  }

  test("icon source filters are offered normally when there is no edited-source identity") {
    val editedPath = Path.of("mods", "shops", "edited.dat")
    val index = IconBuilderSourceIndex(Vector(iconSource("Edited", 74, editedPath)))
    val context = IconBuilderSourceContext(sourcePath = Some(editedPath))

    assertEquals(index.offeredFilterCounts(context).get(IconBuilderSourceFilter.SameDat), Some(1))
  }

  test("source refresh signature changes when merged source metadata changes filters") {
    val basePath = Path.of("mods", "shops", "shop.dat")
    val source =
      iconSource("Shop", 81, basePath).copy(
        ownerTgi = Some(TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)),
        menuIds = Set("0x11111111")
      )
    val enriched =
      IconBuilderSource.unique(
        Vector(
          source,
          source.copy(
            menuIds = Set("0x22222222"),
            sourcePath = Some(Path.of("mods", "shops", "shop-resources.dat")),
            searchTerms = Vector("global")
          )
        )
      )

    assertNotEquals(IconBuilderSourceRefresh.signature(Vector(source)), IconBuilderSourceRefresh.signature(enriched))
  }

  test("source refresh signature changes when icon source label is hydrated") {
    val owner = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val fallback = iconSource(owner.display, 83, Path.of("mods", "shops", "shop.dat")).copy(ownerTgi = Some(owner))
    val resolved = fallback.copy(label = "Resolved Shop")

    assertNotEquals(IconBuilderSourceRefresh.signature(Vector(fallback)), IconBuilderSourceRefresh.signature(Vector(resolved)))
    assertEquals(IconBuilderSource.identityKey(fallback), IconBuilderSource.identityKey(resolved))
  }

  test("source refresh signature changes when icon image metadata is hydrated") {
    val owner = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x44444444)
    val source = iconSource("Shop", 84, Path.of("mods", "shops", "shop.dat")).copy(ownerTgi = Some(owner))
    val updated = source.copy(icon = source.icon.copy(width = Some(44), height = Some(44), bytes = Array[Byte](1, 2, 3, 4)))

    assertNotEquals(IconBuilderSourceRefresh.signature(Vector(source)), IconBuilderSourceRefresh.signature(Vector(updated)))
    assertEquals(IconBuilderSource.identityKey(source), IconBuilderSource.identityKey(updated))
  }

  test("source refresh signature stays stable for equivalent deduplicated sources") {
    val source =
      iconSource("Shop", 82, Path.of("mods", "shops", "shop.dat")).copy(
        ownerTgi = Some(TgiKey(TgiKey.ExemplarType, 0x11111111, 0x33333333)),
        menuIds = Set("0x11111111")
      )

    assertEquals(
      IconBuilderSourceRefresh.signature(IconBuilderSource.unique(Vector(source))),
      IconBuilderSourceRefresh.signature(IconBuilderSource.unique(Vector(source, source)))
    )
  }

  test("all-scope entry display sources preserve per-entry menu membership") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val menuId = "0x12345678"
    val displayKey = EntryDisplayKey(PatchedItemKind.Building, target)
    val analysis =
      TargetAnalysisResult(
        parentId = None,
        resolution = PatchTargetResolution(
          Vector(
            ResolvedPatchTarget(
              patchTgi = TgiKey(TgiKey.CohortType, 0x33333333, 0x44444444),
              assignment = PatchAssignment(menuId, PatchedItemKind.Building, None, Sc4SubmenuProperties.BuildingSubmenus),
              target = PatchTargetReference(target.gid, target.iid),
              overrideChain = None
            )
          ),
          Vector.empty
        ),
        entryDisplays = EntryDisplayResolution(
          Map(
            displayKey -> EntryDisplay(
              key = displayKey,
              name = Some("Shop"),
              description = None,
              icon = Some(image(31)),
              itemOrder = None,
              plopCost = None,
              worth = None,
              catalogLotSize = None,
              sourcePath = Some(Path.of("mods", "shops", "shop.dat")),
              sourceLoadOrder = None,
              binding = DisplayResourceBinding(target),
              blocked = false,
              installed = true
            )
          ),
          Vector.empty
        ),
        vanillaEntries = ch.jevans.sc4menu.menu.VanillaMenuEntryIndex.Empty,
        suppressedVanillaEntries = ch.jevans.sc4menu.menu.VanillaMenuEntryIndex.Empty,
        floraCycleIndex = FloraCycleIndex.Empty,
        nativeBuildingOrdering = NativeBuildingOrdering(0, 0),
        nativeFloraOrdering = NativeFloraOrdering.Empty,
        diagnostics = Vector.empty,
        elapsed = Duration.Zero,
        message = "",
        complete = true
      )

    val sources = IconBuilderSourceCatalog.entryDisplaySources(Vector(analysis))

    assertEquals(sources.map(_.label), Vector("Shop"))
    assertEquals(sources.head.menuIds, Set(menuId))
    assertEquals(
      IconBuilderSourceIndex(sources)
        .filter("", IconBuilderSourceFilterState(Set(IconBuilderSourceFilter.EntriesInMenu)), IconBuilderSourceContext(menuId = Some(menuId)))
        .sources
        .map(_.label),
      Vector("Shop")
    )
  }

  private def row(label: String, icon: Option[ImageResourceSnapshot], sourcePath: Option[Path] = None): EntryTableRow =
    EntryTableRow(
      entryLabel = label,
      description = None,
      icon = icon,
      itemOrder = None,
      installed = Some(true),
      menuLabel = "Commercial",
      parentId = "0x12345678",
      targetTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, label.hashCode),
      itemKind = PatchedItemKind.Building,
      kindLabel = "Building",
      sourceLabel = "submenu patch",
      sourcePath = sourcePath,
      overwritten = false,
      blocked = false,
      sourceLoadOrder = None,
      patchSourceOrder = None,
      nativeTieOrder = None,
      plopCost = None,
      worth = None,
      catalogLotSize = None,
      patchAssignment = None,
      vanillaEntry = None
    )

  private def iconSource(label: String, iconId: Int, sourcePath: Path): IconBuilderSource =
    IconBuilderSource(
      label = label,
      detail = "Menu entry",
      icon = image(iconId),
      kind = IconBuilderSourceKind.Entry,
      sourcePath = Some(sourcePath)
    )

  private def locatedButton(id: Int, buttonId: String, parentId: String): LocatedSubmenuButton =
    LocatedSubmenuButton(
      SubmenuButtonDefinition(
        entryTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, id),
        buttonId = Some(buttonId),
        parentId = Some(parentId),
        buttonClass = None,
        order = None,
        icon = None,
        nameKey = None,
        descriptionKey = None
      ),
      Path.of("menus", s"$buttonId.dat")
    )

  private def image(instanceId: Int, bytes: Array[Byte] = Array[Byte](1, 2, 3)): ImageResourceSnapshot =
    ImageResourceSnapshot(
      entryTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, instanceId),
      kind = ResourceKind.PngImage,
      byteSize = bytes.length,
      width = Some(176),
      height = Some(44),
      bytes = bytes
    )
end IconBuilderSourceSuite
