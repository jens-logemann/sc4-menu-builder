package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedGeneratedEntryAlias
import ch.jevans.sc4menu.menu.{
  GeneratedEntryAlias,
  GeneratedEntryAliasSpec,
  LocatedSubmenuButton,
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuEntryAssignment,
  MenuEntryRef,
  PatchTargetReference,
  PatchedItemKind,
  SubmenuButtonDefinition,
  VanillaMenuEntry,
  VanillaMenuEntryIndex,
  VanillaMenuPlacement,
  VanillaMenuPlacementSource
}
import ch.jevans.sc4menu.model.{Hex, Sc4SubmenuProperties, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.scan.PluginFileState
import ch.jevans.sc4menu.ui.{EntryMenuRelationshipIndex, MenuPathLabelIndex}

import java.nio.file.Path

class EntryMenuRelationshipSuite extends munit.FunSuite:
  test("menu path index resolves full paths through core and submenu parents") {
    val trees = button("Trees", "0x10000001", Hex.u32(TopLevelMenuIds.Flora))
    val simfox = button("SimFox Trees", "0x10000002", "0x10000001")
    val paths =
      MenuPathLabelIndex.build(
        buttons = Vector(trees, simfox),
        childrenByParentId = Map(
          Hex.u32(TopLevelMenuIds.Flora) -> Vector(trees),
          "0x10000001" -> Vector(simfox)
        ),
        buttonLabel = _.definition.icon.getOrElse(""),
        fallbackLabel = identity
      )

    assertEquals(paths.pathText("0x10000002"), "Landscape Tools > Flora > Trees > SimFox Trees")
  }

  test("entry relationship summarizes multiple menu locations and generated aliases") {
    val entry = MenuEntryRef(
      PatchedItemKind.Flora,
      PatchTargetReference(0xe83e0437, 0x19620270),
      Some(4)
    )
    val target = entry.targetTgi
    val trees = button("Trees", "0x10000001", Hex.u32(TopLevelMenuIds.Flora))
    val simfox = button("SimFox Trees", "0x10000002", "0x10000001")
    val evergreen = button("mmp Evergreen Trees", "0x10000003", "0x10000001")
    val paths =
      MenuPathLabelIndex.build(
        buttons = Vector(trees, simfox, evergreen),
        childrenByParentId = Map(
          Hex.u32(TopLevelMenuIds.Flora) -> Vector(trees),
          "0x10000001" -> Vector(simfox, evergreen)
        ),
        buttonLabel = _.definition.icon.getOrElse(""),
        fallbackLabel = identity
      )
    val draft =
      MenuEditDraft(
        MenuAssignmentIndex(
          assignments = Vector(
            assignment("0x10000002", entry),
            assignment("0x10000003", entry)
          ),
          invalidAssignments = Vector.empty
        )
      )
    val alias =
      ManagedGeneratedEntryAlias(
        "alias-1",
        GeneratedEntryAlias(
          TgiKey(TgiKey.ExemplarType, target.gid, 0x22222222),
          GeneratedEntryAliasSpec(
            sourceEntry = entry,
            sourceFile = Path.of("Plugins", "trees.dat"),
            targetParentId = 0x10000003,
            itemOrder = None,
            labelHint = "Broadleaf Tree Alias"
          )
        )
      )
    val relationship =
      EntryMenuRelationshipIndex
        .build(draft, implicitEntries = None, generatedAliases = Vector(alias), paths)
        .relationshipFor(entry)

    assertEquals(
      relationship.menuPaths,
      Vector(
        "Landscape Tools > Flora > Trees > SimFox Trees",
        "Landscape Tools > Flora > Trees > mmp Evergreen Trees"
      )
    )
    assertEquals(
      relationship.menuLocations.map(location => location.parentId -> location.menuPath),
      Vector(
        "0x10000002" -> "Landscape Tools > Flora > Trees > SimFox Trees",
        "0x10000003" -> "Landscape Tools > Flora > Trees > mmp Evergreen Trees"
      )
    )
    assertEquals(
      relationship.aliases.map(_.displayText),
      Vector("Broadleaf Tree Alias -> Landscape Tools > Flora > Trees > mmp Evergreen Trees")
    )
    assert(relationship.detailLines.contains("All Menu Locations"))
    assertEquals(
      relationship.tooltipLists,
      Vector(
        "All Menu Locations" -> Vector(
          "Landscape Tools > Flora > Trees > SimFox Trees",
          "Landscape Tools > Flora > Trees > mmp Evergreen Trees"
        )
      )
    )
    assert(!relationship.tooltipFacts.exists(_._1 == "All Menu Locations"))
    assert(relationship.tooltipFacts.exists { case (label, value) =>
      label == "Aliases" && value == "Broadleaf Tree Alias -> Landscape Tools > Flora > Trees > mmp Evergreen Trees"
    })
  }

  test("entry relationship marks unresolved menu IDs as non-selectable") {
    val entry = MenuEntryRef(
      PatchedItemKind.Building,
      PatchTargetReference(0x11111111, 0x22222222),
      Some(8)
    )
    val knownMenu = button("Known Parks", "0x10000001", Hex.u32(TopLevelMenuIds.Park))
    val paths =
      MenuPathLabelIndex.build(
        buttons = Vector(knownMenu),
        childrenByParentId = Map(Hex.u32(TopLevelMenuIds.Park) -> Vector(knownMenu)),
        buttonLabel = _.definition.icon.getOrElse(""),
        fallbackLabel = identity
      )
    val unresolvedParentId = "0x4A38D8D4"
    val draft =
      MenuEditDraft(
        MenuAssignmentIndex(
          assignments = Vector(
            assignment("0x10000001", entry),
            assignment(unresolvedParentId, entry)
          ),
          invalidAssignments = Vector.empty
        )
      )

    val relationship =
      EntryMenuRelationshipIndex
        .build(draft, implicitEntries = None, generatedAliases = Vector.empty, paths)
        .relationshipFor(entry)

    assertEquals(paths.hasPath("0x10000001"), true)
    assertEquals(paths.hasPath(unresolvedParentId), false)
    assertEquals(
      relationship.menuLocations.map(location => location.parentId -> location.selectable),
      Vector(
        "0x10000001" -> true,
        unresolvedParentId -> false
      )
    )
    assertEquals(
      relationship.menuLocations.filter(_.selectable).map(_.menuPath),
      Vector("Civic Tools > Park > Known Parks")
    )
    assertEquals(relationship.menuPaths, Vector("Civic Tools > Park > Known Parks"))
    assert(!relationship.detailLines.exists(_.contains(unresolvedParentId)))
    assert(!relationship.tooltipFacts.exists { case (_, value) => value.contains(unresolvedParentId) })
    assert(!relationship.tooltipLists.exists { case (_, values) => values.exists(_.contains(unresolvedParentId)) })
  }

  test("entry relationship suppresses implicit menus when an explicit relationship owns the entry") {
    val entry = MenuEntryRef(
      PatchedItemKind.Building,
      PatchTargetReference(0x11111111, 0x22222222),
      Some(8)
    )
    val implicitMenu = button("Implicit Fire Menu", "0x10000001", Hex.u32(TopLevelMenuIds.Fire))
    val explicitMenu = button("Custom Fire Menu", "0x10000002", Hex.u32(TopLevelMenuIds.Fire))
    val paths =
      MenuPathLabelIndex.build(
        buttons = Vector(implicitMenu, explicitMenu),
        childrenByParentId = Map(
          Hex.u32(TopLevelMenuIds.Fire) -> Vector(implicitMenu, explicitMenu)
        ),
        buttonLabel = _.definition.icon.getOrElse(""),
        fallbackLabel = identity
      )
    val draft =
      MenuEditDraft(
        MenuAssignmentIndex(
          assignments = Vector(assignment("0x10000002", entry)),
          invalidAssignments = Vector.empty
        )
      )
    val implicitEntries = VanillaMenuEntryIndex(
      entries = Vector(vanillaEntry("0x10000001", entry)),
      overwrittenEntries = Vector.empty,
      blockedEntries = Vector.empty,
      diagnostics = Vector.empty
    )

    val relationship =
      EntryMenuRelationshipIndex
        .build(draft, Some(implicitEntries), generatedAliases = Vector.empty, paths)
        .relationshipFor(entry)

    assertEquals(
      relationship.menuPaths,
      Vector("Civic Tools > Fire > Custom Fire Menu")
    )
  }

  test("entry relationship preserves all implicit menus when copying from an implicit source") {
    val entry = MenuEntryRef(
      PatchedItemKind.Building,
      PatchTargetReference(0x11111111, 0x22222222),
      Some(8)
    )
    val garbage = button("Garbage", "0x10000001", Hex.u32(TopLevelMenuIds.Fire))
    val water = button("Water", "0x10000002", Hex.u32(TopLevelMenuIds.Fire))
    val custom = button("Custom Utilities", "0x10000003", Hex.u32(TopLevelMenuIds.Fire))
    val paths =
      MenuPathLabelIndex.build(
        buttons = Vector(garbage, water, custom),
        childrenByParentId = Map(
          Hex.u32(TopLevelMenuIds.Fire) -> Vector(garbage, water, custom)
        ),
        buttonLabel = _.definition.icon.getOrElse(""),
        fallbackLabel = identity
      )
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .copyPreservingSource("0x10000001", "0x10000003", entry)
    val implicitEntries = VanillaMenuEntryIndex(
      entries = Vector(
        vanillaEntry("0x10000001", entry),
        vanillaEntry("0x10000002", entry)
      ),
      overwrittenEntries = Vector.empty,
      blockedEntries = Vector.empty,
      diagnostics = Vector.empty
    )

    val relationship =
      EntryMenuRelationshipIndex
        .build(draft, Some(implicitEntries), generatedAliases = Vector.empty, paths)
        .relationshipFor(entry)

    assertEquals(
      relationship.menuPaths.toSet,
      Set(
        "Civic Tools > Fire > Garbage",
        "Civic Tools > Fire > Water",
        "Civic Tools > Fire > Custom Utilities"
      )
    )
    assertEquals(relationship.menuPaths.size, 3)
  }

  test("entry relationship suppresses implicit menus when copying from an explicit source") {
    val entry = MenuEntryRef(
      PatchedItemKind.Building,
      PatchTargetReference(0x11111111, 0x22222222),
      Some(8)
    )
    val explicitSource = button("Managed Source", "0x10000001", Hex.u32(TopLevelMenuIds.Fire))
    val implicitFallback = button("Implicit Fallback", "0x10000002", Hex.u32(TopLevelMenuIds.Fire))
    val copiedTarget = button("Copied Target", "0x10000003", Hex.u32(TopLevelMenuIds.Fire))
    val paths =
      MenuPathLabelIndex.build(
        buttons = Vector(explicitSource, implicitFallback, copiedTarget),
        childrenByParentId = Map(
          Hex.u32(TopLevelMenuIds.Fire) -> Vector(explicitSource, implicitFallback, copiedTarget)
        ),
        buttonLabel = _.definition.icon.getOrElse(""),
        fallbackLabel = identity
      )
    val draft =
      MenuEditDraft(
        MenuAssignmentIndex(
          assignments = Vector(assignment("0x10000001", entry)),
          invalidAssignments = Vector.empty
        )
      ).copyPreservingSource("0x10000001", "0x10000003", entry)
    val implicitEntries = VanillaMenuEntryIndex(
      entries = Vector(vanillaEntry("0x10000002", entry)),
      overwrittenEntries = Vector.empty,
      blockedEntries = Vector.empty,
      diagnostics = Vector.empty
    )

    val relationship =
      EntryMenuRelationshipIndex
        .build(draft, Some(implicitEntries), generatedAliases = Vector.empty, paths)
        .relationshipFor(entry)

    assertEquals(
      relationship.menuPaths,
      Vector(
        "Civic Tools > Fire > Managed Source",
        "Civic Tools > Fire > Copied Target"
      )
    )
  }

  test("entry relationship suppresses implicit menus after copying from an explicit source and removing it") {
    val entry = MenuEntryRef(
      PatchedItemKind.Flora,
      PatchTargetReference(0xE83E0437, 0xAF438720),
      Some(4)
    )
    val explicitSource = button("Bushes, Plants & Flowers", "0x8AAF85B1", Hex.u32(TopLevelMenuIds.Flora))
    val copiedTarget = button("mmp Seasonal Flora", "0xC575A7C1", Hex.u32(TopLevelMenuIds.Flora))
    val paths =
      MenuPathLabelIndex.build(
        buttons = Vector(explicitSource, copiedTarget),
        childrenByParentId = Map(
          Hex.u32(TopLevelMenuIds.Flora) -> Vector(explicitSource, copiedTarget)
        ),
        buttonLabel = _.definition.icon.getOrElse(""),
        fallbackLabel = identity
      )
    val draft =
      MenuEditDraft(
        MenuAssignmentIndex(
          assignments = Vector(assignment("0x8AAF85B1", entry)),
          invalidAssignments = Vector.empty
        )
      )
        .copyPreservingSource("0x8AAF85B1", "0xC575A7C1", entry)
        .remove("0x8AAF85B1", entry)
    val implicitEntries = VanillaMenuEntryIndex(
      entries = Vector(vanillaEntry(Hex.u32(TopLevelMenuIds.Flora), entry)),
      overwrittenEntries = Vector.empty,
      blockedEntries = Vector.empty,
      diagnostics = Vector.empty
    )

    val relationship =
      EntryMenuRelationshipIndex
        .build(draft, Some(implicitEntries), generatedAliases = Vector.empty, paths)
        .relationshipFor(entry)

    assertEquals(
      relationship.menuPaths,
      Vector("Landscape Tools > Flora > mmp Seasonal Flora")
    )
  }

  test("entry relationship suppresses the implicit source after copying from it and removing it") {
    val entry = MenuEntryRef(
      PatchedItemKind.Flora,
      PatchTargetReference(0xE83E0437, 0xAF438720),
      Some(4)
    )
    val copiedTarget = button("mmp Seasonal Flora", "0xC575A7C1", Hex.u32(TopLevelMenuIds.Flora))
    val paths =
      MenuPathLabelIndex.build(
        buttons = Vector(copiedTarget),
        childrenByParentId = Map(Hex.u32(TopLevelMenuIds.Flora) -> Vector(copiedTarget)),
        buttonLabel = _.definition.icon.getOrElse(""),
        fallbackLabel = identity
      )
    val draft =
      MenuEditDraft(MenuAssignmentIndex.Empty)
        .copyPreservingSource(Hex.u32(TopLevelMenuIds.Flora), "0xC575A7C1", entry)
        .remove(Hex.u32(TopLevelMenuIds.Flora), entry)
    val implicitEntries = VanillaMenuEntryIndex(
      entries = Vector(vanillaEntry(Hex.u32(TopLevelMenuIds.Flora), entry)),
      overwrittenEntries = Vector.empty,
      blockedEntries = Vector.empty,
      diagnostics = Vector.empty
    )

    val relationship =
      EntryMenuRelationshipIndex
        .build(draft, Some(implicitEntries), generatedAliases = Vector.empty, paths)
        .relationshipFor(entry)

    assertEquals(relationship.menuPaths, Vector("Landscape Tools > Flora > mmp Seasonal Flora"))
  }

  private def button(label: String, id: String, parentId: String): LocatedSubmenuButton =
    LocatedSubmenuButton(
      SubmenuButtonDefinition(
        entryTgi = TgiKey(TgiKey.ExemplarType, Hex.parseU32(id).toOption.getOrElse(0), Hex.parseU32(id).toOption.getOrElse(0)),
        buttonId = Some(id),
        parentId = Some(parentId),
        buttonClass = None,
        order = None,
        icon = Some(label),
        nameKey = None,
        descriptionKey = None
      ),
      Path.of("buttons", s"$id.dat")
    )

  private def assignment(parentId: String, entry: MenuEntryRef): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = entry.itemKind,
      buttonClass = entry.buttonClass,
      target = entry.target,
      patchTgi = TgiKey(TgiKey.CohortType, 0, 0),
      patchFile = Path.of("patches", s"$parentId.dat"),
      sourcePropertyId = Sc4SubmenuProperties.ItemSubmenuParentId
    )

  private def vanillaEntry(parentId: String, entry: MenuEntryRef): VanillaMenuEntry =
    VanillaMenuEntry(
      parentId = parentId,
      itemKind = entry.itemKind,
      placement = VanillaMenuPlacement(
        menuId = parentId,
        menuLabel = parentId,
        source = VanillaMenuPlacementSource.OccupantGroups,
        sourceValue = parentId,
        sourcePropertyId = Some(Sc4SubmenuProperties.OccupantGroups)
      ),
      targetTgi = entry.targetTgi,
      sourcePath = Path.of("Plugins", "implicit.dat"),
      sourceFile = Path.of("implicit.dat"),
      sourceState = PluginFileState.Enabled,
      sourcePropertyId = Sc4SubmenuProperties.OccupantGroups,
      displayProperties = Map.empty,
      entryOrdinal = 0
    )
