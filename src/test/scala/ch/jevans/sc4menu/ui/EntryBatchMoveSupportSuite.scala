package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{MenuEntryRef, PatchedItemKind}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.ui.{EntryBatchMoveScope, EntryBatchMoveSupport, EntryTableRow, MenuEntryUiKeys}

import java.nio.file.Path

class EntryBatchMoveSupportSuite extends munit.FunSuite:
  test("same DAT candidates use exact source package path and skip rows already in target menu") {
    val anchor = row("Anchor", "source-menu", Path.of("mods", "shops", "shop.dat"), 1)
    val sameDat = row("Same DAT", "other-menu", Path.of("mods", "shops", "shop.dat"), 2)
    val alreadyHere = row("Already Here", "target-menu", Path.of("mods", "shops", "shop.dat"), 3)
    val sameFolder = row("Same Folder", "other-menu", Path.of("mods", "shops", "other.dat"), 4)

    val candidates =
      EntryBatchMoveSupport.candidates(
        EntryBatchMoveScope.SamePackage,
        anchor,
        Vector(anchor, sameDat, alreadyHere, sameFolder),
        targetParentId = "target-menu",
        entryRef
      )

    assertEquals(candidates.map(_.entryLabel), Vector("Anchor", "Same DAT"))
  }

  test("same folder candidates use sc4pac package container semantics") {
    val anchor = row(
      "Anchor",
      "source-menu",
      Path.of("plugins", "pack.example.1.0.sc4pac", "A", "a.SC4Lot"),
      1
    )
    val samePackageFolder = row(
      "Same Package Folder",
      "other-menu",
      Path.of("plugins", "pack.example.1.0.sc4pac", "B", "b.SC4Lot"),
      2
    )
    val unrelated = row(
      "Unrelated",
      "other-menu",
      Path.of("plugins", "other.example.1.0.sc4pac", "B", "b.SC4Lot"),
      3
    )

    val candidates =
      EntryBatchMoveSupport.candidates(
        EntryBatchMoveScope.SameFolder,
        anchor,
        Vector(anchor, samePackageFolder, unrelated),
        targetParentId = "target-menu",
        entryRef
      )

    assertEquals(candidates.map(_.entryLabel), Vector("Anchor", "Same Package Folder"))
  }

  test("same folder candidates include source siblings outside the target menu") {
    val folder = Path.of("plugins", "b62.sears-grand.pond.4.1.sc4pac", "KEEP ONE ... Diggis Version")
    val anchor = row("Sears Grand - Parking", "target-menu", folder.resolve("PLOP_19x9_Parking.SC4Lot"), 1)
    val pond = row("Sears Grand - Pond", "source-menu", folder.resolve("PLOP_3x13_Pond.SC4Lot"), 2)
    val main = row("Sears Grand", "source-menu", folder.resolve("PLOP_16x13_Main.SC4Lot"), 3)
    val alreadyHere = row("Already Here", "target-menu", folder.resolve("PLOP_1x1_Already.SC4Lot"), 4)

    val candidates =
      EntryBatchMoveSupport.candidates(
        EntryBatchMoveScope.SameFolder,
        anchor,
        Vector(anchor, pond, main, alreadyHere),
        targetParentId = "target-menu",
        entryRef
      )

    assertEquals(candidates.map(_.entryLabel), Vector("Sears Grand - Pond", "Sears Grand"))
  }

  test("same folder candidates skip the old source row for a staged target anchor") {
    val folder = Path.of("plugins", "b62.sears-grand.pond.4.1.sc4pac", "KEEP ONE ... Diggis Version")
    val anchor = row("Sears Grand - Parking", "target-menu", folder.resolve("PLOP_19x9_Parking.SC4Lot"), 1)
    val oldSource = row("Sears Grand - Parking", "source-menu", folder.resolve("PLOP_19x9_Parking.SC4Lot"), 1)
    val sibling = row("Sears Grand - Pond", "source-menu", folder.resolve("PLOP_3x13_Pond.SC4Lot"), 2)

    val candidates =
      EntryBatchMoveSupport.candidates(
        EntryBatchMoveScope.SameFolder,
        anchor,
        Vector(anchor, oldSource, sibling),
        targetParentId = "target-menu",
        entryRef
      )

    assertEquals(candidates.map(_.entryLabel), Vector("Sears Grand - Pond"))
  }

  test("read-only and source-less rows are not batch move candidates") {
    val anchor = row("Anchor", "source-menu", Path.of("mods", "shops", "shop.dat"), 1)
    val readOnly = row("Read Only", "other-menu", Path.of("mods", "shops", "shop.dat"), 2, editable = false)
    val noSource = row("No Source", "other-menu", None, 3, editable = true)

    val candidates =
      EntryBatchMoveSupport.candidates(
        EntryBatchMoveScope.SameFolder,
        anchor,
        Vector(anchor, readOnly, noSource),
        targetParentId = "target-menu",
        entryRef
      )

    assertEquals(candidates.map(_.entryLabel), Vector("Anchor"))
  }

  test("same source matching prefers the actual exemplar path over a patch-file fallback") {
    val patchFile = Path.of("899-submenus", "patches", "menu.dat")
    val exemplarFile = Path.of("plugins", "shops", "shop.dat")
    val anchor = row("Anchor", "source-menu", Some(patchFile), 1, editable = true).copy(exemplarSourcePath = Some(exemplarFile))
    val sameExemplar = row("Same Exemplar", "other-menu", exemplarFile, 2)
    val samePatchFileOnly = row("Same Patch File Only", "other-menu", patchFile, 3)

    val candidates =
      EntryBatchMoveSupport.candidates(
        EntryBatchMoveScope.SamePackage,
        anchor,
        Vector(anchor, sameExemplar, samePatchFileOnly),
        targetParentId = "target-menu",
        entryRef
      )

    assertEquals(candidates.map(_.entryLabel), Vector("Anchor", "Same Exemplar"))
  }

  private def row(label: String, parentId: String, sourcePath: Path, instance: Int, editable: Boolean = true): EntryTableRow =
    row(label, parentId, Some(sourcePath), instance, editable)

  private def row(label: String, parentId: String, sourcePath: Option[Path], instance: Int, editable: Boolean): EntryTableRow =
    EntryTableRow(
      entryLabel = label,
      description = None,
      icon = None,
      itemOrder = None,
      installed = Some(true),
      menuLabel = parentId,
      parentId = parentId,
      targetTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, instance),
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
      vanillaEntry = None,
      menuEditable = editable
    )

  private def entryRef(row: EntryTableRow): MenuEntryRef =
    MenuEntryUiKeys.entryRef(row)
end EntryBatchMoveSupportSuite
