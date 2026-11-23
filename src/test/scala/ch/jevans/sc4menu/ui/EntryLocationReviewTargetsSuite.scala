package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedEntryLocationReview, ManagedEntryLocationReviewIndex}
import ch.jevans.sc4menu.menu.{MenuEntryAssignment, PatchedItemKind, PatchTargetReference}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}

import java.nio.file.Path
import java.time.Instant

class EntryLocationReviewTargetsSuite extends munit.FunSuite:
  test("targets use selectable relationship parents when the row parent is unresolved") {
    val unresolvedParent = "0x4A38D8D4"
    val visibleParent = "0xED807F32"
    val row =
      rowFor(unresolvedParent).copy(
        menuRelationship = EntryMenuRelationship(
          menuPaths = Vector("Civic Tools > Park > Reviewed Menu"),
          menuLocations = Vector(
            EntryMenuLocation(unresolvedParent, unresolvedParent, selectable = false),
            EntryMenuLocation(visibleParent, "Civic Tools > Park > Reviewed Menu", selectable = true)
          )
        )
      )
    val entry = MenuEntryUiKeys.entryRef(row)

    assertEquals(EntryLocationReviewTargets.targets(row), Vector(visibleParent -> entry))
  }

  test("targets keep row parent when it is a selectable visible menu") {
    val currentParent = "0xCURRENT1"
    val otherParent = "0xREVIEWED"
    val row =
      rowFor(currentParent).copy(
        menuRelationship = EntryMenuRelationship(
          menuPaths = Vector("Current Menu", "Reviewed Menu"),
          menuLocations = Vector(
            EntryMenuLocation(currentParent, "Current Menu", selectable = true),
            EntryMenuLocation(otherParent, "Reviewed Menu", selectable = true)
          )
        )
      )
    val entry = MenuEntryUiKeys.entryRef(row)

    assertEquals(EntryLocationReviewTargets.targets(row), Vector(currentParent -> entry))
  }

  test("unresolved rows with multiple visible locations require all visible locations reviewed") {
    val unresolvedParent = "0x4A38D8D4"
    val firstParent = "0xED807F32"
    val secondParent = "0xED807F33"
    val row =
      rowFor(unresolvedParent).copy(
        menuRelationship = EntryMenuRelationship(
          menuPaths = Vector("First Menu", "Second Menu"),
          menuLocations = Vector(
            EntryMenuLocation(unresolvedParent, unresolvedParent, selectable = false),
            EntryMenuLocation(firstParent, "First Menu", selectable = true),
            EntryMenuLocation(secondParent, "Second Menu", selectable = true)
          )
        )
      )
    val entry = MenuEntryUiKeys.entryRef(row)
    val oneReviewed =
      ManagedEntryLocationReviewIndex(Vector(review(firstParent, entry)))
    val bothReviewed =
      ManagedEntryLocationReviewIndex(Vector(review(firstParent, entry), review(secondParent, entry)))

    assertEquals(EntryLocationReviewTargets.isReviewed(row, oneReviewed), false)
    assertEquals(EntryLocationReviewTargets.isReviewed(row, bothReviewed), true)
  }

  private def review(parentId: String, entry: ch.jevans.sc4menu.menu.MenuEntryRef): ManagedEntryLocationReview =
    ManagedEntryLocationReview(parentId, entry, Instant.parse("2026-06-01T07:00:00Z"), "session-test")

  private def rowFor(parentId: String): EntryTableRow =
    val assignment =
      MenuEntryAssignment(
        parentId = parentId,
        itemKind = PatchedItemKind.Building,
        buttonClass = None,
        target = PatchTargetReference(0xca386e22, 0x32f18322),
        patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
        patchFile = Path.of("899-submenus/example.dat"),
        sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
      )
    EntryTableRow.patch(
      entryLabel = "Example",
      description = None,
      icon = None,
      itemOrder = None,
      installed = Some(true),
      sourceLoadOrder = None,
      nativeTieOrder = None,
      plopCost = None,
      worth = None,
      catalogLotSize = None,
      menuLabel = "Menu",
      assignment = assignment
    )
