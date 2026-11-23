package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.managed.{ManagedEntryLocationReview, ManagedEntryLocationReviewIndex}
import ch.jevans.sc4menu.menu.{MenuEntryRef, PatchedItemKind, PatchTargetReference}

import java.time.Instant

class ManagedEntryLocationReviewIndexSuite extends munit.FunSuite:
  test("reviewed locations are scoped to the reviewed parent menu") {
    val oldParent = "0xAAAA0001"
    val newParent = "0xBBBB0002"
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222))
    val index =
      ManagedEntryLocationReviewIndex(Vector(review(oldParent, entry)))

    assert(index.isReviewed(oldParent, entry))
    assert(!index.isReviewed(newParent, entry))
  }

  private def review(parentId: String, entry: MenuEntryRef): ManagedEntryLocationReview =
    ManagedEntryLocationReview(parentId, entry, Instant.parse("2026-06-01T07:00:00Z"), "session-test")
