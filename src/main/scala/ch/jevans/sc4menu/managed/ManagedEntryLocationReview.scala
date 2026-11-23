package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{MenuEntryRef, PatchedItemKind}

import java.time.Instant

final case class ManagedEntryLocationReview(
    parentId: String,
    entry: MenuEntryRef,
    reviewedAt: Instant,
    sessionId: String
)

final case class ManagedEntryLocationReviewIndex(reviews: Vector[ManagedEntryLocationReview]):
  private val exactKeys: Set[ManagedEntryLocationReviewIndex.EntryLocationKey] =
    reviews.map(review => ManagedEntryLocationReviewIndex.exactKey(review.parentId, review.entry)).toSet

  private val wildcardKeys: Set[ManagedEntryLocationReviewIndex.EntryLocationBaseKey] =
    reviews
      .filter(review => review.entry.itemKind == PatchedItemKind.Building || review.entry.buttonClass.isEmpty)
      .map(review => ManagedEntryLocationReviewIndex.baseKey(review.parentId, review.entry))
      .toSet

  private val anyButtonClassKeys: Set[ManagedEntryLocationReviewIndex.EntryLocationBaseKey] =
    reviews.map(review => ManagedEntryLocationReviewIndex.baseKey(review.parentId, review.entry)).toSet

  def isReviewed(parentId: String, entry: MenuEntryRef): Boolean =
    if entry.itemKind == PatchedItemKind.Building then wildcardKeys.contains(ManagedEntryLocationReviewIndex.baseKey(parentId, entry))
    else if entry.buttonClass.isEmpty then anyButtonClassKeys.contains(ManagedEntryLocationReviewIndex.baseKey(parentId, entry))
    else
      exactKeys.contains(ManagedEntryLocationReviewIndex.exactKey(parentId, entry)) ||
        wildcardKeys.contains(ManagedEntryLocationReviewIndex.baseKey(parentId, entry))

object ManagedEntryLocationReviewIndex:
  val Empty: ManagedEntryLocationReviewIndex =
    ManagedEntryLocationReviewIndex(Vector.empty)

  private final case class EntryLocationKey(parentId: String, base: EntryLocationBaseKey, buttonClass: Option[Int])
  private final case class EntryLocationBaseKey(parentId: String, itemKind: PatchedItemKind, groupId: Int, instanceId: Int)

  private def exactKey(parentId: String, entry: MenuEntryRef): EntryLocationKey =
    EntryLocationKey(parentId, baseKey(parentId, entry), entry.buttonClass)

  private def baseKey(parentId: String, entry: MenuEntryRef): EntryLocationBaseKey =
    EntryLocationBaseKey(parentId, entry.itemKind, entry.target.groupId, entry.target.instanceId)
