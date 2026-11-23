package ch.jevans.sc4menu.ui

final case class SnapshotLoadTreeSelection(parentId: Option[String]):
  def shouldSelectFirstProvisionalRow: Boolean =
    parentId.isEmpty

object SnapshotLoadTreeSelection:
  def capture(
      selectedTreeParentId: Option[String],
      currentEntryParent: Option[String],
      savedTreeParentId: Option[String]
  ): SnapshotLoadTreeSelection =
    SnapshotLoadTreeSelection(
      selectedTreeParentId
        .orElse(currentEntryParent)
        .orElse(savedTreeParentId)
    )
