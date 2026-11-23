package ch.jevans.sc4menu.ui

object TreeSelectionEntryRenderPolicy:
  def shouldRenderEntries(
      renderEntriesForPayload: Boolean,
      selectedParent: Option[String],
      currentEntryParent: Option[String],
      dragInProgress: Boolean = false
  ): Boolean =
    !dragInProgress && (renderEntriesForPayload || selectedParent != currentEntryParent)
