package ch.jevans.sc4menu.ui

object StartupEntryRenderSelection:
  def parentForInitialRender(
      startup: Boolean,
      entriesTabSelected: Boolean,
      filterBySelectedMenu: Boolean,
      pendingTreeParentId: Option[String],
      currentEntryParent: Option[String],
      savedEntryParentId: Option[String],
      savedTreeParentId: Option[String]
  ): Option[Option[String]] =
    if !startup || !entriesTabSelected then None
    else if filterBySelectedMenu then
      pendingTreeParentId
        .orElse(currentEntryParent)
        .orElse(savedEntryParentId)
        .orElse(savedTreeParentId)
        .map(Some(_))
    else Some(None)
