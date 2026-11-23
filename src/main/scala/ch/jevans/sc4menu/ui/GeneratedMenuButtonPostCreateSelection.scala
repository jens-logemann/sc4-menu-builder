package ch.jevans.sc4menu.ui

object GeneratedMenuButtonPostCreateSelection:
  def selectParentAfterCreate(
      creationParentId: String,
      selectedTreeParentId: Option[String],
      currentEntryParent: Option[String]
  ): Option[String] =
    val activeParent = selectedTreeParentId.orElse(currentEntryParent)
    activeParent match
      case Some(parentId) if parentId.equalsIgnoreCase(creationParentId) =>
        Some(creationParentId)
      case other =>
        other
