package ch.jevans.sc4menu.ui

object EntryEditTargetRules:
  def canAcceptEntries(parentId: String): Either[String, Unit] =
    Right(())

  def acceptsEntries(parentId: String): Boolean =
    canAcceptEntries(parentId).isRight

  def canAcceptMenuButtons(parentId: String): Either[String, Unit] =
    Right(())

  def acceptsMenuButtons(parentId: String): Boolean =
    canAcceptMenuButtons(parentId).isRight

  def shouldShowTreePasteAction(parentId: Option[String]): Boolean =
    parentId.nonEmpty
end EntryEditTargetRules
