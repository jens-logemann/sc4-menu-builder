package ch.jevans.sc4menu.ui

object GlobalIconSourcePrewarmPolicy:
  def afterTargetAnalysis(parentId: Option[String], entryDisplaysIncludeIcons: Boolean): Boolean =
    parentId.isEmpty && !entryDisplaysIncludeIcons
end GlobalIconSourcePrewarmPolicy
