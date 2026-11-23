package ch.jevans.sc4menu.ui

private[ui] object MenuTreeSearch:
  def queryMatches(label: String, parentId: Option[String], query: SearchTextQuery): Boolean =
    query.nonEmpty && query.matchesText(Vector(label, parentId.getOrElse("")))

  def allowsNode(
      query: SearchTextQuery,
      directMatch: Boolean,
      hasDescendantMatch: Boolean,
      ancestorSearchMatched: Boolean
  ): Boolean =
    query.isEmpty || ancestorSearchMatched || directMatch || hasDescendantMatch

  def matchFor(
      query: SearchTextQuery,
      directMatch: Boolean,
      hasDescendantMatch: Boolean
  ): TreeSearchMatch =
    if query.isEmpty then TreeSearchMatch.None
    else if directMatch then TreeSearchMatch.Direct
    else if hasDescendantMatch then TreeSearchMatch.Descendant
    else TreeSearchMatch.None
