package ch.jevans.sc4menu.ui

final case class EntryFilterCounts(
    relatedFlora: Int,
    overridden: Int,
    blocked: Int,
    notInstalled: Int,
    managed: Int,
    needsLocationReview: Int
)

object EntryFilterCounts:
  val Empty: EntryFilterCounts = EntryFilterCounts(0, 0, 0, 0, 0, 0)
