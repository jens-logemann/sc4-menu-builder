package ch.jevans.sc4menu.ui

object TreeEntrySummaryRenderPolicy:
  def shouldKeepProvisionalTree(summaryReady: Boolean, currentTreeRows: Int): Boolean =
    !summaryReady && currentTreeRows > 0
