package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.TreeFilterPreferences

private[ui] final class PerformanceScenarioProgress(
    label: String,
    printProgress: Boolean
):
  private var count = 0
  private var last = ""

  def accept(message: String): Unit =
    count += 1
    last = message
    if printProgress then println(s"[$label] $message")

  def details: Vector[(String, Any)] =
    Vector("progressEvents" -> count, "lastProgress" -> last).filter(_._2.toString.nonEmpty)

private[ui] object PerformanceScenarioReporting:
  def filterLabel(filters: TreeFilterPreferences): String =
    Vector(
      Option.when(filters.hideNodesWithoutEntries)("hide empty"),
      Option.when(filters.hideNodesWithoutInstalledEntries)("hide no-installed"),
      Option.when(filters.showCanonicalOnly)("canonical"),
      Option.when(filters.showCanonicalOnly && filters.showMenusWithInstalledEntries)("with installed-entry menus")
    ).flatten.mkString(", ").nn
