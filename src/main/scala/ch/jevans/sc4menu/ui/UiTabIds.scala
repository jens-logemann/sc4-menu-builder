package ch.jevans.sc4menu.ui

import javax.swing.JTabbedPane

object UiTabIds:
  val Entries = "entries"
  val Export = "export"
  val Diagnostics = "diagnostics"
  val Overview = "overview"
  val Findings = "findings"
  val PatchSources = "patchSources"
  val TargetReferences = "targetReferences"

  def setTabId(tabs: JTabbedPane, index: Int, id: String): Unit =
    tabs.putClientProperty(tabProperty(index), id)

  def tabId(tabs: JTabbedPane, index: Int): Option[String] =
    Option(tabs.getClientProperty(tabProperty(index))).collect { case value: String => value }

  def mainTabId(value: String): String =
    value

  def diagnosticsTabId(value: String): String =
    value

  private def tabProperty(index: Int): String =
    s"sc4menu.tabId.$index"
end UiTabIds
