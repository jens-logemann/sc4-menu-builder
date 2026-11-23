package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import javax.swing.{JComponent, JTabbedPane, JTable}

private[ui] object MainWindowChrome:
  final case class Surfaces(treeBar: SearchFilterBar, entryBar: SearchFilterBar,
      entryScope: EntryScopeSwitch, entryModel: EntryTableModel, entryTable: JTable,
      exportPreview: ExportPreviewPanel, diagnostics: () => DiagnosticsPanel,
      maintenance: MaintenanceMenuButton, activity: BackgroundActivityIndicator)
  trait Host:
    def tabs: Option[JTabbedPane]
    def persistTab(selected: Option[String]): Unit
    def showHelp(topic: String): Unit
    def refreshDeferredPreview(): Unit
    def queueOutputHealth(): Unit
    def refreshRebuildBanner(): Unit
    def refreshDraftTitle(): Unit
    def setWindowTitle(title: String): Unit

/** Tab identity, onboarding and localized main-window presentation. */
private[ui] final class MainWindowChrome(surfaces: MainWindowChrome.Surfaces, host: MainWindowChrome.Host):
  private var onboardingEnabled = false
  def enableOnboarding(): Unit = onboardingEnabled = true
  private def entriesTitle: String = I18n.text("tab.entries")
  private def exportTitle: String = I18n.text("tab.export")
  private def diagnosticsTitle: String = I18n.text("tab.diagnostics")

  def installTabs(tabs: JTabbedPane, entries: JComponent, selected: Option[String]): Unit =
    tabs.addTab(entriesTitle, entries)
    UiTabIds.setTabId(tabs, 0, UiTabIds.Entries)
    tabs.addTab(exportTitle, surfaces.exportPreview)
    UiTabIds.setTabId(tabs, 1, UiTabIds.Export)
    tabs.addTab(diagnosticsTitle, surfaces.diagnostics())
    UiTabIds.setTabId(tabs, 2, UiTabIds.Diagnostics)
    installTooltips(tabs)
    selected.map(UiTabIds.mainTabId).foreach { value =>
      (0 until tabs.getTabCount)
        .find(index => UiTabIds.tabId(tabs, index).contains(value) || tabs.getTitleAt(index) == value)
        .foreach(tabs.setSelectedIndex)
    }
    tabs.addChangeListener(_ =>
      val index = tabs.getSelectedIndex
      val selectedId = Option.when(index >= 0 && index < tabs.getTabCount) {
        UiTabIds.tabId(tabs, index).getOrElse(UiTabIds.mainTabId(tabs.getTitleAt(index)))
      }
      host.persistTab(selectedId)
      showOnboarding(tabs)
      host.refreshDeferredPreview()
      host.queueOutputHealth())

  private def showOnboarding(tabs: JTabbedPane): Unit =
    if !onboardingEnabled then return
    val index = tabs.getSelectedIndex
    if index < 0 || index >= tabs.getTabCount then return
    UiTabIds.tabId(tabs, index).foreach {
      case UiTabIds.Entries => host.showHelp(HelpTopicIds.Entries)
      case UiTabIds.Export => host.showHelp(HelpTopicIds.Export)
      case UiTabIds.Diagnostics => host.showHelp(HelpTopicIds.Diagnostics)
      case _ => ()
    }

  def showModified(dirty: Boolean): Unit =
    host.setWindowTitle(if dirty then s"${Sc4pacLookAndFeel.AppName} *" else Sc4pacLookAndFeel.AppName)
    host.tabs.foreach { tabs =>
      if tabs.getTabCount > 0 then tabs.setTitleAt(0, entriesTitle)
      if tabs.getTabCount > 1 then tabs.setTitleAt(1, if dirty then s"$exportTitle *" else exportTitle)
      if tabs.getTabCount > 2 then tabs.setTitleAt(2, diagnosticsTitle)
      installTooltips(tabs)
    }

  def refreshLocalized(): Unit =
    surfaces.treeBar.setTexts(I18n.text("tree.search.placeholder"),
      searchTooltip = Some(HtmlTooltips.simple(I18n.text("tree.search.tooltip.title"), I18n.text("tree.search.tooltip.text"))),
      filterTooltip = Some(HtmlTooltips.simple(I18n.text("tree.filters.tooltip.title"), I18n.text("tree.filters.tooltip.text"))))
    surfaces.entryBar.setTexts(I18n.text("entries.search.placeholder"),
      searchTooltip = Some(HtmlTooltips.simple(I18n.text("entries.search.tooltip.title"), I18n.text("entries.search.tooltip.text"))),
      filterTooltip = Some(HtmlTooltips.simple(I18n.text("entries.filters.tooltip.title"), I18n.text("entries.filters.tooltip.text"))))
    surfaces.entryScope.refreshTexts()
    surfaces.entryModel.refreshLocalizedColumnNames()
    EntryTableColumnSupport.configure(surfaces.entryTable)
    surfaces.exportPreview.refreshLocalizedTexts()
    surfaces.diagnostics().refreshLocalizedTexts()
    surfaces.maintenance.refreshTexts()
    surfaces.activity.refreshTexts()
    host.refreshRebuildBanner()
    host.refreshDraftTitle()

  private def installTooltips(tabs: JTabbedPane): Unit =
    Vector(I18n.text("tab.entries.tooltip"), I18n.text("tab.export.tooltip"), I18n.text("tab.diagnostics.tooltip"))
      .zipWithIndex.foreach { (text, index) =>
        tabs.setToolTipTextAt(index, HtmlTooltips.simple(tabs.getTitleAt(index), text))
      }
