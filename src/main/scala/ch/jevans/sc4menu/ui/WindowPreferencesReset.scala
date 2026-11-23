package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.{AppConfigAutosaveController, EntryFilterPreferences,
  ExportFilterPreferences, TreeFilterPreferences, UiPreferences}
import java.awt.Frame
import javax.swing.{JSplitPane, JTabbedPane}

private[ui] object WindowPreferencesReset:
  final case class View(treeBar: SearchFilterBar, entryBar: SearchFilterBar,
      exportPreview: ExportPreviewPanel, diagnostics: () => DiagnosticsPanel,
      tabs: () => Option[JTabbedPane], frame: WindowPreferencesController.FrameView,
      split: () => Option[JSplitPane], defaultDivider: Int, details: MainWindowDetailDividers)
  trait Host:
    def clearSourceAndWorkspaceSelection(): Unit
    def resetFilters(): Unit
    def refreshTreeFilters(): Unit
    def refreshSnapshotViews(): Unit
    def finishStatus(): Unit

/** Apply confirmed defaults without persisting restoration-generated control events. */
private[ui] final class WindowPreferencesReset(config: AppConfigAutosaveController,
    preferences: WindowPreferencesController, scopes: EntryScopeController,
    view: WindowPreferencesReset.View, host: WindowPreferencesReset.Host):
  def applyDefaults(): Unit =
    config.update(current => current.copy(
      treeFilters = TreeFilterPreferences.Default,
      entryFilters = EntryFilterPreferences.Default,
      ui = UiPreferences.defaultPreservingHelpTopics(current.ui)))
    host.clearSourceAndWorkspaceSelection()
    preferences.withRestoration {
      scopes.withRestoration {
        scopes.resetPreferences()
        host.resetFilters()
        view.treeBar.setSearchText("")
        view.entryBar.setSearchText("")
        view.exportPreview.applyPreferences(ExportFilterPreferences(), "", None)
        view.diagnostics().applyPreferences(DiagnosticsPanelPreferences())
        view.tabs().foreach(_.setSelectedIndex(0))
        view.frame.setExtendedState(Frame.NORMAL)
        view.frame.component.setSize(1280, 760)
        view.frame.center()
        view.split().foreach(_.setDividerLocation(view.defaultDivider))
        view.details.resetEntryToDefault()
        view.details.alignTreeDetailsDividerWithEntryDetails()
      }
    }
    host.refreshTreeFilters()
    host.refreshSnapshotViews()
    host.finishStatus()
