package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.*
import java.awt.{Component, Frame}
import java.awt.event.ComponentEvent
import java.util.logging.Logger
import javax.swing.{JPanel, JSplitPane, JTabbedPane}

class WindowPreferencesResetSuite extends munit.FunSuite:
  private class Fixture extends WindowPreferencesReset.Host, WindowPreferencesController.FrameView:
    var events = Vector.empty[String]
    var failFilters = false
    var frameState = Frame.MAXIMIZED_BOTH
    var sourceActive = true
    var pendingSelection = true
    val initial = AppConfig.Default.copy(entryFilters = EntryFilterPreferences.defaultForEntryScope(false),
      ui = UiPreferences(selectedMainTab = Some(UiTabIds.Export), dismissedHelpTopics = Set("keep"),
        searches = UiSearchPreferences(tree = "old tree", entries = "old entries")))
    val config = AppConfigAutosaveController(initial, debounceMillis = 60000,
      saveConfig = (_, commit) => { commit(() => ()); Right(()) },
      onConfigChanged = _ => events :+= "config")
    val panel = JPanel()
    val preferences = WindowPreferencesController(this, () => config.currentConfig.ui,
      transform => { config.updateUi(transform); () })
    def searchEvent(): Unit =
      preferences.persist(_.copy(selectedMainTab = Some("listener-write")))
      scopes.persist()
    val treeBar = SearchFilterBar("tree", "", () => searchEvent(), _ => ())
    val entryBar = SearchFilterBar("entries", "", () => searchEvent(), _ => ())
    lazy val scopes = EntryScopeController(EntryScope.AllEntries, initial.ui.entryScopes,
      new EntryScopeHost:
        def searchText = entryBar.searchText
        def setSearchText(text: String): Unit = entryBar.setSearchText(text)
        def captureTable() = EntryScopeTableState(None, None)
        def stageRestoration(state: EntryScopeRuntimeState): Unit = ()
        def updateScopeSwitch(): Unit = ()
        def persist(filters: EntryFilterPreferences, search: String, scopes: EntryScopePreferences): Unit =
          preferences.persist(_.copy(entryScopes = scopes))
        def refreshRows(selectFirst: Boolean): Unit = ()
        def patchSourceActive = false
        def entriesTabSelected = true
        def showPatchSourceDisabled(): Unit = (), Logger.getAnonymousLogger)
    val exportPanel = ExportPreviewPanel(initialSearchText = "old export")
    val diagnostics = DiagnosticsPanel(_ => (), _ => None, () => (),
      initialPreferences = DiagnosticsPanelPreferences(patchSourceSearchText = "old patches", targetReferenceSearchText = "old targets"))
    val tabs = JTabbedPane()
    tabs.addTab("entries", JPanel())
    tabs.addTab("export", JPanel())
    tabs.setSelectedIndex(1)
    tabs.addChangeListener(_ =>
      events :+= "tab"
      require(preferences.isRestoring && scopes.restoring)
      preferences.persist(_.copy(selectedMainTab = Some("listener-write"))))
    val split = JSplitPane()
    split.setDividerLocation(777)
    split.addPropertyChangeListener(JSplitPane.DIVIDER_LOCATION_PROPERTY, _ =>
      events :+= "split"
      preferences.persist(_.copy(mainDividerLocation = Some(999))))
    val details = MainWindowDetailDividers(() => config.currentConfig.ui, () => preferences.isRestoring,
      preferences.persist, () => (), () => ())
    val owner = WindowPreferencesReset(config, preferences, scopes,
      WindowPreferencesReset.View(treeBar, entryBar, exportPanel, () => diagnostics,
        () => Some(tabs), this, () => Some(split), 420, details), this)
    def component: Component = panel
    def extendedState = frameState
    def setExtendedState(value: Int): Unit =
      require(preferences.isRestoring && scopes.restoring)
      require(treeBar.searchText.isEmpty && entryBar.searchText.isEmpty && tabs.getSelectedIndex == 0)
      val (exportFilters, exportSearch, _) = exportPanel.currentPreferences
      require(exportFilters == ExportFilterPreferences() && exportSearch.isEmpty)
      require(diagnostics.currentPreferences.patchSourceSearchText.isEmpty)
      events :+= "frame"
      frameState = value
    def center(): Unit =
      events :+= "center"
      panel.dispatchEvent(ComponentEvent(panel, ComponentEvent.COMPONENT_MOVED))
    def installStateListener(changed: () => Unit): Unit = ()
    def clearSourceAndWorkspaceSelection(): Unit =
      require(config.currentConfig.ui.dismissedHelpTopics == Set("keep"))
      require(!preferences.isRestoring)
      events :+= "clear"
      sourceActive = false
      pendingSelection = false
    def resetFilters(): Unit =
      require(preferences.isRestoring && scopes.restoring && !sourceActive && !pendingSelection)
      events :+= "filters"
      if failFilters then throw IllegalStateException("reset filters failed")
      scopes.applyFilters(EntryFilterPreferences.Default, persist = false)
    def refreshTreeFilters(): Unit =
      require(!preferences.isRestoring && !scopes.restoring)
      events :+= "tree"
    def refreshSnapshotViews(): Unit = events :+= "views"
    def finishStatus(): Unit = events :+= "status"
    def prepare(): Unit =
      treeBar.setSearchText("old tree")
      entryBar.setSearchText("old entries")
      preferences.installListeners()
      events = Vector.empty
  private def fixture(run: Fixture => Unit): Unit = SwingDispatch.onEdtAndWait {
    val f = new Fixture
    try { f.prepare(); run(f) }
    finally f.config.close()
  }

  test("defaults retain help and workspace while restoring controls before refreshing views") {
    fixture { f =>
      f.owner.applyDefaults()
      require(f.events == Vector("config", "clear", "filters", "tab", "frame", "center", "split", "tree", "views", "status"))
      val saved = f.config.currentConfig
      require(saved.ui == UiPreferences.defaultPreservingHelpTopics(f.initial.ui))
      require(saved.treeFilters == TreeFilterPreferences.Default && saved.entryFilters == EntryFilterPreferences.Default)
      require(saved.outputFolder == f.initial.outputFolder && saved.pluginsFolder == f.initial.pluginsFolder)
      require(f.scopes.filters == EntryFilterPreferences.Default && f.scopes.state(EntryScope.AllEntries).searchText.isEmpty)
      require(f.panel.getWidth == 1280 && f.panel.getHeight == 760 && f.frameState == Frame.NORMAL)
      require(f.split.getDividerLocation == 420)
    }
  }
  test("search tab frame and split restoration listeners cannot overwrite committed defaults") {
    fixture { f =>
      f.owner.applyDefaults()
      require(f.events.count(_ == "config") == 1)
      require(f.config.currentConfig.ui.selectedMainTab.isEmpty)
      require(f.config.currentConfig.ui.mainDividerLocation.isEmpty)
      require(!f.preferences.isRestoring && !f.scopes.restoring)
      f.preferences.persist(_.copy(selectedMainTab = Some(UiTabIds.Diagnostics)))
      require(f.config.currentConfig.ui.selectedMainTab.contains(UiTabIds.Diagnostics))
    }
  }
  test("restoration failure releases both suppressions and skips later view refresh and status") {
    fixture { f =>
      f.failFilters = true
      val failure = try { f.owner.applyDefaults(); false } catch case _: IllegalStateException => true
      require(failure && f.events == Vector("config", "clear", "filters"))
      require(!f.preferences.isRestoring && !f.scopes.restoring)
      require(f.config.currentConfig.ui.dismissedHelpTopics == Set("keep"))
      require(f.treeBar.searchText == "old tree" && f.tabs.getSelectedIndex == 1)
    }
  }
  test("absent optional tabs and main split still restore frame and refresh current views") {
    fixture { f =>
      // Use the same concrete state authorities, omitting surfaces not yet installed.
      val view = WindowPreferencesReset.View(f.treeBar, f.entryBar, f.exportPanel, () => f.diagnostics,
        () => None, f, () => None, 420, f.details)
      f.preferences.withRestoration { f.scopes.withRestoration { f.tabs.setSelectedIndex(0) } }
      f.events = Vector.empty
      WindowPreferencesReset(f.config, f.preferences, f.scopes, view, f).applyDefaults()
      require(!f.events.contains("split") && f.events.takeRight(3) == Vector("tree", "views", "status"))
    }
  }
