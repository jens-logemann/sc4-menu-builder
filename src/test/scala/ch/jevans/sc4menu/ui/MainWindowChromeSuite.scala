package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import javax.swing.{JPanel, JTabbedPane, JTable}

class MainWindowChromeSuite extends munit.FunSuite:
  private class Fixture extends MainWindowChrome.Host:
    val pane = JTabbedPane()
    val treeBar = SearchFilterBar("tree", "", () => (), _ => ())
    val entryBar = SearchFilterBar("entries", "", () => (), _ => ())
    val scope = EntryScopeSwitch(EntryScope.ThisMenu, _ => ())
    val model = EntryTableModel()
    val table = JTable(model)
    val exportPanel = ExportPreviewPanel()
    var diagnosticConstruction: Option[Int] = None
    lazy val diagnostics =
      diagnosticConstruction = Some(pane.getTabCount)
      DiagnosticsPanel(_ => (), _ => None, () => ())
    val noop: () => Unit = () => ()
    val maintenance = MaintenanceMenuButton(MaintenanceMenuButton.Actions(
      noop, noop, noop, noop, noop, noop, noop, noop, noop, noop, noop, noop, () => false))
    val activity = BackgroundActivityIndicator()
    var events = Vector.empty[String]
    var title = ""
    var dirty = false
    val owner = MainWindowChrome(MainWindowChrome.Surfaces(treeBar, entryBar, scope, model, table,
      exportPanel, () => diagnostics, maintenance, activity), this)
    def tabs = Some(pane)
    def persistTab(selected: Option[String]): Unit = events :+= s"persist:${selected.getOrElse("none")}"
    def showHelp(topic: String): Unit = events :+= s"help:$topic"
    def refreshDeferredPreview(): Unit = events :+= "preview"
    def queueOutputHealth(): Unit = events :+= "health"
    def refreshRebuildBanner(): Unit = events :+= "banner"
    def refreshDraftTitle(): Unit = { events :+= "draft"; owner.showModified(dirty) }
    def setWindowTitle(value: String): Unit = { title = value; events :+= "title" }
    def install(selected: Option[String] = None): Unit = owner.installTabs(pane, JPanel(), selected)
  private def fixture(language: String = "en")(run: Fixture => Unit): Unit = SwingDispatch.onEdtAndWait {
    val previous = I18n.languageTag
    try
      I18n.setLanguageTag(language)
      run(new Fixture)
    finally I18n.setLanguageTag(previous)
  }

  test("remembered stable tab restores before listener effects and diagnostics remains lazy") {
    fixture() { f =>
      require(f.diagnosticConstruction.isEmpty)
      f.install(Some(UiTabIds.Diagnostics))
      require(f.pane.getSelectedIndex == 2 && f.events.isEmpty)
      require(f.diagnosticConstruction.contains(2))
      require((0 until 3).map(index => UiTabIds.tabId(f.pane, index)).toVector ==
        Vector(Some(UiTabIds.Entries), Some(UiTabIds.Export), Some(UiTabIds.Diagnostics)))
      require(f.pane.getToolTipTextAt(0).contains(I18n.text("tab.entries.tooltip")))
    }
  }
  test("translated remembered title selects the corresponding stable tab") {
    fixture("de") { f =>
      f.install(Some(I18n.text("tab.export")))
      require(f.pane.getSelectedIndex == 1 && f.events.isEmpty)
      f.pane.setSelectedIndex(2)
      require(f.events == Vector("persist:diagnostics", "preview", "health"))
    }
  }
  test("unknown saved tab retains initial entries selection without callbacks") {
    fixture() { f =>
      f.install(Some("missing"))
      require(f.pane.getSelectedIndex == 0 && f.events.isEmpty)
    }
  }
  test("onboarding stays disabled until enabled while preview and Health always follow persistence") {
    fixture() { f =>
      f.install()
      f.pane.setSelectedIndex(1)
      require(f.events == Vector("persist:export", "preview", "health"))
      f.events = Vector.empty
      f.owner.enableOnboarding()
      f.pane.setSelectedIndex(2)
      require(f.events == Vector("persist:diagnostics", s"help:${HelpTopicIds.Diagnostics}", "preview", "health"))
    }
  }
  test("all ordinary tab identities map to their onboarding topics in exact callback order") {
    fixture() { f =>
      f.install(Some(UiTabIds.Diagnostics))
      f.owner.enableOnboarding()
      for (index, id, topic) <- Vector((0, UiTabIds.Entries, HelpTopicIds.Entries),
          (1, UiTabIds.Export, HelpTopicIds.Export), (2, UiTabIds.Diagnostics, HelpTopicIds.Diagnostics)) do
        f.events = Vector.empty
        f.pane.setSelectedIndex(index)
        require(f.events == Vector(s"persist:$id", s"help:$topic", "preview", "health"))
    }
  }
  test("empty selection persists None and skips onboarding while retaining preview and Health") {
    fixture() { f =>
      f.install()
      f.owner.enableOnboarding()
      f.pane.setSelectedIndex(-1)
      require(f.events == Vector("persist:none", "preview", "health"))
    }
  }
  test("modified presentation updates titles and tooltips without replacing tab identities or selection") {
    fixture() { f =>
      f.install(Some(UiTabIds.Export))
      f.owner.showModified(true)
      require(f.title == s"${Sc4pacLookAndFeel.AppName} *")
      require(f.pane.getTitleAt(1) == s"${I18n.text("tab.export")} *")
      require(f.pane.getSelectedIndex == 1 && UiTabIds.tabId(f.pane, 1).contains(UiTabIds.Export))
      require(f.events == Vector("title"))
      f.owner.showModified(false)
      require(f.title == Sc4pacLookAndFeel.AppName && f.pane.getTitleAt(1) == I18n.text("tab.export"))
    }
  }
  test("language refresh retains searches and selection while updating columns before banner and title") {
    fixture() { f =>
      f.install(Some(UiTabIds.Diagnostics))
      f.treeBar.setSearchText("tree search")
      f.entryBar.setSearchText("entry search")
      f.model.addTableModelListener(_ =>
        require(f.treeBar.searchField.getClientProperty("JTextField.placeholderText") == I18n.text("tree.search.placeholder"))
        require(f.entryBar.searchField.getClientProperty("JTextField.placeholderText") == I18n.text("entries.search.placeholder"))
        f.events :+= "columns")
      I18n.setLanguageTag("de")
      f.dirty = true
      f.owner.refreshLocalized()
      require(f.events == Vector("columns", "banner", "draft", "title"))
      require(f.treeBar.searchText == "tree search" && f.entryBar.searchText == "entry search")
      require(f.pane.getSelectedIndex == 2 && f.pane.getTitleAt(2) == I18n.text("tab.diagnostics"))
      require(f.table.getColumnModel.getColumn(0).getPreferredWidth == 420)
      require(f.table.getColumnModel.getColumn(1).getMaxWidth == 140)
      require(f.pane.getTitleAt(1).endsWith(" *"))
    }
  }
