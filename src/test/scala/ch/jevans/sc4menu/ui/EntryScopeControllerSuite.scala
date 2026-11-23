package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.{EntryFilterPreferences, EntryScopeContextPreferences, EntryScopePreferences}
import ch.jevans.sc4menu.menu.{MenuEntryRef, PatchedItemKind, PatchTargetReference}
import java.awt.Point
import java.util.logging.Logger
import javax.swing.{JTextField, SwingUtilities}
import javax.swing.event.{DocumentEvent, DocumentListener}

class EntryScopeControllerSuite extends munit.FunSuite:
  private def onEdt(body: => Unit): Unit = SwingUtilities.invokeAndWait(() => body)
  private val ref = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2))
  private val selected = TableSelectionState(Set("menu" -> ref), 0)
  private val viewport = TableViewportState(Point(0, 40), Some("menu" -> ref), 3)

  private class Fixture(initial: EntryScope = EntryScope.ThisMenu):
    var events = Vector.empty[String]
    var patchActive = false
    var entriesSelected = true
    var table = EntryScopeTableState(None, None)
    var staged: Option[EntryScopeRuntimeState] = None
    var saved = Vector.empty[(EntryFilterPreferences, String, EntryScopePreferences)]
    var refreshes = Vector.empty[Boolean]
    var searchCallbacks = 0
    var failStage = false
    val search = JTextField("menu search")
    val preferences = EntryScopePreferences(
      thisMenu = EntryScopeContextPreferences("menu search", EntryFilterPreferences.Default),
      allEntries = EntryScopeContextPreferences("all search", EntryFilterPreferences.Default.copy(filterBySelectedMenu = false, showManagedOnly = true))
    )
    val controller: EntryScopeController = EntryScopeController(initial, preferences, new EntryScopeHost:
      override def searchText: String = search.getText
      override def setSearchText(text: String): Unit =
        events :+= "search"
        assert(controller.restoring)
        search.setText(text)
      override def captureTable(): EntryScopeTableState =
        events :+= "capture"
        table
      override def stageRestoration(state: EntryScopeRuntimeState): Unit =
        events :+= "stage"
        assert(controller.restoring)
        assertEquals(controller.filters, state.filters)
        staged = Some(state)
        if failStage then throw IllegalStateException("stage failure")
      override def updateScopeSwitch(): Unit = events :+= "switch"
      override def persist(filters: EntryFilterPreferences, text: String, scopes: EntryScopePreferences): Unit =
        events :+= "persist"
        assert(!controller.restoring)
        saved :+= ((filters, text, scopes))
      override def refreshRows(selectFirst: Boolean): Unit =
        events :+= "refresh"
        refreshes :+= selectFirst
      override def patchSourceActive: Boolean = patchActive
      override def entriesTabSelected: Boolean = entriesSelected
      override def showPatchSourceDisabled(): Unit = events :+= "disabled",
      Logger.getAnonymousLogger()
    )
    search.getDocument.addDocumentListener(new DocumentListener:
      private def changed(): Unit =
        if !controller.restoring then
          searchCallbacks += 1
          if !patchActive then
            controller.remember(captureTable = false)
            controller.persist()
      override def insertUpdate(event: DocumentEvent): Unit = changed()
      override def removeUpdate(event: DocumentEvent): Unit = changed()
      override def changedUpdate(event: DocumentEvent): Unit = changed()
    )

  test("scope transition captures once then restores and persists before refreshing") { onEdt {
    val f = Fixture()
    f.table = EntryScopeTableState(Some(viewport), Some(selected))
    f.controller.requestSwitch(EntryScope.AllEntries)
    assertEquals(f.events, Vector("capture", "switch", "search", "stage", "persist", "refresh"))
    assertEquals(f.searchCallbacks, 0)
    assertEquals(f.refreshes, Vector(true))
    assertEquals(f.controller.state(EntryScope.ThisMenu).viewport, Some(viewport))
    assertEquals(f.controller.state(EntryScope.ThisMenu).selection, Some(selected))
    assertEquals(f.saved.last._3.thisMenu.searchText, "menu search")
    assertEquals(f.saved.last._3.allEntries.searchText, "all search")
    assert(f.controller.filters.showManagedOnly)
    f.events = Vector.empty
    f.controller.requestSwitch(EntryScope.ThisMenu)
    assertEquals(f.staged.flatMap(_.selection), Some(selected))
    assertEquals(f.staged.flatMap(_.viewport), Some(viewport))
    assertEquals(f.refreshes, Vector(true, false))
    assertEquals(f.events.count(_ == "capture"), 1)
  }}

  test("either saved selection or viewport suppresses selecting the first row") { onEdt {
    Vector(EntryScopeTableState(Some(viewport), None), EntryScopeTableState(None, Some(selected))).foreach { table =>
      val f = Fixture(EntryScope.AllEntries)
      f.table = table
      f.controller.remember(captureTable = true)
      f.controller.requestSwitch(EntryScope.ThisMenu)
      f.controller.requestSwitch(EntryScope.AllEntries)
      assertEquals(f.refreshes.last, false)
    }
  }}

  test("same scope updates switch without capture persistence or refresh") { onEdt {
    val f = Fixture()
    f.controller.requestSwitch(EntryScope.ThisMenu)
    assertEquals(f.events, Vector("switch"))
    assertEquals(f.saved, Vector.empty)
    assertEquals(f.refreshes, Vector.empty)
  }}

  test("tree selection switches only for active user intent and omits row refresh") { onEdt {
    val f = Fixture(EntryScope.AllEntries)
    f.controller.switchForTreeSelection(false)
    f.entriesSelected = false
    f.controller.switchForTreeSelection(true)
    f.entriesSelected = true
    f.patchActive = true
    f.controller.switchForTreeSelection(true)
    assertEquals(f.events, Vector.empty)
    f.patchActive = false
    f.controller.switchForTreeSelection(true)
    assertEquals(f.events, Vector("capture", "switch", "search", "stage", "persist"))
    assertEquals(f.controller.currentScope, EntryScope.ThisMenu)
    assertEquals(f.refreshes, Vector.empty)
  }}

  test("patch source and inactive tab guard requested switch and toggle differently") { onEdt {
    val f = Fixture()
    f.entriesSelected = false
    f.controller.toggle()
    assertEquals(f.events, Vector.empty)
    f.patchActive = true
    f.controller.requestSwitch(EntryScope.AllEntries)
    assertEquals(f.events, Vector("switch", "disabled"))
    f.events = Vector.empty
    f.entriesSelected = true
    f.controller.toggle()
    assertEquals(f.events, Vector("disabled"))
    assertEquals(f.controller.currentScope, EntryScope.ThisMenu)
  }}

  test("temporary patch scope restores ordinary state without preference persistence") { onEdt {
    val f = Fixture()
    f.table = EntryScopeTableState(Some(viewport), Some(selected))
    f.controller.rememberBeforePatchSource()
    f.patchActive = true
    f.controller.applyFilters(EntryFilterPreferences.PatchSourceContents, persist = false)
    f.search.setText("")
    // MainWindow calls rememberBeforePatchSource only on first entry, retaining the ordinary scope across replacements.
    f.controller.applyFilters(EntryFilterPreferences.PatchSourceContents, persist = false)
    assertEquals(f.events.count(_ == "capture"), 1)
    assertEquals(f.saved, Vector.empty)
    f.patchActive = false
    var fallbackCalls = 0
    val scope = f.controller.consumeScopeBeforePatchSource { fallbackCalls += 1; EntryScope.AllEntries }
    assertEquals(scope, EntryScope.ThisMenu)
    assertEquals(fallbackCalls, 0)
    f.controller.restore(scope)
    f.controller.remember(captureTable = false)
    assertEquals(f.search.getText, "menu search")
    assertEquals(f.staged.flatMap(_.selection), Some(selected))
    assertEquals(f.saved, Vector.empty)
    assertEquals(f.controller.consumeScopeBeforePatchSource(EntryScope.AllEntries), EntryScope.AllEntries)
  }}

  test("nested restoration and throwing view callback retain and release suppression") { onEdt {
    val f = Fixture()
    f.controller.withRestoration {
      f.controller.restore(EntryScope.AllEntries)
      assert(f.controller.restoring)
      f.controller.persist()
      f.search.setText("restoring")
      assertEquals(f.searchCallbacks, 0)
    }
    assert(!f.controller.restoring)
    assertEquals(f.saved, Vector.empty)
    f.failStage = true
    intercept[IllegalStateException](f.controller.requestSwitch(EntryScope.ThisMenu))
    assert(!f.controller.restoring)
    assertEquals(f.saved, Vector.empty)
    assertEquals(f.refreshes, Vector.empty)
  }}

  test("remember without capture preserves table state and filter-only change saves once") { onEdt {
    val f = Fixture()
    f.table = EntryScopeTableState(Some(viewport), Some(selected))
    f.controller.remember(captureTable = true)
    f.table = EntryScopeTableState(None, None)
    f.controller.applyFilters(f.controller.filters.copy(showBlocked = true), persist = true)
    assertEquals(f.events.count(_ == "capture"), 1)
    assertEquals(f.saved.size, 1)
    assertEquals(f.controller.state(EntryScope.ThisMenu).selection, Some(selected))
    assertEquals(f.controller.state(EntryScope.ThisMenu).viewport, Some(viewport))
    f.controller.applyFilters(f.controller.filters, persist = true)
    assertEquals(f.saved.size, 1)
    f.controller.resetPreferences()
    assertEquals(f.controller.state(EntryScope.ThisMenu).selection, None)
    assert(f.controller.filters.showBlocked)
  }}
