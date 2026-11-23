package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.{EntryScope, EntryScopeSwitch}

class EntryScopeSwitchSuite extends munit.FunSuite:
  test("initial scope selects matching segment without firing callback") {
    var selected = Vector.empty[EntryScope]
    val control = EntryScopeSwitch(EntryScope.AllEntries, scope => selected :+= scope)

    assertEquals(control.selectedScopeForTest, EntryScope.AllEntries)
    assertEquals(selected, Vector.empty)
  }

  test("clicking a scope reports that scope") {
    var selected = Vector.empty[EntryScope]
    val control = EntryScopeSwitch(EntryScope.ThisMenu, scope => selected :+= scope)

    control.clickScopeForTest(EntryScope.AllEntries)

    assertEquals(selected, Vector(EntryScope.AllEntries))
  }

  test("disabled reason disables both choices and appears in tooltip") {
    val control = EntryScopeSwitch(EntryScope.ThisMenu, _ => ())

    control.setScopeEnabled(enabled = false, Some("Patch source filter controls this view."))

    assert(!control.isEnabled)
    assert(control.tooltipForTest(EntryScope.ThisMenu).contains("Patch source filter controls this view."))
  }

  test("uses compact tab height") {
    val control = EntryScopeSwitch(EntryScope.ThisMenu, _ => ())

    assertEquals(control.getPreferredSize.height, 28)
    assert(control.getPreferredSize.width <= 230)
  }
end EntryScopeSwitchSuite
