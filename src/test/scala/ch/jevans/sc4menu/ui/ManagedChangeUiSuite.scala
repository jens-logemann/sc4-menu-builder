package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedChangeKind, ManagedChangeRemoval, ManagedChangeRemovalPreview, ManagedChangeScope}
import ch.jevans.sc4menu.menu.{MenuEntryRef, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.ui.{ManagedChangeRemovalDialog, ManagedChangeUi}

import javax.swing.JMenu

class ManagedChangeUiSuite extends munit.FunSuite:
  test("removal options only include managed change kinds that affect the scope") {
    val options =
      ManagedChangeUi.removalOptions(
        ManagedChangeScope.WholeGame,
        removal =>
          removal.kinds match
            case kinds if kinds == Set(ManagedChangeKind.Move)    => preview(1)
            case kinds if kinds == Set(ManagedChangeKind.Reorder) => preview(2)
            case kinds if kinds == ManagedChangeKind.All          => preview(3)
            case _                                                => ManagedChangeRemovalPreview.Empty
      )

    assertEquals(options.map(_.label), Vector("Moves (1)", "Order Changes (2)", "All Managed Changes (3)"))
    assertEquals(options.map(_.removal.kinds), Vector(Set(ManagedChangeKind.Move), Set(ManagedChangeKind.Reorder), ManagedChangeKind.All))
  }

  test("removal options show dependent derived order support separately") {
    val options =
      ManagedChangeUi.removalOptions(
        ManagedChangeScope.WholeGame,
        removal =>
          removal.kinds match
            case kinds if kinds == Set(ManagedChangeKind.Move) => ManagedChangeRemovalPreview(matchingChanges = 3, removedChanges = 4, updatedChanges = 0)
            case _                                             => ManagedChangeRemovalPreview.Empty
      )

    assertEquals(options.map(_.label), Vector("Moves (3 + 1 Derived Order Support)"))
    assertEquals(options.map(_.affectedChanges), Vector(4))
  }

  test("confirmation message leads with the selected scope and lists affected assignments separately") {
    val message =
      ManagedChangeRemovalDialog.confirmationMessage(
        ManagedChangeRemoval(ManagedChangeScope.Entries(Set(entry(0x11111111, 0x22222222))), Set(ManagedChangeKind.Move)),
        "42 selected entries",
        ManagedChangeRemovalPreview(matchingChanges = 42, removedChanges = 84, updatedChanges = 0)
      )

    assert(message.startsWith("Remove managed changes from 42 selected entries?"))
    assert(message.contains("Managed assignments: 42"))
    assert(message.contains("Dependent support changes will also be removed: Derived Order Support: 42"))
    assert(message.contains("Generated DBPF output may become stale until it is rebuilt."))
    assert(!message.startsWith("Remove 84 managed change(s)"))
  }

  test("confirmation message keeps selected entry count distinct from copied assignment fanout") {
    val message =
      ManagedChangeRemovalDialog.confirmationMessage(
        ManagedChangeRemoval(ManagedChangeScope.Entries(Set(entry(0x11111111, 0x22222222))), Set(ManagedChangeKind.Copy)),
        "92 selected entries",
        ManagedChangeRemovalPreview(matchingChanges = 94, removedChanges = 94, updatedChanges = 0)
      )

    assert(message.startsWith("Remove managed changes from 92 selected entries?"))
    assert(message.contains("Managed assignments: 94"))
    assert(!message.startsWith("Remove 94 managed change(s)"))
    assert(!message.contains("Dependent support changes"))
  }

  test("menu-scoped selected entry removals keep the selected-entry label") {
    val label =
      ManagedChangeUi.removalScopeLabel(
        ManagedChangeScope.Menu("0xCA188B41", Set(entry(0x11111111, 0x22222222))),
        "92 selected entries",
        parentId => s"Parent $parentId"
      )

    assertEquals(label, "92 selected entries")
  }

  test("generic menu-scoped removals still resolve to the menu label") {
    val label =
      ManagedChangeUi.removalScopeLabel(
        ManagedChangeScope.Menu("0xCA188B41", Set(entry(0x11111111, 0x22222222))),
        "selected menu",
        parentId => s"Parent $parentId"
      )

    assertEquals(label, "Parent 0xCA188B41")
  }

  test("button creation removal labels dependent work as contained changes") {
    val options =
      ManagedChangeUi.removalOptions(
        ManagedChangeScope.WholeGame,
        removal =>
          removal.kinds match
            case kinds if kinds == Set(ManagedChangeKind.ButtonCreate) =>
              ManagedChangeRemovalPreview(matchingChanges = 1, removedChanges = 4, updatedChanges = 0)
            case _ =>
              ManagedChangeRemovalPreview.Empty
      )

    assertEquals(options.map(_.label), Vector("Generated Submenu Buttons (1 + 3 Contained Changes)"))
  }

  test("removal options are absent when the scope has no managed changes") {
    val options =
      ManagedChangeUi.removalOptions(
        ManagedChangeScope.WholeGame,
        _ => ManagedChangeRemovalPreview.Empty
      )

    assertEquals(options, Vector.empty)
  }

  test("single removal option is shown as a top-level popup action") {
    val item =
      ManagedChangeUi.removalScopeMenu(
        "Remove Managed Changes for Entry",
        ManagedChangeScope.WholeGame,
        "the whole game",
        removal =>
          removal.kinds match
            case kinds if kinds == Set(ManagedChangeKind.Move) => preview(1)
            case _                                             => ManagedChangeRemovalPreview.Empty,
        (_, _) => ()
      ).getOrElse(fail("expected removal item"))

    assert(!item.isInstanceOf[JMenu])
    assertEquals(item.getText, "Remove Moves (1)")
  }

  test("multiple removal options remain grouped in a submenu") {
    val item =
      ManagedChangeUi.removalScopeMenu(
        "Remove Managed Changes for Entry",
        ManagedChangeScope.WholeGame,
        "the whole game",
        removal =>
          removal.kinds match
            case kinds if kinds == Set(ManagedChangeKind.Move)    => preview(1)
            case kinds if kinds == Set(ManagedChangeKind.Reorder) => preview(1)
            case kinds if kinds == ManagedChangeKind.All          => preview(2)
            case _                                                => ManagedChangeRemovalPreview.Empty,
        (_, _) => ()
      ).getOrElse(fail("expected removal menu"))

    assert(item.isInstanceOf[JMenu])
    assertEquals(item.getText, "Remove Managed Changes for Entry")
  }

  test("managed change labels use title-style capitalization") {
    assertEquals(ManagedChangeUi.kindMenuLabel(ManagedChangeKind.Add), "Add Assignments")
    assertEquals(ManagedChangeUi.kindMenuLabel(ManagedChangeKind.Reorder), "Order Changes")
    assertEquals(ManagedChangeUi.kindMenuLabel(ManagedChangeKind.DerivedReorder), "Derived Order Support")
    assertEquals(ManagedChangeUi.kindMenuLabel(ManagedChangeKind.ResourceEdit), "Display Resource Edits")
    assertEquals(ManagedChangeUi.kindMenuLabel(ManagedChangeKind.ButtonCreate), "Generated Submenu Buttons")
    assertEquals(ManagedChangeUi.kindMenuLabel(ManagedChangeKind.Orphan), "Orphaned Entry Intents")
    assertEquals(ManagedChangeUi.kindSetLabel(Set(ManagedChangeKind.Add, ManagedChangeKind.Reorder)), "Add Assignments, Order Changes")
    assertEquals(ManagedChangeUi.kindSetLabel(ManagedChangeKind.All), "All Managed Change Kinds")
    assertEquals(ManagedChangeUi.dependentChangeLabel(Set(ManagedChangeKind.ButtonCreate)), "Contained Changes")
  }

  test("selected-entry removal options keep only change kinds that apply to every selected entry") {
    val first = entry(0x11111111, 0x22222222)
    val second = entry(0x33333333, 0x44444444)
    val options =
      ManagedChangeUi.removalOptionsForEntries(
        Vector(first, second),
        removal =>
          removal.scope match
            case ManagedChangeScope.Entry(candidate) if candidate == first =>
              removal.kinds match
                case kinds if kinds == Set(ManagedChangeKind.Move)    => preview(1)
                case kinds if kinds == Set(ManagedChangeKind.Reorder) => preview(1)
                case kinds if kinds == ManagedChangeKind.All          => preview(2)
                case _                                                => ManagedChangeRemovalPreview.Empty
            case ManagedChangeScope.Entry(candidate) if candidate == second =>
              removal.kinds match
                case kinds if kinds == Set(ManagedChangeKind.Move) => preview(1)
                case kinds if kinds == ManagedChangeKind.All       => preview(1)
                case _                                             => ManagedChangeRemovalPreview.Empty
            case ManagedChangeScope.Entries(entries) if entries == Set(first, second) =>
              removal.kinds match
                case kinds if kinds == Set(ManagedChangeKind.Move) => preview(2)
                case kinds if kinds == ManagedChangeKind.All       => preview(3)
                case _                                             => ManagedChangeRemovalPreview.Empty
            case _ =>
              ManagedChangeRemovalPreview.Empty
      )

    assertEquals(options.map(_.label), Vector("Moves (2)", "All Managed Changes (3)"))
    assertEquals(options.map(_.removal), Vector(
      ManagedChangeRemoval(ManagedChangeScope.Entries(Set(first, second)), Set(ManagedChangeKind.Move)),
      ManagedChangeRemoval(ManagedChangeScope.Entries(Set(first, second)), ManagedChangeKind.All)
    ))
  }

  private def preview(affected: Int): ManagedChangeRemovalPreview =
    ManagedChangeRemovalPreview(matchingChanges = affected, removedChanges = affected, updatedChanges = 0)

  private def entry(groupId: Int, instanceId: Int): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(groupId, instanceId), Some(8))
end ManagedChangeUiSuite
