package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedMenuChange, ManagedMenuOperation}
import ch.jevans.sc4menu.menu.{MenuButtonRef, MenuEntryRef, MenuReorderOrigin, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}
import ch.jevans.sc4menu.ui.MainWindowMutationDelta

class MainWindowMutationDeltaSuite extends munit.FunSuite:
  test("entry placement operations report affected parents and analysis impact") {
    val entry = menuEntry()
    val delta =
      MainWindowMutationDelta.fromManagedChanges(
        Vector(
          ManagedMenuChange("move", ManagedMenuOperation.MoveAssignment("0xAAAA0001", "0xBBBB0002", entry))
        )
      )

    assertEquals(delta.parentIds, Set("0xAAAA0001", "0xBBBB0002"))
    assertEquals(delta.entries, Set(entry))
    assert(delta.entryPlacementOrOrderAffected)
    assert(delta.affectsEntryRows)
    assert(delta.affectsEntryAnalysis)
    assert(!delta.affectsTree)
  }

  test("entry display resource edits affect rows without invalidating placement analysis") {
    val target = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222))
    val delta =
      MainWindowMutationDelta.fromManagedChanges(
        Vector(
          ManagedMenuChange(
            "resource",
            ManagedMenuOperation.EditDisplayResources(
              target,
              DisplayResourceBinding(target.targetTgi),
              Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Edited Name"))
            )
          )
        )
      )

    assertEquals(delta.resourceTargets, Set(target))
    assert(delta.entryDisplayAffected)
    assert(delta.affectsEntryRows)
    assert(!delta.affectsEntryAnalysis)
    assert(!delta.affectsTree)
  }

  test("button icon resource edits affect tree icons and selected button details") {
    val target = DisplayResourceTarget(DisplayResourceOwnerKind.MenuButton, TgiKey(TgiKey.ExemplarType, 0x33333333, 0x44444444))
    val delta =
      MainWindowMutationDelta.fromManagedChanges(
        Vector(
          ManagedMenuChange(
            "button-resource",
            ManagedMenuOperation.EditDisplayResources(
              target,
              DisplayResourceBinding(target.targetTgi),
              Vector(DisplayResourceEdit.IconPng(Vector(1, 2, 3)))
            )
          )
        )
      )

    assertEquals(delta.buttons, Set(MenuButtonRef(target.targetTgi)))
    assert(delta.buttonDisplayAffected)
    assert(delta.buttonIconPossiblyAffected)
    assert(delta.affectsTree)
    assert(!delta.affectsEntryRows)
    assert(!delta.affectsEntryAnalysis)
  }

  test("button name resource edits affect entry rows because menu labels can change") {
    val target = DisplayResourceTarget(DisplayResourceOwnerKind.MenuButton, TgiKey(TgiKey.ExemplarType, 0x33333333, 0x44444444))
    val delta =
      MainWindowMutationDelta.fromManagedChanges(
        Vector(
          ManagedMenuChange(
            "button-name",
            ManagedMenuOperation.EditDisplayResources(
              target,
              DisplayResourceBinding(target.targetTgi),
              Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Edited Button"))
            )
          )
        )
      )

    assert(delta.buttonDisplayAffected)
    assert(delta.entryMenuLabelsAffected)
    assert(delta.affectsTree)
    assert(delta.affectsEntryRows)
    assert(!delta.affectsEntryAnalysis)
  }

  test("derived reorder includes trigger parents and entries") {
    val entry = menuEntry()
    val delta =
      MainWindowMutationDelta.fromManagedChanges(
        Vector(
          ManagedMenuChange(
            "derived",
            ManagedMenuOperation.Reorder(
              "0xBBBB0002",
              Vector(entry),
              Set.empty,
              Vector(10),
              MenuReorderOrigin.DerivedFromPlacement(
                Vector(
                  ch.jevans.sc4menu.menu.MenuPlacementOrderTrigger(
                    ch.jevans.sc4menu.menu.MenuPlacementChangeKind.Move,
                    "0xAAAA0001",
                    "0xBBBB0002",
                    entry
                  )
                )
              )
            )
          )
        )
      )

    assertEquals(delta.parentIds, Set("0xAAAA0001", "0xBBBB0002"))
    assertEquals(delta.entries, Set(entry))
    assert(delta.entryPlacementOrOrderAffected)
  }

  private def menuEntry(): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
end MainWindowMutationDeltaSuite
