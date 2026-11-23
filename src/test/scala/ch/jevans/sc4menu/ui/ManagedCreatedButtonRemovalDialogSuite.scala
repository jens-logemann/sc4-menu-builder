package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedButtonRemovalDisposition

class ManagedCreatedButtonRemovalDialogSuite extends munit.FunSuite:
  test("created button removal uses a simple remove choice when there are no contained changes") {
    val model = ManagedCreatedButtonRemovalDialog.choiceModel(containedChanges = 0, orphanedEntries = 0)

    assertEquals(model.messageKey, "managedButtonRemove.confirm.message.noContained")
    assertEquals(
      model.choices.map(choice => choice.labelKey -> choice.disposition),
      Vector(
        "managedButtonRemove.option.removeButton" -> Some(ManagedButtonRemovalDisposition.RemoveContainedChanges),
        "common.cancel" -> None
      )
    )
  }

  test("created button removal keeps contained-change choices when dependent entry changes exist") {
    val model = ManagedCreatedButtonRemovalDialog.choiceModel(containedChanges = 3, orphanedEntries = 2)

    assertEquals(model.messageKey, "managedButtonRemove.confirm.message")
    assertEquals(model.containedChanges, 3)
    assertEquals(model.orphanedEntries, 2)
    assertEquals(
      model.choices.map(choice => choice.labelKey -> choice.disposition),
      Vector(
        "managedButtonRemove.option.removeContained" -> Some(ManagedButtonRemovalDisposition.RemoveContainedChanges),
        "managedButtonRemove.option.orphanEntries" -> Some(ManagedButtonRemovalDisposition.OrphanContainedEntries),
        "common.cancel" -> None
      )
    )
  }
