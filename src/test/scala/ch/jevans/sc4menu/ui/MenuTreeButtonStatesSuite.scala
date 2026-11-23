package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{
  ManagedDisplayResourceEdit,
  ManagedProjectHealth,
  ManagedProjectHealthIssue,
  ManagedProjectHealthState,
  ManagedResourceOutputFindings,
  ManagedResourceOutputKey
}
import ch.jevans.sc4menu.menu.{
  LocatedSubmenuButton,
  MenuAssignmentIndex,
  MenuButtonDraftIndex,
  MenuButtonRef,
  MenuEditDraft,
  MenuTopology,
  SubmenuButtonDefinition
}
import ch.jevans.sc4menu.model.{Hex, ItemButtonClass, TgiKey}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}
import ch.jevans.sc4menu.ui.{MenuTreeButtonState, MenuTreeButtonStates}

import java.nio.file.Path

class MenuTreeButtonStatesSuite extends munit.FunSuite:
  test("marks menu buttons with managed display edits without overriding generated output state") {
    val editedButton = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0xae352d86)
    val generatedButton = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x34e40b3d)
    val entry = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)

    val states =
      MenuTreeButtonStates.withDisplayEdits(
        Map(generatedButton -> MenuTreeButtonState.ManagedPending),
        Vector(
          resourceEdit(DisplayResourceOwnerKind.MenuButton, editedButton),
          resourceEdit(DisplayResourceOwnerKind.MenuButton, generatedButton),
          resourceEdit(DisplayResourceOwnerKind.Entry, entry)
        )
      )

    assertEquals(
      states,
      Map(
        editedButton -> MenuTreeButtonState.DisplayEdited,
        generatedButton -> MenuTreeButtonState.ManagedPending
      )
    )
  }

  test("does not mark menu buttons when display resource edit is already satisfied") {
    val editedButton = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0xae352d86)
    val edit = resourceEdit(DisplayResourceOwnerKind.MenuButton, editedButton)
    val health =
      ManagedProjectHealth(
        ManagedProjectHealthState.Current,
        Vector.empty,
        Vector.empty,
        managedChangeCount = 1,
        pendingTargetCount = 0,
        resourceOutputEvaluated = true,
        resourceKeysByChangeId =
          Map(edit.changeId -> Set(ManagedResourceOutputKey.Png(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0xae352d86))))
      )

    val states =
      MenuTreeButtonStates.withDisplayEdits(Map.empty, Vector(edit), health)

    assertEquals(states, Map.empty)
    assertEquals(MenuTreeButtonStates.activeDisplayEditedButtonTgis(Vector(edit), health), Set.empty)
  }

  test("keeps menu button display edits active when the matching output resource is stale") {
    val editedButton = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0xae352d86)
    val key = ManagedResourceOutputKey.Png(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0xae352d86))
    val edit = resourceEdit(DisplayResourceOwnerKind.MenuButton, editedButton)
    val health =
      ManagedProjectHealth(
        ManagedProjectHealthState.OutputStale,
        Vector(ManagedProjectHealthIssue.StaleResourceOutput(1)),
        Vector.empty,
        managedChangeCount = 1,
        pendingTargetCount = 0,
        resourceOutputEvaluated = true,
        resourceFindings = ManagedResourceOutputFindings(
          staleResources = 1,
          extraResources = 0,
          externalOverrides = Vector.empty,
          diagnostics = Vector.empty,
          staleKeys = Set(key)
        ),
        resourceKeysByChangeId = Map(edit.changeId -> Set(key))
      )

    val states =
      MenuTreeButtonStates.withDisplayEdits(Map.empty, Vector(edit), health)

    assertEquals(states, Map(editedButton -> MenuTreeButtonState.DisplayEdited))
    assertEquals(MenuTreeButtonStates.activeDisplayEditedButtonTgis(Vector(edit), health), Set(editedButton))
  }

  test("marks effective button moves as pending in the tree") {
    val source = "0xAAAAAAAA"
    val target = "0xBBBBBBBB"
    val moved = button(0x10000001, "0x10000001", source, Some(0))
    val draft =
      MenuEditDraft(MenuAssignmentIndex.Empty)
        .moveButton(source, target, MenuButtonRef.from(moved))

    val states =
      MenuTreeButtonStates.withDraftButtonChanges(
        Map.empty,
        MenuButtonDraftIndex.fromDraft(topologyFor(Vector(moved)), draft)
      )

    assertEquals(states, Map(moved.definition.entryTgi -> MenuTreeButtonState.ManagedPending))
  }

  test("does not mark replayed button moves that already match the loaded topology") {
    val source = "0xAAAAAAAA"
    val target = "0xBBBBBBBB"
    val moved = button(0x10000001, "0x10000001", target, Some(0))
    val draft =
      MenuEditDraft(MenuAssignmentIndex.Empty)
        .moveButton(source, target, MenuButtonRef.from(moved))

    val states =
      MenuTreeButtonStates.withDraftButtonChanges(
        Map.empty,
        MenuButtonDraftIndex.fromDraft(topologyFor(Vector(moved)), draft)
      )

    assertEquals(states, Map.empty)
  }

  test("effective button moves override display-only tree state but preserve stale output") {
    val source = "0xAAAAAAAA"
    val target = "0xBBBBBBBB"
    val moved = button(0x10000001, "0x10000001", source, Some(0))
    val stale = button(0x10000002, "0x10000002", source, Some(1))
    val draft =
      MenuEditDraft(MenuAssignmentIndex.Empty)
        .moveButton(source, target, MenuButtonRef.from(moved))
        .moveButton(source, target, MenuButtonRef.from(stale))

    val states =
      MenuTreeButtonStates.withDraftButtonChanges(
        Map(
          moved.definition.entryTgi -> MenuTreeButtonState.DisplayEdited,
          stale.definition.entryTgi -> MenuTreeButtonState.ManagedStaleOutput
        ),
        MenuButtonDraftIndex.fromDraft(topologyFor(Vector(moved, stale)), draft)
      )

    assertEquals(states(moved.definition.entryTgi), MenuTreeButtonState.ManagedPending)
    assertEquals(states(stale.definition.entryTgi), MenuTreeButtonState.ManagedStaleOutput)
  }

  private def resourceEdit(ownerKind: DisplayResourceOwnerKind, target: TgiKey): ManagedDisplayResourceEdit =
    ManagedDisplayResourceEdit(
      changeId = target.display,
      target = DisplayResourceTarget(ownerKind, target, Some("Edited")),
      binding = DisplayResourceBinding(target),
      edits = Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Edited"))
    )

  private def button(iid: Int, buttonId: String, parentId: String, itemOrder: Option[Int]): LocatedSubmenuButton =
    LocatedSubmenuButton(
      SubmenuButtonDefinition(
        entryTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, iid),
        buttonId = Some(buttonId),
        parentId = Some(parentId),
        buttonClass = Some(Hex.u32(ItemButtonClass.SubmenuButton.id)),
        order = itemOrder.map(Hex.u32),
        icon = None,
        nameKey = None,
        descriptionKey = None
      ),
      Path.of(s"button-$buttonId.dat")
    )

  private def topologyFor(buttons: Vector[LocatedSubmenuButton]): MenuTopology =
    MenuTopology(
      buttons = buttons,
      childrenByParentId = buttons
        .flatMap(button => button.parentId.map(_ -> button))
        .groupBy(_._1)
        .view
        .mapValues(_.map(_._2))
        .toMap,
      duplicateButtonIds = Map.empty,
      orphanEntries = Vector.empty,
      availableParents = Vector.empty
    )
end MenuTreeButtonStatesSuite
