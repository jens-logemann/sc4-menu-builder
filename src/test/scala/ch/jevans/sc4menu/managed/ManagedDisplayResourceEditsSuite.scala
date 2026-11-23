package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.dbpf.DbpfWritableProperty
import ch.jevans.sc4menu.managed.{ManagedDisplayResourceEdit, ManagedDisplayResourceEdits}
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuExportPlan, MenuExportWriteIssue, MenuExportWriter}
import ch.jevans.sc4menu.model.{GeneratedPatchIds, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}

class ManagedDisplayResourceEditsSuite extends munit.FunSuite:
  test("conflicting edits to shared LTEXT and PNG keys block DBPF export") {
    val sharedName = TgiKey(TgiKey.LTextType, 0x33333333, 0x44444444)
    val sharedIcon = 0x55555555
    val firstTarget = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val secondTarget = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222223)
    def edit(id: String, label: String, target: TgiKey, name: String, icon: Byte): ManagedDisplayResourceEdit =
      ManagedDisplayResourceEdit(
        id,
        DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target, Some(label)),
        DisplayResourceBinding(target, nameKey = Some(sharedName), iconInstanceId = Some(sharedIcon)),
        Vector(
          DisplayResourceEdit.Text(DisplayTextField.Name, name),
          DisplayResourceEdit.IconPng(Vector(icon))
        )
      )
    val plan =
      ManagedDisplayResourceEdits.toPlan(
        Vector(
          edit("first", "First Building", firstTarget, "First Name", 1),
          edit("second", "Second Building", secondTarget, "Second Name", 2)
        )
      )

    assertEquals(plan.conflicts.size, 2)
    assertEquals(plan.conflicts.flatMap(_.owners).toSet, Set("First Building", "Second Building"))
    assertEquals(plan.ltexts.map(_.text), Vector("First Name"))
    assertEquals(plan.pngs.map(_.bytes.toVector), Vector(Vector[Byte](1)))
    val issues =
      MenuExportWriter.validate(
        MenuExportPlan.fromDraft(MenuEditDraft(MenuAssignmentIndex.Empty)),
        resourcePlan = plan
      )
    assertEquals(issues.count { case MenuExportWriteIssue.ConflictingDisplayResource(_) => true; case _ => false }, 2)
    assert(!issues.contains(MenuExportWriteIssue.NoChangedTargets))
  }

  test("merges repeated edits for the same target and binding before planning resources") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val binding = DisplayResourceBinding(target)
    val first =
      ManagedDisplayResourceEdit(
        "first",
        DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target, Some("Old label")),
        binding,
        Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Old Name"))
      )
    val second =
      ManagedDisplayResourceEdit(
        "second",
        DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target, Some("New label")),
        binding,
        Vector(
          DisplayResourceEdit.Text(DisplayTextField.Name, "New Name"),
          DisplayResourceEdit.Text(DisplayTextField.Description, "New Description")
        )
      )

    val plan = ManagedDisplayResourceEdits.toPlan(Vector(first, second))

    assertEquals(plan.patches.size, 1)
    assertEquals(plan.ltexts.map(_.text), Vector("New Name", "New Description"))
  }

  test("menu button edits generate new resources and patch existing display keys") {
    val target = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0xae352d86)
    val change =
      ManagedDisplayResourceEdit(
        "button",
        DisplayResourceTarget(DisplayResourceOwnerKind.MenuButton, target, Some("SimFox Trees")),
        DisplayResourceBinding(
          target,
          nameKey = Some(TgiKey(TgiKey.LTextType, 0x123007bb, 0xae352d86)),
          descriptionKey = Some(TgiKey(TgiKey.LTextType, 0x123006aa, 0xae352d86)),
          iconInstanceId = Some(0xae352d86)
        ),
        Vector(
          DisplayResourceEdit.Text(DisplayTextField.Name, "SimFox Trees - edited"),
          DisplayResourceEdit.IconPng(Vector[Byte](1, 2, 3))
        )
      )

    val plan = ManagedDisplayResourceEdits.toPlan(Vector(change))

    assertEquals(plan.ltexts.size, 1)
    assertEquals(plan.ltexts.head.entryTgi.gid, GeneratedPatchIds.GeneratedResourceGroupId)
    assertEquals(plan.ltexts.head.text, "SimFox Trees - edited")
    assertEquals(plan.pngs.size, 1)
    assertNotEquals(plan.pngs.head.entryTgi.iid, 0xae352d86)
    val patch = plan.patches.headOption.getOrElse(fail("expected button resource patch"))
    assertEquals(patch.targetPairs, Vector(target.gid -> target.iid))
    assert(patch.properties.exists(propertyId(_) == Sc4SubmenuProperties.UserVisibleNameKey))
    assert(patch.properties.exists(propertyId(_) == Sc4SubmenuProperties.ItemIcon))
  }

  private def propertyId(property: DbpfWritableProperty): Int =
    property match
      case DbpfWritableProperty.U32Single(id, _)    => id
      case DbpfWritableProperty.U32Multi(id, _)     => id
      case DbpfWritableProperty.StringSingle(id, _) => id
end ManagedDisplayResourceEditsSuite
