package ch.jevans.sc4menu.resource

import ch.jevans.sc4menu.dbpf.DbpfWritableProperty
import ch.jevans.sc4menu.model.{GeneratedPatchIds, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceEditPlan, DisplayResourceKeyPolicy, DisplayTextField}

class DisplayResourceEditPlanSuite extends munit.FunSuite:
  test("reuses existing text and icon resources without patching exemplar keys") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val nameKey = TgiKey(TgiKey.LTextType, 0x33333333, 0x44444444)
    val descriptionKey = TgiKey(0x02026960, 0x55555555, 0x66666666)
    val plan =
      DisplayResourceEditPlan.build(
        DisplayResourceBinding(target, nameKey = Some(nameKey), descriptionKey = Some(descriptionKey), iconInstanceId = Some(0x77777777)),
        Vector(
          DisplayResourceEdit.Text(DisplayTextField.Name, "Name"),
          DisplayResourceEdit.Text(DisplayTextField.Description, "Description"),
          DisplayResourceEdit.IconPng(Vector[Byte](1, 2, 3))
        )
      )

    assertEquals(plan.patches, Vector.empty)
    assertEquals(plan.ltexts.map(resource => resource.entryTgi -> resource.text), Vector(
      nameKey -> "Name",
      TgiKey(TgiKey.LTextType, 0x55555555, 0x66666666) -> "Description"
    ))
    assertEquals(plan.pngs.map(_.entryTgi), Vector(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x77777777)))
    assertEquals(plan.writableEntries.size, 3)
  }

  test("creates generated resources and one cohort patch when exemplar keys are missing") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val plan =
      DisplayResourceEditPlan.build(
        DisplayResourceBinding(target),
        Vector(
          DisplayResourceEdit.Text(DisplayTextField.Name, "Name"),
          DisplayResourceEdit.Text(DisplayTextField.Description, "Description"),
          DisplayResourceEdit.IconPng(Vector[Byte](9, 8, 7))
        )
      )

    assertEquals(plan.ltexts.size, 2)
    assert(plan.ltexts.forall(_.entryTgi.tid == TgiKey.LTextType))
    assert(plan.ltexts.forall(_.entryTgi.gid == GeneratedPatchIds.GeneratedResourceGroupId))
    assertEquals(plan.pngs.size, 1)
    assertEquals(plan.pngs.head.entryTgi.tid, TgiKey.PngType)
    assertEquals(plan.pngs.head.entryTgi.gid, TgiKey.LotIconPngGroup)

    val patch = plan.patches.headOption.getOrElse(fail("expected generated key patch"))
    assertEquals(patch.entryTgi.gid, GeneratedPatchIds.ExemplarPatchGroupId)
    assertEquals(patch.targetPairs, Vector(target.gid -> target.iid))
    assertEquals(
      patch.properties,
      Vector(
        DbpfWritableProperty.U32Multi(
          Sc4SubmenuProperties.UserVisibleNameKey,
          Vector(plan.ltexts(0).entryTgi.tid, plan.ltexts(0).entryTgi.gid, plan.ltexts(0).entryTgi.iid)
        ),
        DbpfWritableProperty.U32Multi(
          Sc4SubmenuProperties.ItemDescriptionKey,
          Vector(plan.ltexts(1).entryTgi.tid, plan.ltexts(1).entryTgi.gid, plan.ltexts(1).entryTgi.iid)
        ),
        DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemIcon, plan.pngs.head.entryTgi.iid)
      )
    )
  }

  test("can force generated resources and patch existing exemplar keys") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val nameKey = TgiKey(TgiKey.LTextType, 0x33333333, 0x44444444)
    val descriptionKey = TgiKey(TgiKey.LTextType, 0x55555555, 0x66666666)
    val plan =
      DisplayResourceEditPlan.build(
        DisplayResourceBinding(target, nameKey = Some(nameKey), descriptionKey = Some(descriptionKey), iconInstanceId = Some(0x77777777)),
        Vector(
          DisplayResourceEdit.Text(DisplayTextField.Name, "Generated Name"),
          DisplayResourceEdit.Text(DisplayTextField.Description, "Generated Description"),
          DisplayResourceEdit.IconPng(Vector[Byte](1, 2, 3))
        ),
        keyPolicy = DisplayResourceKeyPolicy.GenerateAndPatchReferences
      )

    assertEquals(plan.ltexts.size, 2)
    assert(plan.ltexts.forall(_.entryTgi.gid == GeneratedPatchIds.GeneratedResourceGroupId))
    assertEquals(plan.ltexts.map(_.text), Vector("Generated Name", "Generated Description"))
    assertEquals(plan.pngs.size, 1)
    assertEquals(plan.pngs.head.entryTgi.gid, TgiKey.LotIconPngGroup)
    assertNotEquals(plan.pngs.head.entryTgi.iid, 0x77777777)

    val patch = plan.patches.headOption.getOrElse(fail("expected generated key patch"))
    assertEquals(patch.targetPairs, Vector(target.gid -> target.iid))
    assertEquals(
      patch.properties,
      Vector(
        DbpfWritableProperty.U32Multi(
          Sc4SubmenuProperties.UserVisibleNameKey,
          Vector(plan.ltexts(0).entryTgi.tid, plan.ltexts(0).entryTgi.gid, plan.ltexts(0).entryTgi.iid)
        ),
        DbpfWritableProperty.U32Multi(
          Sc4SubmenuProperties.ItemDescriptionKey,
          Vector(plan.ltexts(1).entryTgi.tid, plan.ltexts(1).entryTgi.gid, plan.ltexts(1).entryTgi.iid)
        ),
        DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemIcon, plan.pngs.head.entryTgi.iid)
      )
    )
  }

  test("avoids reserved generated resource and patch TGIs") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val first =
      DisplayResourceEditPlan.build(
        DisplayResourceBinding(target),
        Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Name"), DisplayResourceEdit.IconPng(Vector[Byte](1)))
      )
    val second =
      DisplayResourceEditPlan.build(
        DisplayResourceBinding(target),
        Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Name"), DisplayResourceEdit.IconPng(Vector[Byte](1))),
        reservedTgis = first.ltexts.map(_.entryTgi).toSet ++ first.pngs.map(_.entryTgi).toSet ++ first.patches.map(_.entryTgi).toSet
      )

    assertNotEquals(first.ltexts.head.entryTgi, second.ltexts.head.entryTgi)
    assertNotEquals(first.pngs.head.entryTgi, second.pngs.head.entryTgi)
    assertNotEquals(first.patches.head.entryTgi, second.patches.head.entryTgi)
  }

  test("avoids generated TGIs rejected by an on-demand reservation predicate") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val first =
      DisplayResourceEditPlan.build(
        DisplayResourceBinding(target),
        Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Name"), DisplayResourceEdit.IconPng(Vector[Byte](1)))
      )
    val dynamicallyReserved =
      first.ltexts.map(_.entryTgi).toSet ++ first.pngs.map(_.entryTgi).toSet ++ first.patches.map(_.entryTgi).toSet
    val second =
      DisplayResourceEditPlan.build(
        DisplayResourceBinding(target),
        Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Name"), DisplayResourceEdit.IconPng(Vector[Byte](1))),
        isReservedTgi = dynamicallyReserved.contains
      )

    assertNotEquals(first.ltexts.head.entryTgi, second.ltexts.head.entryTgi)
    assertNotEquals(first.pngs.head.entryTgi, second.pngs.head.entryTgi)
    assertNotEquals(first.patches.head.entryTgi, second.patches.head.entryTgi)
  }
end DisplayResourceEditPlanSuite
