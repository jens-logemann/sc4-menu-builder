package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.menu.{MenuEntryRef, MenuOrderPlanner, PatchedItemKind, PatchTargetReference}

class MenuOrderPlannerSuite extends munit.FunSuite:
  test("extends the affected equal-order Flora tail so inserted rows do not sort to the bottom") {
    val a = flora("00000001")
    val b = flora("00000002")
    val c = flora("00000003")
    val x = flora("00000010")
    val y = flora("00000011")

    val plan =
      MenuOrderPlanner.plan(
        Vector(row(a), row(x), row(y), row(b), row(c)),
        Vector(row(a), row(b), row(c))
      )

    assertEquals(plan.entries, Vector(a, x, y, b, c))
    assertEquals(plan.orderValues, Vector(0, 1, 2, 3, 4))
    assertEquals(plan.changedEntries, Set(x, y, b, c))
  }

  test("uses the surrounding exemplar order range instead of the inserted row order") {
    val a = flora("00000001")
    val b = flora("00000002")
    val x = flora("00000010")

    val plan =
      MenuOrderPlanner.plan(
        Vector(row(a, Some(-96)), row(x, Some(0)), row(b, Some(-96))),
        Vector(row(a, Some(-96)), row(b, Some(-96)))
      )

    assertEquals(plan.orderValues, Vector(-96, -95, -94))
    assertEquals(plan.changedEntries, Set(x, b))
  }

  test("inserting before a negative-order group keeps the group in the negative range") {
    val a = flora("00000001")
    val b = flora("00000002")
    val x = flora("00000010")

    val plan =
      MenuOrderPlanner.plan(
        Vector(row(x, Some(0)), row(a, Some(-96)), row(b, Some(-96))),
        Vector(row(a, Some(-96)), row(b, Some(-96)))
      )

    assertEquals(plan.orderValues, Vector(-96, -95, -94))
    assertEquals(plan.changedEntries, Set(x, a, b))
  }

  test("keeps unchanged prefix rows out of the changed set") {
    val a = flora("00000001")
    val b = flora("00000002")
    val c = flora("00000003")

    val plan =
      MenuOrderPlanner.plan(
        Vector(row(a, Some(5)), row(c, Some(5)), row(b, Some(5))),
        Vector(row(a, Some(5)), row(b, Some(5)), row(c, Some(5)))
      )

    assertEquals(plan.orderValues, Vector(5, 6, 7))
    assertEquals(plan.changedEntries, Set(c, b))
  }

  test("does not create reorder changes when the order is already persistent") {
    val a = flora("00000001")
    val b = flora("00000002")

    val plan =
      MenuOrderPlanner.plan(
        Vector(row(a, Some(0)), row(b, Some(0))),
        Vector(row(a, Some(0)), row(b, Some(0)))
      )

    assertEquals(plan.orderValues, Vector(0, 0))
    assertEquals(plan.changedEntries, Set.empty[MenuEntryRef])
  }

  private def row(entry: MenuEntryRef, order: Option[Int] = None): MenuOrderPlanner.Row =
    MenuOrderPlanner.Row(entry, entry.itemKind, order)

  private def flora(instanceHex: String): MenuEntryRef =
    MenuEntryRef(
      PatchedItemKind.Flora,
      PatchTargetReference(0xe83e0437, java.lang.Integer.parseUnsignedInt(instanceHex, 16)),
      Some(4)
    )
end MenuOrderPlannerSuite
