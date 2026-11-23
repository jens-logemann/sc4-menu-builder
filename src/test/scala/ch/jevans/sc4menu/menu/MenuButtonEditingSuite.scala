package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.DbpfWritableEntry
import ch.jevans.sc4menu.managed.{ManagedChangeKind, ManagedMenuProject}
import ch.jevans.sc4menu.menu.{
  LocatedSubmenuButton,
  MenuAssignmentIndex,
  MenuButtonDraftIndex,
  MenuButtonExportPlan,
  MenuButtonOrderPlanner,
  MenuButtonRef,
  MenuEditDraft,
  MenuEditOperation,
  MenuExportPlan,
  MenuExportWriteOptions,
  MenuExportWriteScope,
  MenuExportWriter,
  MenuParentRef,
  MenuParentSource,
  MenuTopology,
  SubmenuButtonDefinition
}
import ch.jevans.sc4menu.model.{Hex, ItemButtonClass, Sc4SubmenuProperties, StandardSubmenuIds, TgiKey, TopLevelMenuIds}

import java.nio.file.Path

class MenuButtonEditingSuite extends munit.FunSuite:
  test("button order planner preserves the real signed Item Order range") {
    val a = buttonRef(0x10000001)
    val b = buttonRef(0x10000002)
    val moved = buttonRef(0x10000010)

    val plan = MenuButtonOrderPlanner.plan(
      Vector(row(a, Some(-96)), row(moved, Some(1000)), row(b, Some(-96))),
      Vector(row(a, Some(-96)), row(b, Some(-96)))
    )

    assertEquals(plan.buttons, Vector(a, moved, b))
    assertEquals(plan.orderValues, Vector(-96, -95, -94))
    assertEquals(plan.changedButtons, Set(moved, b))
  }

  test("button draft index moves buttons and rejects descendant cycles") {
    val root = Hex.u32(TopLevelMenuIds.Park)
    val target = "0xBBBB0002"
    val parent = button(0x10000001, "0x10000001", root, Some(0))
    val child = button(0x10000002, "0x10000002", "0x10000001", Some(1))
    val sibling = button(0x10000003, "0x10000003", target, Some(-96))
    val topology = topologyFor(Vector(parent, child, sibling))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .moveButton(root, target, MenuButtonRef.from(parent))
      .reorderButtons(target, Vector(MenuButtonRef.from(sibling), MenuButtonRef.from(parent)), Set(MenuButtonRef.from(parent)), Vector(-96, -95))

    val index = MenuButtonDraftIndex.fromDraft(topology, draft)

    assertEquals(index.childrenOf(root).map(_.definition.buttonId.get), Vector.empty)
    assertEquals(index.childrenOf(target).map(_.definition.buttonId.get), Vector("0x10000003", "0x10000001"))
    assertEquals(index.itemOrderOf(MenuButtonRef.from(parent)), Some(-95))
    assert(index.canMove(parent, "0x10000002").isLeft)
  }

  test("button draft index moves generated buttons absent from scanned topology") {
    val source = Hex.u32(TopLevelMenuIds.Rail)
    val passengerRail = Hex.u32(StandardSubmenuIds.PassengerRail)
    val generated = button(0x10000010, "0x10000010", source, Some(-61184))
    val topology = topologyFor(Vector.empty)
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .moveButton(source, passengerRail, MenuButtonRef.from(generated))

    val index = MenuButtonDraftIndex.fromDraft(topology, draft, extraButtons = Vector(generated))

    assertEquals(index.canMove(generated, passengerRail), Right(()))
    assertEquals(index.childrenOf(source).map(_.definition.buttonId.get), Vector.empty)
    assertEquals(index.childrenOf(passengerRail).map(_.definition.buttonId.get), Vector("0x10000010"))
  }

  test("button export plan includes generated buttons absent from scanned topology") {
    val source = Hex.u32(TopLevelMenuIds.Rail)
    val passengerRail = Hex.u32(StandardSubmenuIds.PassengerRail)
    val generated = button(0x10000010, "0x10000010", source, Some(-61184))
    val topology = topologyFor(Vector.empty)
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .moveButton(source, passengerRail, MenuButtonRef.from(generated))

    val plan = MenuButtonExportPlan.fromDraft(topology, draft, extraButtons = Vector(generated))

    assertEquals(plan.changedTargets.map(_.button), Vector(MenuButtonRef.from(generated)))
    assertEquals(plan.changedTargets.head.baseParentId, Some(source))
    assertEquals(plan.changedTargets.head.desiredParentId, Some(passengerRail))
  }

  test("button export plan keeps scanned topology over generated duplicate baseline") {
    val source = Hex.u32(TopLevelMenuIds.Rail)
    val passengerRail = Hex.u32(StandardSubmenuIds.PassengerRail)
    val scanned = button(0x10000010, "0x10000010", passengerRail, Some(-95))
    val generated = button(0x10000010, "0x10000010", source, Some(-61184))
    val topology = topologyFor(Vector(scanned))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .moveButton(source, passengerRail, MenuButtonRef.from(generated))

    val plan = MenuButtonExportPlan.fromDraft(topology, draft, extraButtons = Vector(generated))

    assertEquals(plan.changedTargets, Vector.empty)
    assertEquals(plan.satisfiedTargets.map(_.button), Vector(MenuButtonRef.from(generated)))
  }

  test("button export writer emits parent, button class and Item Order patches") {
    val root = Hex.u32(TopLevelMenuIds.Park)
    val target = "0xBBBB0002"
    val parent = button(0x10000001, "0x10000001", root, Some(0))
    val sibling = button(0x10000002, "0x10000002", target, Some(-96))
    val topology = topologyFor(Vector(parent, sibling))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .moveButton(root, target, MenuButtonRef.from(parent))
      .reorderButtons(target, Vector(MenuButtonRef.from(sibling), MenuButtonRef.from(parent)), Set(MenuButtonRef.from(parent)), Vector(-96, -95))
    val buttonPlan = MenuButtonExportPlan.fromDraft(topology, draft)

    val entries = MenuExportWriter
      .buildEntries(
        MenuExportPlan(Vector.empty, Vector.empty),
        MenuExportWriteOptions(scope = MenuExportWriteScope.ManagedOutput),
        buttonPlan = buttonPlan
      )
      .fold(issues => fail(issues.map(_.message).mkString("; ")), identity)
    val patches = entries.collect { case DbpfWritableEntry.CohortPatch(patch) => patch }
    val properties = patches.flatMap(_.properties)

    assertEquals(patches.flatMap(_.targetPairs).distinct, Vector(parent.definition.entryTgi.gid -> parent.definition.entryTgi.iid))
    assert(properties.contains(ch.jevans.sc4menu.dbpf.DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemSubmenuParentId, Hex.parseU32(target).toOption.get)))
    assert(properties.contains(ch.jevans.sc4menu.dbpf.DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemButtonClass, ItemButtonClass.SubmenuButton.id)))
    assert(properties.contains(ch.jevans.sc4menu.dbpf.DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemOrder, -95)))
  }

  test("managed project round-trips button move and order intent") {
    val root = Hex.u32(TopLevelMenuIds.Park)
    val target = "0xBBBB0002"
    val moved = buttonRef(0x10000001)
    val sibling = buttonRef(0x10000002)
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .moveButton(root, target, moved)
      .reorderButtons(target, Vector(sibling, moved), Set(moved), Vector(-96, -95))

    val project = ManagedMenuProject.fromDraft("project", draft)
    val replayed = project.toDraft(MenuAssignmentIndex.Empty)

    assertEquals(project.changes.map(_.operation.kind).toSet, Set(ManagedChangeKind.ButtonMove, ManagedChangeKind.ButtonReorder))
    assert(replayed.operations.contains(MenuEditOperation.MoveButton(root, target, moved)))
    assert(replayed.operations.contains(MenuEditOperation.ReorderButtons(target, Vector(sibling, moved), Set(moved), Vector(-96, -95))))
  }

  private def row(ref: MenuButtonRef, order: Option[Int]): MenuButtonOrderPlanner.Row =
    MenuButtonOrderPlanner.Row(ref, order)

  private def buttonRef(iid: Int): MenuButtonRef =
    MenuButtonRef(TgiKey(TgiKey.ExemplarType, 0x2a3858e4, iid))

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
    val children =
      buttons
        .flatMap(button => button.parentId.map(_ -> button))
        .groupBy(_._1)
        .view
        .mapValues(_.map(_._2))
        .toMap
    MenuTopology(
      buttons = buttons,
      childrenByParentId = children,
      duplicateButtonIds = Map.empty,
      orphanEntries = Vector.empty,
      availableParents = Vector(MenuParentRef(Hex.u32(TopLevelMenuIds.Park), "Parks", MenuParentSource.TopLevel, None))
    )
end MenuButtonEditingSuite
