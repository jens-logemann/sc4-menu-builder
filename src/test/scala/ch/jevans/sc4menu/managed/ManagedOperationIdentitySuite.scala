package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{GeneratedMenuButton, GeneratedMenuButtonSpec, MenuAssignmentIndex, MenuButtonExportPlan, MenuEditDraft, MenuPlacementChangeKind, MenuPlacementOrderTrigger, MenuReorderOrigin, PatchedItemKind}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}
import ch.jevans.sc4menu.ui.EntryRowSearchContextFingerprint

import java.nio.file.Files
import java.time.Instant

class ManagedOperationIdentitySuite extends munit.FunSuite:
  private def button(name: String, description: String): ManagedMenuOperation =
    ManagedMenuOperation.CreateButton(GeneratedMenuButton(0x12345678,
      GeneratedMenuButtonSpec(name, description, 0xAE352D86, -96, Vector(1.toByte))))

  private def project(operation: ManagedMenuOperation): ManagedMenuProject =
    ManagedMenuProject.empty("identity-contract").copy(changes = Vector(ManagedMenuChange("persisted-id", operation)))

  test("semantic normalization retains distinct delimiter-bearing button content") {
    val first = button("a|b", "c")
    val second = button("a", "b|c")
    val input = project(first).copy(changes = Vector(ManagedMenuChange("first", first), ManagedMenuChange("second", second)))
    assertEquals(input.normalizedSemanticChanges.changes.map(_.id), Vector("first", "second"))
  }

  test("row-search freshness distinguishes formerly colliding button content") {
    assertNotEquals(EntryRowSearchContextFingerprint.forProject(project(button("a|b", "c"))),
      EntryRowSearchContextFingerprint.forProject(project(button("a", "b|c"))))
  }

  test("semantic normalization distinguishes one embedded edit from two edits") {
    val target = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, TgiKey(TgiKey.ExemplarType, 1, 2))
    val binding = DisplayResourceBinding(target.targetTgi)
    val first = ManagedMenuOperation.EditDisplayResources(target, binding,
      Vector(DisplayResourceEdit.Text(DisplayTextField.Description, "y,text:name:x")))
    val second = ManagedMenuOperation.EditDisplayResources(target, binding,
      Vector(DisplayResourceEdit.Text(DisplayTextField.Description, "y"), DisplayResourceEdit.Text(DisplayTextField.Name, "x")))
    val input = project(first).copy(changes = Vector(ManagedMenuChange("first", first), ManagedMenuChange("second", second)))
    assertEquals(input.normalizedSemanticChanges.changes.map(_.id), Vector("first", "second"))
  }
  test("display identity keeps edit ordering irrelevant and multiplicity meaningful") {
    val target = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, TgiKey(TgiKey.ExemplarType, 1, 2))
    val binding = DisplayResourceBinding(target.targetTgi)
    val edits = Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "|,:\n\u0000道路"),
      DisplayResourceEdit.Text(DisplayTextField.Description, ""))
    val operation = ManagedMenuOperation.EditDisplayResources(target, binding, edits)
    assertEquals(operation.semanticKey,
      ManagedMenuOperation.EditDisplayResources(target.copy(labelHint = Some("presentation")), binding, edits.reverse).semanticKey)
    assertNotEquals(operation.semanticKey,
      ManagedMenuOperation.EditDisplayResources(target, binding, edits ++ edits).semanticKey)
  }

  test("reorder identity preserves vector order and normalizes changed sets and trigger order") {
    val first = ManagedMenuProject.entry(PatchedItemKind.Building, 1, 2)
    val second = ManagedMenuProject.entry(PatchedItemKind.Building, 1, 3)
    val trigger = MenuPlacementOrderTrigger(MenuPlacementChangeKind.Move, "0xAAAA0001", "0xBBBB0002", first)
    val other = trigger.copy(entry = second)
    def operation(entries: Vector[ch.jevans.sc4menu.menu.MenuEntryRef], triggers: Vector[MenuPlacementOrderTrigger]) =
      ManagedMenuOperation.Reorder("0xBBBB0002", entries, Set(first, second), Vector(-96, -95),
        MenuReorderOrigin.DerivedFromPlacement(triggers))
    val value = operation(Vector(first, second), Vector(trigger, other))
    assertEquals(value.semanticKey, operation(Vector(first, second), Vector(other, trigger)).semanticKey)
    assertNotEquals(value.semanticKey, operation(Vector(second, first), Vector(trigger, other)).semanticKey)
    assertNotEquals(value.semanticKey, operation(Vector(first, second), Vector(trigger, other, trigger)).semanticKey)
  }

  test("allocation seed remains outside generated button semantic identity") {
    val first = GeneratedMenuButton(0x12345678, GeneratedMenuButtonSpec("Name", "Description", 1, -96, Vector(1.toByte)))
    assertEquals(ManagedMenuOperation.CreateButton(first).semanticKey,
      ManagedMenuOperation.CreateButton(first.copy(spec = first.spec.copy(seed = Some("different allocation seed")))).semanticKey)
  }

  test("ordinary new change IDs keep the established deterministic formula") {
    val entry = ManagedMenuProject.entry(PatchedItemKind.Building, 0x11111111, 0x22222222, Some(8))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)
    assertEquals(ManagedMenuProject.fromDraft("identity-contract", draft).changes.head.id, "chg-2b47b64cd138f4ca")
    assertNotEquals(ManagedOperationIdentity.idSeed(button("a|b", "c")),
      ManagedOperationIdentity.idSeed(button("a", "b|c")))
  }

  test("persisted delimiter-bearing changes retain IDs metadata and export membership after reload and normalization") {
    val root = Files.createTempDirectory("managed-identity-contract")
    val path = root.resolve("project.properties")
    val timestamp = Instant.parse("2026-01-01T00:00:00Z")
    val metadata = ManagedChangeMetadata.created("previous-session", timestamp)
    val input = project(button("a|b", "c")).copy(changes = Vector(
      ManagedMenuChange("old-first", button("a|b", "c"), metadata = metadata),
      ManagedMenuChange("old-second", button("a", "b|c"), metadata = metadata))).withDefaultExportSet()
    try
      assertEquals(ManagedProjectStore.save(input, path), Right(()))
      val loaded = ManagedProjectStore.load(path).fold(fail(_), identity).normalizedSemanticChanges
      assertEquals(loaded.changes, input.changes)
      assertEquals(loaded.exportSets, input.exportSets)
    finally
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)
  }

  test("autosave reuses persisted ordinary change ID and metadata") {
    val entry = ManagedMenuProject.entry(PatchedItemKind.Building, 1, 2)
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)
    val timestamp = Instant.parse("2026-01-01T00:00:00Z")
    val original = ManagedMenuProject.fromDraft("identity-contract", draft, "session", timestamp)
    val input = original.copy(changes = original.changes.map(_.copy(id = "existing-saved-id")),
      exportSets = original.exportSets.map(_.copy(changeIds = Vector("existing-saved-id"))))
    val saved = ManagedMenuProject.replaceSessionDraft("identity-contract", Some(input), draft, "session", timestamp.plusSeconds(30))
    assertEquals(saved.changes, input.changes)
    assertEquals(saved.exportSets, input.exportSets)
  }

  test("pending write intent ignores timestamps but rejects changed operations and export membership") {
    val timestamp = Instant.parse("2026-01-01T00:00:00Z")
    val original = project(button("Name", "Description")).withDefaultExportSet()
    val newerMetadata = original.copy(changes = original.changes.map(_.copy(
      metadata = ManagedChangeMetadata.created("new-session", timestamp))))
    assert(PublishedManagedOutputPlanProjection.sameOutputIntent(original, newerMetadata))
    assert(!PublishedManagedOutputPlanProjection.sameOutputIntent(original,
      original.copy(changes = original.changes.map(_.copy(enabled = false)))))
    assert(!PublishedManagedOutputPlanProjection.sameOutputIntent(original,
      original.copy(changes = Vector(ManagedMenuChange("persisted-id", button("Changed", "Description"))))))
    assert(!PublishedManagedOutputPlanProjection.sameOutputIntent(original,
      original.copy(exportSets = original.exportSets.map(_.copy(changeIds = Vector.empty)))))
  }

  test("published write projection rejects formerly colliding replacement intent") {
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
    val plan = ch.jevans.sc4menu.menu.MenuExportPlan.fromDraft(draft)
    val projection = ManagedOutputPlanProjection(draft, plan, MenuButtonExportPlan.Empty)
    val published = PublishedManagedOutputPlanProjection(plan, project(button("a|b", "c")), projection)
    assertEquals(published.forWrite(plan, project(button("a|b", "c"))), Some(projection))
    assertEquals(published.forWrite(plan, project(button("a", "b|c"))), None)
  }
end ManagedOperationIdentitySuite
