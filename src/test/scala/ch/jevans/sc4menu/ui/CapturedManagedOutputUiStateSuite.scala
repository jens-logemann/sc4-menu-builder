package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedOutputPath
import ch.jevans.sc4menu.menu.*
import java.nio.file.Path
import javax.swing.SwingUtilities

class CapturedManagedOutputUiStateSuite extends munit.FunSuite:
  test("captured draft and plan providers stay lazy and execute once on the requesting worker") {
    val base = MenuExportBaseState.fromIndex(MenuAssignmentIndex.Empty)
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2))
    var liveDraft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)
    val captured = liveDraft
    val sources = CapturedManagedOutputUiState.ImplicitSources(Some(VanillaMenuEntryIndex.Empty), None, None, None)
    var baseCalls = 0
    var planCalls = 0
    var resolvedCalls = 0
    val expected = MenuExportPlan.fromDraft(captured, base)
    val state = CapturedManagedOutputUiState.deferred(
      ManagedOutputPath.matcher(Vector.empty, Path.of("/synthetic")), 7, captured,
      () => {
        assert(!SwingUtilities.isEventDispatchThread)
        baseCalls += 1
        base
      }, sources, None, (actualBase, operations) => {
        assertEquals(actualBase, base)
        assertEquals(operations, MenuExportDraftScope.entryOperations(captured))
        planCalls += 1
        Some(expected)
      }, (actualBase, operations, plan) => {
        assertEquals(actualBase, base)
        assertEquals(operations, MenuExportDraftScope.entryOperations(captured))
        assert(plan eq expected)
        resolvedCalls += 1
      })
    liveDraft = liveDraft.add("0xBBBB0002", entry)
    assertEquals(baseCalls, 0)
    assertEquals(planCalls, 0)
    assertEquals(resolvedCalls, 0)
    assertEquals(sources.resolvedEntries, None)
    val keys = state.managedEntryKeysForDiagnostics
    assert(keys.nonEmpty)
    assertEquals(keys, MenuExportGeneratedTargetKey.forManagedOutputPlan(expected, None))
    assertEquals(state.managedEntryKeysForDiagnostics, keys)
    assertEquals(baseCalls, 1)
    assertEquals(planCalls, 1)
    assertEquals(resolvedCalls, 1)
    assert(sources.resolvedEntries.exists(_ eq VanillaMenuEntryIndex.Empty))
    assert(liveDraft != captured)
  }

  test("shared captured baseline preserves fallback precedence and exposes only evaluated results") {
    val baseline = VanillaMenuEntryIndex.Empty
    val sources = CapturedManagedOutputUiState.ImplicitSources(None, None, None, Some(baseline))
    assertEquals(sources.resolvedEntries, None)
    assert(sources.entries.exists(_ eq baseline))
    assert(sources.entries.exists(_ eq baseline))
    assert(sources.resolvedEntries.exists(_ eq baseline))
  }
