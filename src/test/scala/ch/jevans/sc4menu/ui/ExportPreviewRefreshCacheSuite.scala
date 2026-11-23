package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.ui.ExportPreviewRefreshCache

import java.nio.file.Path

class ExportPreviewRefreshCacheSuite extends munit.FunSuite:
  test("preview draft result is reused for identical snapshot and draft inputs") {
    val cache = new ExportPreviewRefreshCache
    val snapshot = new Object
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
    var calls = 0

    val first = cache.previewDraft(snapshot, draft, managedLoad = None, replaceCurrentSession = false) {
      calls += 1
      draft -> 3
    }
    val second = cache.previewDraft(snapshot, draft, managedLoad = None, replaceCurrentSession = false) {
      calls += 1
      draft.copy(operations = Vector.empty) -> 4
    }

    assertEquals(first._2, 3)
    assertEquals(second._2, 3)
    assertEquals(calls, 1)
  }

  test("preview draft cache invalidates when draft operations change") {
    val cache = new ExportPreviewRefreshCache
    val snapshot = new Object
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
    val changed = draft.add("0x00000001", MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x1, 0x2)))
    var calls = 0

    cache.previewDraft(snapshot, draft, managedLoad = None, replaceCurrentSession = false) {
      calls += 1
      draft -> 1
    }
    val result = cache.previewDraft(snapshot, changed, managedLoad = None, replaceCurrentSession = false) {
      calls += 1
      changed -> 2
    }

    assertEquals(result._2, 2)
    assertEquals(calls, 2)
  }

  test("unmanaged baseline cache invalidates when output folder changes") {
    val cache = new ExportPreviewRefreshCache
    val snapshot = new Object
    val firstOutput = Path.of("/tmp/sc4-output-a")
    val secondOutput = Path.of("/tmp/sc4-output-b")
    val plugins = Path.of("/tmp/sc4-plugins")
    var calls = 0

    cache.unmanagedAssignmentIndex(snapshot, project = None, firstOutput, plugins) {
      calls += 1
      Some(MenuAssignmentIndex.Empty)
    }
    cache.unmanagedAssignmentIndex(snapshot, project = None, firstOutput, plugins) {
      calls += 1
      None
    }
    val changed = cache.unmanagedAssignmentIndex(snapshot, project = None, secondOutput, plugins) {
      calls += 1
      None
    }

    assertEquals(calls, 2)
    assertEquals(changed, None)
  }
