package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedProjectLoad, ManagedProjectSession}
import ch.jevans.sc4menu.menu.*
import java.nio.file.Path
import java.time.{Clock, Instant, ZoneId}

class EntryPasteContextSuite extends munit.FunSuite:
  test("draft and replacement mutation revoke old revisions even after undo-style ABA") {
    val state = EntryDraftState()
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
    state.draft = Some(draft)
    val revision = state.revision
    state.draft = None
    state.draft = Some(draft)
    assert(state.revision > revision)
    val next = state.revision
    state.replacesSession = true
    state.replacesSession = false
    assert(state.revision > next)
    val paths = state.revision
    state.invalidate()
    assert(state.revision > paths)
  }

  test("project set/clear ABA revokes exact edit identity") {
    val root = Path.of("/synthetic")
    val session = ManagedProjectSession(() => root)
    val load = ManagedProjectLoad(ManagedMenuProject.empty("paste"), root, false, Vector.empty)
    session.set(load)
    val token = session.editIdentity
    session.clear()
    session.set(load)
    assert(session.current.contains(load))
    assert(!(session.editIdentity eq token))
  }

  test("captured preview projection reads the admitted project after session replacement") {
    val root = Path.of("/synthetic")
    val base = MenuAssignmentIndex.Empty
    val current = MenuEditDraft(base)
    val pending = current.add("0xAAAA0001", MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2)))
    val project = ManagedMenuProject.replaceSessionDraft("paste", None, pending, "session", Instant.EPOCH)
    val session = ManagedProjectSession(() => root)
    session.set(ManagedProjectLoad(project, root, false, Vector.empty))
    val captured = session.capturePreviewDraft(base, current, false)
    session.clear()
    assertEquals(captured(), project.toReversibleDraft(base))
    assertEquals(session.previewDraft(base, current), current)
  }

  test("captured preview consults the clock only for a replacement projection") {
    var calls = 0
    val clock = new Clock:
      override def getZone: ZoneId = ZoneId.of("UTC")
      override def withZone(zone: ZoneId): Clock = this
      override def instant(): Instant = { calls += 1; Instant.EPOCH }
    val root = Path.of("/synthetic")
    val session = ManagedProjectSession(() => root, clock = clock)
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
    session.capturePreviewDraft(draft.base, draft, false)()
    session.capturePreviewDraft(draft.base, draft, true)()
    assertEquals(calls, 0)
    val pending = draft.add("0xAAAA0001", MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2)))
    val project = ManagedMenuProject.replaceSessionDraft("paste", None, pending, "session", Instant.EPOCH)
    session.set(ManagedProjectLoad(project, root, false, Vector.empty))
    session.capturePreviewDraft(draft.base, draft, false)()
    assertEquals(calls, 0)
    val replacement = session.capturePreviewDraft(draft.base, pending, true)
    assertEquals(calls, 1)
    replacement()
    assertEquals(calls, 1)
  }

  test("queued successor permits exactly one owned draft publication and retains project and roots") {
    val root = Path.of("/synthetic")
    val snapshot = PerformanceScenarioTestSnapshot.snapshot(root)
    val state = EntryDraftState()
    state.draft = Some(MenuEditDraft(MenuAssignmentIndex.Empty))
    val context = EntryPasteContext(snapshot, state.revision, state.draft.get, state.replacesSession, new Object(), root, root)
    val applied = context.draft.add("0xAAAA0001", MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2)))
    state.replaceDraft(applied)
    val after = context.copy(revision = state.revision, draft = state.draft.get, replacesSession = state.replacesSession)
    assert(context.isOwnedSuccessor(after, applied))
    assert(!context.isOwnedSuccessor(after.copy(projectIdentity = new Object()), applied))
    assert(!context.isOwnedSuccessor(after.copy(revision = after.revision + 1), applied))
    assert(!context.isOwnedSuccessor(after.copy(draft = context.draft), applied))
    assert(!context.isOwnedSuccessor(after.copy(outputFolder = root.resolve("other")), applied))
  }

  test("editable authority detects snapshot revision project roots and draft changes") {
    val root = Path.of("/synthetic")
    val snapshot = PerformanceScenarioTestSnapshot.snapshot(root)
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
    val context = EntryPasteContext(snapshot, 1L, draft, false, new Object(), root, root)
    assert(context.matches(context.copy()))
    Vector(context.copy(snapshot = snapshot.copy()), context.copy(revision = 2L),
      context.copy(draft = draft.add("0xAAAA0001", MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2)))),
      context.copy(replacesSession = true), context.copy(projectIdentity = new Object()),
      context.copy(outputFolder = root.resolve("out")), context.copy(pluginsFolder = root.resolve("plugins")))
      .foreach(changed => assert(!context.matches(changed)))
  }
