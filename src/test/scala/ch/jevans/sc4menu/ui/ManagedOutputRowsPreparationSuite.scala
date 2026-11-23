package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedDisplayResourceEdit, ManagedMenuProject, ManagedOutputPath, ManagedProjectLoad}
import ch.jevans.sc4menu.menu.*
import ch.jevans.sc4menu.resource.*
import java.nio.file.Path
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicReference}
import javax.swing.{SwingUtilities, SwingWorker}

class ManagedOutputRowsPreparationSuite extends munit.FunSuite:
  private val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2))
  private val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)
  private val base = MenuExportBaseState.Empty
  private val matcher = ManagedOutputPath.matcher(Vector.empty, Path.of("/synthetic"))

  for current <- Vector(true, false) do
    test(s"held worker resolves captured plan without blocking EDT and adopts only current result: $current") {
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val completed = CountDownLatch(1)
      val failure = AtomicReference[Throwable]()
      val adopts = AtomicInteger()
      val currentFlag = AtomicBoolean(true)
      val sources = CapturedManagedOutputUiState.ImplicitSources(Some(VanillaMenuEntryIndex.Empty), None, None, None)
      val prepared = CapturedManagedOutputUiState.prepare(matcher, 7, draft, () => {
        assert(!SwingUtilities.isEventDispatchThread)
        entered.countDown()
        await(release)
        base
      }, sources, None, None)
      val owner = onEdt {
        val capture = ManagedOutputRowsPreparation(prepared, () => currentFlag.get(), resolved => {
          assert(SwingUtilities.isEventDispatchThread)
          assertEquals(resolved.operations, MenuExportDraftScope.entryOperations(draft))
          adopts.incrementAndGet()
        })
        val worker = new SwingWorker[Unit, Unit]:
          override def doInBackground(): Unit =
            val keys = capture.state.managedEntryKeysForDiagnostics
            assert(keys.nonEmpty)
          override def done(): Unit =
            try
              get()
              capture.publish()
              capture.publish()
            catch case error: Throwable => failure.set(error)
            finally completed.countDown()
        worker.execute()
        capture
      }
      try
        await(entered)
        assertEquals(adopts.get(), 0)
        assertEquals(prepared.resolvedPlan, None)
        onEdt {
          assert(owner.isCurrent)
          currentFlag.set(current)
        }
      finally release.countDown()
      await(completed)
      assertEquals(Option(failure.get()), None)
      assertEquals(adopts.get(), if current then 1 else 0)
      val resolved = prepared.resolvedPlan.get
      val next = CapturedManagedOutputUiState.prepare(matcher, 7, draft, () => base, sources, None, Some(resolved))
      next.state.managedEntryKeysForDiagnostics
      assert(next.resolvedPlan.get.plan eq resolved.plan)
      intercept[IllegalArgumentException](owner.publish())
    }

  test("preview draft supplier stays lazy and evaluates once on the requesting worker") {
    val evaluations = AtomicInteger()
    val sources = CapturedManagedOutputUiState.ImplicitSources(None, None, None, None)
    val prepared = CapturedManagedOutputUiState.prepare(matcher, 0, {
      if SwingUtilities.isEventDispatchThread then throw IllegalStateException("preview computed on EDT")
      evaluations.incrementAndGet()
      draft
    }, () => base, sources, None, None)
    assertEquals(evaluations.get(), 0)
    val completed = CountDownLatch(1)
    val failure = AtomicReference[Throwable]()
    onEdt {
      val worker = new SwingWorker[Unit, Unit]:
        override def doInBackground(): Unit =
          prepared.state.managedEntryKeysForDiagnostics
          prepared.state.managedEntryKeysForDiagnostics
        override def done(): Unit =
          try get() catch case error: Throwable => failure.set(error)
          finally completed.countDown()
      worker.execute()
    }
    await(completed)
    assertEquals(Option(failure.get()), None)
    assertEquals(evaluations.get(), 1)
  }

  test("capture and unused-state publication never force base or source evaluation") {
    val sources = CapturedManagedOutputUiState.ImplicitSources(Some(VanillaMenuEntryIndex.Empty), None, None, None)
    val prepared = CapturedManagedOutputUiState.prepare(matcher, 8, draft, () => fail("unused base forced"), sources, None, None)
    onEdt {
      val owner = ManagedOutputRowsPreparation(prepared, () => true, _ => fail("unused result adopted"))
      assertEquals(owner.state.signature, 8)
      owner.publish()
    }
    assertEquals(prepared.resolvedPlan, None)
    assertEquals(sources.resolvedEntries, None)
  }

  test("captured row context rejects snapshot, project, draft, roots, resources and source replacement") {
    val root = Path.of("/synthetic")
    val snapshot = PerformanceScenarioTestSnapshot.snapshot(root)
    val load = ManagedProjectLoad(ManagedMenuProject.empty("rows"), root.resolve("project"), false, Vector.empty)
    val sources = CapturedManagedOutputUiState.ImplicitSources(Some(VanillaMenuEntryIndex.Empty), None, None, Some(VanillaMenuEntryIndex.Empty))
    val captured = ManagedOutputRowsContext(snapshot, 1L, draft, Vector.empty, Some(load), root.resolve("out"), root,
      false, Some(FloraCycleIndex.Empty), sources)
    val edit = ManagedDisplayResourceEdit("change", DisplayResourceTarget(DisplayResourceOwnerKind.Entry, entry.targetTgi),
      DisplayResourceBinding(entry.targetTgi), Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "changed")))
    assert(captured.matches(captured.copy()))
    val changed = Vector(
      captured.copy(snapshot = PerformanceScenarioTestSnapshot.snapshot(root)),
      captured.copy(generation = 2L), captured.copy(draft = draft.add("0xBBBB0002", entry)),
      captured.copy(resourceEdits = Vector(edit)), captured.copy(project = Some(load.copy())), captured.copy(project = None),
      captured.copy(outputFolder = root.resolve("other")), captured.copy(pluginsFolder = root.resolve("plugins")),
      captured.copy(replacesSession = true), captured.copy(flora = Some(FloraCycleIndex.Empty.copy())),
      captured.copy(implicitSources = sources.copy(cached = Some(VanillaMenuEntryIndex.Empty.copy()))),
      captured.copy(implicitSources = sources.copy(allEntryBaseline = Some(VanillaMenuEntryIndex.Empty.copy())))
    )
    changed.foreach(next => assert(!captured.matches(next), "Changed row authority accepted"))
  }

  private def onEdt[A](body: => A): A = SwingDispatch.onEdtAndWait(body)
  private def await(latch: CountDownLatch): Unit =
    val reached = latch.await(5, TimeUnit.SECONDS)
    assert(reached, "Worker checkpoint timed out")
