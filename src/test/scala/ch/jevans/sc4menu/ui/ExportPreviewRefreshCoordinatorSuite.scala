package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedProjectHealth
import ch.jevans.sc4menu.menu.{MenuButtonExportPlan, MenuExportPlan}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

import java.nio.file.Files
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference
import java.util.logging.Logger
import javax.swing.SwingUtilities

class ExportPreviewRefreshCoordinatorSuite extends munit.FunSuite:
  test("new capture supersedes old result before any view mutation") {
    val host = Host()
    val coordinator = owner(host)
    val old = coordinator.capture(ExportPreviewRefreshScope.DeepHealth).get
    val current = coordinator.capture(ExportPreviewRefreshScope.DeepHealth).get
    assert(!coordinator.publish(old, result(old)))
    assertEquals(host.publications, Vector.empty)
    assert(coordinator.publish(current, result(current)))
    assertEquals(host.publications.map(_._1.generation), Vector(current.generation))
  }

  test("equal-valued replacement snapshot rejects publication by identity") {
    val host = Host()
    val coordinator = owner(host)
    val input = coordinator.capture(ExportPreviewRefreshScope.DeepHealth).get
    SwingDispatch.onEdtAndWait { host.snapshot = Some(input.value.copy()) }
    assert(!coordinator.isCurrent(input))
    assert(!coordinator.publish(input, result(input)))
    assertEquals(host.publications, Vector.empty)
  }

  test("clear invalidates outstanding capture without resetting the snapshot") {
    val host = Host()
    val coordinator = owner(host)
    val input = coordinator.capture(ExportPreviewRefreshScope.DeepHealth).get
    coordinator.clear()
    assertEquals(host.clears, 1)
    assertEquals(host.snapshot, Some(input.value))
    assert(!coordinator.publish(input, result(input)))
    val fresh = coordinator.capture(ExportPreviewRefreshScope.DeepHealth).get
    assert(coordinator.publish(fresh, result(fresh)))
  }

  test("deferred Health never mutates preview and background refresh returns no accepted plan") {
    val host = Host()
    val coordinator = owner(host, input => result(input).copy(outputHealthDeferred = true))
    assertEquals(coordinator.refreshInBackground(), None)
    assertEquals(host.publications, Vector.empty)
    assertEquals(host.clears, 0)
    assertEquals(host.scheduled, Vector.empty)
  }

  test("background entry point rejects EDT planning before capturing intent") {
    val host = Host()
    val coordinator = owner(host, _ => fail("EDT must not plan"))
    SwingDispatch.onEdtAndWait {
      intercept[IllegalArgumentException](coordinator.refreshInBackground())
    }
    assertEquals(host.capturedScopes, Vector.empty)
    assertEquals(host.publications, Vector.empty)
  }

  test("missing snapshot clears and does not invoke the planner") {
    val host = Host()
    SwingDispatch.onEdtAndWait { host.snapshot = None }
    val coordinator = owner(host, _ => fail("no snapshot must not plan"))
    assertEquals(coordinator.refreshInBackground(), None)
    assertEquals(host.clears, 1)
    assertEquals(host.publications, Vector.empty)
  }

  test("background return follows complete EDT publication and can resume Write once") {
    val host = Host()
    val started = CountDownLatch(1)
    val release = CountDownLatch(1)
    val finished = CountDownLatch(1)
    val writes = AtomicReference(Vector.empty[MenuExportPlan])
    val coordinator = owner(host, input =>
      if SwingUtilities.isEventDispatchThread then throw IllegalStateException("Planning moved to EDT")
      started.countDown()
      if !release.await(5, TimeUnit.SECONDS) then throw IllegalStateException("Planner checkpoint timed out")
      result(input)
    )
    val continuation = ExportWritePreviewRefresh()
    var stage: MainWindowBusyStage = null
    var complete: () => Unit = null
    SwingDispatch.onEdtAndWait {
      continuation.request("preview", () => coordinator.refreshInBackground(), () => true, _ => true, plan =>
        if host.publications.isEmpty then throw IllegalStateException("Write preceded publication")
        writes.set(writes.get() :+ plan)
      ) { (work, success) => stage = work; complete = success }
    }
    val error = AtomicReference[Throwable]()
    val worker = Thread(() =>
      try stage.run()
      catch case failure: Throwable => error.set(failure)
      finally finished.countDown()
    )
    worker.start()
    try
      waitFor(started)
      assertEquals(host.publications, Vector.empty)
      SwingDispatch.onEdtAndWait { assert(writes.get().isEmpty) }
    finally release.countDown()
    waitFor(finished)
    worker.join()
    Option(error.get()).foreach(throw _)
    SwingDispatch.onEdtAndWait { complete(); complete() }
    assertEquals(host.publications.size, 1)
    assertEquals(writes.get(), Vector(host.publications.head._2.plan))
  }

  test("clear during blocked planning suppresses publication and accepted-plan return") {
    val host = Host()
    val started = CountDownLatch(1)
    val release = CountDownLatch(1)
    val finished = CountDownLatch(1)
    val accepted = AtomicReference[Option[MenuExportPlan]]()
    val coordinator = owner(host, input =>
      started.countDown()
      if !release.await(5, TimeUnit.SECONDS) then throw IllegalStateException("Planner checkpoint timed out")
      result(input)
    )
    val worker = Thread(() =>
      try accepted.set(coordinator.refreshInBackground())
      finally finished.countDown()
    )
    worker.start()
    try
      waitFor(started)
      coordinator.clear()
    finally release.countDown()
    waitFor(finished)
    worker.join()
    assertEquals(accepted.get(), None)
    assertEquals(host.publications, Vector.empty)
  }

  test("PreviewOnly queues output Health after complete publication and deduplicates admission") {
    val host = Host()
    eligible(host)
    val coordinator = owner(host)
    assert(coordinator.refreshInBackground(ExportPreviewRefreshScope.PreviewOnly).nonEmpty)
    assertEquals(host.events.takeRight(2), Vector("publish", "schedule"))
    assertEquals(host.scheduled.size, 1)
    assertEquals(host.scheduled.head.thread, MainWindowBusyStageThread.Background)
    coordinator.queueOutputHealthIfNeeded()
    coordinator.afterAliasLookup()
    coordinator.afterAliasLookup()
    assertEquals(host.scheduled.size, 1)
    host.scheduled.head.run()
    assertEquals(host.scheduled.size, 2)
    host.scheduled(1).run()
    assertEquals(host.scheduled.size, 2)
    assertEquals(host.capturedScopes, Vector(ExportPreviewRefreshScope.PreviewOnly, ExportPreviewRefreshScope.OutputHealth, ExportPreviewRefreshScope.OutputHealth))
  }

  test("failed output Health releases admission and executes one requested retry") {
    val host = Host()
    eligible(host)
    val failure = IllegalStateException("Health failed")
    val coordinator = owner(host, _ => throw failure)
    coordinator.queueOutputHealthIfNeeded()
    coordinator.afterAliasLookup()
    assert(intercept[IllegalStateException](host.scheduled.head.run()) eq failure)
    assertEquals(host.scheduled.size, 2)
    assert(intercept[IllegalStateException](host.scheduled(1).run()) eq failure)
    coordinator.queueOutputHealthIfNeeded()
    assertEquals(host.scheduled.size, 3)
  }

  test("leaving Export skips queued Health and retry reevaluates eligibility") {
    val host = Host()
    eligible(host)
    val coordinator = owner(host, _ => fail("hidden Export must not plan"))
    coordinator.queueOutputHealthIfNeeded()
    coordinator.afterAliasLookup()
    SwingDispatch.onEdtAndWait { host.healthState = host.healthState.copy(exportTabSelected = false) }
    host.scheduled.head.run()
    assertEquals(host.capturedScopes, Vector.empty)
    assertEquals(host.scheduled.size, 1)
    SwingDispatch.onEdtAndWait { host.healthState = host.healthState.copy(exportTabSelected = true) }
    coordinator.queueOutputHealthIfNeeded()
    assertEquals(host.scheduled.size, 2)
  }

  test("clear discards retry but keeps queued admission until its stage finishes") {
    val host = Host()
    eligible(host)
    val coordinator = owner(host)
    coordinator.queueOutputHealthIfNeeded()
    coordinator.afterAliasLookup()
    coordinator.clear()
    coordinator.queueOutputHealthIfNeeded()
    assertEquals(host.scheduled.size, 1)
    host.scheduled.head.run()
    assertEquals(host.scheduled.size, 1)
    coordinator.queueOutputHealthIfNeeded()
    assertEquals(host.scheduled.size, 2)
  }

  test("snapshot refresh defers off Export and schedules once when selected") {
    val host = Host()
    val coordinator = owner(host)
    coordinator.afterSnapshotLoad(host.snapshot.get.copy(), "old")
    assertEquals(host.events, Vector.empty)
    coordinator.afterSnapshotLoad(host.snapshot.get, "loaded")
    assertEquals(host.events, Vector("idle:loaded"))
    coordinator.refreshDeferredIfSelected()
    assertEquals(host.scheduled.size, 0)
    SwingDispatch.onEdtAndWait { host.healthState = host.healthState.copy(exportTabSelected = true) }
    coordinator.refreshDeferredIfSelected()
    coordinator.refreshDeferredIfSelected()
    assertEquals(host.scheduled.size, 1)
    host.scheduled.head.run()
    assertEquals(host.capturedScopes, Vector(ExportPreviewRefreshScope.PreviewOnly))
  }

  test("clear retains deferred tab refresh until Export is selected") {
    val host = Host()
    val coordinator = owner(host)
    coordinator.afterSnapshotLoad(host.snapshot.get, "loaded")
    coordinator.clear()
    SwingDispatch.onEdtAndWait { host.healthState = host.healthState.copy(exportTabSelected = true) }
    coordinator.refreshDeferredIfSelected()
    coordinator.refreshDeferredIfSelected()
    assertEquals(host.scheduled.size, 1)
  }

  test("output Health eligibility suppresses evaluated, unmanaged and absent output work") {
    val host = Host()
    eligible(host)
    val eligibleState = host.healthState
    val coordinator = owner(host, _ => fail("ineligible Health must not plan"))
    val states = Vector(
      eligibleState.copy(outputEvaluated = true),
      eligibleState.copy(managedProjectPresent = false),
      eligibleState.copy(exportTabSelected = false),
      eligibleState.copy(expectedOutputFiles = Vector.empty),
      eligibleState.copy(expectedOutputFiles = Vector(host.template.outputFolder.resolve("absent.dat")))
    )
    states.foreach { state =>
      SwingDispatch.onEdtAndWait { host.healthState = state }
      coordinator.queueOutputHealthIfNeeded()
    }
    assertEquals(host.scheduled, Vector.empty)
    assertEquals(host.capturedScopes, Vector.empty)
  }

  test("already selected Export schedules snapshot refresh immediately") {
    val host = Host()
    SwingDispatch.onEdtAndWait { host.healthState = host.healthState.copy(exportTabSelected = true) }
    val coordinator = owner(host)
    coordinator.afterSnapshotLoad(host.snapshot.get, "loaded")
    coordinator.refreshDeferredIfSelected()
    assertEquals(host.scheduled.size, 1)
    assertEquals(host.doneMessages, Vector("loaded"))
  }

  test("inline no-snapshot compatibility clears on EDT") {
    val host = Host()
    SwingDispatch.onEdtAndWait { host.snapshot = None }
    owner(host, _ => fail("reset must not plan")).refreshInline()
    assertEquals(host.clears, 1)
  }

  test("absent snapshot clear cannot erase preview installed by the next EDT event") {
    val host = Host()
    val coordinator = owner(host, _ => fail("absent snapshot must not plan"))
    SwingDispatch.onEdtAndWait {
      host.snapshot = None
      host.onSnapshotRead = () => {
        host.onSnapshotRead = () => ()
        SwingUtilities.invokeLater(() => {
          host.snapshot = Some(host.template.value)
          val fresh = coordinator.capture(ExportPreviewRefreshScope.DeepHealth).get
          coordinator.publish(fresh, result(fresh))
        })
      }
    }
    assertEquals(coordinator.refreshInBackground(), None)
    SwingDispatch.onEdtAndWait { () }
    assertEquals(host.events, Vector("clear", "publish"))
  }

  test("deep Health dialog follows only accepted publication on the EDT") {
    val host = Host()
    val coordinator = owner(host)
    val stale = coordinator.capture(ExportPreviewRefreshScope.DeepHealth).get
    val current = coordinator.capture(ExportPreviewRefreshScope.DeepHealth).get
    var shown = 0
    def show(health: ManagedProjectHealth): Unit =
      require(SwingUtilities.isEventDispatchThread)
      require(host.publications.nonEmpty, "dialog preceded publication")
      shown += 1
    coordinator.publishHealth(stale, result(stale))(show)
    coordinator.publishHealth(current, result(current).copy(outputHealthDeferred = true))(show)
    assertEquals(shown, 0)
    coordinator.publishHealth(current, result(current))(show)
    assertEquals(shown, 1)
  }

  for invalidate <- Vector("clear", "recapture", "snapshot") do
    test(s"Health continuation rechecks after accepted reentrant publication ($invalidate)") {
      val host = Host()
      val coordinator = owner(host)
      val input = coordinator.capture(ExportPreviewRefreshScope.DeepHealth).get
      var shown = 0
      host.onPublish = () => invalidate match
        case "clear" => coordinator.clear()
        case "recapture" => coordinator.capture(ExportPreviewRefreshScope.PreviewOnly); ()
        case _ => host.snapshot = Some(input.value.copy())
      coordinator.publishHealth(input, result(input))(_ => shown += 1)
      assertEquals(host.publications.size, 1)
      assertEquals(shown, 0)
    }

  test("Health request guard can close or change intent during publication without opening dialog") {
    val host = Host()
    val coordinator = owner(host)
    val input = coordinator.capture(ExportPreviewRefreshScope.DeepHealth).get
    var current = true
    var shown = 0
    host.onPublish = () => current = false
    coordinator.publishHealth(input, result(input))(_ => shown += 1, () => current)
    assertEquals(host.publications.size, 1)
    assertEquals(shown, 0)
  }

  test("closed or stale intent Health request rejects preview before host publication") {
    val host = Host()
    val coordinator = owner(host)
    val input = coordinator.capture(ExportPreviewRefreshScope.DeepHealth).get
    coordinator.publishHealth(input, result(input))(_ => fail("stale request showed dialog"), () => false)
    assertEquals(host.publications, Vector.empty)
  }

  test("scheduler rejection releases Health admission for a later request") {
    val host = Host()
    eligible(host)
    val coordinator = owner(host)
    SwingDispatch.onEdtAndWait { host.rejectSchedule = true }
    intercept[IllegalStateException](coordinator.queueOutputHealthIfNeeded())
    SwingDispatch.onEdtAndWait { host.rejectSchedule = false }
    coordinator.queueOutputHealthIfNeeded()
    assertEquals(host.scheduled.size, 1)
    host.scheduled.head.run()
    assertEquals(host.publications.size, 1)
  }

  private def waitFor(latch: CountDownLatch): Unit =
    val completed = latch.await(5, TimeUnit.SECONDS)
    assert(completed, "Timed out waiting for refresh phase")

  private def eligible(host: Host): Unit =
    val output = Files.createFile(host.template.outputFolder.getParent.resolve("managed.dat"))
    SwingDispatch.onEdtAndWait { host.healthState = host.healthState.copy(exportTabSelected = true, expectedOutputFiles = Vector(output)) }

  private def owner(host: Host, compute: ExportPreviewRefreshInput => ExportPreviewRefreshResult = result): ExportPreviewRefreshCoordinator =
    ExportPreviewRefreshCoordinator(host, compute, Logger.getLogger("ExportPreviewRefreshCoordinatorSuite"))

  private def result(input: ExportPreviewRefreshInput): ExportPreviewRefreshResult =
    val plan = MenuExportPlan.fromDraft(input.previewDraft)
    ExportPreviewRefreshResult(
      plan, MenuButtonExportPlan.Empty, None,
      ExportPreviewModel.fromPlan(plan, _ => "entry", identity), ExportPreviewIntentResolver.fromDraft(input.previewDraft),
      None, input.resourceEdits, input.generatedButtons, input.managedChangeCount, ManagedProjectHealth.Empty, false
    )

  private final class Host extends ExportPreviewRefreshHost:
    val template = ExportPreviewTestInputs.request(ExportPreviewRefreshScope.DeepHealth)
    var snapshot = Some(template.value): Option[MenuBuilderSnapshot]
    var publications = Vector.empty[(ExportPreviewRefreshInput, ExportPreviewRefreshResult)]
    var scheduled = Vector.empty[MainWindowBusyStage]
    var doneMessages = Vector.empty[String]
    var events = Vector.empty[String]
    var capturedScopes = Vector.empty[ExportPreviewRefreshScope]
    var onPublish: () => Unit = () => ()
    var onSnapshotRead: () => Unit = () => ()
    var rejectSchedule = false
    var clears = 0
    var healthState = ExportPreviewHealthRefreshState(false, true, false, Vector.empty)
    private def checkEdt(): Unit = require(SwingUtilities.isEventDispatchThread, "Host access outside EDT")
    override def currentSnapshot: Option[MenuBuilderSnapshot] =
      checkEdt()
      val value = snapshot
      onSnapshotRead()
      value
    override def capture(value: MenuBuilderSnapshot, generation: Long, scope: ExportPreviewRefreshScope): ExportPreviewRefreshInput =
      checkEdt()
      capturedScopes :+= scope
      template.copy(value = value, generation = generation, scope = scope)
    override def publish(input: ExportPreviewRefreshInput, result: ExportPreviewRefreshResult): Unit =
      checkEdt()
      publications :+= input -> result
      events :+= "publish"
      onPublish()
    override def clear(): Unit =
      checkEdt()
      clears += 1
      events :+= "clear"
    override def healthRefreshState: ExportPreviewHealthRefreshState =
      checkEdt()
      healthState
    override def schedule(stage: MainWindowBusyStage, doneMessage: String): Unit =
      checkEdt()
      if rejectSchedule then throw IllegalStateException("Scheduler rejected admission")
      scheduled :+= stage
      doneMessages :+= doneMessage
      events :+= "schedule"
    override def showIdleStatus(message: String): Unit =
      checkEdt()
      events :+= s"idle:$message"
end ExportPreviewRefreshCoordinatorSuite
