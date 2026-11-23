package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{GeneratedEntryAlias, GeneratedEntryAliasSpec, GeneratedMenuButton, GeneratedMenuButtonSpec, MenuAssignmentIndex, MenuButtonRef, MenuEditDraft, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}
import java.nio.file.{Files, Path}
import java.time.{Clock, Instant, ZoneId, ZoneOffset}
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicReference}

class ManagedProjectSaveContextSuite extends munit.FunSuite:
  private val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2), Some(8))
  private val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)
  private val reviews = Vector("0xAAAA0001" -> entry)
  private val button = GeneratedMenuButton(0x10000010, GeneratedMenuButtonSpec("Button", "Description", 0xAAAA0001, -10, Vector.empty))
  private val removal = ManagedChangeRemoval(ManagedChangeScope.Entry(entry), Set(ManagedChangeKind.Add))
  private val displayTarget = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, entry.targetTgi)
  private def alias(root: Path) = GeneratedEntryAlias(TgiKey(TgiKey.ExemplarType, 1, 3),
    GeneratedEntryAliasSpec(entry, root.resolve("source.dat"), 0xAAAA0001, Some(-10), "Alias"))
  private val writers = Vector[(String, Fixture => Either[String, Unit])](
    "draft" -> (f => f.session.saveDraft(draft, reviews).map(_ => ())),
    "export" -> (f => f.session.saveAfterExport(f.rootA.resolve("out.dat"), draft, reviewedLocations = reviews).map(_ => ())),
    "reviews" -> (f => f.session.saveLocationReviews(reviews).map(_ => ())),
    "resource" -> (f => f.session.saveDisplayResourceEdit(displayTarget, DisplayResourceBinding(entry.targetTgi),
      Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Name")), Some(draft), true).map(_ => ())),
    "button" -> (f => f.session.saveGeneratedButton(button, Some(draft), true).map(_ => ())),
    "alias" -> (f => f.session.saveGeneratedEntryAlias(alias(f.rootA), Some(draft), true).map(_ => ())),
    "alias replacement" -> (f => f.session.replaceCopyChangesWithGeneratedEntryAliases(removal, Vector(alias(f.rootA)), draft, true).map(_ => ())),
    "change removal" -> (f => f.session.removeChanges(removal, draft).map(_ => ())),
    "button removal" -> (f => f.session.removeCreatedButton(MenuButtonRef(button.entryTgi), ManagedButtonRemovalDisposition.RemoveContainedChanges, draft).map(_ => ()))
  )

  for (name, save) <- writers; change <- Vector("set", "clear", "newer-save", "root") do
    test(s"$name construction cannot adopt changed context ($change)") {
      withFixture { f =>
        f.start(() => save(f))
        change match
          case "set" => f.session.set(ManagedProjectLoad(ManagedMenuProject.empty("replacement"), f.pathA, true, Vector.empty))
          case "clear" => f.session.clear()
          case "newer-save" => assert(f.session.saveProject(ManagedMenuProject.empty("newer")).isRight)
          case "root" => f.root.set(f.rootB)
        val current = f.session.current
        val bytes = if Files.exists(f.pathA) then Some(Files.readAllBytes(f.pathA).toVector) else None
        f.finish()
        assert(f.outcome.get().isLeft, "Changed construction context must not authorize persistence")
        assertEquals(f.session.current, current)
        assertEquals(f.stores.get(), if change == "newer-save" then 1 else 0)
        assert(!Files.exists(f.pathB), "Old project construction must not redirect into the new root")
        bytes match
          case Some(value) => assertEquals(Files.readAllBytes(f.pathA).toVector, value)
          case None => assert(!Files.exists(f.pathA))
      }
    }

  for name <- Vector("review removal", "caller project") do
    test(s"$name invocation captures state before root getter returns") {
      val f = Fixture(holdRoot = true)
      try
        f.start(() =>
          if name == "review removal" then f.session.removeLocationReviews(reviews).map(_ => ())
          else f.session.saveProject(ManagedMenuProject.empty("external")).map(_ => ()))
        val replacement = ManagedProjectLoad(ManagedMenuProject.empty("replacement"), f.pathA, true, Vector.empty)
        f.session.set(replacement)
        f.root.set(f.rootB)
        f.finish()
        assert(f.outcome.get().isLeft)
        assertEquals(f.session.current, Some(replacement))
        assertEquals(f.stores.get(), 0)
        assert(!Files.exists(f.pathA) && !Files.exists(f.pathB))
      finally f.close()
    }

  test("equivalent normalized root retains ordinary save metadata and reviews") {
    withFixture { f =>
      f.start(() => f.session.saveDraft(draft, reviews).map(_ => ()))
      f.root.set(f.rootA.resolve("unused/../"))
      f.finish()
      assert(f.outcome.get().isRight)
      assertEquals(f.stores.get(), 1)
      val saved = f.session.current.get
      assertEquals(saved.path, f.pathA)
      assertEquals(saved.project.changes.filter(_.operation.isInstanceOf[ManagedMenuOperation.AddAssignment]).map(_.metadata.sessionId), Vector("captured-session"))
      assert(saved.project.locationReviews.nonEmpty)
    }
  }

  test("no-op removals and previews do not persist or publish") {
    withFixture { f =>
      f.holdFirst.set(false)
      val current = f.session.current
      val absent = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(9, 10), Some(8))
      val absentRemoval = ManagedChangeRemoval(ManagedChangeScope.Entry(absent), Set(ManagedChangeKind.Add))
      assertEquals(f.session.removeChanges(absentRemoval, draft, replaceCurrentSession = false).toOption.get.affectedChanges, 0)
      assertEquals(f.session.removeCreatedButton(MenuButtonRef(TgiKey(TgiKey.ExemplarType, 9, 10)),
        ManagedButtonRemovalDisposition.RemoveContainedChanges, draft, replaceCurrentSession = false).toOption.get.affectedChanges, 0)
      assertEquals(f.session.replaceCopyChangesWithGeneratedEntryAliases(Vector(absentRemoval), Vector.empty, draft, false).toOption.get.affectedChanges, 0)
      f.session.previewRemoveChanges(absentRemoval, draft)
      f.session.previewRemoveCreatedButton(MenuButtonRef(button.entryTgi), ManagedButtonRemovalDisposition.RemoveContainedChanges, draft)
      assertEquals(f.stores.get(), 0)
      assertEquals(f.session.current, current)
    }
  }

  test("root change after admitted Store success prevents publication and retry") {
    val f = Fixture(holdStore = true)
    val typed = AtomicReference[ManagedProjectSaveOutcome]()
    try
      val current = f.session.current
      f.start(() =>
        val result = f.session.saveDraftOutcome(draft, reviews)
        typed.set(result)
        result.toEither.map(_ => ()))
      assert(Files.exists(f.pathA), "Admitted Store has already committed to captured root")
      f.root.set(f.rootB)
      f.finish()
      assert(typed.get().isInstanceOf[ManagedProjectSaveOutcome.Unpublished])
      assert(!typed.get().retryable)
      assertEquals(f.session.current, current)
      assertEquals(f.stores.get(), 1)
      assert(!Files.exists(f.pathB))
    finally f.close()
  }

  test("workspace currentness survives normalized roots and ordinary draft save") {
    withFixture { f =>
      val isCurrent = f.session.captureWorkspaceCurrentness()
      f.root.set(f.rootA.resolve("unused/../"))
      assert(isCurrent())
      f.holdFirst.set(false)
      assert(f.session.saveDraft(draft, reviews).isRight)
      assert(isCurrent(), "Ordinary save must not retire indexing origin")
    }
  }

  for change <- Vector("set", "clear", "root") do
    test(s"workspace currentness rejects changed lifetime or source ($change)") {
      withFixture { f =>
        val isCurrent = f.session.captureWorkspaceCurrentness()
        change match
          case "set" => f.session.set(f.session.current.get)
          case "clear" => f.session.clear()
          case _ => f.root.set(f.rootB)
        assert(!isCurrent())
      }
    }

  private class Fixture(holdRoot: Boolean = false, holdStore: Boolean = false):
    val rootA = Files.createTempDirectory("sc4-save-context-a")
    val rootB = Files.createTempDirectory("sc4-save-context-b")
    val pathA = ManagedProjectStore.defaultPath(rootA)
    val pathB = ManagedProjectStore.defaultPath(rootB)
    val root = AtomicReference[Path](rootA)
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val done = CountDownLatch(1)
    val holdFirst = AtomicBoolean(true)
    val stores = AtomicInteger()
    val outcome = AtomicReference[Either[String, Unit]]()
    val clock = new Clock:
      override def getZone: ZoneId = ZoneOffset.UTC
      override def withZone(zone: ZoneId): Clock = this
      override def instant(): Instant =
        if !holdStore && holdFirst.compareAndSet(true, false) then
          entered.countDown()
          require(release.await(5, TimeUnit.SECONDS), "Construction release timed out")
        Instant.parse("2026-10-08T00:00:00Z")
    val session = ManagedProjectSession(() =>
      val captured = root.get()
      if holdRoot && holdFirst.compareAndSet(true, false) then
        entered.countDown()
        require(release.await(5, TimeUnit.SECONDS), "Root getter release timed out")
      captured,
      sessionId = "captured-session", clock = clock,
      store = (project, target, authority) =>
        stores.incrementAndGet()
        val result = ManagedProjectStore.saveIfCurrent(project, target, authority)
        if holdStore && holdFirst.compareAndSet(true, false) then
          entered.countDown()
          require(release.await(5, TimeUnit.SECONDS), "Store return release timed out")
        result)
    session.set(ManagedProjectLoad(ManagedMenuProject.empty("initial").withGeneratedButton(button, "initial-session", Instant.EPOCH), pathA, false, Vector.empty))
    var thread: Thread = null
    def start(save: () => Either[String, Unit]): Unit =
      thread = Thread(() =>
        try outcome.set(save())
        finally done.countDown())
      thread.start()
      assert(entered.await(5, TimeUnit.SECONDS), "Construction did not reach the clock")
    def finish(): Unit =
      release.countDown()
      assert(done.await(5, TimeUnit.SECONDS), "Construction never finished")
      thread.join(5000)
      assert(!thread.isAlive)
    def close(): Unit =
      release.countDown()
      if thread != null then thread.join(5000)
      Files.deleteIfExists(pathA)
      Files.deleteIfExists(pathB)
      Files.deleteIfExists(rootA)
      Files.deleteIfExists(rootB)

  private def withFixture(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally f.close()
