package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import java.nio.file.Files
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference

class ManagedProjectSessionPublicationSuite extends munit.FunSuite:
  private val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2), Some(8))
  private val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)

  for clear <- Vector(false, true) do
    test(s"held save cannot publish over replaced session state (clear=$clear)") {
      withFixture { f =>
        f.start(() => f.session.saveProject(ManagedMenuProject.empty("held")))
        val replacement = ManagedProjectLoad(ManagedMenuProject.empty("replacement"), f.path, true, Vector.empty)
        if clear then f.session.clear() else f.session.set(replacement)
        f.finish()
        assertEquals(f.session.current, if clear then None else Some(replacement))
        assert(f.outcome.get().isLeft, "Stale publication must not authorize caller settlement")
        // Retired staging must preserve the prior durable project.
        assertEquals(ManagedProjectStore.load(f.path).map(_.projectId), Right("baseline"))
      }
    }

  test("newer successful save keeps both durable bytes and session publication") {
    withFixture { f =>
      f.start(() => f.session.saveProject(ManagedMenuProject.empty("held")))
      val newer = f.session.saveProject(ManagedMenuProject.empty("newer")).toOption.get
      f.finish()
      assertEquals(f.session.current, Some(newer))
      assertEquals(ManagedProjectStore.load(f.path).map(_.projectId), Right("newer"))
      assert(f.outcome.get().isLeft)
    }
  }

  test("stale export cannot publish or rotate the replacement draft session") {
    withFixture { f =>
      f.start(() => f.session.saveAfterExport(f.root.resolve("output.dat"), draft))
      f.session.clear()
      f.finish()
      assertEquals(f.session.current, None)
      assert(f.outcome.get().isLeft)
      val newer = f.session.saveDraft(draft).toOption.get
      assertEquals(newer.project.changes.map(_.metadata.sessionId).distinct, Vector("original-session"))
    }
  }

  for newerSave <- Vector(false, true) do
    test(s"publication is revoked after Store success before return (newerSave=$newerSave)") {
      val f = Fixture(afterCommit = true)
      try
        f.start(() => f.session.saveProject(ManagedMenuProject.empty("held")))
        val replacement =
          if newerSave then f.session.saveProject(ManagedMenuProject.empty("newer")).toOption.get
          else ManagedProjectLoad(ManagedMenuProject.empty("replacement"), f.path, true, Vector.empty)
        if !newerSave then f.session.set(replacement)
        f.finish()
        assertEquals(f.session.current, Some(replacement))
        assert(f.outcome.get().isLeft)
        assertEquals(ManagedProjectStore.load(f.path).map(_.projectId), Right(if newerSave then "newer" else "held"))
      finally f.close()
    }

  test("newer failed disk write leaves old successful publication eligible") {
    withFixture { f =>
      f.start(() => f.session.saveProject(ManagedMenuProject.empty("held")))
      assert(f.session.saveProject(ManagedMenuProject.empty("fail")).isLeft)
      f.finish()
      assert(f.outcome.get().isRight)
      assertEquals(f.session.current.map(_.project.projectId), Some("held"))
      assertEquals(ManagedProjectStore.load(f.path).map(_.projectId), Right("held"))
    }
  }

  test("typed retired-stage rejection never requests an automatic retry") {
    withFixture { f =>
      val typed = AtomicReference[ManagedProjectSaveOutcome]()
      f.start(() =>
        val outcome = f.session.saveDraftOutcome(draft)
        typed.set(outcome)
        outcome.toEither)
      f.session.clear()
      f.finish()
      assert(typed.get().isInstanceOf[ManagedProjectSaveOutcome.Rejected])
      assert(!typed.get().retryable)
      assert(typed.get().toEither.isLeft)
      assertEquals(f.session.current, None)
    }
  }

  test("output root turnover after staging preserves the original durable bytes") {
    withFixture { f =>
      f.start(() => f.session.saveProject(ManagedMenuProject.empty("held")))
      f.outputRoot = f.root.resolve("replacement")
      f.finish()
      assertEquals(ManagedProjectStore.load(f.path).map(_.projectId), Right("baseline"))
      assert(f.outcome.get().isLeft)
      assertEquals(f.session.current, None)
      assert(!Files.exists(f.outputRoot))
    }
  }

  private class Fixture(afterCommit: Boolean = false):
    val root = Files.createTempDirectory("sc4-session-publication")
    var outputRoot = root
    val path = ManagedProjectStore.defaultPath(root)
    require(ManagedProjectStore.save(ManagedMenuProject.empty("baseline"), path).isRight)
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val finished = CountDownLatch(1)
    val outcome = AtomicReference[Either[String, ManagedProjectLoad]]()
    var holdNext = true
    val session = ManagedProjectSession(() => outputRoot, sessionId = "original-session", store = (project, target, authority) =>
      if holdNext then
        holdNext = false
        if afterCommit then
          val result = ManagedProjectStore.saveIfCurrent(project, target, authority)
          entered.countDown()
          require(release.await(5, TimeUnit.SECONDS), "Held save return timed out")
          result
        else
          ManagedProjectStore.saveWithStore(project, target, authority = Some(authority)) { (props, output) =>
            props.store(output, "held")
            entered.countDown()
            require(release.await(5, TimeUnit.SECONDS), "Held save release timed out")
          }
      else if project.projectId == "fail" then
        ManagedProjectStore.saveWithStore(project, target, authority = Some(authority))((_, _) => throw java.io.IOException("synthetic failed write"))
      else ManagedProjectStore.saveIfCurrent(project, target, authority)
    )
    var thread: Thread = null
    def start(save: () => Either[String, ManagedProjectLoad]): Unit =
      thread = Thread(() =>
        try outcome.set(save())
        finally finished.countDown())
      thread.start()
      assert(entered.await(5, TimeUnit.SECONDS), "Save never reached physical staging")
    def finish(): Unit =
      release.countDown()
      assert(finished.await(5, TimeUnit.SECONDS), "Save never finished")
      thread.join(5000)
      assert(!thread.isAlive)
      val files = Files.list(root)
      try
        import scala.jdk.CollectionConverters.*
        assertEquals(files.iterator().asScala.toVector, Vector(path), "Owned temporary stage must be removed")
      finally files.close()
    def close(): Unit =
      release.countDown()
      if thread != null then thread.join(5000)
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)

  private def withFixture(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally f.close()
