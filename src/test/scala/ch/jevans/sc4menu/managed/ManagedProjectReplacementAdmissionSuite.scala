package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.util.OutputWriteAdmission
import java.nio.file.{Files, Path}
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference
import scala.jdk.CollectionConverters.*

class ManagedProjectReplacementAdmissionSuite extends munit.FunSuite:
  for outcome <- Vector("root-reject", "root-throw", "snapshot-reject") do
    test(s"late $outcome preserves bytes and releases stage and migration exclusion") {
      fixture { (root, path) =>
        val before = Files.readAllBytes(path).toVector
        val authority = new ManagedProjectReplacementAuthority(
          () => if outcome == "root-throw" then throw IllegalStateException("root read failed") else outcome != "root-reject",
          replace => if outcome == "snapshot-reject" then false else { replace(); true })
        assert(ManagedProjectStore.saveIfCurrent(ManagedMenuProject.empty("old"), path, authority).isLeft)
        assertEquals(Files.readAllBytes(path).toVector, before)
        assertOnlyProject(root, path)
        val admission = OutputWriteAdmission.shared.reserveMigration(Vector(root)).fold(error => fail(error), identity)
        admission.close()
      }
    }

  test("root observation runs outside replacement ordering and cannot block a newer successful save") {
    fixture { (root, path) =>
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val result = AtomicReference[Either[String, Unit]]()
      val authority = new ManagedProjectReplacementAuthority(() =>
        entered.countDown()
        require(release.await(5, TimeUnit.SECONDS), "Root observation release timed out")
        true, replace => { replace(); true })
      val old = Thread(() => result.set(ManagedProjectStore.saveIfCurrent(ManagedMenuProject.empty("old"), path, authority)))
      old.start()
      try
        val staged = entered.await(5, TimeUnit.SECONDS)
        assert(staged)
        assert(ManagedProjectStore.save(ManagedMenuProject.empty("newer"), path).isRight)
      finally
        release.countDown()
        old.join(5000)
      assert(!old.isAlive)
      assert(result.get().isLeft)
      assertEquals(ManagedProjectStore.load(path).map(_.projectId), Right("newer"))
      assertOnlyProject(root, path)
    }
  }

  test("Session invalidation serializes with an admitted physical rename while reads remain lock-free") {
    fixture { (root, path) =>
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val invalidating = CountDownLatch(1)
      val invalidated = CountDownLatch(1)
      val outcome = AtomicReference[Either[String, ManagedProjectLoad]]()
      val session = ManagedProjectSession(() => root, store = (project, target, authority) =>
        val result = ManagedProjectStore.saveWithStore(project, target, authority = Some(authority),
          replace = (temp, destination) =>
            entered.countDown()
            require(release.await(5, TimeUnit.SECONDS), "Rename release timed out")
            Files.move(temp, destination, java.nio.file.StandardCopyOption.REPLACE_EXISTING)
            ())((props, output) => props.store(output, "physical admission"))
        // No Store or Session mutation lock is retained while waiting for UI retirement.
        require(invalidated.await(5, TimeUnit.SECONDS), "Invalidation did not settle after rename")
        result)
      val baseline = ManagedProjectLoad(ManagedMenuProject.empty("baseline"), path, true, Vector.empty)
      session.set(baseline)
      val writer = Thread(() => outcome.set(session.saveProject(ManagedMenuProject.empty("held"))))
      val clear = Thread(() =>
        invalidating.countDown()
        session.clear()
        invalidated.countDown())
      writer.start()
      try
        val replacing = entered.await(5, TimeUnit.SECONDS)
        assert(replacing)
        clear.start()
        val started = invalidating.await(5, TimeUnit.SECONDS)
        assert(started)
        val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(5)
        while clear.getState != Thread.State.BLOCKED && invalidated.getCount != 0 && System.nanoTime() < deadline do
          Thread.sleep(1)
        assertEquals(clear.getState, Thread.State.BLOCKED, "Invalidation must reach the held Session monitor")
        assertEquals(session.current, Some(baseline), "Snapshot read must not wait on held rename")
        assertEquals(invalidated.getCount, 1L)
        assertEquals(ManagedProjectStore.load(path).map(_.projectId), Right("baseline"))
      finally
        release.countDown()
        writer.join(5000)
        clear.join(5000)
      assert(!writer.isAlive && !clear.isAlive)
      assertEquals(session.current, None)
      assertEquals(ManagedProjectStore.load(path).map(_.projectId), Right("held"))
      assert(outcome.get().swap.toOption.exists(_.contains("was saved")), "Committed bytes retain unpublished outcome")
      assertOnlyProject(root, path)
    }
  }

  private def assertOnlyProject(root: Path, path: Path): Unit =
    val files = Files.list(root)
    try assertEquals(files.iterator().asScala.toVector, Vector(path))
    finally files.close()

  private def fixture(body: (Path, Path) => Unit): Unit =
    val root = Files.createTempDirectory("sc4-project-replacement")
    val path = ManagedProjectStore.defaultPath(root)
    try
      assert(ManagedProjectStore.save(ManagedMenuProject.empty("baseline"), path).isRight)
      body(root, path)
    finally
      Files.deleteIfExists(path)
      Files.delete(root)
