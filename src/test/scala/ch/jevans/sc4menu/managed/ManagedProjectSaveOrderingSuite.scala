package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.util.PathSaveOrdering
import java.io.IOException
import java.nio.file.{Files, Path}
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference

class ManagedProjectSaveOrderingSuite extends munit.FunSuite:
  for alias <- Vector(false, true) do
    test(s"older staged save cannot overwrite a newer successful save ($alias)") {
      val f = Fixture()
      val oldPath = if alias then f.root.resolve("unused/../project.properties") else f.path
      try
        f.startHeld(oldPath)
        assertEquals(ManagedProjectStore.save(f.newer, f.path), Right(()))
        val committedBytes = Files.readAllBytes(f.path).toVector
        f.releaseAndJoin()
        assertEquals(Files.readAllBytes(f.path).toVector, committedBytes)
        assertEquals(ManagedProjectStore.load(f.path), Right(f.newer))
        assert(f.outcome.get().isLeft, "Superseded save must not publish success to its session")
        f.assertNoTemps()
      finally f.close()
    }

  test("newer serialization failure leaves an older valid staged save eligible") {
    val f = Fixture()
    try
      f.startHeld(f.path)
      val failure = ManagedProjectStore.saveWithStore(f.newer, f.path)((_, _) => throw IOException("newer serialization failed"))
      assert(failure.left.exists(_.contains("newer serialization failed")))
      f.releaseAndJoin()
      assertEquals(f.outcome.get(), Right(()))
      assertEquals(ManagedProjectStore.load(f.path), Right(f.older))
      f.assertNoTemps()
    finally f.close()
  }

  test("newer rename failure does not advance successful commit ordering") {
    val f = Fixture()
    try
      f.startHeld(f.path)
      val failure = ManagedProjectStore.saveWithStore(f.newer, f.path) { (props, output) =>
        props.store(output, "newer")
        Files.createDirectory(f.path)
      }
      assert(failure.isLeft)
      Files.delete(f.path)
      f.releaseAndJoin()
      assertEquals(f.outcome.get(), Right(()))
      assertEquals(ManagedProjectStore.load(f.path), Right(f.older))
      f.assertNoTemps()
    finally f.close()
  }

  test("different project paths commit independently while old serialization is held") {
    val f = Fixture()
    val other = f.root.resolve("other.properties")
    try
      f.startHeld(f.path)
      assertEquals(ManagedProjectStore.save(f.newer, other), Right(()))
      assertEquals(ManagedProjectStore.load(other), Right(f.newer))
      f.releaseAndJoin()
      assertEquals(f.outcome.get(), Right(()))
      assertEquals(ManagedProjectStore.load(f.path), Right(f.older))
      f.assertNoTemps()
    finally
      Files.deleteIfExists(other)
      f.close()
  }

  test("newer failure cannot undo a previously successful ordering watermark") {
    val f = Fixture()
    try
      f.startHeld(f.path)
      assertEquals(ManagedProjectStore.save(f.newer, f.path), Right(()))
      val committedBytes = Files.readAllBytes(f.path).toVector
      assert(ManagedProjectStore.saveWithStore(ManagedMenuProject.empty("failed"), f.path)((_, _) => throw IOException("failed")).isLeft)
      f.releaseAndJoin()
      assert(f.outcome.get().isLeft)
      assertEquals(Files.readAllBytes(f.path).toVector, committedBytes)
      f.assertNoTemps()
    finally f.close()
  }

  test("successful, superseded and failed reservations release all retained paths") {
    val ordering = PathSaveOrdering()
    val path = Path.of("ordering-test.properties")
    for failure <- Vector(false, true) do
      val old = ordering.reserve(path)
      val newer = ordering.reserve(path.resolveSibling("unused/../ordering-test.properties"))
      assertEquals(ordering.retainedPathCount, 1)
      try
        if failure then intercept[IOException](newer.commit(() => throw IOException("rename failed")))
        else assert(newer.commit(() => ()))
        assertEquals(old.commit(() => ()), failure)
      finally
        newer.close()
        newer.close()
        assertEquals(ordering.retainedPathCount, 1)
        old.close()
      assertEquals(ordering.retainedPathCount, 0)
  }

  test("different paths reserve and commit while another replacement is held") {
    val ordering = PathSaveOrdering()
    val held = ordering.reserve(Path.of("held.properties"))
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val result = AtomicReference[Boolean]()
    val thread = Thread(() =>
      try result.set(held.commit(() => { entered.countDown(); require(release.await(5, TimeUnit.SECONDS)) }))
      finally held.close()
    )
    thread.start()
    try
      assert(entered.await(5, TimeUnit.SECONDS))
      val other = ordering.reserve(Path.of("other.properties"))
      try assert(other.commit(() => ()))
      finally other.close()
    finally
      release.countDown()
      thread.join(5000)
    assert(!thread.isAlive)
    assertEquals(result.get(), true)
    assertEquals(ordering.retainedPathCount, 0)
  }

  test("rejected commit guard does not supersede an older valid reservation") {
    val ordering = PathSaveOrdering()
    val old = ordering.reserve(Path.of("guarded.properties"))
    val newer = ordering.reserve(Path.of("guarded.properties"))
    try
      assert(!newer.commitIfCurrent(() => false))
      assert(old.commit(() => ()))
      intercept[IllegalArgumentException](newer.commitIfCurrent(() => true))
    finally
      old.close()
      newer.close()
    assertEquals(ordering.retainedPathCount, 0)
  }

  test("throwing commit guard leaves older reservation eligible and releases state") {
    val ordering = PathSaveOrdering()
    val old = ordering.reserve(Path.of("throwing-guard.properties"))
    val newer = ordering.reserve(Path.of("throwing-guard.properties"))
    try
      intercept[IOException](newer.commitIfCurrent(() => throw IOException("guard failed")))
      assert(old.commit(() => ()))
    finally
      newer.close()
      old.close()
    assertEquals(ordering.retainedPathCount, 0)
  }

  private class Fixture:
    val root = Files.createTempDirectory("sc4-save-ordering")
    val path = root.resolve("project.properties")
    val older = ManagedMenuProject.empty("older")
    val newer = ManagedMenuProject.empty("newer")
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val finished = CountDownLatch(1)
    val outcome = AtomicReference[Either[String, Unit]]()
    val thread = AtomicReference[Thread]()
    def startHeld(target: Path): Unit =
      val next = Thread(() =>
        try outcome.set(ManagedProjectStore.saveWithStore(older, target) { (props, output) =>
          props.store(output, "older")
          entered.countDown()
          require(release.await(5, TimeUnit.SECONDS), "Timed out releasing old serialization")
        })
        finally finished.countDown()
      )
      thread.set(next)
      next.start()
      assert(entered.await(5, TimeUnit.SECONDS), "Old serialization never started")
    def releaseAndJoin(): Unit =
      release.countDown()
      assert(finished.await(5, TimeUnit.SECONDS), "Old save never completed")
      thread.get().join(5000)
      assert(!thread.get().isAlive)
    def assertNoTemps(): Unit =
      val paths = Files.list(root)
      try assert(!paths.anyMatch(_.getFileName.toString.endsWith(".tmp")))
      finally paths.close()
    def close(): Unit =
      release.countDown()
      Option(thread.get()).foreach(_.join(5000))
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)
