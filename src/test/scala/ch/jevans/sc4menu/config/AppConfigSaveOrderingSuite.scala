package ch.jevans.sc4menu.config

import java.io.IOException
import java.nio.file.{Files, Path}
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference

class AppConfigSaveOrderingSuite extends munit.FunSuite:
  for alias <- Vector(false, true) do
    test(s"older staged save cannot overwrite a newer successful save ($alias)") {
      val f = Fixture()
      val oldPath = if alias then f.root.resolve("unused/../settings.properties") else f.path
      try
        f.startHeld(oldPath)
        assertEquals(AppConfigStore.save(f.newer, f.path), Right(()))
        val committedBytes = Files.readAllBytes(f.path).toVector
        f.releaseAndJoin()
        assertEquals(Files.readAllBytes(f.path).toVector, committedBytes)
        assertEquals(AppConfigStore.load(f.path).config, f.newer)
        assert(f.outcome.get().isLeft, "Superseded save must not publish success to its session")
        f.assertNoTemps()
      finally f.close()
    }

  test("newer serialization failure leaves an older valid staged save eligible") {
    val f = Fixture()
    try
      f.startHeld(f.path)
      val failure = AppConfigStore.saveWithStore(f.newer, f.path)((_, _) => throw IOException("newer serialization failed"))
      assert(failure.left.exists(_.contains("newer serialization failed")))
      f.releaseAndJoin()
      assertEquals(f.outcome.get(), Right(()))
      assertEquals(AppConfigStore.load(f.path).config, f.older)
      f.assertNoTemps()
    finally f.close()
  }

  test("newer rename failure does not advance successful commit ordering") {
    val f = Fixture()
    try
      f.startHeld(f.path)
      val failure = AppConfigStore.saveWithStore(f.newer, f.path) { (props, output) =>
        props.store(output, "newer")
        Files.createDirectory(f.path)
      }
      assert(failure.isLeft)
      Files.delete(f.path)
      f.releaseAndJoin()
      assertEquals(f.outcome.get(), Right(()))
      assertEquals(AppConfigStore.load(f.path).config, f.older)
      f.assertNoTemps()
    finally f.close()
  }

  test("different settings paths commit independently while old serialization is held") {
    val f = Fixture()
    val other = f.root.resolve("other.properties")
    try
      f.startHeld(f.path)
      assertEquals(AppConfigStore.save(f.newer, other), Right(()))
      assertEquals(AppConfigStore.load(other).config, f.newer)
      f.releaseAndJoin()
      assertEquals(f.outcome.get(), Right(()))
      assertEquals(AppConfigStore.load(f.path).config, f.older)
      f.assertNoTemps()
    finally
      Files.deleteIfExists(other)
      f.close()
  }

  test("newer failure cannot undo a previously successful ordering watermark") {
    val f = Fixture()
    try
      f.startHeld(f.path)
      assertEquals(AppConfigStore.save(f.newer, f.path), Right(()))
      val committedBytes = Files.readAllBytes(f.path).toVector
      assert(AppConfigStore.saveWithStore(f.newer, f.path)((_, _) => throw IOException("failed")).isLeft)
      f.releaseAndJoin()
      assert(f.outcome.get().isLeft)
      assertEquals(Files.readAllBytes(f.path).toVector, committedBytes)
      f.assertNoTemps()
    finally f.close()
  }

  test("guard rejection preserves previous settings bytes and removes private stage") {
    val f = Fixture()
    try
      assertEquals(AppConfigStore.save(f.older, f.path), Right(()))
      val before = Files.readAllBytes(f.path).toVector
      var checks = 0
      val result = AppConfigStore.saveGuarded(f.newer, f.path)(_ => { checks += 1; false })
      assert(result.isLeft)
      assertEquals(checks, 1)
      assertEquals(Files.readAllBytes(f.path).toVector, before)
      f.assertNoTemps()
    finally f.close()
  }

  test("guarded commit installs only through the provided rename action") {
    val f = Fixture()
    try
      var commits = 0
      assertEquals(AppConfigStore.saveGuarded(f.newer, f.path)(action => { commits += 1; action(); true }), Right(()))
      assertEquals(commits, 1)
      assertEquals(AppConfigStore.load(f.path).config, f.newer)
      f.assertNoTemps()
    finally f.close()
  }

  private class Fixture:
    val root = Files.createTempDirectory("sc4-save-ordering")
    val path = root.resolve("settings.properties")
    val older = AppConfig.Default.copy(outputFolder = root.resolve("older"))
    val newer = AppConfig.Default.copy(outputFolder = root.resolve("newer"))
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val finished = CountDownLatch(1)
    val outcome = AtomicReference[Either[String, Unit]]()
    val thread = AtomicReference[Thread]()
    def startHeld(target: Path): Unit =
      val next = Thread(() =>
        try outcome.set(AppConfigStore.saveWithStore(older, target) { (props, output) =>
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
