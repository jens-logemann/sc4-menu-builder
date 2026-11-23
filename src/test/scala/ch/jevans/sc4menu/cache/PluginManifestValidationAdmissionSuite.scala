package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}
import java.nio.file.{Files, Path}
import java.util.concurrent.{CancellationException, CountDownLatch, Executors, TimeUnit}
import scala.jdk.CollectionConverters.*

class PluginManifestValidationAdmissionSuite extends munit.FunSuite:
  test("retry retains original authority and cannot outrank a newer successful manifest") {
    withFixture { f =>
      val admission = f.prepare()
      try
        val first = admission.newAttempt().get
        intercept[CancellationException](first.run(_ => throw CancellationException("yield")))
        assertEquals(f.cache.save(f.plugins, true, f.files(2)), Right(()))
        val bytes = Files.readAllBytes(f.path).toVector
        val retry = admission.newAttempt().get
        assert(retry.run(_.saveInventory(f.files(1))).toEither.left.exists(_.contains("superseded")))
        assertEquals(Files.readAllBytes(f.path).toVector, bytes)
        assert(admission.newAttempt().isEmpty)
      finally admission.close()
    }
  }

  test("cancelled Future is done before physical finally and cannot admit a retry") {
    withFixture { f =>
      val admission = f.prepare()
      val entered = CountDownLatch(1)
      val interrupted = CountDownLatch(1)
      val release = CountDownLatch(1)
      val exited = CountDownLatch(1)
      val attempt = admission.newAttempt().get
      val running = f.executor.submit[Unit](() =>
        try attempt.run { _ =>
          entered.countDown()
          try release.await()
          catch
            case _: InterruptedException =>
              interrupted.countDown()
              require(release.await(5, TimeUnit.SECONDS))
          throw CancellationException("yielded")
        }
        finally exited.countDown()
      )
      try
        await(entered)
        assert(running.cancel(true))
        await(interrupted)
        assert(running.isDone)
        assert(admission.hasActiveAttempt)
        assert(admission.newAttempt().isEmpty)
        release.countDown()
        await(exited)
        assert(!admission.hasActiveAttempt)
        admission.newAttempt().get.abandonQueued()
      finally { release.countDown(); admission.close(); await(exited) }
    }
  }

  test("permanent retirement abandons queued attempts and releases the original reservation") {
    withFixture { f =>
      val count = PluginManifestCache.saveOrdering.retainedPathCount
      val admission = f.prepare()
      val attempt = admission.newAttempt().get
      admission.close()
      admission.close()
      assert(!admission.hasActiveAttempt)
      assert(admission.newAttempt().isEmpty)
      intercept[CancellationException](attempt.run(_ => fail("Abandoned attempt ran")))
      assertEquals(PluginManifestCache.saveOrdering.retainedPathCount, count)
      assert(!Files.exists(f.path))
    }
  }

  test("retiring running admission retains original publication scope until physical exit") {
    withFixture { f =>
      val count = PluginManifestCache.saveOrdering.retainedPathCount
      val admission = f.prepare()
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val attempt = admission.newAttempt().get
      val running = f.executor.submit(() => attempt.run { writer =>
        entered.countDown()
        require(release.await(5, TimeUnit.SECONDS))
        writer.saveInventory(f.files(1))
      })
      try
        await(entered)
        admission.close()
        assert(admission.hasActiveAttempt)
        assert(admission.newAttempt().isEmpty)
        assertEquals(PluginManifestCache.saveOrdering.retainedPathCount, count + 1)
        release.countDown()
        assertEquals(running.get(5, TimeUnit.SECONDS), PluginManifestSaveResult.Saved)
        assertEquals(f.loadedSize, 1L)
        assertEquals(PluginManifestCache.saveOrdering.retainedPathCount, count)
      finally { release.countDown(); admission.close() }
    }
  }

  test("escaped old writer cannot claim publication while a later attempt is running") {
    withFixture { f =>
      val admission = f.prepare()
      var escaped: PluginManifestSaveWriter = null
      try
        admission.newAttempt().get.run(writer => escaped = writer)
        admission.newAttempt().get.run { writer =>
          assert(escaped.saveInventory(f.files(1)).toEither.isLeft)
          assertEquals(writer.saveInventory(f.files(2)), PluginManifestSaveResult.Saved)
          assert(writer.saveInventory(f.files(1)).toEither.isLeft)
        }
        assertEquals(f.loadedSize, 2L)
        assert(admission.newAttempt().isEmpty)
      finally admission.close()
    }
  }

  test("terminal failed publication cannot remint an attempt and does not block an older writer") {
    withFixture { f =>
      val older = f.cache.prepareSave(f.plugins, true)
      val admission = f.prepare()
      try
        val result = admission.newAttempt().get.run(_.saveInventory(f.files(2), afterStaging = _ => throw IllegalStateException("write failed")))
        assert(result.toEither.isLeft)
        assert(admission.newAttempt().isEmpty)
        assertEquals(older.run(_.saveInventory(f.files(1))), PluginManifestSaveResult.Saved)
        assertEquals(f.loadedSize, 1L)
      finally { admission.close(); older.abandonQueued() }
    }
  }

  test("maintenance between attempts invalidates original fence") {
    withFixture { f =>
      val admission = f.prepare()
      try
        admission.newAttempt().get.run(_ => ())
        f.cache.clear()
        assert(admission.newAttempt().get.run(_.saveInventory(f.files(1))).toEither.left.exists(_.contains("invalidated")))
        assert(!Files.exists(f.path))
        assert(admission.newAttempt().isEmpty)
      finally admission.close()
    }
  }

  test("settled no-write attempts do not advance successful publication") {
    withFixture { f =>
      val older = f.cache.prepareSave(f.plugins, true)
      val admission = f.prepare()
      try
        admission.newAttempt().get.run(_ => ())
        admission.close()
        assertEquals(older.run(_.saveInventory(f.files(1))), PluginManifestSaveResult.Saved)
      finally { admission.close(); older.abandonQueued() }
    }
  }

  test("abandoning an unstarted attempt permits retry with the same original admission") {
    withFixture { f =>
      val admission = f.prepare()
      try
        val first = admission.newAttempt().get
        first.abandonQueued()
        first.abandonQueued()
        intercept[CancellationException](first.run(_ => fail("Abandoned attempt ran")))
        assertEquals(f.cache.save(f.plugins, true, f.files(2)), Right(()))
        assert(admission.newAttempt().get.run(_.saveInventory(f.files(1))).toEither.isLeft)
        assertEquals(f.loadedSize, 2L)
      finally admission.close()
    }
  }

  private final class Fixture:
    val root = Files.createTempDirectory("sc4-manifest-validation-admission")
    val plugins = Files.createDirectory(root.resolve("Plugins"))
    val cache = PluginManifestCache(root.resolve("cache"))
    val path = cache.pathFor(plugins, true)
    val executor = Executors.newSingleThreadExecutor()
    def prepare(): PluginManifestValidationAdmission = cache.prepareValidation(plugins, true)
    def files(size: Long): Vector[PluginFile] = Vector(
      PluginFile(plugins.resolve("out.dat"), Path.of("out.dat"), PluginFileKind.Dat, PluginFileState.Enabled, size, 1))
    def loadedSize: Long = cache.load(plugins, true).result.get.files.head.sizeBytes

  private def withFixture(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally
      f.executor.shutdownNow()
      require(f.executor.awaitTermination(5, TimeUnit.SECONDS))
      val stream = Files.walk(f.root)
      try stream.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
      finally stream.close()

  private def await(latch: CountDownLatch): Unit = assert(latch.await(5, TimeUnit.SECONDS), "Physical checkpoint timed out")
