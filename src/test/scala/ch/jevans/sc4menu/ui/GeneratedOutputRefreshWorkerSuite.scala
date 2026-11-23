package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{PluginManifestCache, PluginManifestCacheStatus, PluginManifestSaveRequest}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}
import java.nio.file.{Files, Path}
import java.util.concurrent.{CopyOnWriteArrayList, CountDownLatch, ExecutionException, TimeUnit}
import javax.swing.{SwingUtilities, SwingWorker}
import scala.jdk.CollectionConverters.*

class GeneratedOutputRefreshWorkerSuite extends munit.FunSuite:
  for outcome <- Vector("success", "left", "throw"); boundary <- Vector("reload", "close") do
    test(s"$boundary rejects held $outcome publication and fallback") {
      withFixture { f =>
        val done = SwingDispatch.onEdtAndWait {
          val worker = f.start(() => outcome match
            case "success" => Right("old")
            case "left" => Left("old failure")
            case _ => throw IllegalStateException("old failure"))
          if outcome == "throw" then intercept[ExecutionException](worker.get(5, TimeUnit.SECONDS))
          else worker.get(5, TimeUnit.SECONDS)
          if boundary == "close" then { f.open = false; f.owner.retire() }
          else f.current = false
          f.observe(worker)
        }
        await(done)
        assert(f.events.isEmpty)
        SwingDispatch.onEdtAndWait(assert(!f.busy.isActive))
      }
    }

  for fails <- Vector(false, true) do
    test(s"old completion cannot clear replacement busy ownership (failure=$fails)") {
      withFixture { f =>
        val release = CountDownLatch(1)
        var replacement: SwingWorker[Either[String, String], Unit] = null
        try
          val done = SwingDispatch.onEdtAndWait {
            val old = f.start(() => if fails then throw IllegalStateException("old") else Right("old"))
            if fails then intercept[ExecutionException](old.get(5, TimeUnit.SECONDS)) else old.get(5, TimeUnit.SECONDS)
            replacement = f.start(() => { release.await(); Right("new") })
            f.observe(old)
          }
          await(done)
          assert(f.events.isEmpty)
          SwingDispatch.onEdtAndWait(assert(f.busy.isActive))
        finally release.countDown()
        await(f.observe(replacement))
        assertEquals(f.events.asScala.toVector, Vector("publish:new"))
        SwingDispatch.onEdtAndWait(assert(!f.busy.isActive))
      }
    }

  test("accepted publication may replace captured snapshot and still releases its operation") {
    withFixture { f =>
      f.resultAction = (_, guard) => if guard() then { f.events.add("apply"); f.current = false }
      await(SwingDispatch.onEdtAndWait(f.observe(f.start(() => Right("accepted")))))
      assertEquals(f.events.asScala.toVector, Vector("apply"))
      SwingDispatch.onEdtAndWait(assert(!f.busy.isActive))
    }
  }

  test("observer retirement suppresses publication using supplied currentness guard") {
    withFixture { f =>
      f.resultAction = (_, guard) => { f.owner.retire(); if guard() then f.events.add("obsolete apply") }
      await(SwingDispatch.onEdtAndWait(f.observe(f.start(() => Right("old")))))
      assert(f.events.isEmpty)
    }
  }

  test("failure observer reentrancy suppresses obsolete reload") {
    withFixture { f =>
      f.failureAction = (_, guard) => { f.current = false; if guard() then f.events.add("obsolete reload") }
      await(SwingDispatch.onEdtAndWait(f.observe(f.start(() => throw IllegalStateException("failed")))))
      assert(f.events.isEmpty)
      SwingDispatch.onEdtAndWait(assert(!f.busy.isActive))
    }
  }

  test("current returned and thrown failures retain fallback") {
    withFixture { f =>
      await(SwingDispatch.onEdtAndWait(f.observe(f.start(() => Left("reason")))))
      await(SwingDispatch.onEdtAndWait(f.observe(f.start(() => throw IllegalStateException("failed")))))
      assertEquals(f.events.asScala.toVector, Vector("reload:reason", "failure:failed"))
    }
  }

  test("retirement releases presentation while physical build finishes off EDT") {
    withFixture { f =>
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val finished = CountDownLatch(1)
      var worker: SwingWorker[Either[String, String], Unit] = null
      try
        worker = SwingDispatch.onEdtAndWait(f.start(() => {
          if SwingUtilities.isEventDispatchThread then throw IllegalStateException("build on EDT")
          entered.countDown(); release.await(); finished.countDown(); Right("physical")
        }))
        await(entered)
        SwingDispatch.onEdtAndWait { f.owner.retire(); assert(!f.busy.isActive); assert(!worker.isCancelled) }
      finally release.countDown()
      await(finished)
      await(f.observe(worker))
      assert(f.events.isEmpty)
    }
  }

  test("closed or stale admission never builds; lifecycle requires EDT") {
    withFixture { f =>
      intercept[IllegalArgumentException](f.owner.retire())
      SwingDispatch.onEdtAndWait {
        f.current = false
        assert(!f.admit(() => { f.events.add("build"); Right("bad") }))
        f.current = true; f.open = false
        assert(!f.admit(() => { f.events.add("build"); Right("bad") }))
        assert(!f.busy.isActive)
      }
      assert(f.events.isEmpty)
    }
  }

  test("busy acquisition changing context rejects before scheduling") {
    withFixture { f =>
      f.acquireAction = () => f.current = false
      SwingDispatch.onEdtAndWait {
        assert(!f.admit(() => { f.events.add("build"); Right("bad") }))
        assert(!f.busy.isActive)
      }
      assert(f.events.isEmpty)
    }
  }

  test("reentrant busy acquisition preserves replacement worker and busy slot") {
    withFixture { f =>
      val release = CountDownLatch(1)
      var replacement: SwingWorker[Either[String, String], Unit] = null
      try
        SwingDispatch.onEdtAndWait {
          f.acquireAction = () => {
            f.acquireAction = () => ()
            replacement = f.start(() => { release.await(); Right("replacement") })
          }
          assert(!f.admit(() => { f.events.add("obsolete build"); Right("old") }))
          assert(f.busy.isActive, "Outer busy acquisition must not erase replacement slot")
        }
      finally release.countDown()
      await(f.observe(replacement))
      assertEquals(f.events.asScala.toVector, Vector("publish:replacement"))
    }
  }

  test("cancelling busy during acquisition rejects scheduling") {
    withFixture { f =>
      f.acquireAction = () => f.busy.cancel()
      SwingDispatch.onEdtAndWait {
        assert(!f.admit(() => { f.events.add("build"); Right("bad") }))
        assert(!f.busy.isActive)
      }
      assert(f.events.isEmpty)
    }
  }

  test("retiring an accepted queued refresh abandons its manifest before any output work") {
    withManifest { (cache, plugins, request) =>
      var scheduled: SwingWorker[Either[String, String], Unit] = null
      withFixture({ f =>
        f.abandonAction = () => request.abandonQueued()
        val worker = SwingDispatch.onEdtAndWait {
          val admitted = f.start(() => request.run(_ => { f.events.add("physical"); Right("bad") }))
          f.open = false
          f.owner.retire()
          assert(!f.busy.isActive)
          admitted
        }
        assert(scheduled eq worker)
        worker.execute()
        await(f.observe(worker))
        assert(f.events.isEmpty)
        assertEquals(cache.load(plugins, true).status, PluginManifestCacheStatus.Missing)
      }, Some(worker => scheduled = worker))
    }
  }

  for boundary <- Vector("closed", "stale", "acquire", "execute") do
    test(s"$boundary rejection abandons prepared manifest admission") {
      withManifest { (cache, plugins, request) =>
        withFixture({ f =>
          f.abandonAction = () => request.abandonQueued()
          SwingDispatch.onEdtAndWait {
            boundary match
              case "closed" => f.open = false
              case "stale" => f.current = false
              case "acquire" => f.acquireAction = () => f.current = false
              case _ => ()
            assert(!f.admit(() => request.run(_ => { f.events.add("physical"); Right("bad") })))
            assert(!f.busy.isActive)
          }
          intercept[java.util.concurrent.CancellationException](request.run(_ => ()))
          assert(!f.events.contains("physical"))
          assertEquals(cache.load(plugins, true).status, PluginManifestCacheStatus.Missing)
        }, if boundary == "execute" then Some(_ => throw IllegalStateException("dispatch rejected")) else None)
      }
    }

  test("close retires UI while admitted manifest physical work keeps its original ticket") {
    withManifest { (cache, plugins, request) =>
      withFixture { f =>
        val entered = CountDownLatch(1)
        val release = CountDownLatch(1)
        var worker: SwingWorker[Either[String, String], Unit] = null
        val file = PluginFile(plugins.resolve("out.dat"), Path.of("out.dat"), PluginFileKind.Dat, PluginFileState.Enabled, 2, 1)
        f.abandonAction = () => request.abandonQueued()
        try
          worker = SwingDispatch.onEdtAndWait(f.start(() => request.run(writer => {
            entered.countDown(); require(release.await(5, TimeUnit.SECONDS))
            writer.saveInventory(Vector(file)).toEither.map(_ => "saved")
          })))
          await(entered)
          SwingDispatch.onEdtAndWait { f.open = false; f.owner.retire(); assert(!f.busy.isActive) }
        finally release.countDown()
        await(f.observe(worker))
        assert(f.events.isEmpty)
        assertEquals(cache.load(plugins, true).result.get.files, Vector(file))
      }
    }
  }

  private def withManifest(body: (PluginManifestCache, Path, PluginManifestSaveRequest) => Unit): Unit =
    val root = Files.createTempDirectory("sc4-delta-producer-owner")
    val cache = PluginManifestCache(root.resolve("cache"))
    val plugins = root.resolve("plugins")
    val request = cache.prepareSave(plugins, true)
    try body(cache, plugins, request)
    finally
      request.abandonQueued()
      val stream = Files.walk(root)
      try stream.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
      finally stream.close()

  private class Fixture(execute: Option[SwingWorker[Either[String, String], Unit] => Unit] = None):
    var open = true
    var current = true
    val events = CopyOnWriteArrayList[String]()
    var acquireAction: () => Unit = () => ()
    var abandonAction: () => Unit = () => ()
    var resultAction: (Either[String, String], () => Boolean) => Unit = (result, guard) =>
      if guard() then events.add(result.fold(reason => s"reload:$reason", value => s"publish:$value"))
    var failureAction: (Throwable, () => Boolean) => Unit = (error, guard) =>
      if guard() then events.add(s"failure:${error.getMessage}")
    val busy = MainWindowBusySlot(_ => {
      acquireAction()
      val operation = new MainWindowBusyOperation(null, 0L)
      val closed = classOf[MainWindowBusyOperation].getDeclaredField("closed")
      closed.setAccessible(true); closed.setBoolean(operation, true)
      operation
    })
    val owner = GeneratedOutputRefreshWorker[Either[String, String]](busy, () => open, execute)
    val observations = java.util.IdentityHashMap[SwingWorker[Either[String, String], Unit], CountDownLatch]()
    def admit(build: () => Either[String, String]): Boolean =
      val capturedAbandon = abandonAction
      owner.start("refresh", build, () => current, (result, guard) => resultAction(result, guard), (error, guard) => failureAction(error, guard), capturedAbandon)
    def start(build: () => Either[String, String]): SwingWorker[Either[String, String], Unit] =
      val release = CountDownLatch(1)
      require(admit(() => { release.await(); build() }))
      val field = owner.getClass.getDeclaredFields.find(_.getName.endsWith("activeSlot")).get
      field.setAccessible(true)
      val worker = field.get(owner).asInstanceOf[Option[Product]].get.productElement(0).asInstanceOf[SwingWorker[Either[String, String], Unit]]
      val done = CountDownLatch(1)
      worker.addPropertyChangeListener(event =>
        if event.getPropertyName == "state" && event.getNewValue == SwingWorker.StateValue.DONE then done.countDown())
      observations.put(worker, done)
      release.countDown()
      worker
    def observe(worker: SwingWorker[Either[String, String], Unit]): CountDownLatch = observations.get(worker)

  private def withFixture(body: Fixture => Unit, execute: Option[SwingWorker[Either[String, String], Unit] => Unit] = None): Unit =
    val f = Fixture(execute)
    try body(f)
    finally SwingDispatch.onEdtAndWait { f.open = false; f.owner.retire(); f.busy.cancel() }

  private def await(latch: CountDownLatch): Unit =
    assert(latch.await(5, TimeUnit.SECONDS), "delta completion did not dispatch")
