package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.PluginManifestCache
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import java.util.concurrent.{CancellationException, CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicBoolean
import java.util.logging.{Level, Logger}
import javax.swing.{SwingUtilities, SwingWorker}

class SnapshotLoadWorkerSuite extends munit.FunSuite:
  test("build stays background and current publication precedes finish and post-load preview on EDT") {
    val host = Host()
    SwingDispatch.onEdtAndWait {
      worker().load(_ => {
        assert(!SwingUtilities.isEventDispatchThread)
        "workspace"
      }, host)
    }
    await(host.completed)
    assertEquals(host.events, Vector("current", "current", "current", "publish:workspace", "finish:true", "after:workspace:ready"))
    assertEquals(host.finishedMessage, Some("ready"))
  }

  test("progress forwards only the latest accumulated chunk before completion") {
    val host = Host()
    val progressProduced = CountDownLatch(1)
    SwingDispatch.onEdtAndWait {
      worker().load(progress => {
        progress("first")
        progress("latest")
        progressProduced.countDown()
        "workspace"
      }, host)
      // Hold the EDT until both chunks are queued, so process receives one deterministic batch.
      val produced = progressProduced.await(5, TimeUnit.SECONDS)
      require(produced, "Progress checkpoint timed out")
    }
    await(host.completed)
    assertEquals(host.events.filter(_.startsWith("progress:")), Vector("progress:latest"))
    assert(host.events.indexOf("progress:latest") < host.events.indexOf("publish:workspace"))
  }

  test("superseded successful load finishes without publishing or post-load work") {
    staleLoad(failBuild = false)
  }

  test("superseded failed load is rejected before get without an unavailable message") {
    staleLoad(failBuild = true)
  }

  test("current build failure finishes once with failure status and skips publication and preview") {
    val host = Host()
    SwingDispatch.onEdtAndWait(worker().load(_ => throw IllegalStateException("synthetic load failure"), host))
    await(host.completed)
    assertEquals(host.events, Vector("current", "current", "current", "finish:true"))
    assert(host.finishedMessage.exists(_.contains("synthetic load failure")))
  }

  test("publication failure finishes once and does not run post-load preview") {
    val host = new Host():
      override def publishLoaded(loaded: String): String =
        super.publishLoaded(loaded)
        throw IllegalStateException("synthetic publication failure")
    SwingDispatch.onEdtAndWait(worker().load(_ => "workspace", host))
    await(host.completed)
    assertEquals(host.events, Vector("current", "current", "current", "publish:workspace", "finish:true"))
    assert(host.finishedMessage.exists(_.contains("synthetic publication failure")))
  }

  test("current admission is captured once even when publication changes generation") {
    val host = new Host():
      override def publishLoaded(loaded: String): String =
        current.set(false)
        super.publishLoaded(loaded)
    SwingDispatch.onEdtAndWait(worker().load(_ => "workspace", host))
    await(host.completed)
    assertEquals(host.events, Vector("current", "current", "current", "publish:workspace", "finish:true", "after:workspace:ready"))
  }

  test("stale progress and completion retain a newer busy operation") {
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val busy = MainWindowBusySlot(_ => noOpBusyOperation())
    var newer: MainWindowBusyOperation = null
    var older: MainWindowBusyOperation = null
    val host = new Host():
      override def updateProgress(message: String): Unit =
        busy.update(older, message)
        super.updateProgress(message)
      override def finish(isCurrentLoad: Boolean, message: Option[String]): Unit =
        busy.finish(older, message)
        super.finish(isCurrentLoad, message)
    SwingDispatch.onEdtAndWait {
      older = busy.begin("old")
      worker().load(progress => {
        entered.countDown()
        release.await()
        progress("stale progress")
        "old workspace"
      }, host)
    }
    await(entered)
    SwingDispatch.onEdtAndWait {
      host.current.set(false)
      newer = busy.begin("newer")
    }
    release.countDown()
    await(host.completed)
    SwingDispatch.onEdtAndWait {
      assert(busy.isCurrent(newer))
      assert(busy.isActive)
      busy.cancel()
    }
    assertEquals(host.finishedMessage, None)
    assert(host.events.contains("progress:stale progress"))
  }

  test("closed window rejects load progress and success without cancelling background work") {
    closedLoad(failBuild = false)
  }

  test("closed window rejects failure status while releasing captured busy lifetime") {
    closedLoad(failBuild = true)
  }

  test("close during publication suppresses finish status and post-load work") {
    val host = new Host():
      override def publishLoaded(loaded: String): String =
        val message = super.publishLoaded(loaded)
        open.set(false)
        message
    SwingDispatch.onEdtAndWait(worker().load(_ => "workspace", host))
    await(host.completed)
    assertEquals(host.events, Vector("current", "current", "current", "publish:workspace", "finish:false"))
    assertEquals(host.finishedMessage, None)
  }

  test("close during finish suppresses post-load continuation") {
    val host = new Host():
      override def finish(isCurrentLoad: Boolean, message: Option[String]): Unit =
        super.finish(isCurrentLoad, message)
        open.set(false)
        completed.countDown()
    SwingDispatch.onEdtAndWait(worker().load(_ => "workspace", host))
    await(host.completed)
    SwingDispatch.onEdtAndWait {
      assert(!host.events.exists(_.startsWith("after:")))
    }
  }

  test("closed window rejects admission before executing a build") {
    val host = Host()
    val built = AtomicBoolean(false)
    host.open.set(false)
    SwingDispatch.onEdtAndWait {
      worker().load(_ => { built.set(true); "workspace" }, host)
    }
    assert(!built.get())
    assert(host.events.isEmpty)
  }

  test("scheduling rejects off-EDT calls before starting a build") {
    var built = false
    intercept[IllegalArgumentException] {
      worker().load(_ => { built = true; "workspace" }, Host())
    }
    assert(!built)
  }

  test("closed admission releases the real queued manifest request") {
    withRequest { (_, request, _) =>
      val host = Host()
      host.open.set(false)
      SwingDispatch.onEdtAndWait {
        assert(!worker().load(_ => request.run(_ => "workspace"), host, () => request.abandonQueued()))
      }
      intercept[CancellationException](request.run(_ => "abandoned"))
      assert(host.events.isEmpty)
    }
  }

  test("dispatch rejection settles busy and releases real queued admission") {
    withRequest { (_, request, _) =>
      val host = Host()
      val owner = worker(Some(_ => throw IllegalStateException("dispatch rejected")))
      SwingDispatch.onEdtAndWait {
        assert(!owner.load(_ => request.run(_ => "workspace"), host, () => request.abandonQueued()))
      }
      intercept[CancellationException](request.run(_ => "abandoned"))
      assertEquals(host.events, Vector("current", "current", "current", "finish:true"))
      assert(host.finishedMessage.exists(_.contains("dispatch rejected")))
    }
  }

  test("queued close retires admission before held dispatch begins") {
    withRequest { (cache, request, root) =>
      val host = Host()
      val physical = AtomicBoolean(false)
      var queued: SwingWorker[String, String] = null
      val owner = worker(Some(worker => queued = worker))
      SwingDispatch.onEdtAndWait {
        assert(owner.load(_ => request.run { writer =>
          physical.set(true)
          writer.saveInventory(Vector.empty)
          "workspace"
        }, host, () => request.abandonQueued()))
        host.open.set(false)
        owner.retireQueued()
        queued.execute()
      }
      await(host.completed)
      assert(!physical.get())
      assert(!Files.exists(cache.pathFor(root, true)))
      assertEquals(host.events, Vector("current", "current", "finish:false"))
    }
  }

  test("replacement retires queued request without releasing replacement ownership") {
    withRequest { (_, request, _) =>
      val host = Host()
      val newer = Host()
      val physical = AtomicBoolean(false)
      var queued = Vector.empty[SwingWorker[String, String]]
      val owner = worker(Some(worker => queued :+= worker))
      SwingDispatch.onEdtAndWait {
        assert(owner.load(_ => request.run { _ => physical.set(true); "old" }, host, () => request.abandonQueued()))
        host.current.set(false)
        assert(owner.load(_ => "new", newer))
        queued.foreach(_.execute())
      }
      await(host.completed)
      await(newer.completed)
      assert(!physical.get())
      assertEquals(host.events, Vector("current", "current", "current", "finish:false"))
      assertEquals(newer.events, Vector("current", "current", "current", "publish:new", "finish:true", "after:new:ready"))
    }
  }

  test("stale outer admission cannot retire a newer queued manifest request") {
    withRequest { (cache, newerRequest, root) =>
      val olderRequest = cache.prepareSave(root, true)
      val stale = Host()
      stale.current.set(false)
      val newer = Host()
      var queued: SwingWorker[String, String] = null
      val owner = worker(Some(worker => queued = worker))
      try
        SwingDispatch.onEdtAndWait {
          assert(owner.load(_ => newerRequest.run { writer =>
            assert(writer.saveInventory(Vector.empty).toEither.isRight)
            "newer"
          }, newer, () => newerRequest.abandonQueued()))
          assert(!owner.load(_ => olderRequest.run(_ => "stale"), stale, () => olderRequest.abandonQueued()))
          queued.execute()
        }
        await(newer.completed)
        intercept[CancellationException](olderRequest.run(_ => "abandoned"))
        assert(Files.exists(cache.pathFor(root, true)))
        assertEquals(stale.events, Vector("current"))
        assert(newer.events.contains("publish:newer"))
      finally olderRequest.abandonQueued()
    }
  }

  test("retiring a running load retains manifest authority through physical completion") {
    withRequest { (cache, request, root) =>
      val host = Host()
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val saved = AtomicBoolean(false)
      val owner = worker()
      try
        SwingDispatch.onEdtAndWait {
          assert(owner.load(_ => request.run { writer =>
            entered.countDown()
            require(release.await(5, TimeUnit.SECONDS))
            saved.set(writer.saveInventory(Vector.empty).toEither.isRight)
            "workspace"
          }, host, () => request.abandonQueued()))
        }
        await(entered)
        SwingDispatch.onEdtAndWait {
          host.open.set(false)
          owner.retireQueued()
        }
      finally release.countDown()
      await(host.completed)
      assert(saved.get())
      assert(Files.exists(cache.pathFor(root, true)))
      assertEquals(host.events, Vector("current", "current", "finish:false"))
    }
  }

  test("throwing admission observer releases the real request before queue transfer") {
    withRequest { (_, request, _) =>
      val host = new Host():
        override def isOpen: Boolean = throw IllegalStateException("admission observer")
      SwingDispatch.onEdtAndWait {
        intercept[IllegalStateException](worker().load(_ => request.run(_ => "workspace"), host, () => request.abandonQueued()))
      }
      intercept[CancellationException](request.run(_ => "abandoned"))
    }
  }

  private def withRequest(body: (PluginManifestCache, ch.jevans.sc4menu.cache.PluginManifestSaveRequest, Path) => Unit): Unit =
    val root = Files.createTempDirectory("sc4-snapshot-worker-plugins")
    val cacheRoot = Files.createTempDirectory("sc4-snapshot-worker-cache")
    val cache = PluginManifestCache(cacheRoot)
    val request = cache.prepareSave(root, true)
    try body(cache, request, root)
    finally
      request.abandonQueued()
      for owned <- Vector(root, cacheRoot) do
        val stream = Files.walk(owned)
        try stream.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
        finally stream.close()

  private def closedLoad(failBuild: Boolean): Unit =
    val host = Host()
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val interrupted = AtomicBoolean(false)
    SwingDispatch.onEdtAndWait {
      worker().load(progress => {
        entered.countDown()
        try release.await()
        catch case _: InterruptedException => interrupted.set(true)
        progress("after close")
        if failBuild then throw IllegalStateException("after close failure")
        "workspace"
      }, host)
    }
    await(entered)
    SwingDispatch.onEdtAndWait(host.open.set(false))
    release.countDown()
    await(host.completed)
    assert(!interrupted.get())
    assert(!host.events.exists(_.startsWith("progress:")))
    assert(!host.events.exists(_.startsWith("publish:")))
    assert(!host.events.exists(_.startsWith("after:")))
    assert(host.events.contains("finish:false"))
    assertEquals(host.finishedMessage, None)

  private def staleLoad(failBuild: Boolean): Unit =
    val host = Host()
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val interrupted = AtomicBoolean(false)
    SwingDispatch.onEdtAndWait {
      worker().load(_ => {
        entered.countDown()
        try release.await()
        catch case _: InterruptedException => interrupted.set(true)
        if failBuild then throw IllegalStateException("stale failure")
        "old workspace"
      }, host)
    }
    await(entered)
    SwingDispatch.onEdtAndWait(host.current.set(false))
    release.countDown()
    await(host.completed)
    assert(!interrupted.get())
    assertEquals(host.events, Vector("current", "current", "current", "finish:false"))
    assertEquals(host.finishedMessage, None)

  private class Host extends SnapshotLoadHost[String]:
    val open = AtomicBoolean(true)
    override def isOpen: Boolean =
      assert(SwingUtilities.isEventDispatchThread)
      open.get()
    val current = AtomicBoolean(true)
    val completed = CountDownLatch(1)
    var events = Vector.empty[String]
    var finishedMessage: Option[String] = None
    override def isCurrent: Boolean =
      assert(SwingUtilities.isEventDispatchThread)
      events :+= "current"
      current.get()
    override def updateProgress(message: String): Unit =
      assert(SwingUtilities.isEventDispatchThread)
      events :+= s"progress:$message"
    override def publishLoaded(loaded: String): String =
      assert(SwingUtilities.isEventDispatchThread)
      events :+= s"publish:$loaded"
      "ready"
    override def finish(isCurrentLoad: Boolean, message: Option[String]): Unit =
      assert(SwingUtilities.isEventDispatchThread)
      events :+= s"finish:$isCurrentLoad"
      finishedMessage = message
      if message != Some("ready") then completed.countDown()
    override def afterLoaded(loaded: String, message: String): Unit =
      assert(SwingUtilities.isEventDispatchThread)
      events :+= s"after:$loaded:$message"
      completed.countDown()

  private def worker(execute: Option[SwingWorker[String, String] => Unit] = None): SnapshotLoadWorker[String] =
    val logger = Logger.getAnonymousLogger()
    logger.setLevel(Level.OFF)
    SnapshotLoadWorker[String](logger, execute)

  private def noOpBusyOperation(): MainWindowBusyOperation =
    // Exercise real slot identity without constructing a JFrame in headless tests.
    val operation = new MainWindowBusyOperation(null, 0L)
    val closed = classOf[MainWindowBusyOperation].getDeclaredField("closed")
    closed.setAccessible(true)
    closed.setBoolean(operation, true)
    operation

  private def await(latch: CountDownLatch): Unit =
    val reached = latch.await(5, TimeUnit.SECONDS)
    assert(reached, "Worker checkpoint timed out")
