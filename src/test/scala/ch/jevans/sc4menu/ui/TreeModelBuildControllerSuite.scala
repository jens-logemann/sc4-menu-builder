package ch.jevans.sc4menu.ui

import java.util.concurrent.{CopyOnWriteArrayList, CountDownLatch, ExecutionException, TimeUnit}
import java.util.logging.Logger
import javax.swing.{SwingUtilities, SwingWorker}
import scala.jdk.CollectionConverters.*

class TreeModelBuildControllerSuite extends munit.FunSuite:
  test("forgotten completed success cannot publish or settle startup") {
    withFixture { f =>
      val done = SwingDispatch.onEdtAndWait {
        val worker = f.start(_ => "old")
        worker.get(5, TimeUnit.SECONDS)
        f.controller.cancelWorker()
        f.controller.forgetWorker()
        f.observe(worker)
      }
      await(done)
      assert(f.events.isEmpty)
    }
  }

  test("completed failure cannot report status or completion over a replacement") {
    withFixture { f =>
      val release = CountDownLatch(1)
      try
        val done = SwingDispatch.onEdtAndWait {
          val old = f.start(_ => throw IllegalStateException("old failure"))
          intercept[ExecutionException](old.get(5, TimeUnit.SECONDS))
          f.start(_ => { release.await(); "new" })
          f.observe(old)
        }
        await(done)
        assert(f.events.isEmpty)
        SwingDispatch.onEdtAndWait {
          assert(!f.controller.isIdle && f.busy.isActive)
        }
      finally release.countDown()
    }
  }

  for fails <- Vector(false, true) do
    test(s"close discards completed worker (failure=$fails)") {
      withFixture { f =>
        val done = SwingDispatch.onEdtAndWait {
          val worker = f.start(_ => if fails then throw IllegalStateException("closed failure") else "old")
          if fails then intercept[ExecutionException](worker.get(5, TimeUnit.SECONDS))
          else worker.get(5, TimeUnit.SECONDS)
          f.open = false
          f.controller.cancelWorker()
          f.controller.forgetWorker()
          f.busy.cancel()
          f.observe(worker)
        }
        await(done)
        assert(f.events.isEmpty)
      }
    }

  test("running close cancellation cannot settle or prewarm") {
    withFixture { f =>
      val entered = CountDownLatch(1)
      val worker = SwingDispatch.onEdtAndWait {
        f.start(_ => { entered.countDown(); CountDownLatch(1).await(); "old" })
      }
      await(entered)
      val done = SwingDispatch.onEdtAndWait {
        val observed = f.observe(worker)
        f.open = false
        f.controller.cancelWorker()
        f.controller.forgetWorker()
        f.busy.cancel()
        observed
      }
      await(done)
      assert(f.events.isEmpty)
    }
  }

  test("current success builds off EDT, publishes on EDT and completes after busy release") {
    withFixture { f =>
      val done = SwingDispatch.onEdtAndWait {
        f.observe(f.start(_ => { require(!SwingUtilities.isEventDispatchThread); "current" }))
      }
      await(done)
      assertEquals(f.events.asScala.toVector, Vector("publish:current", "settled", "complete"))
      SwingDispatch.onEdtAndWait(assert(f.controller.isIdle && !f.busy.isActive))
    }
  }

  test("current failure still reports and releases busy before completion") {
    withFixture { f =>
      val done = SwingDispatch.onEdtAndWait(f.observe(f.start(_ => throw IllegalStateException("current failure"))))
      await(done)
      assertEquals(f.events.asScala.toVector, Vector("failure", "settled", "complete"))
      SwingDispatch.onEdtAndWait(assert(f.controller.isIdle && !f.busy.isActive))
    }
  }

  test("context change rejects publication and startup effects while releasing its own worker") {
    withFixture { f =>
      val done = SwingDispatch.onEdtAndWait {
        val worker = f.start(_ => "old context")
        worker.get(5, TimeUnit.SECONDS)
        f.current = false
        f.observe(worker)
      }
      await(done)
      assert(f.events.isEmpty)
      SwingDispatch.onEdtAndWait(assert(f.controller.isIdle && !f.busy.isActive))
    }
  }

  test("retained worker failure after context change cannot affect status or startup") {
    withFixture { f =>
      val done = SwingDispatch.onEdtAndWait {
        val worker = f.start(_ => throw IllegalStateException("old context failure"))
        intercept[ExecutionException](worker.get(5, TimeUnit.SECONDS))
        f.current = false
        f.observe(worker)
      }
      await(done)
      assert(f.events.isEmpty)
      SwingDispatch.onEdtAndWait(assert(f.controller.isIdle && !f.busy.isActive))
    }
  }

  for duringPublish <- Vector(true, false) do
    test(s"replacement admitted by callback survives callback failure (publish=$duringPublish)") {
      withFixture { f =>
        val release = CountDownLatch(1)
        def replace(): Unit =
          f.start(_ => { release.await(); "replacement" })
          throw IllegalStateException("callback failed after replacement")
        try
          val done = SwingDispatch.onEdtAndWait {
            if duringPublish then f.publishAction = _ => { f.events.add("publish:old"); replace() }
            else f.settleAction = () => { f.events.add("settled"); replace() }
            f.observe(f.start(_ => "old"))
          }
          await(done)
          assertEquals(f.events.asScala.toVector,
            if duringPublish then Vector("publish:old") else Vector("publish:old", "settled"))
          SwingDispatch.onEdtAndWait(assert(!f.controller.isIdle && f.busy.isActive))
        finally release.countDown()
      }
    }

  test("owned running cancellation still settles and releases busy") {
    withFixture { f =>
      val entered = CountDownLatch(1)
      val worker = SwingDispatch.onEdtAndWait(f.start(_ => { entered.countDown(); CountDownLatch(1).await(); "current" }))
      await(entered)
      val done = SwingDispatch.onEdtAndWait {
        val observed = f.observe(worker)
        f.controller.cancelWorker()
        observed
      }
      await(done)
      assertEquals(f.events.asScala.toVector, Vector("settled", "complete"))
    }
  }

  test("background admission is nonblocking and lifecycle mutation requires EDT") {
    withFixture { f =>
      intercept[IllegalArgumentException](f.controller.beginRequest())
      intercept[IllegalArgumentException](f.controller.cancelWorker())
      intercept[IllegalArgumentException](f.controller.forgetWorker())
      val done = SwingDispatch.onEdtAndWait {
        f.observe(f.start(_ => { require(!f.controller.isIdle); "current" }))
      }
      await(done)
      val field = f.controller.getClass.getDeclaredFields.find(_.getName.endsWith("activeWorker")).get
      assert(java.lang.reflect.Modifier.isVolatile(field.getModifiers))
    }
  }

  private class Fixture:
    var open = true
    var current = true
    val events = CopyOnWriteArrayList[String]()
    var publishAction: String => Unit = result => events.add(s"publish:$result")
    var settleAction: () => Unit = () => events.add("settled")
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val busy = MainWindowBusySlot(_ => {
      val operation = new MainWindowBusyOperation(null, 0L)
      val closed = classOf[MainWindowBusyOperation].getDeclaredField("closed")
      closed.setAccessible(true)
      closed.setBoolean(operation, true)
      operation
    })
    val controller: TreeModelBuildController[String] = TreeModelBuildController[String](busy, logger,
      () => { require(SwingUtilities.isEventDispatchThread); events.add("failure") },
      () => events.add(if controller.isIdle && !busy.isActive then "complete" else "invalid-complete"))
    val observations = java.util.IdentityHashMap[SwingWorker[String, Unit], CountDownLatch]()
    def start(build: (() => Boolean) => String): SwingWorker[String, Unit] =
      val releaseBuild = CountDownLatch(1)
      val request = controller.beginRequest()
      controller.start(request, busy.begin("tree"), cancelled => { releaseBuild.await(); build(cancelled) }, () => open && current,
        result => { require(SwingUtilities.isEventDispatchThread); publishAction(result) },
        () => settleAction())
      val field = controller.getClass.getDeclaredFields.find(_.getName.endsWith("activeWorker")).get
      field.setAccessible(true)
      val worker = field.get(controller).asInstanceOf[Option[SwingWorker[String, Unit]]].get
      val done = CountDownLatch(1)
      worker.addPropertyChangeListener(event =>
        if event.getPropertyName == "state" && event.getNewValue == SwingWorker.StateValue.DONE then done.countDown())
      observations.put(worker, done)
      releaseBuild.countDown()
      worker
    def observe(worker: SwingWorker[String, Unit]): CountDownLatch = observations.get(worker)

  private def withFixture(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally SwingDispatch.onEdtAndWait {
      f.open = false
      f.controller.cancelWorker()
      f.controller.forgetWorker()
      f.busy.cancel()
    }

  private def await(latch: CountDownLatch): Unit =
    assert(latch.await(5, TimeUnit.SECONDS), "Worker completion did not dispatch")
