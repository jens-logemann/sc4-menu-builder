package ch.jevans.sc4menu.ui

import java.util.concurrent.{CopyOnWriteArrayList, CountDownLatch, ExecutionException, TimeUnit}
import java.util.logging.Logger
import javax.swing.{SwingUtilities, SwingWorker}
import scala.jdk.CollectionConverters.*

class ForegroundEntryAnalysisControllerSuite extends munit.FunSuite:
  test("forgotten completed success cannot publish or complete") {
    withFixture { f =>
      val done = SwingDispatch.onEdtAndWait {
        val old = f.start(_ => "old")
        old.get(5, TimeUnit.SECONDS)
        f.controller.cancelWorker()
        f.controller.forgetWorker()
        f.observe(old)
      }
      await(done)
      assert(f.events.isEmpty)
    }
  }

  test("old completed failure cannot clear replacement or report failure") {
    withFixture { f =>
      val release = CountDownLatch(1)
      try
        val done = SwingDispatch.onEdtAndWait {
          val old = f.start(_ => throw IllegalStateException("old"))
          intercept[ExecutionException](old.get(5, TimeUnit.SECONDS))
          f.controller.cancelWorker()
          f.controller.forgetWorker()
          f.start(_ => { release.await(); "new" })
          f.observe(old)
        }
        await(done)
        assert(f.events.isEmpty)
        SwingDispatch.onEdtAndWait(assert(!f.controller.isIdle && f.busy.isActive))
      finally release.countDown()
    }
  }

  for fails <- Vector(false, true) do
    test(s"closed completed worker has no UI effects (failure=$fails)") {
      withFixture { f =>
        val done = SwingDispatch.onEdtAndWait {
          val old = f.start(_ => if fails then throw IllegalStateException("old") else "old")
          if fails then intercept[ExecutionException](old.get(5, TimeUnit.SECONDS)) else old.get(5, TimeUnit.SECONDS)
          f.open = false
          f.controller.cancelWorker()
          f.controller.forgetWorker()
          f.busy.cancel()
          f.observe(old)
        }
        await(done)
        assert(f.events.isEmpty)
      }
    }

  test("invalidated context failure cannot report or complete") {
    withFixture { f =>
      val done = SwingDispatch.onEdtAndWait {
        val old = f.start(_ => throw IllegalStateException("old context"))
        intercept[ExecutionException](old.get(5, TimeUnit.SECONDS))
        f.current = false
        f.observe(old)
      }
      await(done)
      assert(f.events.isEmpty)
    }
  }

  test("replacement admitted during publication survives renderer failure") {
    withFixture { f =>
      val release = CountDownLatch(1)
      try
        f.publishAction = _ => {
          f.events.add("publish:old")
          f.controller.forgetWorker()
          f.start(_ => { release.await(); "new" })
          throw IllegalStateException("renderer failed")
        }
        val done = SwingDispatch.onEdtAndWait(f.observe(f.start(_ => "old")))
        await(done)
        assertEquals(f.events.asScala.toVector, Vector("publish:old"))
        SwingDispatch.onEdtAndWait(assert(!f.controller.isIdle && f.busy.isActive))
      finally release.countDown()
    }
  }

  test("current success builds off EDT and publishes before idle completion") {
    withFixture { f =>
      val done = SwingDispatch.onEdtAndWait(f.observe(f.start(_ => { require(!SwingUtilities.isEventDispatchThread); "current" })))
      await(done)
      assertEquals(f.events.asScala.toVector, Vector("publish:current", "complete"))
    }
  }

  test("current failure reports and releases busy before completion") {
    withFixture { f =>
      val done = SwingDispatch.onEdtAndWait(f.observe(f.start(_ => throw IllegalStateException("current"))))
      await(done)
      assertEquals(f.events.asScala.toVector, Vector("failure", "complete"))
    }
  }

  test("queued progress from forgotten worker cannot update replacement diagnostics") {
    withFixture { f =>
      val release = CountDownLatch(1)
      try
        val done = SwingDispatch.onEdtAndWait {
          val old = f.start(_ => "old", Vector("one", "two"))
          old.get(5, TimeUnit.SECONDS)
          f.controller.forgetWorker()
          f.start(_ => { release.await(); "new" })
          f.observe(old)
        }
        await(done)
        assert(f.events.isEmpty)
        SwingDispatch.onEdtAndWait(assert(!f.controller.isIdle && f.busy.isActive))
      finally release.countDown()
    }
  }

  test("current coalesced progress consumes latest chunk only on EDT") {
    withFixture { f =>
      val done = SwingDispatch.onEdtAndWait {
        val worker = f.start(_ => "current", Vector("one", "two"))
        worker.get(5, TimeUnit.SECONDS)
        f.observe(worker)
      }
      await(done)
      assertEquals(f.events.asScala.toVector, Vector("progress:two", "publish:current", "complete"))
    }
  }

  test("context mismatch success releases own busy without UI completion") {
    withFixture { f =>
      val done = SwingDispatch.onEdtAndWait {
        val worker = f.start(_ => "old draft")
        worker.get(5, TimeUnit.SECONDS)
        f.current = false
        f.observe(worker)
      }
      await(done)
      assert(f.events.isEmpty)
      SwingDispatch.onEdtAndWait(assert(f.controller.isIdle && !f.busy.isActive))
    }
  }

  test("owned cancellation preserves no-button/prewarm completion policy") {
    withFixture { f =>
      val entered = CountDownLatch(1)
      val worker = SwingDispatch.onEdtAndWait(f.start(_ => { entered.countDown(); CountDownLatch(1).await(); "old" }))
      await(entered)
      val done = SwingDispatch.onEdtAndWait {
        val latch = f.observe(worker)
        f.controller.cancelWorker()
        latch
      }
      await(done)
      assert(f.events.isEmpty)
      SwingDispatch.onEdtAndWait(assert(f.controller.isIdle && !f.busy.isActive))
    }
  }

  test("running cancellation callback cannot erase a replacement") {
    withFixture { f =>
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val old = SwingDispatch.onEdtAndWait(f.start(_ => { entered.countDown(); CountDownLatch(1).await(); "old" }))
      await(entered)
      try
        val done = SwingDispatch.onEdtAndWait {
          f.controller.revoke()
          f.start(_ => { release.await(); "new" })
          f.observe(old)
        }
        await(done)
        assert(f.events.isEmpty)
        SwingDispatch.onEdtAndWait(assert(!f.controller.isIdle && f.busy.isActive))
      finally release.countDown()
    }
  }

  test("full invalidation revokes completed old-draft success in unchanged context") {
    withFixture { f =>
      val done = SwingDispatch.onEdtAndWait {
        val old = f.start(_ => "old draft")
        old.get(5, TimeUnit.SECONDS)
        f.controller.revoke()
        f.observe(old)
      }
      await(done)
      assert(f.events.isEmpty)
      SwingDispatch.onEdtAndWait(assert(f.controller.isIdle && !f.busy.isActive))
    }
  }

  test("scoped invalidation retains unaffected request but revokes matching completed work") {
    withFixture { f =>
      val done = SwingDispatch.onEdtAndWait {
        val worker = f.start(_ => "selected")
        worker.get(5, TimeUnit.SECONDS)
        f.controller.revokeScopes(Set(None))
        assertEquals(f.controller.request, Some(f.request))
        assert(!f.controller.isIdle && f.busy.isActive)
        f.observe(worker)
      }
      await(done)
      assertEquals(f.events.asScala.toVector, Vector("publish:selected", "complete"))
      f.events.clear()
      val revoked = SwingDispatch.onEdtAndWait {
        val old = f.start(_ => "affected")
        old.get(5, TimeUnit.SECONDS)
        f.controller.revokeScopes(Set(Some("menu")))
        f.observe(old)
      }
      await(revoked)
      assert(f.events.isEmpty)
    }
  }

  test("publication guard and captured busy cannot settle reentrant replacement") {
    withFixture { f =>
      val release = CountDownLatch(1)
      try
        f.publicationAction = (_, publication) => {
          f.check(publication.isCurrent(), "Publication should initially own worker")
          f.controller.revoke()
          f.start(_ => { release.await(); "new" })
          f.check(!publication.isCurrent(), "Publication must lose ownership after replacement")
          f.busy.finish(publication.operation, "old")
          f.check(!f.controller.isIdle && f.busy.isActive, "Replacement must retain busy ownership")
        }
        val done = SwingDispatch.onEdtAndWait(f.observe(f.start(_ => "old")))
        await(done)
        assert(f.events.isEmpty)
        SwingDispatch.onEdtAndWait(assert(!f.controller.isIdle && f.busy.isActive))
      finally release.countDown()
    }
  }

  test("completion predicate rejects replacement admitted by button callback") {
    withFixture { f =>
      val release = CountDownLatch(1)
      try
        f.completionAction = mayComplete => {
          f.check(mayComplete(), "Completion should initially be current")
          f.start(_ => { release.await(); "new" })
          f.check(!mayComplete(), "Replacement must invalidate old completion")
        }
        val done = SwingDispatch.onEdtAndWait(f.observe(f.start(_ => "old")))
        await(done)
        assertEquals(f.events.asScala.toVector, Vector("publish:old"))
        SwingDispatch.onEdtAndWait(assert(!f.controller.isIdle && f.busy.isActive))
      finally release.countDown()
    }
  }

  test("lifecycle mutations require EDT and background admission remains nonblocking") {
    withFixture { f =>
      intercept[IllegalArgumentException](f.controller.cancelWorker())
      intercept[IllegalArgumentException](f.controller.forgetWorker())
      intercept[IllegalArgumentException](f.controller.revoke())
      intercept[IllegalArgumentException](f.controller.revokeScopes(Set.empty))
      val done = SwingDispatch.onEdtAndWait(f.observe(f.start(_ => { require(!f.controller.isIdle); "current" })))
      await(done)
      val field = f.controller.getClass.getDeclaredFields.find(_.getName.endsWith("activeSlot")).get
      assert(java.lang.reflect.Modifier.isVolatile(field.getModifiers))
    }
  }

  test("cached busy settlement preserves owned foreground status fallback") {
    withFixture { f =>
      f.publicationAction = (_, publication) => {
        f.busy.finishCurrent()
        publication.update(f.busy, "partial", () => f.events.add("idle-partial"))
        publication.finish(f.busy, "ready", () => f.events.add("idle-ready"))
      }
      val done = SwingDispatch.onEdtAndWait(f.observe(f.start(_ => "current")))
      await(done)
      assertEquals(f.events.asScala.toVector, Vector("idle-partial", "idle-ready", "complete"))
    }
  }

  test("publication cannot fall back after context changes or touch a different busy operation") {
    withFixture { f =>
      f.publicationAction = (_, publication) => {
        f.busy.begin("other")
        publication.update(f.busy, "old", () => f.events.add("wrong-fallback"))
        publication.finish(f.busy, "old", () => f.events.add("wrong-fallback"))
        f.check(f.busy.isActive, "Different busy operation must survive")
        f.busy.cancel()
        f.current = false
        publication.finish(f.busy, "old", () => f.events.add("wrong-context-fallback"))
        publication.update(f.busy, "old", () => f.events.add("wrong-context-fallback"))
      }
      val done = SwingDispatch.onEdtAndWait(f.observe(f.start(_ => "old")))
      await(done)
      assert(f.events.isEmpty)
    }
  }

  private class Fixture:
    val callbackFailures = CopyOnWriteArrayList[String]()
    def check(condition: Boolean, message: String): Unit = if !condition then callbackFailures.add(message)
    var open = true
    var current = true
    val events = CopyOnWriteArrayList[String]()
    var publishAction: String => Unit = result => events.add(s"publish:$result")
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val busy = MainWindowBusySlot(_ => {
      val operation = new MainWindowBusyOperation(null, 0L)
      val closed = classOf[MainWindowBusyOperation].getDeclaredField("closed")
      closed.setAccessible(true)
      closed.setBoolean(operation, true)
      operation
    })
    val controller = ForegroundEntryAnalysisController[String](busy, logger)
    val request = ForegroundEntryAnalysisController.Request(Some("menu"), TargetAnalysisDisplayMode.NamesOnly, None)
    var publicationAction: (String, ForegroundEntryAnalysisController.Publication) => Unit = (result, _) => publishAction(result)
    var completionAction: (() => Boolean) => Unit = _ => events.add(if controller.isIdle && !busy.isActive then "complete" else "invalid-complete")
    val observations = java.util.IdentityHashMap[SwingWorker[String, String], CountDownLatch]()
    def start(build: (() => Boolean) => String, partials: Vector[String] = Vector.empty): SwingWorker[String, String] =
      val releaseBuild = CountDownLatch(1)
      controller.start(request, busy.begin("analysis"), (cancel, progress) => { releaseBuild.await(); partials.foreach(progress); build(() => { cancel(); false }) }, () => open && current,
        (partial, _) => { require(SwingUtilities.isEventDispatchThread); events.add(s"progress:$partial") },
        (result, publication) => { require(SwingUtilities.isEventDispatchThread); publicationAction(result, publication) },
        _ => events.add("failure"),
        guard => completionAction(guard))
      val field = controller.getClass.getDeclaredFields.find(_.getName.endsWith("activeSlot")).get
      field.setAccessible(true)
      val worker = field.get(controller).asInstanceOf[Option[Product]].get.productElement(0).asInstanceOf[SwingWorker[String, String]]
      val done = CountDownLatch(1)
      worker.addPropertyChangeListener(event =>
        if event.getPropertyName == "state" && event.getNewValue == SwingWorker.StateValue.DONE then done.countDown())
      observations.put(worker, done)
      releaseBuild.countDown()
      worker
    def observe(worker: SwingWorker[String, String]): CountDownLatch = observations.get(worker)

  private def withFixture(body: Fixture => Unit): Unit =
    val f = Fixture()
    try
      body(f)
      assertEquals(f.callbackFailures.asScala.toVector, Vector.empty)
    finally SwingDispatch.onEdtAndWait {
      f.open = false
      f.controller.cancelWorker()
      f.controller.forgetWorker()
      f.busy.cancel()
    }

  private def await(latch: CountDownLatch): Unit =
    assert(latch.await(5, TimeUnit.SECONDS), "Worker completion did not dispatch")
