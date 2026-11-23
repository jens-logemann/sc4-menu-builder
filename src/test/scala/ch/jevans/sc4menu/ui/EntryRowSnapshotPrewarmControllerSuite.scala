package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{EntryRowSearchCoverage, EntryRowSearchIndex}
import java.util.concurrent.{CopyOnWriteArrayList, CountDownLatch, ExecutionException, TimeUnit}
import java.util.concurrent.atomic.AtomicBoolean
import java.util.logging.{Handler, Level, LogRecord, Logger}
import javax.swing.{SwingUtilities, SwingWorker}
import scala.jdk.CollectionConverters.*

class EntryRowSnapshotPrewarmControllerSuite extends munit.FunSuite:
  private val index = EntryRowSearchIndex("test", EntryRowSearchCoverage.Full, Map.empty, rowSnapshotFingerprint = "test")

  test("build/save callback stays background and current publication precedes EDT completion") {
    val f = Fixture()
    var published: Option[EntryRowSearchIndex] = None
    SwingDispatch.onEdtAndWait {
      f.controller.start(_ => {
        require(!SwingUtilities.isEventDispatchThread)
        f.events.add("build")
        f.events.add("save")
        Some(index)
      }, () => {
        require(SwingUtilities.isEventDispatchThread)
        f.events.add("current")
        true
      }, next => {
        require(SwingUtilities.isEventDispatchThread)
        published = Some(next)
        f.events.add("publish")
      })
    }
    await(f.completed)
    assert(published.get eq index)
    assertEquals(f.events.asScala.toVector, Vector("build", "save", "current", "publish", "complete"))
    SwingDispatch.onEdtAndWait(assert(!f.controller.isRunning))
  }

  test("stale result completes without publication") {
    val f = Fixture()
    SwingDispatch.onEdtAndWait(f.controller.start(_ => Some(index), () => false, _ => fail("Stale index published")))
    await(f.completed)
    assertEquals(f.events.asScala.toVector, Vector("complete"))
    SwingDispatch.onEdtAndWait(assert(!f.controller.isRunning))
  }

  test("empty persisted result checks currentness but skips publication") {
    val f = Fixture()
    SwingDispatch.onEdtAndWait(f.controller.start(_ => None, () => {
      f.events.add("current")
      true
    }, _ => fail("Empty result published")))
    await(f.completed)
    assertEquals(f.events.asScala.toVector, Vector("current", "complete"))
  }

  test("stale build failure is logged before currentness and completion releases admission") {
    val f = Fixture()
    val error = IllegalStateException("synthetic failure")
    SwingDispatch.onEdtAndWait(f.controller.start(_ => throw error, () => fail("Failure must be retrieved before currentness"), _ => fail("Failure published")))
    await(f.completed)
    assert(f.warnings.asScala.toVector.exists(_.getThrown eq error))
    SwingDispatch.onEdtAndWait(assert(!f.controller.isRunning))
  }

  test("cancellation interrupts build before persistence without completion effects") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    val interrupted = CountDownLatch(1)
    val saved = AtomicBoolean(false)
    SwingDispatch.onEdtAndWait(f.controller.start(_ => {
      entered.countDown()
      try CountDownLatch(1).await()
      catch
        case error: InterruptedException =>
          interrupted.countDown()
          throw error
      saved.set(true)
      Some(index)
    }, () => fail("Cancelled result checked"), _ => fail("Cancelled result published")))
    await(entered)
    SwingDispatch.onEdtAndWait(f.controller.cancel())
    await(interrupted)
    await(f.completed)
    assert(!saved.get())
    assert(f.warnings.isEmpty)
    assert(!f.events.asScala.toVector.contains("complete"))
    SwingDispatch.onEdtAndWait(assert(!f.controller.isRunning))
  }

  test("cancellation after persistence retains save effect and suppresses UI publication") {
    val f = Fixture()
    val saved = CountDownLatch(1)
    val leftBuild = CountDownLatch(1)
    SwingDispatch.onEdtAndWait(f.controller.start(_ => {
      saved.countDown()
      try CountDownLatch(1).await()
      catch case _: InterruptedException => ()
      leftBuild.countDown()
      Some(index)
    }, () => fail("Cancelled saved result checked"), _ => fail("Cancelled saved result published")))
    await(saved)
    SwingDispatch.onEdtAndWait(f.controller.cancel())
    await(leftBuild)
    await(f.completed)
    assertEquals(saved.getCount, 0L)
    assert(f.warnings.isEmpty)
    assert(!f.events.asScala.toVector.contains("complete"))
  }

  test("completed worker allows replacement before done and old callbacks retain newer running worker") {
    val f = Fixture(observations = 2)
    val entered = CountDownLatch(1)
    SwingDispatch.onEdtAndWait {
      f.controller.start(_ => Some(index), () => fail("Old currentness checked"), _ => fail("Old result published"))
      completedBuild(f.controller)
      f.controller.start(_ => {
        entered.countDown()
        CountDownLatch(1).await()
        Some(index)
      }, () => true, _ => fail("Cancelled replacement published"))
    }
    await(entered)
    await(f.discarded)
    SwingDispatch.onEdtAndWait {
      assert(f.controller.isRunning)
      assert(f.events.isEmpty)
      f.controller.cancel()
    }
    await(f.completed)
    assert(f.events.isEmpty)
  }

  test("cancelled completed prewarm cannot publish or run completion after close or reset") {
    val f = Fixture()
    SwingDispatch.onEdtAndWait {
      f.controller.start(_ => Some(index), () => { f.events.add("current"); true }, _ => f.events.add("publish"))
      completedBuild(f.controller)
      f.controller.cancel()
    }
    await(f.completed)
    assert(f.events.isEmpty)
  }

  test("cancelled completed failure is discarded before get without failure warning or completion") {
    val f = Fixture()
    SwingDispatch.onEdtAndWait {
      f.controller.start(_ => throw IllegalStateException("old failure"), () => true, _ => ())
      completedBuild(f.controller)
      f.controller.cancel()
    }
    await(f.completed)
    assert(f.warnings.isEmpty)
    assert(f.events.isEmpty)
  }

  test("old completion cannot publish or remove an already completed replacement") {
    val f = Fixture(observations = 2)
    SwingDispatch.onEdtAndWait {
      f.controller.start(_ => Some(index), () => true, _ => f.events.add("old publish"))
      completedBuild(f.controller)
      f.controller.start(_ => Some(index), () => true, _ => f.events.add("new publish"))
      completedBuild(f.controller)
    }
    await(f.completed)
    assertEquals(f.events.asScala.toVector, Vector("new publish", "complete"))
  }

  Vector(false, true).foreach { failPublication =>
    test(s"publication replacement preserves ownership and suppresses old completion; failure=$failPublication") {
      val f = Fixture()
      val newPublished = CountDownLatch(1)
      SwingDispatch.onEdtAndWait {
        f.controller.start(_ => Some(index), () => true, _ => {
          f.controller.start(_ => Some(index), () => true, _ => {
            f.events.add("new publish")
            newPublished.countDown()
          })
          completedBuild(f.controller)
          if failPublication then throw IllegalStateException("old publication failure")
        })
      }
      await(newPublished)
      SwingDispatch.onEdtAndWait {
        assertEquals(f.events.asScala.toVector, Vector("new publish", "complete"))
        assertEquals(f.warnings.size(), if failPublication then 1 else 0)
      }
    }
  }

  test("running worker rejects duplicate admission before its build is invoked") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    SwingDispatch.onEdtAndWait(f.controller.start(_ => {
      entered.countDown()
      CountDownLatch(1).await()
      None
    }, () => true, _ => ()))
    await(entered)
    SwingDispatch.onEdtAndWait {
      intercept[IllegalArgumentException](f.controller.start(_ => fail("Duplicate build invoked"), () => true, _ => ()))
      f.controller.cancel()
    }
    await(f.completed)
  }

  test("publication failure logs and still releases admission before completion") {
    val f = Fixture()
    val error = IllegalStateException("synthetic publication failure")
    SwingDispatch.onEdtAndWait(f.controller.start(_ => Some(index), () => true, _ => throw error))
    await(f.completed)
    assert(f.warnings.asScala.toVector.exists(_.getThrown eq error))
    SwingDispatch.onEdtAndWait(assert(!f.controller.isRunning))
  }

  test("lifecycle rejects off-EDT access before scheduling or callbacks") {
    val f = Fixture()
    intercept[IllegalArgumentException](f.controller.start(_ => fail("Off EDT build"), () => true, _ => ()))
    intercept[IllegalArgumentException](f.controller.cancel())
    intercept[IllegalArgumentException](f.controller.isRunning)
    assert(f.events.isEmpty)
  }

  private class Fixture(observations: Int = 1):
    val events = CopyOnWriteArrayList[String]()
    val warnings = CopyOnWriteArrayList[LogRecord]()
    val completed = CountDownLatch(observations)
    val discarded = CountDownLatch(1)
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    logger.setLevel(Level.ALL)
    logger.addHandler(new Handler:
      override def publish(record: LogRecord): Unit =
        if record.getLevel.intValue() >= Level.WARNING.intValue() then warnings.add(record)
        if record.getMessage == "Discarded unowned all-entry row snapshot prewarm result" then
          discarded.countDown()
          completed.countDown()
      override def flush(): Unit = ()
      override def close(): Unit = ()
    )
    val controller = EntryRowSnapshotPrewarmController(logger, () => {
      require(SwingUtilities.isEventDispatchThread)
      events.add("complete")
      completed.countDown()
    })

  private def completedBuild(controller: EntryRowSnapshotPrewarmController): Unit =
    val field = controller.getClass.getDeclaredFields.find(_.getName.endsWith("activeWorker")).get
    field.setAccessible(true)
    val worker = field.get(controller).asInstanceOf[Option[SwingWorker[Option[EntryRowSearchIndex], Unit]]].get
    try worker.get(5, TimeUnit.SECONDS)
    catch case _: ExecutionException => ()

  private def await(latch: CountDownLatch): Unit =
    val reached = latch.await(5, TimeUnit.SECONDS)
    assert(reached, "Worker checkpoint timed out")
