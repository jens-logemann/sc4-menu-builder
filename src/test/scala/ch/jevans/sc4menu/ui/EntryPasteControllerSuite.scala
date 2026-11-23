package ch.jevans.sc4menu.ui

import java.util.concurrent.{CountDownLatch, TimeUnit}
import javax.swing.SwingUtilities

class EntryPasteControllerSuite extends munit.FunSuite:
  test("held membership work keeps EDT responsive and FIFO copies rebase only after owned edits") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val finished = CountDownLatch(2)
    onEdt {
      assert(f.owner.request(0, context => {
        assert(SwingUtilities.isEventDispatchThread)
        () => {
          if SwingUtilities.isEventDispatchThread then throw IllegalStateException("EDT computation")
          entered.countDown()
          release.await()
          context + 1
        }
      }, f.apply, changed => { f.settled :+= changed; finished.countDown() }))
      f.owner.request(0, context => {
        f.captured :+= context
        () => context + 1
      }, f.apply, changed => { f.settled :+= changed; finished.countDown() })
    }
    try
      await(entered)
      onEdt { assertEquals(f.applied, Vector.empty); assertEquals(f.captured, Vector.empty) }
    finally release.countDown()
    await(finished)
    onEdt {
      assertEquals(f.applied, Vector(1, 2))
      assertEquals(f.captured, Vector(1))
      assertEquals(f.settled, Vector(true, true))
      assertEquals(f.errors, Vector.empty)
    }
  }

  test("external edit rejects active and queued work without capturing the queued supplier") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val finished = CountDownLatch(2)
    onEdt {
      f.owner.request(0, _ => () => { entered.countDown(); release.await(); 1 }, f.apply,
        changed => { f.settled :+= changed; finished.countDown() })
      f.owner.request(0, _ => { f.captured :+= 0; () => 2 }, f.apply,
        changed => { f.settled :+= changed; finished.countDown() })
    }
    try
      await(entered)
      onEdt { f.context = Some(10) }
    finally release.countDown()
    await(finished)
    onEdt {
      assertEquals(f.applied, Vector.empty)
      assertEquals(f.captured, Vector.empty)
      assertEquals(f.settled, Vector(false, false))
      assertEquals(f.stale, 2)
    }
  }

  test("positional queued drop retains its original ordinal and refuses rebasing after another paste") {
    val f = Fixture()
    val finished = CountDownLatch(2)
    onEdt {
      f.owner.request(0, _ => () => 1, f.apply, _ => finished.countDown())
      f.owner.request(0, _ => { f.captured :+= 0; () => 2 }, f.apply,
        changed => { f.settled :+= changed; finished.countDown() }, mayRebase = false)
    }
    await(finished)
    onEdt {
      assertEquals(f.applied, Vector(1))
      assertEquals(f.captured, Vector.empty)
      assertEquals(f.settled, Vector(false))
    }
  }

  test("cancel settles active and queue once and late completion preserves replacement") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val oldExited = CountDownLatch(1)
    val nextEntered = CountDownLatch(1)
    val nextRelease = CountDownLatch(1)
    val nextFinished = CountDownLatch(1)
    onEdt {
      f.owner.request(0, _ => () => {
        entered.countDown()
        try release.await()
        catch case _: InterruptedException => release.await()
        oldExited.countDown()
        1
      }, f.apply, changed => f.settled :+= changed)
      f.owner.request(0, _ => () => 2, f.apply, changed => f.settled :+= changed)
    }
    await(entered)
    onEdt {
      f.owner.cancel()
      f.owner.request(0, _ => () => { nextEntered.countDown(); nextRelease.await(); 3 }, f.apply,
        changed => { f.settled :+= changed; nextFinished.countDown() })
    }
    try
      await(nextEntered)
      release.countDown()
      await(oldExited)
      onEdt { assertEquals(f.applied, Vector.empty); assertEquals(f.settled, Vector(false, false)) }
    finally
      release.countDown()
      nextRelease.countDown()
    await(nextFinished)
    onEdt { assertEquals(f.applied, Vector(3)); assertEquals(f.settled, Vector(false, false, true)) }
  }

  for phase <- Vector("capture", "build", "apply") do
    test(s"$phase failure settles once and releases the next request") {
      val f = Fixture()
      val finished = CountDownLatch(2)
      onEdt {
        f.owner.request(0, _ => {
          if phase == "capture" then throw IllegalStateException(phase)
          () => if phase == "build" then throw IllegalStateException(phase) else 1
        }, (_, _) => throw IllegalStateException(phase),
          changed => { f.settled :+= changed; finished.countDown() })
        f.owner.request(0, _ => () => 2, f.apply,
          changed => { f.settled :+= changed; finished.countDown() })
      }
      await(finished)
      onEdt {
        assertEquals(f.applied, Vector(2))
        assertEquals(f.settled, Vector(false, true))
        assertEquals(f.errors.map(_.getMessage), Vector(phase))
      }
    }

  test("source turnover recaptures the active request before queued edits without early settlement") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val finished = CountDownLatch(2)
    var version = 0
    var capturedVersion = -1
    var attempts = 0
    onEdt {
      f.owner.request(0, context => {
        capturedVersion = version
        attempts += 1
        val first = attempts == 1
        () => {
          if first then { entered.countDown(); release.await() }
          context + 1
        }
      }, f.apply, changed => { f.settled :+= changed; finished.countDown() },
        isResultCurrent = () => capturedVersion == version)
      f.owner.request(0, context => { f.captured :+= context; () => context + 1 }, f.apply,
        changed => { f.settled :+= changed; finished.countDown() })
    }
    try
      await(entered)
      onEdt { version = 1; assertEquals(f.settled, Vector.empty) }
    finally release.countDown()
    await(finished)
    onEdt {
      assertEquals(attempts, 2)
      assertEquals(f.applied, Vector(1, 2))
      assertEquals(f.captured, Vector(1))
      assertEquals(f.settled, Vector(true, true))
      assertEquals(f.stale, 0)
    }
  }

  for phase <- Vector("capture", "completion") do
    test(s"interrupted $phase restores interrupt flag and settles the request") {
      val finished = CountDownLatch(1)
      var contextReads = 0
      var observedInterrupt = false
      var changed = true
      var errors = Vector.empty[Throwable]
      val owner = EntryPasteController[Int, Int](() => {
        contextReads += 1
        if phase == "completion" && contextReads == 2 then throw InterruptedException("completion")
        Some(0)
      }, _ == _, () => (), error => errors :+= error, ownedSuccessor = (_, after, result) => after == result)
      onEdt {
        owner.request(0, _ => {
          if phase == "capture" then throw InterruptedException("capture")
          () => 1
        }, (_, _) => true, value => {
          changed = value
          observedInterrupt = Thread.interrupted()
          finished.countDown()
        })
      }
      await(finished)
      onEdt {
        assert(!changed)
        assert(observedInterrupt)
        assertEquals(errors.map(_.getMessage), Vector(phase))
      }
    }

  test("external publication during apply cannot be adopted as the queued edit successor") {
    val finished = CountDownLatch(2)
    var context = 0
    var captured = Vector.empty[Int]
    var settled = Vector.empty[Boolean]
    var stale = 0
    val owner = EntryPasteController[Int, Int](() => Some(context), _ == _, () => stale += 1,
      error => throw error, ownedSuccessor = (before, after, result) => after == before + 1 && after == result)
    onEdt {
      owner.request(0, _ => () => 1, (_, _) => { context = 10; true },
        value => { settled :+= value; finished.countDown() })
      owner.request(0, expected => { captured :+= expected; () => 2 }, (_, _) => true,
        value => { settled :+= value; finished.countDown() })
    }
    await(finished)
    onEdt { assertEquals(captured, Vector.empty); assertEquals(settled, Vector(true, false)); assertEquals(stale, 1) }
  }

  test("throwing admission currentness settles and a subsequent request runs") {
    val finished = CountDownLatch(2)
    var failCurrent = true
    var settled = Vector.empty[Boolean]
    var errors = Vector.empty[Throwable]
    val owner = EntryPasteController[Int, Int](() => {
      if failCurrent then { failCurrent = false; throw IllegalStateException("currentness") }
      Some(0)
    }, _ == _, () => (), error => errors :+= error, ownedSuccessor = (_, after, result) => after == result)
    onEdt {
      owner.request(0, _ => () => 1, (_, _) => true, value => { settled :+= value; finished.countDown() })
      owner.request(0, _ => () => 2, (_, _) => true, value => { settled :+= value; finished.countDown() })
    }
    await(finished)
    onEdt { assertEquals(settled, Vector(false, true)); assertEquals(errors.map(_.getMessage), Vector("currentness")) }
  }

  test("capture cancellation and reentrant completion cannot replace newer worker ownership") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val finished = CountDownLatch(1)
    onEdt {
      f.owner.request(0, _ => {
        f.owner.cancel()
        f.owner.request(0, _ => () => { entered.countDown(); release.await(); 3 }, f.apply,
          value => { f.settled :+= value; finished.countDown() })
        () => 1
      }, f.apply, value => f.settled :+= value)
    }
    try
      await(entered)
      onEdt { assertEquals(f.applied, Vector.empty); assertEquals(f.settled, Vector(false)) }
    finally release.countDown()
    await(finished)
    onEdt { assertEquals(f.applied, Vector(3)); assertEquals(f.settled, Vector(false, true)) }
  }

  test("synchronous stale admission and off-EDT lifecycle reject before capture") {
    val f = Fixture()
    onEdt {
      f.owner.request(10, _ => fail("stale capture"), f.apply, changed => f.settled :+= changed)
      assertEquals(f.settled, Vector(false))
    }
    intercept[IllegalArgumentException](f.owner.cancel())
    intercept[IllegalArgumentException](f.owner.request(0, _ => () => 1, f.apply, _ => ()))
  }

  private final class Fixture:
    var context: Option[Int] = Some(0)
    var applied = Vector.empty[Int]
    var captured = Vector.empty[Int]
    var settled = Vector.empty[Boolean]
    var errors = Vector.empty[Throwable]
    var stale = 0
    def apply(before: Int, next: Int): Boolean =
      assert(SwingUtilities.isEventDispatchThread)
      assertEquals(context, Some(before))
      applied :+= next
      context = Some(next)
      true
    val owner = EntryPasteController[Int, Int](() => context, _ == _, () => stale += 1, error => errors :+= error,
      ownedSuccessor = (_, after, result) => after == result)

  private def onEdt[A](body: => A): A = SwingDispatch.onEdtAndWait(body)
  private def await(latch: CountDownLatch): Unit =
    val reached = latch.await(5, TimeUnit.SECONDS)
    assert(reached, "Paste worker checkpoint timed out")
