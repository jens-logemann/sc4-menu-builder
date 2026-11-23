package ch.jevans.sc4menu.ui

import javax.swing.Timer

class StartupBackgroundCompletionControllerSuite extends munit.FunSuite:
  test("scheduling is lazy and validation alone never starts completion") {
    SwingDispatch.onEdtAndWait {
      val f = Fixture()
      f.controller.scheduleCheck()
      f.controller.markStarted("plugin-validation")
      f.controller.activityChanged(Set("plugin-validation"))
      assertEquals(f.creations, 0)
      assert(!f.controller.reported)
    }
  }

  test("relevant start stops and finish debounces using the same 700 ms nonrepeating timer") {
    SwingDispatch.onEdtAndWait {
      val f = Fixture()
      f.controller.markStarted("plugin-prewarm")
      assertEquals(f.creations, 1)
      assertEquals(f.timer.getDelay, 700)
      assert(!f.timer.isRepeats)
      assertEquals(f.timer.stops, 1)
      f.controller.scheduleCheck()
      f.controller.scheduleCheck()
      assertEquals(f.timer.restarts, 2)
      assertEquals(f.creations, 1)
      f.controller.markStarted("entry-icon-prewarm")
      assertEquals(f.timer.stops, 2)
    }
  }

  test("active startup keys stop checking while unrelated active validation permits checking") {
    SwingDispatch.onEdtAndWait {
      val f = Fixture()
      f.controller.markStarted("entry-icon-prewarm")
      f.controller.activityChanged(Set("plugin-validation", "entry-icon-prewarm"))
      assertEquals(f.timer.restarts, 0)
      f.controller.activityChanged(Set("plugin-validation"))
      assertEquals(f.timer.restarts, 1)
    }
  }

  for (idle, busy) <- Vector((false, false), (true, true)) do
    test(s"live prewarm/busy state causes retry (idle=$idle, busy=$busy)") {
      SwingDispatch.onEdtAndWait {
        val f = Fixture()
        f.controller.markStarted("plugin-prewarm")
        f.controller.scheduleCheck()
        f.idle = idle
        f.busy = busy
        f.timer.tick()
        assertEquals(f.reports, 0)
        assert(!f.controller.reported)
        assertEquals(f.timer.restarts, 2)
        f.idle = true
        f.busy = false
        f.timer.tick()
        assertEquals(f.reports, 1)
        assert(f.controller.reported)
      }
    }

  test("completion reports once and later activity cannot rearm it") {
    SwingDispatch.onEdtAndWait {
      val f = Fixture()
      f.controller.markStarted("plugin-prewarm")
      f.controller.scheduleCheck()
      f.timer.tick()
      assert(f.controller.reported)
      val stops = f.timer.stops
      f.controller.markStarted("entry-icon-prewarm")
      f.controller.scheduleCheck()
      f.controller.activityChanged(Set.empty)
      f.timer.tick()
      assertEquals(f.reports, 1)
      assertEquals(f.timer.restarts, 1)
      assertEquals(f.timer.stops, stops)
    }
  }

  test("refresh-required suppression still records completion and does not publish later") {
    SwingDispatch.onEdtAndWait {
      val f = Fixture()
      f.controller.markStarted("plugin-prewarm")
      f.publishAllowed = false
      f.timer.tick()
      assert(f.controller.reported)
      assertEquals(f.reports, 0)
      f.publishAllowed = true
      f.timer.tick()
      assertEquals(f.reports, 0)
    }
  }

  test("pending timer callback after close cannot report or retry") {
    SwingDispatch.onEdtAndWait {
      val f = Fixture()
      f.controller.markStarted("plugin-prewarm")
      f.controller.scheduleCheck()
      f.open = false
      f.timer.tick()
      assertEquals(f.reports, 0)
      assert(!f.controller.reported)
      assertEquals(f.timer.restarts, 1)
    }
  }

  test("reported state is set before publication reenters scheduling") {
    SwingDispatch.onEdtAndWait {
      val f = Fixture()
      f.reportAction = () => {
        assert(f.controller.reported)
        f.controller.markStarted("entry-icon-prewarm")
        f.controller.scheduleCheck()
      }
      f.controller.markStarted("plugin-prewarm")
      f.controller.scheduleCheck()
      f.timer.tick()
      assertEquals(f.timer.restarts, 1)
      assertEquals(f.reports, 1)
    }
  }

  test("publication failure cannot rearm or duplicate an already reported cycle") {
    SwingDispatch.onEdtAndWait {
      val f = Fixture()
      f.reportAction = () => throw IllegalStateException("renderer failure")
      f.controller.markStarted("plugin-prewarm")
      intercept[IllegalStateException](f.timer.tick())
      assert(f.controller.reported)
      f.reportAction = () => ()
      f.controller.scheduleCheck()
      f.timer.tick()
      assertEquals(f.reports, 1)
      assertEquals(f.timer.restarts, 0)
    }
  }

  test("lifecycle mutations require EDT while reported is a nonblocking read") {
    val f = Fixture()
    assert(!f.controller.reported)
    intercept[IllegalArgumentException](f.controller.markStarted("plugin-prewarm"))
    intercept[IllegalArgumentException](f.controller.activityChanged(Set.empty))
    intercept[IllegalArgumentException](f.controller.scheduleCheck())
  }

  private class ManualTimer(delay: Int, run: () => Unit) extends Timer(delay, _ => ()):
    var restarts = 0
    var stops = 0
    override def restart(): Unit = restarts += 1
    override def stop(): Unit = stops += 1
    def tick(): Unit = run()

  private class Fixture:
    var open = true
    var idle = true
    var busy = false
    var publishAllowed = true
    var creations = 0
    var reports = 0
    var reportAction: () => Unit = () => ()
    var timer: ManualTimer = null
    val controller = StartupBackgroundCompletionController(
      Set("plugin-prewarm", "entry-icon-prewarm"), () => open, () => idle, () => busy,
      () => publishAllowed, () => { reports += 1; reportAction() },
      (delay, tick) => { creations += 1; timer = ManualTimer(delay, tick); timer })
