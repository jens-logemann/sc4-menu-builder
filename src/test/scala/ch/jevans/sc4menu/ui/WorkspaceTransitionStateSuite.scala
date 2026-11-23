package ch.jevans.sc4menu.ui

import java.util.concurrent.{CountDownLatch, TimeUnit}

class WorkspaceTransitionStateSuite extends munit.FunSuite:
  test("settings and reload share admission until the captured owner releases") {
    SwingDispatch.onEdtAndWait {
      val state = WorkspaceTransitionState()
      val settings = state.acquireFence()
      require(state.isFenced && state.owns(settings))
      var rejected = false
      try state.acquireFence()
      catch case _: IllegalArgumentException => rejected = true
      require(rejected && state.owns(settings))
      state.release(settings)
      val reload = state.acquireFence()
      require(state.isFenced && state.owns(reload) && !state.owns(settings))
      state.release(reload)
      require(!state.isFenced)
    }
  }

  test("obsolete and repeated completion cannot release a newer transition") {
    SwingDispatch.onEdtAndWait {
      val state = WorkspaceTransitionState()
      val old = state.acquireFence()
      state.release(old)
      state.release(old)
      val current = state.acquireFence()
      state.release(old)
      require(state.isFenced && state.owns(current))
      state.release(current)
      require(!state.isFenced)
    }
  }

  test("generation changes revoke captured load authority without releasing a save fence") {
    SwingDispatch.onEdtAndWait {
      val state = WorkspaceTransitionState()
      val captured = state.generation
      val fence = state.acquireFence()
      require(state.advanceGeneration() == captured + 1)
      require(state.generation != captured && state.owns(fence))
      require(state.advanceGeneration() == captured + 2)
      state.release(fence)
      require(state.generation == captured + 2)
    }
  }

  test("background currentness observes the same generation after EDT advancement") {
    val state = SwingDispatch.onEdtAndWait(WorkspaceTransitionState())
    val ready = CountDownLatch(1)
    val changed = CountDownLatch(1)
    val seen = CountDownLatch(1)
    val reader = new Thread(() =>
      val before = state.generation
      ready.countDown()
      if changed.await(5, TimeUnit.SECONDS) && state.generation == before + 1 then seen.countDown())
    reader.start()
    try
      val started = ready.await(5, TimeUnit.SECONDS)
      assert(started)
      SwingDispatch.onEdtAndWait(state.advanceGeneration())
      changed.countDown()
      val observed = seen.await(5, TimeUnit.SECONDS)
      assert(observed)
    finally
      changed.countDown()
      reader.join(5000)
    assert(!reader.isAlive)
  }

  test("mutations reject background callers and leave admission intact") {
    val state = SwingDispatch.onEdtAndWait(WorkspaceTransitionState())
    val fence = SwingDispatch.onEdtAndWait(state.acquireFence())
    intercept[IllegalArgumentException](state.advanceGeneration())
    intercept[IllegalArgumentException](state.acquireFence())
    intercept[IllegalArgumentException](state.release(fence))
    SwingDispatch.onEdtAndWait {
      require(state.generation == 0 && state.owns(fence))
      state.release(fence)
    }
  }
