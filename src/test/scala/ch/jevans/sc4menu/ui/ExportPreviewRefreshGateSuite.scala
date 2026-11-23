package ch.jevans.sc4menu.ui

import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicBoolean

class ExportPreviewRefreshGateSuite extends munit.FunSuite:
  test("an older refresh finishing after a newer refresh cannot publish") {
    val gate = ExportPreviewRefreshGate()
    val oldGeneration = gate.next()
    val releaseOld = CountDownLatch(1)
    val oldFinished = CountDownLatch(1)
    val oldPublished = AtomicBoolean(false)
    val oldWorker = Thread(() =>
      if !releaseOld.await(5, TimeUnit.SECONDS) then throw IllegalStateException("Timed out releasing old refresh")
      oldPublished.set(gate.isCurrent(oldGeneration))
      oldFinished.countDown()
    )
    oldWorker.start()

    val newGeneration = gate.next()
    assert(gate.isCurrent(newGeneration))
    releaseOld.countDown()
    assert(oldFinished.await(5, TimeUnit.SECONDS), "Timed out waiting for old refresh")
    oldWorker.join()

    assert(!oldPublished.get())
  }

  test("clearing the preview invalidates the current refresh") {
    val gate = ExportPreviewRefreshGate()
    val generation = gate.next()
    gate.invalidate()
    assert(!gate.isCurrent(generation))
  }
