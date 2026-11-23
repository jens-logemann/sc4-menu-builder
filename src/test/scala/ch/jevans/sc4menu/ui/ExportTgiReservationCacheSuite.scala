package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.model.TgiKey
import java.nio.file.Path
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference

class ExportTgiReservationCacheSuite extends munit.FunSuite:
  private val first = Set(TgiKey(TgiKey.CohortType, 1, 1))
  private val second = Set(TgiKey(TgiKey.CohortType, 1, 2))

  test("memoization keys exact source identity and normalized output") {
    val cache = ExportTgiReservationCache[Object]()
    val source = Object()
    var builds = Vector.empty[Path]
    val resolve = cache.capture(source) { path => builds :+= path; first }
    assertEquals(resolve(Path.of("/output/child/../one.dat")), first)
    assertEquals(resolve(Path.of("/output/one.dat")), first)
    assertEquals(builds.size, 1)
    resolve(Path.of("/output/two.dat"))
    assertEquals(builds.size, 2)
    cache.capture(Object()) { _ => builds :+= Path.of("foreign"); second }(Path.of("/output/two.dat"))
    assertEquals(builds.size, 3)
  }

  test("held old preparation returns its own values but cannot republish after invalidation and ABA") {
    val cache = ExportTgiReservationCache[Object]()
    val source = Object()
    val output = Path.of("/output.dat")
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val result = AtomicReference[Set[TgiKey]]()
    val old = cache.capture(source) { _ => entered.countDown(); require(release.await(5, TimeUnit.SECONDS)); first }
    val worker = Thread(() => result.set(old(output)))
    worker.start()
    try
      assert(entered.await(5, TimeUnit.SECONDS))
      cache.invalidate()
      var builds = 0
      val fresh = cache.capture(source) { _ => builds += 1; second }
      assertEquals(fresh(output), second)
      release.countDown()
      worker.join(5000)
      assert(!worker.isAlive)
      assertEquals(result.get(), first)
      assertEquals(fresh(output), second)
      assertEquals(builds, 1)
    finally
      release.countDown()
      worker.join(5000)
  }

  test("failed construction is not cached") {
    val cache = ExportTgiReservationCache[Object]()
    var attempts = 0
    val resolve = cache.capture(Object()) { _ =>
      attempts += 1
      if attempts == 1 then throw IllegalStateException("synthetic preparation failure")
      first
    }
    intercept[IllegalStateException](resolve(Path.of("/output.dat")))
    assertEquals(resolve(Path.of("/output.dat")), first)
    assertEquals(attempts, 2)
  }
