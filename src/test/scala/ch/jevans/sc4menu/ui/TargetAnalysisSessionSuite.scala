package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{EntryDisplayResolution, EntryDisplayResolveOptions, FloraCycleIndex, NativeBuildingOrdering, NativeFloraOrdering, PatchTargetResolution, VanillaMenuEntryIndex}
import java.lang.reflect.Modifier
import java.util.concurrent.{CountDownLatch, TimeUnit}
import scala.concurrent.duration.Duration

class TargetAnalysisSessionSuite extends munit.FunSuite:
  test("selection and scope retention preserve cache identity and generation") {
    val session = TargetAnalysisSession()
    val analysis = result(Some("menu"))
    session.cacheResult(analysis)
    val cached = session.cache
    session.select(Some(analysis))
    session.retainScope(Some("menu"))
    assert(session.current.get eq analysis)
    session.retainScope(None)
    assertEquals(session.current, None)
    assert(session.cache eq cached)
    assertEquals(session.generation, 0L)
  }

  test("full reset clears current and cache and advances once") {
    val session = populatedSession()
    session.reset()
    assertEquals(session.current, None)
    assert(session.cache eq TargetAnalysisSessionCache.Empty)
    assertEquals(session.generation, 1L)
    session.reset()
    assertEquals(session.generation, 2L)
  }

  test("reset installs exact fallback captured before intervening cache changes") {
    val session = populatedSession()
    val fallback = session.cache.withoutAnalysesPreservingDisplayFallbacks
    val displayed = fallback.allEntryDisplayForRows(TargetAnalysisDisplayMode.NamesOnly).get
    session.cacheResult(result(None).copy(message = "intervening"))
    session.reset(fallback)
    assert(session.cache eq fallback)
    assert(session.cache.allEntryDisplayForRows(TargetAnalysisDisplayMode.NamesOnly).get eq displayed)
    assert(!session.cache.hasAllEntryNames)
    assertEquals(session.current, None)
    assertEquals(session.generation, 1L)
  }

  test("draft invalidation retains row display fallback without satisfying prewarm admission") {
    val session = populatedSession()
    val original = session.current.get
    session.invalidateRetainingDisplays()
    assertEquals(session.current, None)
    assert(!session.cache.hasAllEntryNames)
    assert(session.cache.hasAllEntryNamesForRows)
    assert(session.cache.allEntryDisplayForRows(TargetAnalysisDisplayMode.NamesOnly).get eq original)
    assertEquals(session.generation, 1L)
  }

  test("scope discard retains unrelated cache and current until explicit publication boundaries") {
    val session = populatedSession()
    val selected = result(Some("menu"))
    session.cacheResult(selected)
    session.select(Some(selected))
    val all = session.cache.best(None, TargetAnalysisDisplayMode.NamesOnly).get
    session.discardScopes(Set(Some("menu")))
    assertEquals(session.cache.best(Some("menu"), TargetAnalysisDisplayMode.NamesOnly), None)
    assert(session.cache.best(None, TargetAnalysisDisplayMode.NamesOnly).get eq all)
    assert(session.current.get eq selected)
    assertEquals(session.generation, 0L)
    session.advanceGeneration()
    session.select(None)
    assertEquals(session.generation, 1L)
  }

  test("cache admission keeps explicit options and transient candidates unchanged") {
    val session = TargetAnalysisSession()
    val analysis = result(None)
    session.cacheResult(None, EntryDisplayResolveOptions.NamesOnly, analysis)
    assert(session.cache.exact(None, TargetAnalysisDisplayMode.NamesOnly).get eq analysis)
    val candidate = analysis.copy(scopeCoverage = TargetAnalysisScopeCoverage.CandidateTargets(Set.empty))
    val fresh = TargetAnalysisSession()
    fresh.cacheResult(candidate)
    fresh.select(Some(candidate))
    assert(!fresh.cache.hasAllEntryNames)
    assert(fresh.current.get eq candidate)
    assertEquals(fresh.generation, 0L)
  }

  test("background generation observes invalidation while an analysis build is in flight") {
    val session = TargetAnalysisSession()
    val entered = CountDownLatch(1)
    val continueBuild = CountDownLatch(1)
    var rejected = false
    val worker = new Thread(() => {
      val captured = session.generation
      entered.countDown()
      continueBuild.await()
      rejected = captured != session.generation
    })
    worker.start()
    val started = entered.await(5, TimeUnit.SECONDS)
    assert(started)
    session.reset()
    continueBuild.countDown()
    worker.join(5000)
    assert(!worker.isAlive && rejected)
    // The latch verifies the sequence; the modifier separately protects production's unsynchronized reads.
    val generationFields = classOf[TargetAnalysisSession].getDeclaredFields.filter(_.getType == java.lang.Long.TYPE)
    assertEquals(generationFields.length, 1)
    assert(Modifier.isVolatile(generationFields.head.getModifiers))
  }

  private def populatedSession(): TargetAnalysisSession =
    val session = TargetAnalysisSession()
    val analysis = result(None)
    session.cacheResult(analysis)
    session.select(Some(analysis))
    session

  private def result(parentId: Option[String]): TargetAnalysisResult =
    TargetAnalysisResult(
      parentId = parentId,
      resolution = PatchTargetResolution(Vector.empty, Vector.empty),
      entryDisplays = EntryDisplayResolution(Map.empty, Vector.empty),
      vanillaEntries = VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty),
      suppressedVanillaEntries = VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty),
      floraCycleIndex = FloraCycleIndex.Empty,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty,
      diagnostics = Vector.empty,
      elapsed = Duration.Zero,
      message = "test",
      complete = true,
      entryDisplaysIncludeNames = true,
      entryDisplaysIncludeIcons = false,
      entryDisplaysIncludeDescriptions = false
    )
