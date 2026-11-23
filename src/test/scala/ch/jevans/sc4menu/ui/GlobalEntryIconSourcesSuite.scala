package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.menu.*
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.resource.DisplayResourceBinding
import java.util.logging.Logger
import scala.concurrent.duration.Duration

class GlobalEntryIconSourcesSuite extends munit.FunSuite:
  private val target = TgiKey(TgiKey.ExemplarType, 1, 2)
  private def analysis(icon: Boolean = true, name: String = "Shop"): TargetAnalysisResult =
    val key = EntryDisplayKey(PatchedItemKind.Building, target)
    val image = ImageResourceSnapshot(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 1), ResourceKind.PngImage,
      3, Some(176), Some(44), Array[Byte](1, 2, 3))
    val display = EntryDisplay(key, Some(name), None, if icon then Some(image) else None, None, None, None, None,
      None, None, DisplayResourceBinding(target), false, true)
    TargetAnalysisResult(None, PatchTargetResolution(Vector.empty, Vector.empty), EntryDisplayResolution(Map(key -> display), Vector.empty),
      VanillaMenuEntryIndex.Empty, VanillaMenuEntryIndex.Empty, FloraCycleIndex.Empty,
      NativeBuildingOrdering.Empty, NativeFloraOrdering.Empty, Vector.empty, Duration.Zero, "result", true,
      entryDisplaysIncludeIcons = icon)
  private class Fixture:
    var snapshot = Option("current")
    var reads = 0
    var queued = Vector.empty[String]
    var messages = Vector.empty[String]
    val session = TargetAnalysisSession()
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val owner = GlobalEntryIconSources[String](session, () => { reads += 1; snapshot },
      value => queued :+= value, message => messages :+= message, logger)

  test("request marks readiness and queues only names before reporting missing icons") {
    val f = Fixture()
    f.owner.request(message = Some("waiting"))
    assert(f.owner.requested && f.owner.sources.isEmpty)
    assertEquals(f.queued, Vector("current"))
    assertEquals(f.messages, Vector("waiting"))
  }
  test("override avoids snapshot lookup and repeated cold requests retain names admission") {
    val f = Fixture()
    f.owner.request(Some("override"))
    f.owner.request(Some("override"))
    assertEquals(f.reads, 0)
    assertEquals(f.queued, Vector("override", "override"))
  }
  test("absent snapshot still records request without queuing physical work") {
    val f = Fixture()
    f.snapshot = None
    f.owner.request()
    assert(f.owner.requested && f.queued.isEmpty)
  }
  test("warm name-only row fallback omits queue and preserves existing refresh readiness") {
    val f = Fixture()
    f.session.cacheResult(analysis(icon = false))
    f.owner.request(message = Some("waiting"))
    assertEquals(f.queued, Vector.empty)
    assertEquals(f.messages, Vector.empty)
    assert(f.owner.requested && f.owner.sources.isEmpty)
  }
  test("cached icons publish sources and suppress waiting activity") {
    val f = Fixture()
    f.session.cacheResult(analysis())
    f.owner.request(message = Some("waiting"))
    assertEquals(f.owner.sources.map(_.label), Vector("Shop"))
    assert(f.owner.requested && f.queued.isEmpty && f.messages.isEmpty)
  }
  test("same source signature preserves published vector identity while changed label replaces it") {
    val f = Fixture()
    f.session.cacheResult(analysis())
    assert(f.owner.refresh())
    val published = f.owner.sources
    f.session.cacheResult(analysis())
    assert(f.owner.refresh())
    assert(f.owner.sources eq published)
    f.session.cacheResult(analysis(name = "Changed"))
    assert(f.owner.refresh())
    assertEquals(f.owner.sources.map(_.label), Vector("Changed"))
    assert(!(f.owner.sources eq published))
  }
  test("candidate icons do not certify global source readiness") {
    val f = Fixture()
    f.session.cacheResult(analysis().copy(scopeCoverage = TargetAnalysisScopeCoverage.CandidateTargets(Set(target))))
    assert(!f.owner.refresh())
    assert(!f.owner.requested && f.owner.sources.isEmpty)
  }
  test("clear resets requested and source state; cached refresh can restore it") {
    val f = Fixture()
    f.session.cacheResult(analysis())
    assert(f.owner.refresh())
    f.owner.clear()
    assert(!f.owner.requested && f.owner.sources.isEmpty)
    assert(f.owner.refresh())
    assert(f.owner.requested && f.owner.sources.nonEmpty)
  }
