package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.*
import ch.jevans.sc4menu.model.TgiKey
import java.util.logging.Logger
import scala.concurrent.duration.Duration

class BackgroundEntryAnalysisCoordinatorSuite extends munit.FunSuite:
  private val target = TgiKey(TgiKey.ExemplarType, 1, 2)
  private def result(icons: Boolean = false, candidate: Boolean = false): TargetAnalysisResult = TargetAnalysisResult(None,
    PatchTargetResolution(Vector.empty, Vector.empty), EntryDisplayResolution(Map.empty, Vector.empty),
    VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty),
    VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty), FloraCycleIndex.Empty,
    NativeBuildingOrdering.Empty, NativeFloraOrdering.Empty, Vector.empty, Duration.Zero, "result", true,
    entryDisplaysIncludeIcons = icons,
    scopeCoverage = if candidate then TargetAnalysisScopeCoverage.CandidateTargets(Set(target)) else TargetAnalysisScopeCoverage.Full)

  private class Fixture extends BackgroundEntryAnalysisCoordinator.Host[String]:
    var scope: Option[String] = None
    var filterBySelectedNode = false
    var allEntriesVisible = true
    var requiredMode = TargetAnalysisDisplayMode.NamesOnly
    var startupComplete = true
    var rowSearchFactsReady = true
    var metadata = true
    var globalIconsRequested = false
    var candidateScope: Option[AllEntryAnalysisCandidateScope] = None
    var events = Vector.empty[String]
    var hook: String => Unit = _ => ()
    val session = TargetAnalysisSession()
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val coordinator = BackgroundEntryAnalysisCoordinator[String](session, this, logger)
    def phase(name: String): Unit = { events :+= name; hook(name) }
    def hasMetadata(value: String): Boolean = { phase("metadata"); metadata }
    def draft(value: String): MenuEditDraft = { phase("draft"); MenuEditDraft(MenuAssignmentIndex.Empty) }
    def candidates(draft: MenuEditDraft): Option[AllEntryAnalysisCandidateScope] = { phase("candidates"); candidateScope }
    def markStarted(): Unit = phase("started")
    def queueNames(value: String, candidates: Option[AllEntryAnalysisCandidateScope]): Unit = phase(if candidates.isEmpty then "names" else "candidateNames")
    def queueIcons(value: String): Unit = phase("icons")
    def yieldValidation(reason: String): Unit = phase("yield")
    def maybeStart(): Unit = phase("start")
    def queueRowSnapshot(value: String, analysis: TargetAnalysisResult): Unit = { require(session.cache.hasAllEntryNames); phase("rowSnapshot") }
    def refreshRows(): Unit = { require(session.current.nonEmpty); phase("rows") }
    def requestGlobalIcons(value: String): Unit = phase("requestIcons")
    def refreshGlobalIcons(): Unit = phase("refreshIcons")
    def completeExportLabels(analysis: TargetAnalysisResult): Unit = phase("exportLabels")
    def queueOutputHealth(): Unit = phase("health")
    def refreshOverview(value: String): Unit = phase("overview")
    def scheduleCompletionCheck(): Unit = phase("completion")
    def status(value: String, completion: BackgroundEntryAnalysisCoordinator.Completion, analysis: Option[TargetAnalysisResult]): Option[String] =
      phase(s"status:$completion")
      Some(value)

  test("missing names and icons queue once in phase order before yielding validation") {
    val f = Fixture()
    assert(f.coordinator.queue("snapshot", None, true, "test"))
    assertEquals(f.events, Vector("started", "names", "started", "icons", "yield", "start"))
  }
  test("warm cache queues no physical work or startup effects") {
    val f = Fixture()
    f.session.cacheResult(result(icons = true))
    assert(!f.coordinator.queue("snapshot", None, true, "test"))
    assertEquals(f.events, Vector.empty)
  }
  test("candidate names never promote the request to broad icon hydration") {
    val f = Fixture()
    val candidates = Some(AllEntryAnalysisCandidateScope(Set(target), "search"))
    assert(f.coordinator.queue("snapshot", candidates, true, "test"))
    assertEquals(f.events, Vector("started", "candidateNames", "yield", "start"))
    assert(!f.coordinator.includeIcons(TargetAnalysisDisplayMode.WithIcons, candidates))
  }
  test("startup names-only deferral does not queue icons even when globally requested") {
    val f = Fixture()
    f.globalIconsRequested = true
    f.coordinator.queueStartup("snapshot", TargetAnalysisDisplayMode.NamesOnly, None)
    assertEquals(f.events, Vector("started", "names", "yield", "start"))
  }
  test("hidden entries do not queue visible-icon work") {
    val f = Fixture()
    f.allEntriesVisible = false
    assert(!f.coordinator.queueVisibleIcons("snapshot", "test"))
    assertEquals(f.events, Vector.empty)
  }
  test("full names adoption caches before row prewarm and completes export labels before icon queue") {
    val f = Fixture()
    assertEquals(f.coordinator.namesLoaded("snapshot", result()), Some("snapshot"))
    assertEquals(f.events, Vector("started", "rowSnapshot", "rows", "exportLabels", "started", "icons", "yield", "start", "overview", "completion", "status:Names"))
  }
  test("candidate adoption stays transient and skips row snapshot and export-label completion") {
    val f = Fixture()
    val analysis = result(candidate = true)
    f.candidateScope = Some(AllEntryAnalysisCandidateScope(Set(target), "search"))
    f.globalIconsRequested = true
    f.coordinator.namesLoaded("snapshot", analysis)
    assert(f.session.current.exists(_ eq analysis))
    assert(!f.session.cache.hasAllEntryNames)
    assertEquals(f.events, Vector("started", "draft", "candidates", "rows", "requestIcons", "overview", "completion", "status:Names"))
  }
  test("stale or hidden candidate result does not replace selected analysis") {
    for hidden <- Vector(false, true) do
      val f = Fixture()
      f.filterBySelectedNode = hidden
      f.coordinator.apply("snapshot", EntryDisplayResolveOptions.NamesOnly, result(candidate = true))
      assert(f.session.current.isEmpty && !f.session.cache.hasAllEntryNames)
      assert(!f.events.contains("rows"))
      if hidden then assertEquals(f.events, Vector.empty)
  }
  test("row snapshot callback can change visibility before cached row adoption") {
    val f = Fixture()
    f.hook = name => if name == "rowSnapshot" then f.scope = Some("menu")
    f.coordinator.apply("snapshot", EntryDisplayResolveOptions.NamesOnly, result())
    assert(f.session.cache.hasAllEntryNames && f.session.current.isEmpty)
    assertEquals(f.events, Vector("rowSnapshot"))
  }
  test("cold selected-menu search facts use only name rebuild and suppress global icon request") {
    val f = Fixture()
    f.startupComplete = false
    f.rowSearchFactsReady = false
    f.globalIconsRequested = true
    f.coordinator.afterForeground("snapshot", result().copy(parentId = Some("menu")))
    assertEquals(f.events, Vector("metadata", "started", "names", "yield", "start"))
  }
  test("all-entry and partial foreground results do not inspect metadata or queue background work") {
    val f = Fixture()
    f.coordinator.afterForeground("snapshot", result())
    f.coordinator.afterForeground("snapshot", result().copy(parentId = Some("menu"), complete = false))
    assertEquals(f.events, Vector.empty)
  }
  test("metadata completion with warm names preserves visible icons health diagnostics and status ordering") {
    val f = Fixture()
    f.session.cacheResult(result())
    f.globalIconsRequested = true
    f.coordinator.metadataLoaded("snapshot")
    assertEquals(f.events, Vector("started", "started", "icons", "yield", "start", "requestIcons", "health", "overview", "completion", "status:Metadata"))
  }
  test("icons completion refreshes global sources after adoption before diagnostics") {
    val f = Fixture()
    f.session.cacheResult(result())
    f.coordinator.iconsLoaded("snapshot", result(icons = true))
    assert(f.session.cache.hasAllEntryIcons)
    assertEquals(f.events, Vector("started", "rowSnapshot", "rows", "refreshIcons", "overview", "completion", "status:Icons"))
  }
