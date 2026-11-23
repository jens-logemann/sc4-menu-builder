package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.*
import ch.jevans.sc4menu.model.TgiKey
import java.util.concurrent.{CopyOnWriteArrayList, CountDownLatch, TimeUnit}
import java.util.logging.Logger
import javax.swing.{SwingUtilities, SwingWorker}
import scala.concurrent.duration.Duration
import scala.jdk.CollectionConverters.*

class ForegroundEntryAnalysisCoordinatorSuite extends munit.FunSuite:
  private def result(scope: Option[String], complete: Boolean = true, icons: Boolean = false,
      descriptions: Boolean = false): TargetAnalysisResult = TargetAnalysisResult(scope,
    PatchTargetResolution(Vector.empty, Vector.empty), EntryDisplayResolution(Map.empty, Vector.empty),
    VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty),
    VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty), FloraCycleIndex.Empty,
    NativeBuildingOrdering.Empty, NativeFloraOrdering.Empty, Vector.empty, Duration.Zero, "result", complete,
    entryDisplaysIncludeIcons = icons, entryDisplaysIncludeDescriptions = descriptions)

  private class Fixture extends ForegroundEntryAnalysisCoordinator.Host[AnyRef], ForegroundEntryAnalysisCoordinator.View[AnyRef]:
    val value = new Object
    var closed = false
    var snapshot: Option[AnyRef] = Some(value)
    var scope: Option[String] = Some("menu")
    var requiredMode = TargetAnalysisDisplayMode.NamesOnly
    var hasScope = true
    var analyzable = true
    var startupRenderPending = false
    var activeBackgroundPrewarm = false
    var candidates: Option[AllEntryAnalysisCandidateScope] = None
    val events = CopyOnWriteArrayList[String]()
    var effectHook: String => Unit = _ => ()
    val session = TargetAnalysisSession()
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val busy = MainWindowBusySlot(_ => {
      val operation = new MainWindowBusyOperation(null, 0L)
      val field = classOf[MainWindowBusyOperation].getDeclaredField("closed")
      field.setAccessible(true)
      field.setBoolean(operation, true)
      operation
    })
    val foreground = ForegroundEntryAnalysisController[TargetAnalysisResult](busy, logger)
    val coordinator = ForegroundEntryAnalysisCoordinator[AnyRef](session, foreground, busy, this, this, logger)
    val release = CountDownLatch(1)
    var completions = Vector.empty[CountDownLatch]
    var builtOptions: Option[EntryDisplayResolveOptions] = None
    def phase(name: String): Unit =
      require(SwingUtilities.isEventDispatchThread)
      events.add(name)
      effectHook(name)
    def canAnalyze(value: AnyRef): Boolean = analyzable
    def draft(value: AnyRef): MenuEditDraft = { phase("draft"); MenuEditDraft(MenuAssignmentIndex.Empty) }
    def candidateScope(scope: Option[String], draft: MenuEditDraft): Option[AllEntryAnalysisCandidateScope] = { phase("candidates"); candidates }
    def queueStartup(value: AnyRef, mode: TargetAnalysisDisplayMode, candidates: Option[AllEntryAnalysisCandidateScope]): Unit = phase("defer")
    def queueVisibleIcons(value: AnyRef, reason: String): Unit = { require(reason == "cached all-entry rows"); phase("visibleIcons") }
    def cancelPluginPrewarm(): Unit = phase("cancelPrewarm")
    def begin(scopeLabel: String, status: Option[String]): MainWindowBusyOperation = { phase("begin"); busy.begin("analysis") }
    def build(value: AnyRef, scope: Option[String], draft: MenuEditDraft, publish: TargetAnalysisResult => Unit,
        cancel: () => Unit, options: EntryDisplayResolveOptions, candidates: Option[AllEntryAnalysisCandidateScope]): TargetAnalysisResult =
      require(!SwingUtilities.isEventDispatchThread)
      events.add("build")
      builtOptions = Some(options)
      require(release.await(5, TimeUnit.SECONDS))
      cancel()
      result(scope)
    def mayApply(value: AnyRef, scope: Option[String]): Boolean = snapshot.exists(_ eq value) && this.scope == scope
    def partialStatus(result: TargetAnalysisResult): Unit = phase("partial")
    def failure(message: String): Unit = phase("failure")
    def buttonEnabled(enabled: Boolean): Unit = phase(s"button:$enabled")
    def maybeStartPluginPrewarm(): Unit = phase("restartPrewarm")
    def measured(label: String, action: () => Unit): Unit =
      action()
      phase(label match
        case "target analysis cache update" => "cache"
        case "refresh entry table after target analysis" => "rowsMeasured"
        case "refresh target reference diagnostics" => "referencesMeasured"
        case "refresh diagnostics overview after target analysis" => "overviewMeasured")
    def refreshGlobalIconSources(): Unit = phase("refreshIcons")
    def requestGlobalIconSources(): Unit = phase("requestIcons")
    def queueAfterForeground(value: AnyRef, result: TargetAnalysisResult): Unit = phase("prewarm")
    def refreshRows(selectFirst: Boolean): Unit = phase(s"rows:$selectFirst")
    def targetRows(result: TargetAnalysisResult): () => Unit = { phase("prepareReferences"); () => phase("references") }
    def targetStatus(message: String): Unit = phase("targetStatus")
    def targetDetails(details: TargetReferenceStatusDetails): Unit = phase("details")
    def refreshOverview(): Unit = phase("overview")
    def entryBusy(busy: Boolean): Unit = phase(s"entryBusy:$busy")
    def mainStatus(message: String, busy: Boolean): Unit = phase(s"mainBusy:$busy")
    def observe(): Unit =
      val field = foreground.getClass.getDeclaredFields.find(_.getName.endsWith("activeSlot")).get
      field.setAccessible(true)
      val worker = field.get(foreground).asInstanceOf[Option[Product]].get.productElement(0).asInstanceOf[SwingWorker[TargetAnalysisResult, TargetAnalysisResult]]
      val done = CountDownLatch(1)
      worker.addPropertyChangeListener(event =>
        if event.getPropertyName == "state" && event.getNewValue == SwingWorker.StateValue.DONE then done.countDown())
      completions :+= done
    def await(): Unit =
      release.countDown()
      completions.foreach(done => assert(done.await(5, TimeUnit.SECONDS)))
      SwingDispatch.onEdtAndWait(())
    def observed = events.asScala.toVector
    def close(): Unit =
      release.countDown()
      SwingDispatch.onEdtAndWait { closed = true; foreground.revoke() }
      completions.foreach(done => assert(done.await(5, TimeUnit.SECONDS)))
  private def fixture(body: Fixture => Unit): Unit =
    val f = new Fixture
    try body(f)
    finally f.close()

  test("cache hit omits build and prewarm cancellation while preserving all-entry icon readiness") {
    fixture { f => SwingDispatch.onEdtAndWait {
      f.scope = None
      val cached = result(None)
      f.session.cacheResult(cached)
      f.coordinator.ensure(f.value, renderCached = false)
      assert(f.session.current.exists(_ eq cached))
      assertEquals(f.observed, Vector("draft", "candidates", "visibleIcons"))
      assert(f.foreground.isIdle && f.builtOptions.isEmpty)
    } }
  }
  test("startup candidate NamesOnly defers but explicit icon hydration admits existing foreground worker") {
    fixture { f =>
      SwingDispatch.onEdtAndWait {
        f.scope = None
        f.startupRenderPending = true
        f.candidates = Some(AllEntryAnalysisCandidateScope(Set(TgiKey(TgiKey.ExemplarType, 1, 2)), "search"))
        f.coordinator.ensure(f.value)
        assert(f.foreground.isIdle && f.observed.contains("defer"))
        f.coordinator.ensure(f.value, Some(TargetAnalysisDisplayMode.IconImagesOnly))
        f.observe()
        assertEquals(f.foreground.request.map(_.candidateScope), Some(f.candidates))
        assertEquals(f.foreground.request.map(_.mode), Some(TargetAnalysisDisplayMode.IconImagesOnly))
      }
      f.await()
      assert(f.builtOptions.nonEmpty && f.observed.contains("restartPrewarm"))
    }
  }
  test("satisfied worker stays owned while same-scope mode upgrade revokes and replaces it") {
    fixture { f =>
      SwingDispatch.onEdtAndWait {
        f.coordinator.analyze()
        f.observe()
        f.coordinator.ensure(f.value)
        assertEquals(f.completions.size, 1)
        f.coordinator.ensure(f.value, Some(TargetAnalysisDisplayMode.TextOnly))
        f.observe()
        assertEquals(f.foreground.request.map(_.mode), Some(TargetAnalysisDisplayMode.TextOnly))
      }
      f.await()
      assertEquals(f.observed.count(_ == "begin"), 2)
    }
  }
  test("another-scope worker remains busy and is not revoked by unsatisfied selected scope") {
    fixture { f =>
      SwingDispatch.onEdtAndWait {
        f.coordinator.analyze()
        f.observe()
        f.scope = Some("other")
        f.coordinator.ensure(f.value)
        assertEquals(f.foreground.request.map(_.parentId), Some(Some("menu")))
        assert(f.busy.isActive)
      }
      f.await()
      assertEquals(f.observed.count(_ == "begin"), 1)
      assert(!f.observed.contains("cache"))
    }
  }
  test("unrelated global generation advance preserves selected foreground publication") {
    fixture { f =>
      SwingDispatch.onEdtAndWait { f.coordinator.analyze(); f.observe(); f.session.advanceGeneration() }
      f.await()
      assert(f.observed.contains("cache") && f.observed.contains("details") && f.observed.contains("restartPrewarm"))
      assert(f.session.current.exists(_.parentId == Some("menu")))
    }
  }
  test("complete cache rendering preserves ordered entry-local publication") {
    fixture { f => SwingDispatch.onEdtAndWait {
      f.coordinator.render(result(f.scope), selectFirst = true)
      assertEquals(f.observed, Vector("cache", "prewarm", "rows:true", "rowsMeasured", "prepareReferences", "references", "referencesMeasured", "details", "overview", "overviewMeasured", "entryBusy:false", "mainBusy:false"))
    } }
  }
  test("partial result remains transient and settles partial diagnostics without complete cache effects") {
    fixture { f => SwingDispatch.onEdtAndWait {
      f.coordinator.render(result(f.scope, complete = false))
      assert(f.session.cache.best(f.scope, TargetAnalysisDisplayMode.NamesOnly).isEmpty)
      assertEquals(f.observed, Vector("rows:false", "rowsMeasured", "prepareReferences", "references", "referencesMeasured", "targetStatus", "entryBusy:true", "mainBusy:true"))
    } }
  }
  for effect <- Vector("cache", "requestIcons", "refreshIcons", "prewarm", "rows:false", "references", "details", "overview") do
    test(s"foreground publication retirement after $effect suppresses later effects") {
      fixture { f => SwingDispatch.onEdtAndWait {
        if effect == "requestIcons" || effect == "refreshIcons" then f.scope = None
        var current = true
        f.effectHook = name => if name == effect then current = false
        val publication = ForegroundEntryAnalysisController.Publication(f.busy.begin("analysis"), () => current)
        f.coordinator.render(result(f.scope, icons = effect == "refreshIcons"), foregroundPublication = Some(publication))
        assert(f.observed.contains(effect))
        assert(!f.observed.contains("entryBusy:false") && !f.observed.contains("mainBusy:false"))
      } }
    }
  test("candidate coverage stays transient even after complete render") {
    fixture { f => SwingDispatch.onEdtAndWait {
      f.scope = None
      val candidate = result(None).copy(scopeCoverage = TargetAnalysisScopeCoverage.CandidateTargets(Set(TgiKey(TgiKey.ExemplarType, 1, 2))))
      f.coordinator.render(candidate)
      assert(f.session.current.exists(_ eq candidate))
      assert(f.session.cache.best(None, TargetAnalysisDisplayMode.NamesOnly).isEmpty)
    } }
  }
  test("merged display rendering selects the cache result and stable cache reads retain identity") {
    fixture { f => SwingDispatch.onEdtAndWait {
      f.requiredMode = TargetAnalysisDisplayMode.WithIcons
      f.session.cacheResult(result(f.scope, descriptions = true))
      val iconResult = result(f.scope, icons = true)
      f.coordinator.render(iconResult)
      val selected = f.session.current.get
      assert(f.coordinator.cached(f.scope, f.requiredMode).exists(_ eq selected))
      assert(f.coordinator.cached(f.scope, f.requiredMode).exists(_ eq selected))
      assert(selected.entryDisplaysIncludeIcons && selected.entryDisplaysIncludeDescriptions)
      f.coordinator.render(iconResult)
      assert(f.coordinator.cached(f.scope, f.requiredMode).exists(_ eq f.session.current.get))
    } }
  }
  test("cached render can release busy while owned foreground publication uses idle status fallback") {
    fixture { f => SwingDispatch.onEdtAndWait {
      val operation = f.busy.begin("analysis")
      f.busy.finishCurrent()
      f.coordinator.render(result(f.scope), foregroundPublication = Some(ForegroundEntryAnalysisController.Publication(operation, () => true)))
      assertEquals(f.observed.last, "mainBusy:false")
    } }
  }
