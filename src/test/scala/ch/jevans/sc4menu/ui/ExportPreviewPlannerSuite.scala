package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.TgiIndex
import ch.jevans.sc4menu.managed.ManagedDraftOverlay
import ch.jevans.sc4menu.menu.{
  FloraCycleIndex,
  MenuAssignmentIndex,
  MenuButtonExportPlan,
  MenuButtonExportTargetPlan,
  MenuButtonRef,
  MenuExportPlan,
  VanillaMenuEntryIndex
}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.perf.PerformanceSpan
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

import java.nio.file.Path
import java.util.concurrent.{CopyOnWriteArrayList, CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference
import java.util.logging.Logger
import javax.swing.{SwingUtilities, SwingWorker}
import scala.concurrent.duration.Duration
import scala.jdk.CollectionConverters.*

class ExportPreviewPlannerSuite extends munit.FunSuite:
  private val entry = ExportPreviewTestInputs.entry

  test("preview-only planning retains captured labels and plans without Health IO") {
    val input = request(ExportPreviewRefreshScope.PreviewOnly)
    val sources = RecordingSources()
    val result = planner(sources).build(input)
    assertEquals(sources.events.asScala.toVector, Vector("entries", "buttons", "baseline", "labels"))
    assertEquals(result.plan, MenuExportPlan.fromDraft(input.previewDraft))
    assertEquals(result.buttonPlan, MenuButtonExportPlan.Empty)
    assertEquals(result.preview.rows.map(_.entryLabel), Vector("draft label"))
    assertEquals(result.preview.rows.head.plannedMenus.map(_.label), Vector("parent label"))
    assertEquals(result.managedChangeCount, input.managedChangeCount)
    assertEquals(result.managedOutputProjection, None)
    assert(!result.outputHealthDeferred)
    assert(!result.health.resourceOutputEvaluated)
    assert(result.phaseTimings.exists(_.label == "nested cached plan"))
    assert(!input.value.menuMetadataSource.isLoaded)
  }

  test("nonempty button plans retain targets and use the shared label capability") {
    val input = request(ExportPreviewRefreshScope.PreviewOnly)
    val sources = RecordingSources()
    val tgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x9007891e)
    val target = MenuButtonExportTargetPlan(
      MenuButtonRef(tgi), tgi, Some("0x9007891E"), Path.of("buttons.dat"),
      Some("0xAAAA0001"), Some("0xAAAA0001"), Some(0), Some(3), false, true
    )
    sources.buttons = MenuButtonExportPlan(Vector(target))
    val result = planner(sources).build(input)
    assertEquals(result.buttonPlan, sources.buttons)
    assertEquals(result.preview.buttonRows.head.buttonLabel, "button label")
    assertEquals(result.preview.buttonRows.head.target, target)
  }

  test("captured entry labels fall back through alias, resolved, analysis and TGI") {
    val input = request(ExportPreviewRefreshScope.PreviewOnly)
    val variants = Vector(
      input.copy(draftEntryLabels = Map.empty) -> "alias label",
      input.copy(draftEntryLabels = Map.empty, generatedAliasLabels = Map.empty) -> "resolved label",
      input.copy(draftEntryLabels = Map.empty, generatedAliasLabels = Map.empty, resolvedExportLabels = Map.empty) -> "analysis label",
      input.copy(draftEntryLabels = Map.empty, generatedAliasLabels = Map.empty, resolvedExportLabels = Map.empty, targetAnalysisLabels = Map.empty) -> entry.targetTgi.display
    )
    variants.foreach { case (captured, expected) =>
      assertEquals(planner(RecordingSources()).build(captured).preview.rows.head.entryLabel, expected)
    }
  }

  test("output Health uses the narrow alias lookup without broad plugin analysis") {
    val input = request(ExportPreviewRefreshScope.OutputHealth)
    val sources = RecordingSources()
    val result = planner(sources).build(input)
    assertEquals(sources.aliasTgis, Set(entry.targetTgi))
    assert(sources.events.contains("aliases"))
    assert(!sources.events.contains("plugin"))
    assert(!result.outputHealthDeferred)
    assert(result.health.resourceOutputEvaluated)
    assert(!input.value.menuMetadataSource.isLoaded)
  }

  test("deep Health loads plugin context only for a managed project") {
    val input = request(ExportPreviewRefreshScope.DeepHealth)
    val sources = RecordingSources()
    planner(sources).build(input)
    assertEquals(sources.events.asScala.toVector, Vector("entries", "buttons", "baseline", "plugin", "aliases", "labels"))
    val unmanagedSources = RecordingSources()
    planner(unmanagedSources).build(input.copy(managedLoad = None, generatedAliases = Vector.empty))
    assert(!unmanagedSources.events.contains("plugin"))
  }

  test("unavailable alias lookup marks output Health deferred and keeps preview-only findings") {
    val sources = RecordingSources()
    sources.aliasContext = GeneratedAliasHealthContext(
      GeneratedAliasHealthLookup(None, GeneratedAliasHealthLookupSource.Deferred, 1), None
    )
    val result = planner(sources).build(request(ExportPreviewRefreshScope.OutputHealth))
    assert(result.outputHealthDeferred)
    assert(!result.health.resourceOutputEvaluated)
    assertEquals(result.preview.rows.head.entryLabel, "draft label")
  }

  test("reversible projection reads implicit baseline after entry planning and skips captured flora fallback") {
    val input = request(ExportPreviewRefreshScope.PreviewOnly)
    val load = input.managedLoad.get
    val reversible = load.copy(project = load.project.copy(draftOverlay = Some(ManagedDraftOverlay(Vector.empty, Vector.empty, Vector.empty))))
    val sources = RecordingSources()
    val result = planner(sources).build(input.copy(managedLoad = Some(reversible), floraCycleIndex = Some(FloraCycleIndex.Empty)))
    assert(result.managedOutputProjection.nonEmpty)
    assertEquals(sources.events.asScala.toVector, Vector("entries", "buttons", "implicit entries", "baseline", "labels"))
    val fallback = RecordingSources()
    planner(fallback).build(input.copy(managedLoad = Some(reversible)))
    assertEquals(fallback.events.asScala.toVector.take(4), Vector("entries", "buttons", "implicit entries", "implicit flora"))
  }

  test("planner failure propagates without requesting later dependencies") {
    val sources = RecordingSources()
    val failure = IllegalStateException("plan unavailable")
    sources.beforeEntries = () => throw failure
    val thrown = intercept[IllegalStateException](planner(sources).build(request(ExportPreviewRefreshScope.DeepHealth)))
    assert(thrown eq failure)
    assertEquals(sources.events.asScala.toVector, Vector("entries"))
  }

  test("real planner executes lazy alias lookup in the worker while EDT remains responsive") {
    val input = request(ExportPreviewRefreshScope.OutputHealth)
    val sources = RecordingSources()
    val started = CountDownLatch(1)
    val release = CountDownLatch(1)
    val completedLatch = CountDownLatch(1)
    val result = AtomicReference[Either[Throwable, ExportPreviewRefreshResult]]()
    sources.beforeAliases = () =>
      if SwingUtilities.isEventDispatchThread then throw IllegalStateException("Alias lookup must run off EDT")
      started.countDown()
      if !release.await(5, TimeUnit.SECONDS) then throw IllegalStateException("Alias checkpoint timed out")
    val worker = new SwingWorker[ExportPreviewRefreshResult, Unit]:
      override def doInBackground(): ExportPreviewRefreshResult = planner(sources).build(input)
      override def done(): Unit =
        try result.set(Right(get()))
        catch case error: Exception => result.set(Left(error))
        finally completedLatch.countDown()
    SwingUtilities.invokeAndWait(() => worker.execute())
    try
      val reached = started.await(5, TimeUnit.SECONDS)
      assert(reached)
      val edtEvent = CountDownLatch(1)
      SwingUtilities.invokeLater(() => edtEvent.countDown())
      val responsive = edtEvent.await(5, TimeUnit.SECONDS)
      assert(responsive)
    finally release.countDown()
    val completed = completedLatch.await(5, TimeUnit.SECONDS)
    assert(completed)
    result.get() match
      case Right(value) => assert(!value.outputHealthDeferred)
      case Left(error) => throw error
  }

  private def planner(sources: RecordingSources): ExportPreviewPlanner =
    ExportPreviewPlanner(sources, Logger.getLogger("ExportPreviewPlannerSuite"))

  private final class RecordingSources extends ExportPreviewPlanningSources:
    val events = CopyOnWriteArrayList[String]()
    var buttons = MenuButtonExportPlan.Empty
    var aliasTgis = Set.empty[TgiKey]
    var beforeEntries: () => Unit = () => ()
    var beforeAliases: () => Unit = () => ()
    var aliasContext = GeneratedAliasHealthContext(
      GeneratedAliasHealthLookup(Some(TgiIndex.Empty), GeneratedAliasHealthLookupSource.CurrentPluginAnalysis, 1), None
    )
    override def entryPlan(input: ExportPreviewRefreshInput, phaseSink: PerformanceSpan => Unit): MenuExportPlan =
      events.add("entries")
      beforeEntries()
      phaseSink(PerformanceSpan("nested cached plan", Duration.Zero))
      MenuExportPlan.fromDraft(input.previewDraft)
    override def buttonPlan(input: ExportPreviewRefreshInput): MenuButtonExportPlan =
      events.add("buttons")
      buttons
    override def implicitEntries(value: MenuBuilderSnapshot): Option[VanillaMenuEntryIndex] =
      events.add("implicit entries")
      None
    override def implicitFloraCycleIndex(value: MenuBuilderSnapshot): Option[FloraCycleIndex] =
      events.add("implicit flora")
      None
    override def unmanagedBase(input: ExportPreviewRefreshInput): Option[MenuAssignmentIndex] =
      events.add("baseline")
      None
    override def pluginAnalysis(value: MenuBuilderSnapshot): ExportPreviewPluginHealth =
      events.add("plugin")
      ExportPreviewPluginHealth(TgiIndex.Empty, FloraCycleIndex.Empty)
    override def aliasHealthContext(value: MenuBuilderSnapshot, sourceTgis: Set[TgiKey]): GeneratedAliasHealthContext =
      events.add("aliases")
      beforeAliases()
      aliasTgis = sourceTgis
      aliasContext
    override def parentLabels(input: ExportPreviewRefreshInput): String => String =
      events.add("labels")
      _ => "parent label"
    override def buttonLabel(input: ExportPreviewRefreshInput, target: MenuButtonExportTargetPlan): String = "button label"

  private def request(scope: ExportPreviewRefreshScope): ExportPreviewRefreshInput =
    ExportPreviewTestInputs.request(scope)
end ExportPreviewPlannerSuite
