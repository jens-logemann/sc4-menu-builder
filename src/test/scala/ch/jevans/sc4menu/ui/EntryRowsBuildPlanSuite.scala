package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{EntryRowSearchCoverage, EntryRowSearchIndex}
import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, TgiIndex}
import ch.jevans.sc4menu.menu.*
import ch.jevans.sc4menu.scan.PluginScanResult
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginMenuMetadataSource}

import java.nio.file.Path
import java.util.concurrent.{CancellationException, CountDownLatch, TimeUnit}
import java.util.logging.Logger
import javax.swing.SwingUtilities
import scala.concurrent.duration.Duration

class EntryRowsBuildPlanSuite extends munit.FunSuite:
  private val base = EntryTableRowsBuilder.BaseRows(Vector.empty, 0, "cached")
  private val rows = EntryTableRowsBuilder.Result(Vector.empty, Vector.empty, EntryFilterCounts.Empty, 0, "result", 0, 0, base)
  private val index = EntryRowSearchIndex("test", EntryRowSearchCoverage.Full, Map.empty, rowSnapshotFingerprint = "test")

  test("projection-hit keys preserve admission without evaluating row or managed-output providers") {
    val input = capturedInput().copy(managedOutputState = ManagedOutputUiState.deferred(
      ch.jevans.sc4menu.managed.ManagedOutputPath.matcher(Vector.empty, Path.of("/synthetic")), signature = 42
    )(throw AssertionError("Deferred generated keys evaluated")))
    val keys = EntryRowsCacheKeys.fromInput(input)
    val cache = EntryRowsProjectionCache()
    cache.store(keys.projection, rows)
    assert(cache.cached(EntryRowsCacheKeys.fromInput(input).projection).exists(_ eq rows))
    assert(keys.base.snapshotValue eq input.value)
    assert(keys.base.managedOutputState eq input.managedOutputState)
    assert(keys.projection.base eq keys.base)
  }

  test("input-derived keys retain each base and projection invalidation boundary") {
    val input = capturedInput()
    val keys = EntryRowsCacheKeys.fromInput(input)
    val baseCache = EntryRowsBaseCache()
    val projectionCache = EntryRowsProjectionCache()
    baseCache.store(keys.base, base)
    projectionCache.store(keys.projection, rows)
    val baseChanges = Vector(
      input.copy(value = minimalSnapshot()), input.copy(scope = Some("other")),
      input.copy(showRelatedFloraEntries = !input.showRelatedFloraEntries)
    )
    baseChanges.foreach { changed =>
      val next = EntryRowsCacheKeys.fromInput(changed)
      assertEquals(baseCache.cached(next.base), None)
      assertEquals(projectionCache.cached(next.projection), None)
    }
    val projectionChanges = Vector(
      input.copy(searchText = "changed"), input.copy(filterEntriesBySelectedNode = true),
      input.copy(showOverriddenEntries = true), input.copy(showBlockedEntries = true),
      input.copy(showNotInstalledEntries = true), input.copy(showManagedOnly = true),
      input.copy(showNeedsLocationReviewOnly = true),
      input.copy(sourcePackageFilter = Some(PatchSourceContentFilter(Path.of("source.dat"), Set("parent"), "source"))),
      input.copy(sourceAvailability = PluginFileAvailability(Some(Set("source.dat"))))
    )
    projectionChanges.foreach { changed =>
      val next = EntryRowsCacheKeys.fromInput(changed)
      assert(baseCache.cached(next.base).exists(_ eq base))
      assertEquals(projectionCache.cached(next.projection), None)
    }
  }

  test("populated capture preserves analysis, edit, draft-row, review and relationship ownership") {
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x1000, 0x2000))
    val analysis = TargetAnalysisResult(None, PatchTargetResolution(Vector.empty, Vector.empty),
      EntryDisplayResolution(Map.empty, Vector.empty), VanillaMenuEntryIndex.Empty, VanillaMenuEntryIndex.Empty,
      FloraCycleIndex.Empty, NativeBuildingOrdering.Empty, NativeFloraOrdering.Empty, Vector.empty,
      Duration.Zero, "test", complete = true)
    val edit = ch.jevans.sc4menu.managed.ManagedDisplayResourceEdit("test",
      ch.jevans.sc4menu.resource.DisplayResourceTarget(ch.jevans.sc4menu.resource.DisplayResourceOwnerKind.Entry, entry.targetTgi),
      ch.jevans.sc4menu.resource.DisplayResourceBinding(entry.targetTgi),
      Vector(ch.jevans.sc4menu.resource.DisplayResourceEdit.Text(ch.jevans.sc4menu.resource.DisplayTextField.Name, "Changed")))
    val assignment = MenuEntryAssignment("parent", entry.itemKind, None, entry.target, entry.targetTgi, Path.of("source.dat"), 0)
    val row = EntryTableRow.patch("Row", None, None, None, Some(true), None, None, None, None, None,
      menuLabel = "Parent", assignment = assignment)
    val review = ch.jevans.sc4menu.managed.ManagedEntryLocationReviewIndex(Vector(
      ch.jevans.sc4menu.managed.ManagedEntryLocationReview("parent", entry, java.time.Instant.EPOCH, "test")))
    val relationships = EntryMenuRelationshipIndex(Map(entry -> EntryMenuRelationship(menuPaths = Vector("Parent"))))
    val input = capturedInput().copy(targetAnalysis = Some(analysis), resourceEdits = Vector(edit),
      draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("parent", entry), draftDisplayRows = Map(entry -> row),
      locationReviewIndex = review, menuRelationships = relationships)
    val keys = EntryRowsCacheKeys.fromInput(input)
    assert(keys.base.targetAnalysis.exists(_ eq analysis))
    assert(keys.base.resourceEdits eq input.resourceEdits)
    assert(keys.base.draft eq input.draft)
    assert(keys.base.draftDisplayRows eq input.draftDisplayRows)
    assert(keys.projection.locationReviewIndex eq review)
    assertEquals(keys.projection.menuRelationshipSignature, relationships.signature)
    val baseCache = EntryRowsBaseCache()
    val projectionCache = EntryRowsProjectionCache()
    baseCache.store(keys.base, base)
    projectionCache.store(keys.projection, rows)
    Vector(input.copy(targetAnalysis = Some(analysis.copy())), input.copy(resourceEdits = Vector.empty),
      input.copy(draft = MenuEditDraft(MenuAssignmentIndex.Empty)), input.copy(draftDisplayRows = Map.empty),
      input.copy(managedOutputState = ManagedOutputUiState.deferred(
        ch.jevans.sc4menu.managed.ManagedOutputPath.matcher(Vector.empty, Path.of("/synthetic")), 43
      )(throw AssertionError("Deferred keys evaluated")))).foreach { changed =>
        assertEquals(baseCache.cached(EntryRowsCacheKeys.fromInput(changed).base), None)
      }
    Vector(input.copy(locationReviewIndex = ch.jevans.sc4menu.managed.ManagedEntryLocationReviewIndex.Empty),
      input.copy(menuRelationships = EntryMenuRelationshipIndex.Empty)).foreach { changed =>
        val next = EntryRowsCacheKeys.fromInput(changed)
        assert(baseCache.cached(next.base).exists(_ eq base))
        assertEquals(projectionCache.cached(next.projection), None)
      }
  }

  test("base hit projects once without materialization, cold build or persistence") {
    val operations = CountingOperations()
    val plan = EntryRowsBuildPlan(capturedInput(), Some(base), None, false)
    assertEquals(operations.events, Vector.empty) // Construction must be inert.
    val result = plan.run(operations, () => false)
    assertEquals(operations.events, Vector("project"))
    assert(result.rows eq rows)
    assert(!result.usedPersistentSnapshot)
    assertEquals(result.savedSearchIndex, None)
  }

  test("persistent snapshot materializes once and projects once with saved-index metadata") {
    val operations = CountingOperations(Some(base))
    val result = EntryRowsBuildPlan(capturedInput(), None, Some(index), true).run(operations, () => false)
    assertEquals(operations.events, Vector("materialize", "project", "save"))
    assert(result.rows eq rows)
    assert(result.usedPersistentSnapshot)
    assert(result.savedSearchIndex.exists(_ eq index))
  }

  test("missing persistent rows fall back to one cold build; persistence remains captured policy") {
    for persist <- Vector(false, true) do
      val operations = CountingOperations(None)
      val result = EntryRowsBuildPlan(capturedInput(), None, Some(index), persist).run(operations, () => false)
      assertEquals(operations.events, Vector("materialize", "build") ++ Option.when(persist)("save"))
      assert(!result.usedPersistentSnapshot)
      assertEquals(result.savedSearchIndex.nonEmpty, persist)
  }

  test("cancellation reaches the builder unchanged and stops persistence") {
    val cancelled: () => Boolean = () => true
    val operations = new CountingOperations():
      override def buildRows(input: EntryTableRowsBuilder.Input): EntryTableRowsBuilder.Result =
        assert(input.isCancelled eq cancelled)
        if input.isCancelled() then throw CancellationException()
        fail("Cancellation was not observed")
    intercept[CancellationException] {
      EntryRowsBuildPlan(capturedInput(), None, None, true).run(operations, cancelled)
    }
    assertEquals(operations.events, Vector.empty)
  }

  test("default operations preserve existing builder and cached projection results") {
    val input = capturedInput().copy(parentLabel = identity, cachedDisplayNames = _ => Map.empty)
    val operations = new EntryRowsBuildOperations:
      override def materializeSnapshot(value: EntryRowSearchIndex): Option[EntryTableRowsBuilder.BaseRows] =
        fail("No snapshot admitted")
      override def saveSearchIndex(value: EntryTableRowsBuilder.Result): Option[EntryRowSearchIndex] =
        fail("No persistence admitted")
    val direct = EntryTableRowsBuilder.build(input)
    val cold = EntryRowsBuildPlan(input, None, None, false).run(operations, () => false)
    val cached = EntryRowsBuildPlan(input, Some(direct.baseRows), None, false).run(operations, () => false)
    assertEquals(cold.rows, direct)
    assertEquals(cached.rows, EntryTableRowsBuilder.projectRows(direct.baseRows, input))
  }

  test("controller runs admitted persistent materialization and save off EDT before publication") {
    val completed = CountDownLatch(1)
    val operations = new CountingOperations(Some(base)):
      override def materializeSnapshot(value: EntryRowSearchIndex): Option[EntryTableRowsBuilder.BaseRows] =
        assert(!SwingUtilities.isEventDispatchThread)
        super.materializeSnapshot(value)
      override def saveSearchIndex(value: EntryTableRowsBuilder.Result): Option[EntryRowSearchIndex] =
        assert(!SwingUtilities.isEventDispatchThread)
        super.saveSearchIndex(value)
    val plan = EntryRowsBuildPlan(capturedInput(), None, Some(index), true)
    var accepted: Option[EntryRowsRefreshController.Result] = None
    SwingDispatch.onEdtAndWait {
      val busy = MainWindowBusySlot(_ => noOpBusyOperation())
      val controller = EntryRowsRefreshController(busy, Logger.getAnonymousLogger(), _ => fail("Build failed"),
        () => (), () => completed.countDown())
      controller.start(controller.beginRequest(), cancelled => plan.run(operations, cancelled), () => true, result => {
        assert(SwingUtilities.isEventDispatchThread)
        accepted = Some(result)
      })
    }
    val reached = completed.await(5, TimeUnit.SECONDS)
    assert(reached, "Build completion timed out")
    assertEquals(operations.events, Vector("materialize", "project", "save"))
    assert(accepted.exists(_.usedPersistentSnapshot))
  }

  private class CountingOperations(materialized: Option[EntryTableRowsBuilder.BaseRows] = None) extends EntryRowsBuildOperations:
    var events = Vector.empty[String]
    override def materializeSnapshot(value: EntryRowSearchIndex): Option[EntryTableRowsBuilder.BaseRows] =
      assert(value eq index)
      events :+= "materialize"
      materialized
    override def buildRows(input: EntryTableRowsBuilder.Input): EntryTableRowsBuilder.Result =
      events :+= "build"
      rows
    override def projectRows(value: EntryTableRowsBuilder.BaseRows, input: EntryTableRowsBuilder.Input): EntryTableRowsBuilder.Result =
      assert(value eq base)
      events :+= "project"
      rows
    override def saveSearchIndex(value: EntryTableRowsBuilder.Result): Option[EntryRowSearchIndex] =
      assert(value eq rows)
      events :+= "save"
      Some(index)

  private def capturedInput(): EntryTableRowsBuilder.Input = EntryTableRowsBuilder.Input(
    value = minimalSnapshot(), scope = None, draft = MenuEditDraft(MenuAssignmentIndex.Empty),
    targetAnalysis = None, resourceEdits = Vector.empty, draftDisplayRows = Map.empty,
    searchText = "query", filterEntriesBySelectedNode = false, showRelatedFloraEntries = false,
    showOverriddenEntries = false, showBlockedEntries = false,
    parentLabel = _ => throw AssertionError("Label provider evaluated during capture"),
    cachedDisplayNames = _ => throw AssertionError("Display cache evaluated during capture")
  )

  private def minimalSnapshot(): MenuBuilderSnapshot =
    val scan = PluginScanResult(Vector.empty, Vector.empty)
    val dbpf = DbpfPackageIndexResult(Vector.empty, Vector.empty)
    MenuBuilderSnapshot(AppConfig.Default, scan, scan, dbpf, CoreMenuIconResolution(Map.empty, Map.empty, Vector.empty), scan,
      PluginMenuMetadataSource.eager(ch.jevans.sc4menu.workspace.PluginMenuMetadataAnalysis(
        dbpf, TgiIndex.Empty, Vector.empty, dbpf, TgiIndex.Empty, Vector.empty, FloraCycleIndex.Empty,
        ch.jevans.sc4menu.cache.PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
        ch.jevans.sc4menu.cache.PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0), Vector.empty, Duration.Zero
      )), dbpf, TgiIndex.Empty, Vector.empty, ButtonResourceResolution(Vector.empty, Vector.empty),
      ButtonIconResolution(Vector.empty, Vector.empty), MenuAssignmentIndex.Empty, None,
      MenuTopology.fromFacts(Vector.empty), Duration.Zero)

  private def noOpBusyOperation(): MainWindowBusyOperation =
    val operation = new MainWindowBusyOperation(null, 0L)
    val closed = classOf[MainWindowBusyOperation].getDeclaredField("closed")
    closed.setAccessible(true)
    closed.setBoolean(operation, true)
    operation
