package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.*
import ch.jevans.sc4menu.menu.*
import ch.jevans.sc4menu.model.TgiKey
import java.util.concurrent.{CopyOnWriteArrayList, CountDownLatch, TimeUnit}
import java.util.logging.Logger
import javax.swing.SwingUtilities
import scala.jdk.CollectionConverters.*

class TreeEntrySummaryCoordinatorSuite extends munit.FunSuite:
  private val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2))
  private val move = MenuEditOperation.Move("source", "target", entry)
  private val initial = MenuTreeEntrySummary(Map("source" -> MenuTreeEntryCounts(1, 1)))
  private val missing = TreeEntrySummaryCacheLoad(TreeEntrySummaryCacheStatus.Missing, None, None)
  private def row(installed: Boolean): EntryTableRow = EntryTableRow("Shop", None, None, None, Some(installed), "Source", "source",
    entry.targetTgi, itemKind = PatchedItemKind.Building, kindLabel = "Building", sourceLabel = "patch",
    overwritten = false, blocked = false, sourceLoadOrder = None, patchSourceOrder = None, nativeTieOrder = None,
    plopCost = None, worth = None, catalogLotSize = None, patchAssignment = None, vanillaEntry = None)

  private class Fixture extends TreeEntrySummaryCoordinator.Host[String]:
    var snapshot = Option("original")
    var needsSummary = true
    var currentDraft = MenuEditDraft(MenuAssignmentIndex.Empty)
    var loaded = missing
    var builtSourceComplete = true
    var cachedClassifier: Option[MenuEntryRef => Boolean] = None
    var requests = Vector.empty[DisplaySnapshotRequest]
    var savedComplete = Vector.empty[Boolean]
    val events = CopyOnWriteArrayList[String]()
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val completed = CountDownLatch(1)
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val busy = MainWindowBusySlot(_ => {
      events.add("busy")
      val operation = new MainWindowBusyOperation(null, 0L)
      val field = classOf[MainWindowBusyOperation].getDeclaredField("closed")
      field.setAccessible(true)
      field.setBoolean(operation, true)
      operation
    })
    val coordinator = TreeEntrySummaryCoordinator[String](busy, this, logger)
    def phase(name: String): Unit = { require(SwingUtilities.isEventDispatchThread); events.add(name) }
    def draft(value: String): MenuEditDraft = { phase(s"draft:$value"); currentDraft }
    def load(value: String, draft: MenuEditDraft): TreeEntrySummaryCacheLoad = { phase("load"); loaded }
    def resolve(value: String, draft: MenuEditDraft, cached: TreeEntrySummaryCacheLoad, progress: String => Unit): TreeEntrySummaryCacheResolution =
      require(!SwingUtilities.isEventDispatchThread && (cached eq loaded))
      events.add("resolve")
      entered.countDown()
      require(release.await(5, TimeUnit.SECONDS))
      events.add("persistCaptured")
      TreeEntrySummaryCacheResolution(initial, cached, true, !builtSourceComplete, None, builtSourceComplete)
    def save(value: String, draft: MenuEditDraft, summary: MenuTreeEntrySummary, sourceComplete: Boolean): Either[String, Boolean] =
      phase("save")
      savedComplete :+= sourceComplete
      Right(sourceComplete)
    def cachedInstalledClassifier(value: String, request: DisplaySnapshotRequest): Option[MenuEntryRef => Boolean] =
      phase("peek")
      requests :+= request
      cachedClassifier
    def entryRef(row: EntryTableRow): MenuEntryRef = MenuEntryUiKeys.entryRef(row)
    def preparationDetails: String = "Preparing tree filter summary"
    def progress(message: String): Unit = phase("progress")
    def failure(): Unit = phase("failure")
    def updateFilterUi(): Unit = phase("filter")
    def refreshOverview(value: String): Unit = phase(s"overview:$value")
    def refreshOverview(): Unit = phase("overview")
    def render(value: String): Unit = phase(s"render:$value")
    def renderWhenReady(value: String): Unit =
      require(!coordinator.worker.hasWorker && !busy.isActive)
      phase(s"retry:$value")
    def maybeStartPluginPrewarm(): Unit = { phase("prewarm"); completed.countDown() }
    def observed = events.asScala.toVector
    def hit(): Unit =
      loaded = TreeEntrySummaryCacheLoad(TreeEntrySummaryCacheStatus.Hit, Some(initial), None)
      SwingDispatch.onEdtAndWait(coordinator.ensure("original"))
      events.clear()
    def finish(): Unit =
      release.countDown()
      assert(completed.await(5, TimeUnit.SECONDS))
      SwingDispatch.onEdtAndWait(())
    def close(): Unit =
      release.countDown()
      SwingDispatch.onEdtAndWait { coordinator.worker.cancelWorker(); coordinator.worker.forgetWorker(); busy.finishCurrent() }
  private def fixture(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally f.close()

  test("cache Hit installs complete summary before UI effects without busy or background work") {
    fixture { f =>
      f.loaded = TreeEntrySummaryCacheLoad(TreeEntrySummaryCacheStatus.Hit, Some(initial), None)
      SwingDispatch.onEdtAndWait(f.coordinator.ensure("original"))
      assert(f.coordinator.summary.contains(initial) && f.coordinator.sourceComplete)
      assertEquals(f.observed, Vector("draft:original", "load", "filter", "overview:original"))
      assert(!f.coordinator.worker.hasWorker && !f.busy.isActive)
    }
  }
  test("unneeded existing and running summary paths omit repeated cache load") {
    fixture { f =>
      f.needsSummary = false
      SwingDispatch.onEdtAndWait(f.coordinator.ensure("original"))
      assertEquals(f.observed, Vector.empty)
      f.needsSummary = true
      f.hit()
      SwingDispatch.onEdtAndWait(f.coordinator.ensure("original"))
      assertEquals(f.observed, Vector.empty)
      SwingDispatch.onEdtAndWait { f.coordinator.clear(); f.loaded = missing; f.coordinator.ensure("original") }
      assert(f.entered.await(5, TimeUnit.SECONDS))
      SwingDispatch.onEdtAndWait(f.coordinator.ensure("original"))
      f.finish()
      assertEquals(f.observed.count(_ == "load"), 1)
    }
  }
  test("background cache resolution preserves captured persistence and accepted rendering before completion") {
    fixture { f =>
      SwingDispatch.onEdtAndWait(f.coordinator.ensure("original"))
      f.finish()
      assert(f.coordinator.summary.contains(initial))
      assertEquals(f.observed, Vector("draft:original", "load", "progress", "busy", "resolve", "persistCaptured", "draft:original", "render:original", "filter", "overview", "prewarm"))
    }
  }
  test("changed draft discards captured result and retries latest snapshot only after worker and busy release") {
    fixture { f =>
      SwingDispatch.onEdtAndWait(f.coordinator.ensure("original"))
      assert(f.entered.await(5, TimeUnit.SECONDS))
      SwingDispatch.onEdtAndWait { f.currentDraft = f.currentDraft.copy(operations = Vector(move)); f.snapshot = Some("latest") }
      f.finish()
      assert(f.coordinator.summary.isEmpty && f.observed.contains("persistCaptured"))
      assert(f.observed.contains("retry:latest") && !f.observed.contains("render:latest"))
    }
  }
  test("clear retains source completeness without cancellation or replacement scheduling") {
    fixture { f =>
      f.hit()
      SwingDispatch.onEdtAndWait(f.coordinator.clear())
      assert(f.coordinator.summary.isEmpty && f.coordinator.sourceComplete)
      assertEquals(f.observed, Vector.empty)
    }
  }
  test("provisional decision reads current tree rows after synchronous cached publication") {
    fixture { f =>
      f.loaded = TreeEntrySummaryCacheLoad(TreeEntrySummaryCacheStatus.Hit, Some(initial), None)
      val keep = SwingDispatch.onEdtAndWait(f.coordinator.prepareAndKeepProvisional("original", { f.phase("rowsRead"); 5 }))
      assert(!keep)
      assertEquals(f.observed.last, "rowsRead")
      assert(f.observed.indexOf("rowsRead") > f.observed.indexOf("filter"))
    }
  }
  test("missing required summary keeps existing provisional rows during preparation") {
    fixture { f =>
      val keep = SwingDispatch.onEdtAndWait(f.coordinator.prepareAndKeepProvisional("original", 5))
      assert(keep && f.coordinator.loading)
      f.finish()
      assert(!f.coordinator.loading)
    }
  }
  test("installed display rows avoid targeted plugin peek and preserve duplicate row precedence") {
    fixture { f =>
      f.hit()
      SwingDispatch.onEdtAndWait(f.coordinator.updateDraft(Vector(move), Vector(row(true), row(false))))
      assertEquals(f.coordinator.summary.get.countsFor("target"), MenuTreeEntryCounts(1, 0))
      assert(f.requests.isEmpty)
      assertEquals(f.savedComplete, Vector(true))
    }
  }
  test("missing row facts request exact cached coverage and apply returned installed classification") {
    fixture { f =>
      f.hit()
      f.cachedClassifier = Some(_ => true)
      SwingDispatch.onEdtAndWait(f.coordinator.updateDraft(Vector(move), Vector.empty))
      assertEquals(f.requests, Vector(DisplaySnapshotRequest.targeted(Set(entry.targetTgi))))
      assertEquals(f.coordinator.summary.get.countsFor("target"), MenuTreeEntryCounts(1, 1))
    }
  }
  test("unavailable targeted coverage drops summary without saving and retains completeness") {
    fixture { f =>
      f.hit()
      SwingDispatch.onEdtAndWait(f.coordinator.updateDraft(Vector(move), Vector.empty))
      assert(f.coordinator.summary.isEmpty && f.coordinator.sourceComplete && f.savedComplete.isEmpty)
      assertEquals(f.observed.last, "overview")
    }
  }
  test("count-neutral operations use empty-request false fallback without dropping summary") {
    fixture { f =>
      f.hit()
      SwingDispatch.onEdtAndWait(f.coordinator.updateDraft(Vector(MenuEditOperation.CopySource("source", entry)), Vector.empty))
      assertEquals(f.requests, Vector(DisplaySnapshotRequest.None))
      assert(f.coordinator.summary.contains(initial))
    }
  }
  test("source-incomplete build passes withholding authority through subsequent delta save") {
    fixture { f =>
      f.builtSourceComplete = false
      SwingDispatch.onEdtAndWait(f.coordinator.ensure("original"))
      f.finish()
      SwingDispatch.onEdtAndWait(f.coordinator.updateDraft(Vector(move), Vector(row(true))))
      assert(!f.coordinator.sourceComplete)
      assertEquals(f.savedComplete, Vector(false))
    }
  }
