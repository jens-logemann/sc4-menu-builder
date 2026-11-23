package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.MenuExportPlan
import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, TimeUnit}
import javax.swing.{SwingUtilities, SwingWorker}
import scala.jdk.CollectionConverters.*

class MainWindowRefreshControllerSuite extends munit.FunSuite:
  private val plan = MenuExportPlan(Vector.empty, Vector.empty)
  private val request = MainWindowRefreshRequest.draftChanged("done")
  private class Fixture extends MainWindowRefreshController.Host[String], MainWindowRefreshController.StageRunner:
    val events = ConcurrentLinkedQueue[String]()
    val done = CountDownLatch(1)
    var current: Option[String] = Some("snapshot")
    var snapshotReads = 0
    var schedules = 0
    var captured = Vector.empty[MainWindowBusyStage]
    var finishedMessage = ""
    var failurePrefix = ""
    @volatile var failure: Option[Throwable] = None
    var entriesRequest: Option[MainWindowRefreshRequest] = None
    var treeRequest: Option[MainWindowRefreshRequest] = None
    var scope: Option[ExportPreviewRefreshScope] = None
    var exportResults = List(Some(plan): Option[MenuExportPlan])
    var exportCalls = 0
    var failUi = false
    var failExport = false
    var exportHook: () => Unit = () => ()
    val owner = MainWindowRefreshController[String](this, this)
    def edt(name: String): Unit = { require(SwingUtilities.isEventDispatchThread); events.add(name); () }
    def snapshot: Option[String] = { snapshotReads += 1; current }
    def updateDraftTitle(): Unit = edt("title")
    def clearTreeIcons(): Unit = edt("icons")
    def refreshEntries(value: MainWindowRefreshRequest): Unit =
      entriesRequest = Some(value)
      edt("entries")
      if failUi then throw IllegalStateException("UI failed")
    def refreshTree(value: MainWindowRefreshRequest): Unit = { treeRequest = Some(value); edt("tree") }
    def updateAnalysisControls(value: String): Unit = { require(value == "snapshot"); edt("controls") }
    def refreshEntryDetails(): Unit = edt("details")
    def refreshSelectedTreeDetails(): Unit = edt("selected-tree")
    def refreshExport(value: ExportPreviewRefreshScope): Option[MenuExportPlan] =
      require(!SwingUtilities.isEventDispatchThread)
      scope = Some(value)
      exportCalls += 1
      events.add("export")
      exportHook()
      if failExport then throw IllegalStateException("Export failed")
      val result = exportResults.headOption.flatten
      exportResults = exportResults.drop(1)
      result
    def finishWithoutSnapshot(message: String): Unit = { require(message == "done"); edt("no-snapshot") }
    def runStages(stages: Vector[MainWindowBusyStage], message: String, prefix: String, onSuccess: () => Unit): Unit =
      require(SwingUtilities.isEventDispatchThread)
      schedules += 1
      captured = stages
      finishedMessage = message
      failurePrefix = prefix
      def failed(error: Throwable): Unit =
        failure = Some(Option(error.getCause).getOrElse(error))
        done.countDown()
      def next(index: Int): Unit =
        if index >= stages.size then
          try onSuccess()
          catch case error: Exception => failed(error)
          finally done.countDown()
        else
          val stage = stages(index)
          stage.thread match
            case MainWindowBusyStageThread.Edt => SwingUtilities.invokeLater(() =>
              try { stage.run(); next(index + 1) }
              catch case error: Exception => failed(error))
            case MainWindowBusyStageThread.Background =>
              val worker = new SwingWorker[Unit, Unit]:
                def doInBackground(): Unit = stage.run()
                override def done(): Unit =
                  try { get(); next(index + 1) }
                  catch case error: Exception => failed(error)
              worker.execute()
      next(0)
    def await(): Unit =
      val completed = done.await(5, TimeUnit.SECONDS)
      assert(completed, "Stage completion timed out")
    def observed = events.asScala.toVector
  private def fixture = SwingDispatch.onEdtAndWait(new Fixture)

  test("empty draft delta forwards Full invalidation to the staged Entries refresh boundary") {
    val f = fixture
    val value = MainWindowRefreshRequest.draftChanged("done", MainWindowMutationDelta.Empty,
      treeFiltersActive = false, analysisInvalidation = Some(DraftAnalysisInvalidation.Full))
    SwingDispatch.onEdtAndWait(f.owner.refresh("snapshot", value))
    f.await()
    assertEquals(f.failure, None)
    assertEquals(f.entriesRequest.flatMap(_.analysisInvalidation), Some(DraftAnalysisInvalidation.Full))
    assertEquals(f.observed, Vector("title", "entries", "controls", "export"))
    assertEquals(f.scope, Some(ExportPreviewRefreshScope.PreviewOnly))
  }

  test("title icons Entries controls and details precede background Export with unchanged request") {
    val f = fixture
    val value = request.copy(invalidateTreeIcons = true, refreshEntryDetails = true, refreshSelectedTreeDetails = true,
      analysisInvalidation = Some(DraftAnalysisInvalidation.Full), selectTreeParentId = Some("selected"), expandTreeParentId = Some("expanded"))
    SwingDispatch.onEdtAndWait(f.owner.refresh("snapshot", value))
    f.await()
    assertEquals(f.observed, Vector("title", "icons", "entries", "controls", "details", "selected-tree", "export"))
    assertEquals(f.entriesRequest, Some(value))
    assertEquals(f.treeRequest, None)
    assertEquals(f.captured.map(_.thread), Vector(MainWindowBusyStageThread.Edt, MainWindowBusyStageThread.Background))
    assertEquals(f.finishedMessage, value.doneMessage)
    assertEquals(f.failurePrefix, value.failurePrefix)
    assertEquals(f.failure, None)
  }
  test("tree-only refresh forwards selection and retains details after tree publication") {
    val f = fixture
    val value = request.copy(refreshEntries = false, refreshExportPreview = false, refreshSelectedTreeDetails = true)
    SwingDispatch.onEdtAndWait(f.owner.refresh("snapshot", value))
    f.await()
    assertEquals(f.observed, Vector("title", "tree", "controls", "selected-tree"))
    assertEquals(f.treeRequest, Some(value))
    assertEquals(f.captured.map(_.thread), Vector(MainWindowBusyStageThread.Edt))
  }
  test("ordinary deep refresh uses requested Health scope and accepts unpublished result without retries") {
    val f = fixture
    f.exportResults = List(None)
    SwingDispatch.onEdtAndWait(f.owner.refresh("snapshot", request.copy(refreshDeepHealth = true)))
    f.await()
    assertEquals(f.scope, Some(ExportPreviewRefreshScope.DeepHealth))
    assertEquals(f.exportCalls, 1)
    assertEquals(f.failure, None)
  }
  test("write continuation forces PreviewOnly and receives exact successfully published plan after retries") {
    val f = fixture
    f.exportResults = List(None, None, Some(plan))
    var continued: Option[MenuExportPlan] = None
    SwingDispatch.onEdtAndWait(f.owner.refresh("snapshot", request.copy(refreshDeepHealth = true), Some(value =>
      f.edt("write")
      continued = Some(value))))
    f.await()
    assertEquals(f.scope, Some(ExportPreviewRefreshScope.PreviewOnly))
    assertEquals(f.exportCalls, 3)
    assert(continued.exists(_ eq plan))
    assertEquals(f.observed.takeRight(4), Vector("export", "export", "export", "write"))
  }
  for mode <- Vector("UI", "Export", "unpublished") do
    test(s"$mode failure cannot run the Write continuation") {
      val f = fixture
      f.failUi = mode == "UI"
      f.failExport = mode == "Export"
      if mode == "unpublished" then f.exportResults = List.empty
      SwingDispatch.onEdtAndWait(f.owner.refresh("snapshot", request, Some(_ => f.edt("write"))))
      f.await()
      assert(f.failure.nonEmpty)
      assert(!f.observed.contains("write"))
      assertEquals(f.exportCalls, if mode == "UI" then 0 else if mode == "unpublished" then 3 else 1)
    }
  test("continuation without Export is rejected before title invalidation or stage scheduling") {
    val f = fixture
    val failure = SwingDispatch.onEdtAndWait {
      try { f.owner.refresh("snapshot", request.copy(refreshExportPreview = false), Some(_ => ())); false }
      catch case _: IllegalArgumentException => true
    }
    assert(failure)
    assertEquals(f.observed, Vector.empty)
    assertEquals(f.schedules, 0)
  }
  test("no snapshot updates title and completion without scheduling stages") {
    val f = fixture
    SwingDispatch.onEdtAndWait { f.current = None; f.owner.refreshCurrent(request) }
    assertEquals(f.observed, Vector("title", "no-snapshot"))
    assertEquals(f.snapshotReads, 1)
    assertEquals(f.schedules, 0)
  }
  test("current refresh captures snapshot once before deferred stages run") {
    val f = fixture
    SwingDispatch.onEdtAndWait {
      f.owner.refreshCurrent(request)
      f.current = None
    }
    f.await()
    assertEquals(f.snapshotReads, 1)
    assert(f.observed.contains("controls"))
    assertEquals(f.failure, None)
  }
  test("empty refresh forwards completion with no UI or background stages") {
    val f = fixture
    val value = request.copy(refreshEntries = false, refreshTree = false, refreshExportPreview = false, updateAnalyzeTargets = false)
    SwingDispatch.onEdtAndWait(f.owner.refresh("snapshot", value))
    f.await()
    assertEquals(f.observed, Vector("title"))
    assertEquals(f.captured, Vector.empty)
    assertEquals(f.failure, None)
  }
  test("held background Export keeps EDT responsive and continues only after physical stage exit") {
    val f = fixture
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    f.exportHook = () => { entered.countDown(); require(release.await(5, TimeUnit.SECONDS)) }
    try
      SwingDispatch.onEdtAndWait(f.owner.refresh("snapshot", request, Some(_ => f.edt("write"))))
      val started = entered.await(5, TimeUnit.SECONDS)
      assert(started)
      SwingDispatch.onEdtAndWait(f.edt("responsive"))
      assert(!f.observed.contains("write"))
    finally release.countDown()
    f.await()
    assert(f.observed.indexOf("responsive") < f.observed.indexOf("write"))
    assertEquals(f.failure, None)
  }
