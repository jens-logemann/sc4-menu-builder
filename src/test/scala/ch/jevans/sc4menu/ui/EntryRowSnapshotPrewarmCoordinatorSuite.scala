package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{EntryRowSearchCoverage, EntryRowSearchIndex}
import ch.jevans.sc4menu.menu.*
import ch.jevans.sc4menu.scan.{DiagnosticCode, DiagnosticSeverity, ScanDiagnostic}
import java.util.concurrent.{CopyOnWriteArrayList, CountDownLatch, TimeUnit}
import java.util.logging.Logger
import javax.swing.SwingUtilities
import scala.concurrent.duration.Duration
import scala.jdk.CollectionConverters.*

class EntryRowSnapshotPrewarmCoordinatorSuite extends munit.FunSuite:
  private def analysis: TargetAnalysisResult = TargetAnalysisResult(None,
    PatchTargetResolution(Vector.empty, Vector.empty), EntryDisplayResolution(Map.empty, Vector.empty),
    VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty),
    VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty), FloraCycleIndex.Empty,
    NativeBuildingOrdering.Empty, NativeFloraOrdering.Empty, Vector.empty, Duration.Zero, "result", true)

  private class Fixture extends EntryRowSnapshotPrewarmCoordinator.Host[String, String]:
    var closed = false
    var allEntriesRowsVisible = false
    var matching = true
    var hasCachedRows = false
    var fingerprint = "context"
    var outputMatches = true
    var emptySave = false
    val index = EntryRowSearchIndex("context", EntryRowSearchCoverage.Full, Map.empty, rowSnapshotFingerprint = "rows")
    val session = TargetAnalysisSession()
    val events = CopyOnWriteArrayList[String]()
    val built = CountDownLatch(1)
    val release = CountDownLatch(1)
    val complete = CountDownLatch(1)
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val worker = EntryRowSnapshotPrewarmController(logger, () => { events.add("complete"); complete.countDown() })
    val coordinator = EntryRowSnapshotPrewarmCoordinator[String, String](session, worker, this, logger)
    var contextHook: () => Unit = () => ()
    def snapshotMatches(value: String): Boolean = matching
    def ensureContext(value: String): Unit =
      require(SwingUtilities.isEventDispatchThread)
      events.add("context")
      contextHook()
    def capture(value: String, analysis: TargetAnalysisResult): EntryRowSnapshotPrewarmCoordinator.Preparation[String] =
      require(SwingUtilities.isEventDispatchThread)
      events.add("capture")
      EntryRowSnapshotPrewarmCoordinator.Preparation(
        build = cancelled =>
          require(!SwingUtilities.isEventDispatchThread)
          events.add("build")
          built.countDown()
          require(release.await(5, TimeUnit.SECONDS))
          "rows",
        save = rows =>
          require(!SwingUtilities.isEventDispatchThread && rows == "rows")
          events.add("save")
          if emptySave then None else Some(index),
        outputCurrent = () => outputMatches,
        publishOutput = () => { require(SwingUtilities.isEventDispatchThread); events.add("output") })
    def adopt(index: EntryRowSearchIndex): Unit =
      require(SwingUtilities.isEventDispatchThread && (index eq this.index))
      events.add("adopt")
    def observed = events.asScala.toVector
    def launch(): Unit = SwingDispatch.onEdtAndWait(coordinator.queue("snapshot", analysis))
    def finish(): Unit =
      release.countDown()
      assert(complete.await(5, TimeUnit.SECONDS))
      SwingDispatch.onEdtAndWait(())
    def close(): Unit =
      release.countDown()
      SwingDispatch.onEdtAndWait(worker.cancel())
  private def fixture(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally f.close()

  test("ineligible full-row inputs omit context capture and physical work") {
    for reason <- Vector("closed", "visible", "snapshot", "incomplete", "icons", "source", "candidate") do fixture { f =>
      val next = reason match
        case "closed" => f.closed = true; analysis
        case "visible" => f.allEntriesRowsVisible = true; analysis
        case "snapshot" => f.matching = false; analysis
        case "incomplete" => analysis.copy(complete = false)
        case "icons" => analysis.copy(entryDisplaysIncludeNames = false, entryDisplaysIncludeIcons = true)
        case "source" => analysis.copy(diagnostics = Vector(ScanDiagnostic(None, DiagnosticSeverity.Warning, "unreadable", DiagnosticCode.DbpfReadFailed)))
        case "candidate" => analysis.copy(scopeCoverage = TargetAnalysisScopeCoverage.CandidateTargets(Set.empty))
      SwingDispatch.onEdtAndWait(f.coordinator.queue("snapshot", next))
      assertEquals(f.observed, Vector.empty)
    }
  }
  test("context initialization precedes warm-cache admission without expensive capture") {
    fixture { f =>
      f.contextHook = () => f.hasCachedRows = true
      f.launch()
      assertEquals(f.observed, Vector("context"))
    }
  }
  test("running worker still initializes context but avoids duplicate capture") {
    fixture { f =>
      f.launch()
      assert(f.built.await(5, TimeUnit.SECONDS))
      f.launch()
      f.finish()
      assertEquals(f.observed.count(_ == "context"), 2)
      assertEquals(f.observed.count(_ == "capture"), 1)
    }
  }
  test("captured background build and save precede output publication then index adoption") {
    fixture { f =>
      f.launch()
      f.finish()
      assertEquals(f.observed, Vector("context", "capture", "build", "save", "output", "adopt", "complete"))
    }
  }
  for reason <- Vector("closed", "snapshot", "generation", "fingerprint", "output") do
    test(s"$reason turnover preserves physical save while rejecting stale UI adoption") {
      fixture { f =>
        f.launch()
        assert(f.built.await(5, TimeUnit.SECONDS))
        SwingDispatch.onEdtAndWait {
          reason match
            case "closed" => f.closed = true
            case "snapshot" => f.matching = false
            case "generation" => f.session.advanceGeneration()
            case "fingerprint" => f.fingerprint = "replacement"
            case "output" => f.outputMatches = false
        }
        f.finish()
        assertEquals(f.observed, Vector("context", "capture", "build", "save", "complete"))
      }
    }
  test("empty save never publishes output or adopts an index") {
    fixture { f =>
      f.emptySave = true
      f.launch()
      f.finish()
      assertEquals(f.observed, Vector("context", "capture", "build", "save", "complete"))
    }
  }
