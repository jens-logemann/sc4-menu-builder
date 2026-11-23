package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.{TgiLookup, TgiOccurrence}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.ui.{GeneratedAliasHealthLookup, GeneratedAliasHealthLookupSource}

import java.nio.file.{Files, Path}

class GeneratedAliasHealthLookupSuite extends munit.FunSuite:
  test("automatic Health uses the current plugin analysis when metadata is not published") {
    val sourceTgis = (1 to 4).map(index => TgiKey(TgiKey.ExemplarType, 0xe83e0437, index)).toSet
    val current = RecordingLookup()
    val baseline = RecordingLookup()

    val selected =
      GeneratedAliasHealthLookup.select(
        sourceTgis = sourceTgis,
        loadedMetadata = None,
        currentPluginAnalysis = Some(current),
        implicitExportBaseline = Some(baseline),
        loadPluginGraph = () => fail("graph cache must not load when current analysis is available")
      )

    assertEquals(selected.source, GeneratedAliasHealthLookupSource.CurrentPluginAnalysis)
    assertEquals(selected.index, Some(current))
    assertEquals(current.prefetched, Vector(sourceTgis))
    assertEquals(baseline.prefetched, Vector.empty)
    assert(!selected.deferred)
  }

  test("automatic Health falls back to the retained baseline and then the graph cache") {
    val sourceTgis = Set(TgiKey(TgiKey.ExemplarType, 0xe83e0437, 1))
    val baseline = RecordingLookup()
    val fromBaseline =
      GeneratedAliasHealthLookup.select(sourceTgis, None, None, Some(baseline), () => fail("graph cache should not load"))

    assertEquals(fromBaseline.source, GeneratedAliasHealthLookupSource.ImplicitExportBaseline)
    assertEquals(baseline.prefetched, Vector(sourceTgis))

    val graph = RecordingLookup()
    var graphLoads = 0
    val fromGraph =
      GeneratedAliasHealthLookup.select(
        sourceTgis,
        None,
        None,
        None,
        () =>
          graphLoads += 1
          Some(graph)
      )

    assertEquals(fromGraph.source, GeneratedAliasHealthLookupSource.PluginGraphCache)
    assertEquals(graphLoads, 1)
    assertEquals(graph.prefetched, Vector(sourceTgis))
  }

  test("automatic alias Health explicitly defers when no narrow lookup is available") {
    val sourceTgis = Set(TgiKey(TgiKey.ExemplarType, 0xe83e0437, 1))
    val deferred = GeneratedAliasHealthLookup.select(sourceTgis, None, None, None, () => None)

    assert(deferred.deferred)
    assertEquals(deferred.source, GeneratedAliasHealthLookupSource.Deferred)
    assertEquals(deferred.index, None)

    val notRequired = GeneratedAliasHealthLookup.select(Set.empty, None, None, None, () => fail("empty aliases must not load a graph"))
    assertEquals(notRequired.source, GeneratedAliasHealthLookupSource.NotRequired)
  }

  test("MainWindow capture does not load alias Health data") {
    val source = Files.readString(Path.of("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"))
    val captureStart = source.indexOf("  private def captureExportPreviewRefreshInput(")
    val captureEnd = source.indexOf("  private lazy val exportPreviewSources", captureStart)
    assert(captureStart >= 0 && captureEnd > captureStart, "Could not find Export refresh input capture")
    val capture = source.substring(captureStart, captureEnd)
    assert(!capture.contains("generatedAliasHealthContext"))
    assert(!capture.contains("exportPreviewPlanner.build"))
  }

  private final class RecordingLookup extends TgiLookup:
    var prefetched: Vector[Set[TgiKey]] = Vector.empty

    override def prefetch(tgis: Set[TgiKey]): Unit =
      prefetched :+= tgis

    override def occurrences(tgi: TgiKey): Vector[TgiOccurrence] =
      Vector.empty

  private object RecordingLookup:
    def apply(): RecordingLookup = new RecordingLookup
end GeneratedAliasHealthLookupSuite
