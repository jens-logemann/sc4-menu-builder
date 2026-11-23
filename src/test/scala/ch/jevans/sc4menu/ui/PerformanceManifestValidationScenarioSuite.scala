package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.PluginManifestCache
import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.perf.{PerformanceRecorder, PerformanceReport}
import ch.jevans.sc4menu.scan.PluginScanResult
import ch.jevans.sc4menu.testing.PluginScannerForTest
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

class PerformanceManifestValidationScenarioSuite extends munit.FunSuite:
  test("scenario scan cannot replace newer inventory published before its return") {
    withFixture { f =>
      var progressEvents = 0
      var bytes = Vector.empty[Byte]
      val recorder = PerformanceRecorder("manifest scenario")
      PerformanceManifestValidationScenario.run(f.config, PluginScanResult(Vector.empty, Vector.empty), recorder, 1,
        _ =>
          progressEvents += 1
          if progressEvents == 2 then
            Files.write(f.plugins.resolve("newer.dat"), Array[Byte](1))
            val newer = PluginScannerForTest.scanLike(f.plugins)
            assertEquals(f.cache.save(f.plugins, true, newer.files, newer.directories), Right(()))
            bytes = Files.readAllBytes(f.path).toVector
        , () => Vector("progressEvents" -> progressEvents), f.cache)
      assert(bytes.nonEmpty)
      assertEquals(Files.readAllBytes(f.path).toVector, bytes)
      assert(event(recorder.report, "cached manifest validation result")("save").contains("superseded"))
    }
  }

  test("full scan preserves scenario spans, progress details and saved event") {
    withFixture { f =>
      Files.write(f.plugins.resolve("fixture.dat"), Array[Byte](1))
      var count = 0
      val recorder = PerformanceRecorder("manifest scenario")
      PerformanceManifestValidationScenario.run(f.config, PluginScanResult(Vector.empty, Vector.empty), recorder, 1,
        _ => count += 1, () => Vector("progressEvents" -> count), f.cache)
      val report = recorder.report
      assertEquals(report.spans.map(_.label), Vector("cached manifest fast validation", "cached manifest validation scan",
        "cached manifest validation comparison", "cached manifest validation cache save"))
      assertEquals(report.spans(1).details.toMap.apply("progressEvents"), count.toString)
      val result = event(report, "cached manifest validation result")
      assertEquals(result("mode"), "scan")
      assertEquals(result("matches"), "false")
      assertEquals(result("scannedFiles"), "1")
      assertEquals(result("save"), "saved")
      assertEquals(f.cache.load(f.plugins, true).result.get.files.map(_.relativePath), Vector(Path.of("fixture.dat")))
    }
  }

  test("fast verified no-write path preserves prior bytes without authoritative publication") {
    withFixture { f =>
      val scan = PluginScannerForTest.scanLike(f.plugins)
      assertEquals(f.cache.save(f.plugins, true, scan.files, scan.directories), Right(()))
      val bytes = Files.readAllBytes(f.path).toVector
      val prior = f.cache.prepareSave(f.plugins, true)
      try
        val recorder = PerformanceRecorder("manifest scenario")
        PerformanceManifestValidationScenario.run(f.config, scan, recorder, 1, _ => fail("Full scan on fast hit"), () => Vector.empty, f.cache)
        assertEquals(Files.readAllBytes(f.path).toVector, bytes)
        assertEquals(recorder.report.spans.map(_.label), Vector("cached manifest fast validation"))
        val result = event(recorder.report, "cached manifest validation result")
        assertEquals(result("mode"), "fast")
        assertEquals(result("save"), "skipped")
        assertEquals(prior.run(_.saveInventory(scan.files, scan.directories).toEither), Right(()))
      finally prior.abandonQueued()
    }
  }

  test("fast directory reconciliation saves through the original scenario writer") {
    withFixture { f =>
      val scan = PluginScannerForTest.scanLike(f.plugins)
      val stale = scan.copy(directories = scan.directories.map(d => d.copy(modifiedMillis = d.modifiedMillis - 1)))
      assertEquals(f.cache.save(f.plugins, true, stale.files, stale.directories), Right(()))
      val recorder = PerformanceRecorder("manifest scenario")
      PerformanceManifestValidationScenario.run(f.config, stale, recorder, 1, _ => fail("Unexpected full scan"), () => Vector.empty, f.cache)
      assertEquals(recorder.report.spans.map(_.label), Vector("cached manifest fast validation", "cached manifest reconciled directory save"))
      assertEquals(event(recorder.report, "cached manifest validation result")("save"), "saved")
      assertEquals(f.cache.load(f.plugins, true).result.get.directories, scan.directories)
    }
  }

  test("maintenance after scanning rejects captured publication and keeps span/event shape") {
    withFixture { f =>
      val recorder = PerformanceRecorder("manifest scenario")
      PerformanceManifestValidationScenario.run(f.config, PluginScanResult(Vector.empty, Vector.empty), recorder, 1,
        _ => (), () => { f.cache.clear(); Vector.empty }, f.cache)
      assert(event(recorder.report, "cached manifest validation result")("save").contains("invalidated"))
      assert(!Files.exists(f.path))
    }
  }

  test("failed full scan skips manifest publication and records existing error event") {
    withFixture { f =>
      Files.delete(f.plugins)
      Files.write(f.plugins, Array[Byte](1))
      val recorder = PerformanceRecorder("manifest scenario")
      PerformanceManifestValidationScenario.run(f.config, PluginScanResult(Vector.empty, Vector.empty), recorder, 1,
        _ => (), () => Vector.empty, f.cache)
      val result = event(recorder.report, "cached manifest validation result")
      assertEquals(result("mode"), "scan")
      assertEquals(result("errors"), "1")
      assertEquals(result("save"), "skipped")
      assert(!Files.exists(f.path))
    }
  }

  private final class Fixture:
    val root = Files.createTempDirectory("sc4-perf-manifest")
    val plugins = Files.createDirectory(root.resolve("Plugins"))
    val cache = PluginManifestCache(root.resolve("cache"))
    val path = cache.pathFor(plugins, true)
    val config = AppConfig.Default.copy(pluginsFolder = plugins, includeDisabledFiles = true)

  private def withFixture(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally
      val stream = Files.walk(f.root)
      try stream.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
      finally stream.close()

  private def event(report: PerformanceReport, label: String): Map[String, String] =
    report.events.find(_.label == label).get.details.toMap
