package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.{AppConfig, AppPaths}
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, TgiIndex}
import ch.jevans.sc4menu.managed.{ManagedProjectLoad, ManagedProjectStore}
import ch.jevans.sc4menu.menu.*
import ch.jevans.sc4menu.scan.PluginScanResult
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginManifestStartupMode, PluginMenuMetadataAnalysis, PluginMenuMetadataSource}

import java.nio.file.Path
import scala.concurrent.duration.Duration

class SnapshotLoadPlanSuite extends munit.FunSuite:
  private val first = AppConfig.Default.copy(outputFolder = AppPaths.cacheDirectory.resolve("snapshot-config-first"))
  private val second = first.copy(outputFolder = AppPaths.cacheDirectory.resolve("snapshot-config-second"))

  test("configuration replacement between snapshot and managed stages cannot mix output contexts") {
    var liveConfig = first
    val plan = SnapshotLoadPlan(liveConfig, PluginManifestStartupMode.UseCachedIfAvailable)
    val operations = new RecordingOperations:
      override def loadSnapshot(config: AppConfig, mode: PluginManifestStartupMode, progress: String => Unit): MenuBuilderSnapshot =
        val loaded = super.loadSnapshot(config, mode, progress)
        liveConfig = second
        loaded
    val (snapshot, managed) = plan.build(operations, _ => ())((snapshot, managed) => snapshot -> managed)
    assert(snapshot.config eq first)
    assertEquals(managed.path.getParent, first.outputFolder)
    assertEquals(operations.calls, Vector("snapshot", "managed"))
  }

  test("configuration replacement before background execution retains admitted request") {
    var liveConfig = first
    val plan = SnapshotLoadPlan(liveConfig, PluginManifestStartupMode.ForceScan)
    liveConfig = second
    val operations = RecordingOperations()
    val result = plan.build(operations, _ => ())((snapshot, managed) => snapshot -> managed)
    assert(result._1.config eq first)
    assertEquals(result._2.path.getParent, first.outputFolder)
    assertEquals(operations.modes, Vector(PluginManifestStartupMode.ForceScan))
  }

  test("one snapshot and managed load precede one assembly with unchanged objects and progress") {
    val operations = RecordingOperations()
    val progress: String => Unit = _ => ()
    val result = SnapshotLoadPlan(first, PluginManifestStartupMode.UseCachedIfAvailable)
      .build(operations, progress) { (snapshot, managed) =>
        assertEquals(operations.calls, Vector("snapshot", "managed"))
        assert(snapshot eq operations.snapshotResult)
        assert(managed eq operations.managedResult)
        operations.calls :+= "assemble"
        snapshot
      }
    assert(result.config eq first)
    assert(operations.receivedProgress eq progress)
    assertEquals(operations.calls, Vector("snapshot", "managed", "assemble"))
  }

  test("snapshot failure prevents managed loading and assembly") {
    val operations = new RecordingOperations:
      override def loadSnapshot(config: AppConfig, mode: PluginManifestStartupMode, progress: String => Unit): MenuBuilderSnapshot =
        throw IllegalStateException("snapshot failure")
    intercept[IllegalStateException] {
      SnapshotLoadPlan(first, PluginManifestStartupMode.ForceScan).build(operations, _ => ()) { (_, _) =>
        fail("Assembly after failure")
      }
    }
    assertEquals(operations.calls, Vector.empty)
  }

  test("managed failure prevents display-store assembly") {
    val operations = new RecordingOperations:
      override def loadManagedProject(outputFolder: Path): ManagedProjectLoad = throw IllegalStateException("managed failure")
    intercept[IllegalStateException] {
      SnapshotLoadPlan(first, PluginManifestStartupMode.ForceScan).build(operations, _ => ()) { (_, _) =>
        fail("Assembly after failure")
      }
    }
    assertEquals(operations.calls, Vector("snapshot"))
  }

  private class RecordingOperations extends SnapshotLoadOperations:
    var calls = Vector.empty[String]
    var modes = Vector.empty[PluginManifestStartupMode]
    var receivedProgress: String => Unit = _ => ()
    var snapshotResult: MenuBuilderSnapshot = null
    var managedResult: ManagedProjectLoad = null
    override def loadSnapshot(config: AppConfig, mode: PluginManifestStartupMode, progress: String => Unit): MenuBuilderSnapshot =
      calls :+= "snapshot"
      modes :+= mode
      receivedProgress = progress
      snapshotResult = minimalSnapshot(config)
      snapshotResult
    override def loadManagedProject(outputFolder: Path): ManagedProjectLoad =
      calls :+= "managed"
      managedResult = ManagedProjectStore.loadOrCreate(outputFolder)
      managedResult

  private def minimalSnapshot(config: AppConfig): MenuBuilderSnapshot =
    val scan = PluginScanResult(Vector.empty, Vector.empty)
    val dbpf = DbpfPackageIndexResult(Vector.empty, Vector.empty)
    val metadata = PluginMenuMetadataAnalysis(dbpf, TgiIndex.Empty, Vector.empty, dbpf, TgiIndex.Empty,
      Vector.empty, FloraCycleIndex.Empty, ch.jevans.sc4menu.cache.PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
      ch.jevans.sc4menu.cache.PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0), Vector.empty, Duration.Zero)
    MenuBuilderSnapshot(config, scan, scan, dbpf, CoreMenuIconResolution(Map.empty, Map.empty, Vector.empty), scan,
      PluginMenuMetadataSource.eager(metadata), dbpf, TgiIndex.Empty, Vector.empty,
      ButtonResourceResolution(Vector.empty, Vector.empty), ButtonIconResolution(Vector.empty, Vector.empty),
      MenuAssignmentIndex.Empty, None, MenuTopology.fromFacts(Vector.empty), Duration.Zero)
