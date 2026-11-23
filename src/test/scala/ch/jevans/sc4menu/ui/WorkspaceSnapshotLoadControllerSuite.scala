package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.PluginManifestCache
import ch.jevans.sc4menu.config.{AppConfig, ConfigPathIssue}
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, TgiIndex}
import ch.jevans.sc4menu.managed.{ManagedProjectLoad, ManagedProjectStore}
import ch.jevans.sc4menu.menu.*
import ch.jevans.sc4menu.scan.PluginScanResult
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginManifestStartupMode, PluginMenuMetadataAnalysis, PluginMenuMetadataSource}
import java.nio.file.{Files, Path}
import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, TimeUnit}
import java.util.logging.Logger
import javax.swing.SwingUtilities
import scala.concurrent.duration.Duration
import scala.jdk.CollectionConverters.*

class WorkspaceSnapshotLoadControllerSuite extends munit.FunSuite:
  private type Loaded = (MenuBuilderSnapshot, ManagedProjectLoad)
  private class Fixture(val root: Path) extends WorkspaceSnapshotLoadController.Host[Loaded]:
    val events = ConcurrentLinkedQueue[String]()
    val finished = CountDownLatch(1)
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val after = CountDownLatch(1)
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val state = WorkspaceTransitionState()
    val rebuild = CacheRebuildRefreshState()
    var config = AppConfig.Default.copy(pluginsFolder = Files.createDirectories(root.resolve("Plugins")),
      gameDataFolder = None, localeDatFile = None, outputFolder = root.resolve("Output"))
    var open = true
    var reads = 0
    var held = false
    var reject = false
    var validationFailure = false
    var prepareFailure = false
    var prepareHook: () => Unit = () => ()
    var receivedMode: Option[PluginManifestStartupMode] = None
    var receivedToken = -1L
    var installed: Option[Loaded] = None
    var completionCurrent = false
    val worker = SnapshotLoadWorker[Loaded](logger)
    val operations = new SnapshotLoadOperations:
      override def loadSnapshot(captured: AppConfig, mode: PluginManifestStartupMode, progress: String => Unit): MenuBuilderSnapshot =
        require(!SwingUtilities.isEventDispatchThread)
        events.add("snapshot")
        receivedMode = Some(mode)
        entered.countDown()
        if held then require(release.await(5, TimeUnit.SECONDS))
        minimalSnapshot(captured)
      override def loadManagedProject(output: Path): ManagedProjectLoad =
        events.add("project")
        ManagedProjectStore.loadOrCreate(output)
    val owner = WorkspaceSnapshotLoadController[Loaded](worker, state, rebuild, logger, this,
      cacheFactory = () => { events.add("manifest"); PluginManifestCache(root.resolve("Cache")) },
      operations = (_, writer) =>
        require(writer.matchesProfile(configAtPreparation.pluginsFolder, configAtPreparation.includeDisabledFiles))
        operations,
      validate = captured =>
        require(SwingUtilities.isEventDispatchThread)
        configAtPreparation = captured
        events.add("validate")
        if validationFailure then throw IllegalStateException("validation failed")
        if reject then Vector(ConfigPathIssue("Plugins", captured.pluginsFolder, "missing")) else Vector.empty)
    private var configAtPreparation = config
    def isOpen = open
    def currentConfig: AppConfig = { reads += 1; config }
    def rejectPaths(issues: Vector[ConfigPathIssue]): Unit = events.add("rejected")
    def prepareReload(captured: AppConfig, generation: Long, token: Long): SnapshotLoadHost[Loaded] =
      require(SwingUtilities.isEventDispatchThread && generation == state.generation)
      receivedToken = token
      events.add("reset")
      if prepareFailure then throw IllegalStateException("reset failed")
      prepareHook()
      new SnapshotLoadHost[Loaded]:
        def isOpen = open
        def isCurrent = generation == state.generation
        def updateProgress(message: String): Unit = events.add("progress")
        def publishLoaded(loaded: Loaded): String =
          require(SwingUtilities.isEventDispatchThread)
          events.add("publish")
          installed = Some(loaded)
          "ready"
        def finish(current: Boolean, message: Option[String]): Unit =
          events.add("finish")
          completionCurrent = current
          finished.countDown()
        def afterLoaded(loaded: Loaded, message: String): Unit = { events.add("after"); after.countDown() }
    def assemble(snapshot: MenuBuilderSnapshot, project: ManagedProjectLoad): Loaded =
      require(!SwingUtilities.isEventDispatchThread)
      events.add("assemble")
      snapshot -> project
  private def fixture(run: Fixture => Unit): Unit =
    val root = Files.createTempDirectory("workspace-load-owner-")
    val f = SwingDispatch.onEdtAndWait(new Fixture(root))
    try run(f)
    finally
      f.release.countDown()
      SwingDispatch.onEdtAndWait(f.worker.retireQueued())
      val paths = Files.walk(root)
      try paths.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
      finally paths.close()
  private def await(latch: CountDownLatch): Unit =
    val completed = latch.await(5, TimeUnit.SECONDS)
    assert(completed)

  test("one captured configuration governs snapshot project and assembly after live replacement") {
    fixture { f =>
      val original = f.config
      SwingDispatch.onEdtAndWait {
        f.prepareHook = () => f.config = original.copy(outputFolder = f.root.resolve("Other"))
        f.owner.load(true)
      }
      await(f.after)
      assertEquals(f.reads, 1)
      assert(f.installed.get._1.config eq original)
      assertEquals(f.installed.get._2.path.getParent, original.outputFolder)
      assertEquals(f.receivedMode, Some(PluginManifestStartupMode.ForceScan))
      assertEquals(f.events.asScala.toVector, Vector("manifest", "validate", "reset", "snapshot", "project", "assemble", "publish", "finish", "after"))
    }
  }
  test("cached startup mode remains the default") {
    fixture { f =>
      SwingDispatch.onEdtAndWait(f.owner.load(false))
      await(f.after)
      assertEquals(f.receivedMode, Some(PluginManifestStartupMode.UseCachedIfAvailable))
    }
  }
  test("path rejection performs no reset generation advance or physical load") {
    fixture { f =>
      SwingDispatch.onEdtAndWait { f.reject = true; f.owner.load(false) }
      assertEquals(f.state.generation, 0L)
      assertEquals(f.events.asScala.toVector, Vector("manifest", "validate", "rejected"))
    }
  }
  test("closed admission performs no config read or manifest reservation") {
    fixture { f =>
      SwingDispatch.onEdtAndWait { f.open = false; f.owner.load(false) }
      assertEquals(f.reads, 0)
      assert(f.events.isEmpty)
    }
  }
  test("rebuild token is captured before validation observers") {
    fixture { f =>
      SwingDispatch.onEdtAndWait {
        f.rebuild.rebuilt()
        f.prepareHook = () => f.rebuild.rebuilt()
        f.owner.load(false)
      }
      await(f.after)
      assertEquals(f.receivedToken, 1L)
      assertEquals(f.rebuild.reloadToken, 2L)
    }
  }
  for change <- Vector("generation", "close", "retire") do
    test(s"$change during physical load prevents stale installation while physical work finishes") {
      fixture { f =>
        SwingDispatch.onEdtAndWait { f.held = true; f.owner.load(false) }
        await(f.entered)
        SwingDispatch.onEdtAndWait {
          change match
            case "generation" => f.state.advanceGeneration()
            case "close" => f.open = false
            case "retire" => f.state.advanceGeneration(); f.worker.retireQueued()
          f.release.countDown()
        }
        await(f.finished)
        assert(f.events.contains("assemble"))
        assert(f.installed.isEmpty)
        assert(!f.completionCurrent)
        assert(!f.events.contains("after"))
      }
    }
  for stage <- Vector("validation", "reset") do
    test(s"throwing $stage permits a subsequent admitted load") {
      fixture { f =>
        val failure = SwingDispatch.onEdtAndWait {
          f.validationFailure = stage == "validation"
          f.prepareFailure = stage == "reset"
          try { f.owner.load(false); None }
          catch case error: IllegalStateException => Some(error)
        }
        assert(failure.nonEmpty)
        SwingDispatch.onEdtAndWait {
          f.validationFailure = false
          f.prepareFailure = false
          f.owner.load(false)
        }
        await(f.after)
        assert(f.installed.nonEmpty)
      }
    }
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
