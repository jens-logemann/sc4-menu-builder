package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{PluginDirectoryCacheStats, PluginExemplarMetadataCacheStats}
import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, TgiIndex}
import ch.jevans.sc4menu.menu.{
  ButtonIconResolution,
  ButtonResourceResolution,
  CoreMenuIconResolution,
  EntryDisplayResolution,
  FloraCycleIndex,
  MenuAssignmentIndex,
  MenuTopology,
  NativeBuildingOrdering,
  NativeFloraOrdering,
  PatchTargetResolution,
  VanillaMenuEntryIndex
}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.scan.PluginScanResult
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginMenuMetadataAnalysis, PluginMenuMetadataSource}

import java.nio.file.Files
import java.util.concurrent.{CancellationException, CopyOnWriteArrayList, CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}
import javax.swing.SwingUtilities
import java.util.logging.Logger
import scala.concurrent.duration.Duration
import scala.jdk.CollectionConverters.*

class PluginAnalysisPrewarmControllerSuite extends munit.FunSuite:
  private def waitFor(latch: CountDownLatch): Unit =
    val reached = latch.await(5, TimeUnit.SECONDS)
    assert(reached, "Timed out waiting for prewarm phase")

  private def onEdt[A](body: => A): A =
    val result = AtomicReference[A]()
    SwingUtilities.invokeAndWait(() => result.set(body))
    result.get()

  test("metadata prewarm stays queued while foreground startup work has priority") {
    val snapshot = minimalSnapshot()
    val loadCount = AtomicInteger(0)
    val controller = PluginAnalysisPrewarmController(
      busy = MainWindowBusySlot(_ => throw AssertionError("metadata prewarm should not start while canRun is false")),
      logger = Logger.getLogger("PluginAnalysisPrewarmControllerSuite"),
      currentSnapshot = () => Some(snapshot),
      sameSnapshot = (left, right) => left eq right,
      canRun = () => false,
      hasMetadata = _ => false,
      hasAllEntryNames = _ => true,
      hasAllEntryIcons = _ => true,
      loadMetadata = (_, _, _) =>
        loadCount.incrementAndGet()
        throw AssertionError("metadata prewarm should not load while canRun is false"),
      loadAllEntryNames = (_, _, _, _) => throw AssertionError("names prewarm should not run"),
      loadAllEntryIcons = (_, _, _, _) => throw AssertionError("icons prewarm should not run"),
      onMetadataLoaded = (_, _) => None,
      onAllEntryNamesLoaded = (_, _) => None,
      onAllEntryIconsLoaded = (_, _) => None,
      metadataDelayMillis = 0,
      namesDelayMillis = 0,
      iconDelayMillis = 0
    )

    onEdt {
      controller.queueMetadata(snapshot)
      controller.maybeStart()
    }
    assert(!onEdt(controller.isIdle))

    assertEquals(loadCount.get(), 0)
  }

  test("icon prewarm reports passive status without occupying the main busy slot") {
    val snapshot = minimalSnapshot()
    val busyBeginCount = AtomicInteger(0)
    val passiveMessages = CopyOnWriteArrayList[String]()
    val finishedMessages = CopyOnWriteArrayList[Option[String]]()
    val done = CountDownLatch(1)
    val passiveDone = CountDownLatch(1)
    val busy = MainWindowBusySlot { _ =>
      busyBeginCount.incrementAndGet()
      throw AssertionError("icon prewarm should not start a main busy operation")
    }
    val controller = PluginAnalysisPrewarmController(
      busy = busy,
      logger = Logger.getLogger("PluginAnalysisPrewarmControllerSuite"),
      currentSnapshot = () => Some(snapshot),
      sameSnapshot = (left, right) => left eq right,
      canRun = () => true,
      hasMetadata = _ => true,
      hasAllEntryNames = _ => true,
      hasAllEntryIcons = _ => false,
      loadMetadata = (_, _, _) => throw AssertionError("metadata prewarm should not run"),
      loadAllEntryNames = (_, _, _, _) => throw AssertionError("names prewarm should not run"),
      loadAllEntryIcons = (_, _, progress, _) =>
        progress("icons hydrated")
        emptyTargetAnalysis(includeIcons = true),
      onMetadataLoaded = (_, _) => None,
      onAllEntryNamesLoaded = (_, _) => None,
      onAllEntryIconsLoaded = (_, _) =>
        done.countDown()
        Some("Entry icons preloaded"),
      passiveStatus = message =>
        passiveMessages.add(message),
      passiveFinished = message =>
        finishedMessages.add(message)
        if message.contains("Entry icons preloaded") then passiveDone.countDown(),
      metadataDelayMillis = 0,
      namesDelayMillis = 0,
      iconDelayMillis = 0
    )

    onEdt(controller.queueAllEntryIcons(snapshot))

    waitFor(done)
    waitFor(passiveDone)
    assertEquals(busyBeginCount.get(), 0)
    val messages = passiveMessages.asScala.toVector
    assert(messages.exists(_.contains("Preloading entry icons")))
    assertEquals(finishedMessages.asScala.toVector, Vector(Some("Entry icons preloaded")))
  }

  test("icon prewarm starts after queued names prewarm completes") {
    val snapshot = minimalSnapshot()
    val events = CopyOnWriteArrayList[String]()
    val iconDone = CountDownLatch(1)
    val namesLoaded = AtomicInteger(0)
    val iconsLoaded = AtomicInteger(0)
    val controller = PluginAnalysisPrewarmController(
      busy = MainWindowBusySlot(_ => noOpBusyOperation()),
      logger = Logger.getLogger("PluginAnalysisPrewarmControllerSuite"),
      currentSnapshot = () => Some(snapshot),
      sameSnapshot = (left, right) => left eq right,
      canRun = () => true,
      hasMetadata = _ => true,
      hasAllEntryNames = _ => namesLoaded.get() > 0,
      hasAllEntryIcons = _ => iconsLoaded.get() > 0,
      loadMetadata = (_, _, _) => throw AssertionError("metadata prewarm should not run"),
      loadAllEntryNames = (_, _, _, _) =>
        events.add("names")
        emptyTargetAnalysis(includeIcons = false).copy(entryDisplaysIncludeNames = true),
      loadAllEntryIcons = (_, _, _, _) =>
        events.add("icons")
        emptyTargetAnalysis(includeIcons = true),
      onMetadataLoaded = (_, _) => None,
      onAllEntryNamesLoaded = (_, _) =>
        namesLoaded.incrementAndGet()
        None,
      onAllEntryIconsLoaded = (_, _) =>
        iconsLoaded.incrementAndGet()
        iconDone.countDown()
        None,
      metadataDelayMillis = 0,
      namesDelayMillis = 0,
      iconDelayMillis = 0
    )

    onEdt(controller.queueAllEntryNames(snapshot))
    onEdt(controller.queueAllEntryIcons(snapshot))

    waitFor(iconDone)
    assertEquals(events.asScala.toVector, Vector("names", "icons"))
  }

  test("target prewarm carries candidate scope to the loader and keeps it over later broad queues") {
    val snapshot = minimalSnapshot()
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val candidate = AllEntryAnalysisCandidateScope(Set(target), "search index matched 1 target")
    val receivedCandidates = CopyOnWriteArrayList[Option[AllEntryAnalysisCandidateScope]]()
    val done = CountDownLatch(1)
    val controller = PluginAnalysisPrewarmController(
      busy = MainWindowBusySlot { _ =>
        throw AssertionError("passive icon prewarm should not start a main busy operation")
      },
      logger = Logger.getLogger("PluginAnalysisPrewarmControllerSuite"),
      currentSnapshot = () => Some(snapshot),
      sameSnapshot = (left, right) => left eq right,
      canRun = () => true,
      hasMetadata = _ => true,
      hasAllEntryNames = _ => true,
      hasAllEntryIcons = _ => false,
      loadMetadata = (_, _, _) => throw AssertionError("metadata prewarm should not run"),
      loadAllEntryNames = (_, _, _, _) => throw AssertionError("names prewarm should not run"),
      loadAllEntryIcons = (_, candidateScope, _, _) =>
        receivedCandidates.add(candidateScope)
        emptyTargetAnalysis(includeIcons = true).copy(
          scopeCoverage = TargetAnalysisScopeCoverage.CandidateTargets(candidateScope.map(_.targets).getOrElse(Set.empty))
        ),
      onMetadataLoaded = (_, _) => None,
      onAllEntryNamesLoaded = (_, _) => None,
      onAllEntryIconsLoaded = (_, result) =>
        assertEquals(result.scopeCoverage, TargetAnalysisScopeCoverage.CandidateTargets(Set(target)))
        done.countDown()
        Some("Entry icons preloaded"),
      metadataDelayMillis = 0,
      namesDelayMillis = 0,
      iconDelayMillis = 50
    )

    onEdt(controller.queueAllEntryIcons(snapshot, Some(candidate)))
    onEdt(controller.queueAllEntryIcons(snapshot))

    waitFor(done)
    assertEquals(receivedCandidates.asScala.toVector, Vector(Some(candidate)))
  }

  test("target prewarm cancellation stops speculative icon work") {
    val snapshot = minimalSnapshot()
    val started = CountDownLatch(1)
    val cancelled = CountDownLatch(1)
    val loadedCount = AtomicInteger(0)
    val busy = MainWindowBusySlot { _ =>
      throw AssertionError("passive icon prewarm should not start a main busy operation")
    }
    val blockingIconLoad: (MenuBuilderSnapshot, Option[AllEntryAnalysisCandidateScope], String => Unit, () => Unit) => TargetAnalysisResult =
      (_, _, _, cancelIfRequested) =>
        started.countDown()
        try
          cancelIfRequested()
          CountDownLatch(1).await()
          emptyTargetAnalysis(includeIcons = true)
        catch
          case error: CancellationException =>
            cancelled.countDown()
            throw error
          case _: InterruptedException =>
            cancelled.countDown()
            throw CancellationException("icon prewarm interrupted")
    val controller = PluginAnalysisPrewarmController(
      busy = busy,
      logger = Logger.getLogger("PluginAnalysisPrewarmControllerSuite"),
      currentSnapshot = () => Some(snapshot),
      sameSnapshot = (left, right) => left eq right,
      canRun = () => true,
      hasMetadata = _ => true,
      hasAllEntryNames = _ => true,
      hasAllEntryIcons = _ => false,
      loadMetadata = (_, _, _) => throw AssertionError("metadata prewarm should not run"),
      loadAllEntryNames = (_, _, _, _) => throw AssertionError("names prewarm should not run"),
      loadAllEntryIcons = blockingIconLoad,
      onMetadataLoaded = (_, _) => None,
      onAllEntryNamesLoaded = (_, _) => None,
      onAllEntryIconsLoaded = (_, _) =>
        loadedCount.incrementAndGet()
        Some("Entry icons preloaded"),
      metadataDelayMillis = 0,
      namesDelayMillis = 0,
      iconDelayMillis = 0
    )

    onEdt(controller.queueAllEntryIcons(snapshot))
    waitFor(started)

    onEdt(controller.cancelTargetAnalysisPrewarm())

    waitFor(cancelled)
    assertEquals(loadedCount.get(), 0)
  }

  test("target prewarm yields to foreground work and resumes when idle") {
    val snapshot = minimalSnapshot()
    val canRunFlag = java.util.concurrent.atomic.AtomicBoolean(true)
    val firstStarted = CountDownLatch(1)
    val checkForeground = CountDownLatch(1)
    val yielded = CountDownLatch(1)
    val done = CountDownLatch(1)
    val loadCount = AtomicInteger(0)
    val loadedCount = AtomicInteger(0)
    val controller = PluginAnalysisPrewarmController(
      busy = MainWindowBusySlot { _ =>
        throw AssertionError("passive icon prewarm should not start a main busy operation")
      },
      logger = Logger.getLogger("PluginAnalysisPrewarmControllerSuite"),
      currentSnapshot = () => Some(snapshot),
      sameSnapshot = (left, right) => left eq right,
      canRun = () => canRunFlag.get(),
      hasMetadata = _ => true,
      hasAllEntryNames = _ => true,
      hasAllEntryIcons = _ => loadedCount.get() > 0,
      loadMetadata = (_, _, _) => throw AssertionError("metadata prewarm should not run"),
      loadAllEntryNames = (_, _, _, _) => throw AssertionError("names prewarm should not run"),
      loadAllEntryIcons = (_, _, _, cancelIfRequested) =>
        val attempt = loadCount.incrementAndGet()
        if attempt == 1 then
          firstStarted.countDown()
          if !checkForeground.await(5, TimeUnit.SECONDS) then throw IllegalStateException("Foreground checkpoint timed out")
          cancelIfRequested()
          throw IllegalStateException("Foreground work should make prewarm yield")
        else emptyTargetAnalysis(includeIcons = true),
      onMetadataLoaded = (_, _) => None,
      onAllEntryNamesLoaded = (_, _) => None,
      onAllEntryIconsLoaded = (_, _) =>
        loadedCount.incrementAndGet()
        done.countDown()
        Some("Entry icons preloaded"),
      passiveFinished = _ =>
        if loadCount.get() == 1 && loadedCount.get() == 0 then yielded.countDown(),
      metadataDelayMillis = 0,
      namesDelayMillis = 0,
      iconDelayMillis = 0,
      targetRetryDelayMillis = 10
    )

    onEdt(controller.queueAllEntryIcons(snapshot))
    waitFor(firstStarted)

    canRunFlag.set(false)
    checkForeground.countDown()
    waitFor(yielded)
    assertEquals(loadedCount.get(), 0)

    canRunFlag.set(true)

    waitFor(done)
    assertEquals(loadCount.get(), 2)
    assertEquals(loadedCount.get(), 1)
  }

  test("pending target prewarm retries automatically when foreground workers become idle") {
    val snapshot = minimalSnapshot()
    val canRunFlag = java.util.concurrent.atomic.AtomicBoolean(false)
    val done = CountDownLatch(1)
    val loadCount = AtomicInteger(0)
    val controller = PluginAnalysisPrewarmController(
      busy = MainWindowBusySlot { _ =>
        throw AssertionError("passive icon prewarm should not start a main busy operation")
      },
      logger = Logger.getLogger("PluginAnalysisPrewarmControllerSuite"),
      currentSnapshot = () => Some(snapshot),
      sameSnapshot = (left, right) => left eq right,
      canRun = () => canRunFlag.get(),
      hasMetadata = _ => true,
      hasAllEntryNames = _ => true,
      hasAllEntryIcons = _ => loadCount.get() > 0,
      loadMetadata = (_, _, _) => throw AssertionError("metadata prewarm should not run"),
      loadAllEntryNames = (_, _, _, _) => throw AssertionError("names prewarm should not run"),
      loadAllEntryIcons = (_, _, _, _) =>
        loadCount.incrementAndGet()
        emptyTargetAnalysis(includeIcons = true),
      onMetadataLoaded = (_, _) => None,
      onAllEntryNamesLoaded = (_, _) => None,
      onAllEntryIconsLoaded = (_, _) =>
        done.countDown()
        Some("Entry icons preloaded"),
      metadataDelayMillis = 0,
      namesDelayMillis = 0,
      iconDelayMillis = 0,
      targetRetryDelayMillis = 10
    )

    onEdt(controller.queueAllEntryIcons(snapshot))
    assert(!onEdt(controller.isIdle))
    assertEquals(loadCount.get(), 0)

    canRunFlag.set(true)

    waitFor(done)
    assertEquals(loadCount.get(), 1)
  }

  private def emptyTargetAnalysis(includeIcons: Boolean): TargetAnalysisResult =
    TargetAnalysisResult(
      parentId = None,
      resolution = PatchTargetResolution(Vector.empty, Vector.empty),
      entryDisplays = EntryDisplayResolution(Map.empty, Vector.empty),
      vanillaEntries = VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty),
      suppressedVanillaEntries = VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty),
      floraCycleIndex = FloraCycleIndex.Empty,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty,
      diagnostics = Vector.empty,
      elapsed = Duration.Zero,
      message = "test",
      complete = true,
      entryDisplaysIncludeIcons = includeIcons
    )

  private def minimalSnapshot(): MenuBuilderSnapshot =
    val root = Files.createTempDirectory("sc4-prewarm-controller")
    val emptyIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty)
    val emptyScan = PluginScanResult(Vector.empty, Vector.empty)
    val metadata = PluginMenuMetadataAnalysis(
      pluginIndex = emptyIndex,
      pluginTgiIndex = TgiIndex.Empty,
      packageSnapshots = Vector.empty,
      menuPackageIndex = emptyIndex,
      menuTgiIndex = TgiIndex.Empty,
      submenuFacts = Vector.empty,
      floraCycleIndex = FloraCycleIndex.Empty,
      directoryStats = PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
      exemplarStats = PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0),
      diagnostics = Vector.empty,
      elapsed = Duration.Zero
    )
    MenuBuilderSnapshot(
      AppConfig.Default.copy(
        pluginsFolder = root,
        outputFolder = root.resolve("output"),
        gameDataFolder = Some(root),
        localeDatFile = Some(root.resolve("SimCityLocale.dat")),
        canonicalTreeSourceFolder = None
      ),
      emptyScan,
      emptyScan,
      emptyIndex,
      CoreMenuIconResolution(Map.empty, Map.empty, Vector.empty),
      emptyScan,
      PluginMenuMetadataSource.eager(metadata),
      emptyIndex,
      TgiIndex.Empty,
      Vector.empty,
      ButtonResourceResolution(Vector.empty, Vector.empty),
      ButtonIconResolution(Vector.empty, Vector.empty),
      MenuAssignmentIndex.Empty,
      None,
      MenuTopology.fromFacts(Vector.empty),
      Duration.Zero
    )

  private def noOpBusyOperation(): MainWindowBusyOperation =
    // Keep this test headless: the names tier needs a busy operation, but no Swing frame should be created here.
    val operation = new MainWindowBusyOperation(null, 0L)
    val closed = classOf[MainWindowBusyOperation].getDeclaredField("closed")
    closed.setAccessible(true)
    closed.setBoolean(operation, true)
    operation
end PluginAnalysisPrewarmControllerSuite
