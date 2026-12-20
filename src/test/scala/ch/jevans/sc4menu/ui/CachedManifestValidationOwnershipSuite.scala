package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.*
import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, TgiIndex}
import ch.jevans.sc4menu.menu.*
import ch.jevans.sc4menu.scan.{PluginScanResult, PluginScanSource}
import ch.jevans.sc4menu.testing.PluginScannerForTest
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginMenuMetadataAnalysis, PluginMenuMetadataSource}
import java.nio.file.{Files, Path}
import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}
import java.util.logging.{Handler, Level, LogRecord, Logger}
import javax.swing.{SwingUtilities, SwingWorker}
import scala.concurrent.duration.Duration
import scala.jdk.CollectionConverters.*

class CachedManifestValidationOwnershipSuite extends munit.FunSuite:
  test("queued validation cannot replace newer real manifest bytes") {
    withFixture { f =>
      val queued = CountDownLatch(1)
      var work: SwingWorker[?, String] = null
      val owner = f.controller(Some(value => { work = value; queued.countDown() }))
      try
        SwingDispatch.onEdtAndWait {
          owner.startIfNeeded(f.value, 1L)
          assertEquals(owner.state, CachedPluginManifestValidationState.Pending, s"messages=${f.messages}")
        }
        assert(queued.await(5, TimeUnit.SECONDS), "Validation was not dispatched")
        val transient = f.plugins.resolve("newer.dat")
        Files.write(transient, Array[Byte](1))
        val newer = PluginScannerForTest.scanLike(f.plugins)
        assertEquals(f.cache.save(f.plugins, true, newer.files, newer.directories), Right(()))
        val bytes = Files.readAllBytes(f.path).toVector
        Files.delete(transient)
        work.execute()
        await(f.finished)
        assertEquals(Files.readAllBytes(f.path).toVector, bytes)
        assert(f.messages.exists(_.contains("superseded")))
      finally SwingDispatch.onEdtAndWait(owner.cancel())
    }
  }

  test("yield cannot queue a retry while cancelled Future still has physical IO") {
    withFixture { f =>
      val entered = CountDownLatch(1)
      val interrupted = CountDownLatch(1)
      val release = CountDownLatch(1)
      val retry = CountDownLatch(1)
      val dispatches = AtomicInteger(0)
      var physical: Thread = null
      var retryWork: SwingWorker[?, String] = null
      f.logger.addHandler(new Handler:
        override def publish(record: LogRecord): Unit =
          if record.getMessage.startsWith("Cached Plugins manifest fast validation") && entered.getCount > 0 then
            entered.countDown()
            try release.await()
            catch
              case _: InterruptedException =>
                interrupted.countDown()
                require(release.await(5, TimeUnit.SECONDS))
        override def flush(): Unit = ()
        override def close(): Unit = ()
      )
      val owner = f.controller(Some(value =>
        if dispatches.incrementAndGet() == 1 then
          physical = Thread(() => value.run(), "validation-physical-fixture")
          physical.start()
        else
          retryWork = value
          retry.countDown()
      ))
      try
        SwingDispatch.onEdtAndWait(owner.startIfNeeded(f.value, 1L))
        await(entered)
        SwingDispatch.onEdtAndWait(owner.yieldToForegroundWork("test foreground"))
        await(interrupted)
        assert(!retry.await(300, TimeUnit.MILLISECONDS), "Retry admitted before cancelled physical work exited")
        SwingDispatch.onEdtAndWait(assert(!owner.isIdle))
        val newerFile = f.plugins.resolve("newer-during-yield.dat")
        Files.write(newerFile, Array[Byte](1))
        val newer = PluginScannerForTest.scanLike(f.plugins)
        assertEquals(f.cache.save(f.plugins, true, newer.files, newer.directories), Right(()))
        val newerBytes = Files.readAllBytes(f.path).toVector
        Files.delete(newerFile)
        release.countDown()
        await(retry)
        retryWork.execute()
        await(f.finished)
        assertEquals(Files.readAllBytes(f.path).toVector, newerBytes)
        assert(f.messages.exists(_.contains("superseded")))
      finally
        release.countDown()
        SwingDispatch.onEdtAndWait(owner.cancel())
        if physical != null then
          physical.join(5000)
          assert(!physical.isAlive)
    }
  }

  test("permanent queued cancellation prevents late dispatch from writing") {
    withFixture { f =>
      val queued = CountDownLatch(1)
      var work: SwingWorker[?, String] = null
      val owner = f.controller(Some(value => { work = value; queued.countDown() }))
      SwingDispatch.onEdtAndWait(owner.startIfNeeded(f.value, 1L))
      await(queued)
      SwingDispatch.onEdtAndWait {
        owner.cancel()
        f.runPhysical(work)
      }
      awaitIdle(owner)
      assert(!Files.exists(f.path))
      assert(f.messages.isEmpty)
      SwingDispatch.onEdtAndWait(assertEquals(owner.state, CachedPluginManifestValidationState.NotRequired))
    }
  }

  test("workspace reset retains physical exclusion before replacement validation starts") {
    withFixture { f =>
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val replacementQueued = CountDownLatch(1)
      val calls = AtomicInteger(0)
      val dispatches = AtomicInteger(0)
      val operations = new CachedPluginManifestValidationOperations:
        override def run(value: MenuBuilderSnapshot, cache: PluginManifestCache, writer: PluginManifestSaveWriter,
            logger: Logger, progress: String => Unit, cancel: () => Unit): CachedPluginManifestValidationResult =
          if calls.incrementAndGet() == 1 then
            entered.countDown()
            awaitIgnoringInterrupt(release)
          super.run(value, cache, writer, logger, progress, cancel)
      val owner = f.controller(Some(work =>
        if dispatches.incrementAndGet() > 1 then replacementQueued.countDown()
        f.runPhysical(work)
      ), operations)
      try
        SwingDispatch.onEdtAndWait(owner.startIfNeeded(f.value, 1L))
        await(entered)
        SwingDispatch.onEdtAndWait {
          owner.reset()
          f.generation = 2L
          owner.startIfNeeded(f.value, 2L)
          assert(!owner.isIdle)
        }
        assert(!replacementQueued.await(200, TimeUnit.MILLISECONDS), "Replacement overlaps old physical validation")
        release.countDown()
        await(replacementQueued)
        await(f.finished)
        awaitIdle(owner)
        assertEquals(calls.get(), 2)
        assertEquals(f.messages.size, 1)
        SwingDispatch.onEdtAndWait(assertEquals(owner.state, CachedPluginManifestValidationState.Verified))
      finally
        release.countDown()
        SwingDispatch.onEdtAndWait(owner.cancel())
    }
  }

  test("yield after terminal staging preserves committed result and never starts another writer") {
    withFixture { f =>
      val staged = CountDownLatch(1)
      val release = CountDownLatch(1)
      val calls = AtomicInteger(0)
      val operations = new CachedPluginManifestValidationOperations:
        override def run(value: MenuBuilderSnapshot, cache: PluginManifestCache, writer: PluginManifestSaveWriter,
            logger: Logger, progress: String => Unit, cancel: () => Unit): CachedPluginManifestValidationResult =
          calls.incrementAndGet()
          val scan = PluginScannerForTest.scanLike(f.plugins)
          val result = writer.saveInventory(scan.files, scan.directories, afterStaging = _ =>
            staged.countDown()
            awaitIgnoringInterrupt(release)
          )
          CachedPluginManifestValidationResult(scan, true, Some(result.toEither), None, false)
      val owner = f.controller(Some(f.runPhysical), operations)
      try
        SwingDispatch.onEdtAndWait(owner.startIfNeeded(f.value, 1L))
        await(staged)
        SwingDispatch.onEdtAndWait {
          owner.yieldToForegroundWork("terminal test")
          assert(!owner.isIdle)
        }
        release.countDown()
        await(f.finished)
        awaitIdle(owner)
        assertEquals(calls.get(), 1)
        assertEquals(f.messages.size, 1)
        assert(f.cache.load(f.plugins, true).result.nonEmpty)
        SwingDispatch.onEdtAndWait(assertEquals(owner.state, CachedPluginManifestValidationState.Verified))
      finally
        release.countDown()
        SwingDispatch.onEdtAndWait(owner.cancel())
    }
  }

  for route <- Vector("cancel", "progress", "canStart", "logger") do
    test(s"$route observer replacement retains only the new request and timer") {
      withFixture { f =>
        val once = AtomicBoolean(false)
        val queued = CountDownLatch(1)
        val dispatches = AtomicInteger(0)
        var work: SwingWorker[?, String] = null
        var owner: CachedPluginManifestValidationController = null
        def replace(): Unit =
          if once.compareAndSet(false, true) then
            f.generation = 2L
            owner.startIfNeeded(f.value, 2L)
        route match
          case "cancel" => f.cancelHook = () => replace()
          case "progress" => f.progressHook = _ => replace()
          case "canStart" => f.canStartHook = () => { replace(); true }
          case "logger" => f.logger.addHandler(new Handler:
            override def publish(record: LogRecord): Unit =
              if record.getMessage.startsWith("Starting Cached Plugins") then replace()
            override def flush(): Unit = ()
            override def close(): Unit = ()
          )
        owner = f.controller(Some(value => { work = value; dispatches.incrementAndGet(); queued.countDown() }))
        try
          SwingDispatch.onEdtAndWait(owner.startIfNeeded(f.value, 1L))
          await(queued)
          SwingDispatch.onEdtAndWait(f.runPhysical(work))
          await(f.finished)
          awaitIdle(owner)
          assertEquals(dispatches.get(), 1)
          assertEquals(f.messages.size, 1)
          SwingDispatch.onEdtAndWait(assertEquals(owner.state, CachedPluginManifestValidationState.Verified))
        finally SwingDispatch.onEdtAndWait(owner.cancel())
      }
    }

  test("finish observer starts a replacement without old cleanup erasing its timer") {
    withFixture { f =>
      val dispatches = AtomicInteger(0)
      val completed = CountDownLatch(1)
      var owner: CachedPluginManifestValidationController = null
      f.finishHook = _ =>
        if f.messages.size == 1 then
          f.generation = 2L
          owner.startIfNeeded(f.value, 2L)
          require(owner.state == CachedPluginManifestValidationState.Pending)
        else completed.countDown()
      owner = f.controller(Some(work => { dispatches.incrementAndGet(); f.runPhysical(work) }))
      try
        SwingDispatch.onEdtAndWait(owner.startIfNeeded(f.value, 1L))
        await(completed)
        awaitIdle(owner)
        assertEquals(dispatches.get(), 2)
        assertEquals(f.messages.size, 2)
      finally SwingDispatch.onEdtAndWait(owner.cancel())
    }
  }

  test("throwing initial progress retires its prepared authority and reports failure") {
    withFixture { f =>
      val paths = PluginManifestAdmissionTestProbe.retainedProfiles
      f.progressHook = _ => throw IllegalStateException("progress failed")
      val owner = f.controller(Some(_ => fail("Dispatch after failed progress")))
      SwingDispatch.onEdtAndWait {
        owner.startIfNeeded(f.value, 1L)
        assert(owner.isIdle)
        assertEquals(owner.state, CachedPluginManifestValidationState.Failed)
      }
      assertEquals(PluginManifestAdmissionTestProbe.retainedProfiles, paths)
      assert(f.messages.exists(_.contains("progress failed")))
    }
  }

  test("throwing cancel observer releases a not-yet-adopted prepared request") {
    withFixture { f =>
      val paths = PluginManifestAdmissionTestProbe.retainedProfiles
      f.cancelHook = () => throw IllegalStateException("cancel failed")
      val owner = f.controller(Some(_ => fail("Dispatch after failed cancel")))
      SwingDispatch.onEdtAndWait {
        intercept[IllegalStateException](owner.startIfNeeded(f.value, 1L))
        assert(owner.isIdle)
      }
      assertEquals(PluginManifestAdmissionTestProbe.retainedProfiles, paths)
      assert(!Files.exists(f.path))
    }
  }

  test("terminal diagnostic failure still finishes a successfully published validation") {
    withFixture { f =>
      val logged = CountDownLatch(1)
      f.logger.addHandler(new Handler:
        override def publish(record: LogRecord): Unit =
          if record.getMessage.startsWith("Cached Plugins manifest verified") then
            logged.countDown()
            throw IllegalStateException("terminal logger failed")
        override def flush(): Unit = ()
        override def close(): Unit = ()
      )
      val owner = f.controller(Some(f.runPhysical))
      // The logger failure is meant to escape to the event thread. Capture it so it is asserted, not printed.
      val uncaught = ConcurrentLinkedQueue[Throwable]()
      val previousHandler = Thread.getDefaultUncaughtExceptionHandler
      Thread.setDefaultUncaughtExceptionHandler((_, error) => uncaught.add(error))
      try
        SwingDispatch.onEdtAndWait(owner.startIfNeeded(f.value, 1L))
        await(logged)
        await(f.finished)
        awaitIdle(owner)
        assertEquals(uncaught.asScala.toVector.map(_.toString),
          Vector("java.lang.IllegalStateException: terminal logger failed"))
        assertEquals(f.messages.size, 1)
        assert(f.cache.load(f.plugins, true).result.nonEmpty)
        SwingDispatch.onEdtAndWait(require(owner.state == CachedPluginManifestValidationState.Verified))
      finally
        try SwingDispatch.onEdtAndWait(owner.cancel())
        finally Thread.setDefaultUncaughtExceptionHandler(previousHandler)
    }
  }

  for error <- Vector[Throwable](InterruptedException("physical interruption"), AssertionError("physical failure")) do
    test(s"physical ${error.getClass.getSimpleName} retains a failed completion") {
      withFixture { f =>
        val operations = new CachedPluginManifestValidationOperations:
          override def run(value: MenuBuilderSnapshot, cache: PluginManifestCache, writer: PluginManifestSaveWriter,
              logger: Logger, progress: String => Unit, cancel: () => Unit): CachedPluginManifestValidationResult =
            throw error
        val owner = f.controller(Some(f.runPhysical), operations)
        try
          SwingDispatch.onEdtAndWait(owner.startIfNeeded(f.value, 1L))
          await(f.finished)
          awaitIdle(owner)
          assert(f.messages.exists(_.contains(error.getMessage)))
          assert(!Files.exists(f.path))
          SwingDispatch.onEdtAndWait(require(owner.state == CachedPluginManifestValidationState.Failed))
        finally SwingDispatch.onEdtAndWait(owner.cancel())
      }
    }

  test("dispatch rejection releases queued physical ownership and reports failure") {
    withFixture { f =>
      val owner = f.controller(Some(_ => throw IllegalStateException("dispatch rejected")))
      try
        SwingDispatch.onEdtAndWait(owner.startIfNeeded(f.value, 1L))
        await(f.finished)
        awaitIdle(owner)
        assert(f.messages.exists(_.contains("dispatch rejected")))
        assert(!Files.exists(f.path))
        SwingDispatch.onEdtAndWait(require(owner.state == CachedPluginManifestValidationState.Failed))
      finally SwingDispatch.onEdtAndWait(owner.cancel())
    }
  }

  private def awaitIgnoringInterrupt(latch: CountDownLatch): Unit =
    try require(latch.await(5, TimeUnit.SECONDS))
    catch case _: InterruptedException => require(latch.await(5, TimeUnit.SECONDS))

  private def awaitIdle(owner: CachedPluginManifestValidationController): Unit =
    val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(5)
    var idle = false
    while !idle && System.nanoTime() < deadline do
      SwingDispatch.onEdtAndWait { idle = owner.isIdle }
      if !idle then Thread.sleep(10)
    assert(idle, "Validation physical owner did not settle")

  private final class Fixture:
    val root = Files.createTempDirectory("sc4-cached-validation-owner")
    val plugins = Files.createDirectory(root.resolve("Plugins"))
    val cache = PluginManifestCache(root.resolve("cache"))
    val path = cache.pathFor(plugins, true)
    val value = minimalSnapshot(AppConfig.Default.copy(pluginsFolder = plugins, includeDisabledFiles = true))
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    logger.setLevel(Level.ALL)
    val finished = CountDownLatch(1)
    var current = value
    var generation = 1L
    var progressHook: String => Unit = _ => ()
    var finishHook: Option[String] => Unit = _ => ()
    var cancelHook: () => Unit = () => ()
    var canStartHook: () => Boolean = () => true
    var threads = Vector.empty[Thread]
    def runPhysical(work: SwingWorker[?, String]): Unit =
      val thread = Thread(() => work.run(), "validation-owned-fixture")
      threads :+= thread
      thread.start()
    var messages = Vector.empty[String]
    def controller(execute: Option[SwingWorker[?, String] => Unit],
        operations: CachedPluginManifestValidationOperations = CachedPluginManifestValidationOperations.Default): CachedPluginManifestValidationController =
      CachedPluginManifestValidationController(logger,
        () => { require(SwingUtilities.isEventDispatchThread); Some(current) },
        () => { require(SwingUtilities.isEventDispatchThread); generation }, (a, b) => a eq b,
        () => canStartHook(), message => progressHook(message), message =>
          messages ++= message
          try finishHook(message)
          finally finished.countDown()
        , () => cancelHook(), validationDelayMillis = 0, retryDelayMillis = 0, manifestCache = cache,
        execute = execute, operations = operations)

  private def withFixture(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally
      f.threads.foreach(_.join(5000))
      assert(f.threads.forall(!_.isAlive), "Owned validation thread remains running")
      val stream = Files.walk(f.root)
      try stream.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
      finally stream.close()

  private def minimalSnapshot(config: AppConfig): MenuBuilderSnapshot =
    val scan = PluginScanResult(Vector.empty, Vector.empty)
    val cached = scan.copy(source = PluginScanSource.CachedManifest)
    val dbpf = DbpfPackageIndexResult(Vector.empty, Vector.empty)
    val metadata = PluginMenuMetadataAnalysis(dbpf, TgiIndex.Empty, Vector.empty, dbpf, TgiIndex.Empty,
      Vector.empty, FloraCycleIndex.Empty, PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
      PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0), Vector.empty, Duration.Zero)
    MenuBuilderSnapshot(config, scan, scan, dbpf, CoreMenuIconResolution(Map.empty, Map.empty, Vector.empty), cached,
      PluginMenuMetadataSource.eager(metadata), dbpf, TgiIndex.Empty, Vector.empty,
      ButtonResourceResolution(Vector.empty, Vector.empty), ButtonIconResolution(Vector.empty, Vector.empty),
      MenuAssignmentIndex.Empty, None, MenuTopology.fromFacts(Vector.empty), Duration.Zero)

  private def await(latch: CountDownLatch): Unit = assert(latch.await(5, TimeUnit.SECONDS), "Validation checkpoint timed out")
