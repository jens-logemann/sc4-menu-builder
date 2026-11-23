package ch.jevans.sc4menu.config

import java.nio.file.{Files, Path}
import java.util.concurrent.{CountDownLatch, Delayed, FutureTask, ScheduledFuture, ScheduledThreadPoolExecutor, TimeUnit}
import java.util.concurrent.atomic.AtomicReference
import scala.collection.mutable.ArrayBuffer
import scala.jdk.CollectionConverters.*

class AppConfigControllerAuthoritySuite extends munit.FunSuite:
  private class ManualScheduler extends ScheduledThreadPoolExecutor(1):
    val jobs = ArrayBuffer.empty[Runnable]
    val futures = ArrayBuffer.empty[ScheduledFuture[?]]
    override def schedule(command: Runnable, delay: Long, unit: TimeUnit): ScheduledFuture[?] =
      val future = new FutureTask[Unit](() => (), ()) with ScheduledFuture[Unit]:
        override def getDelay(unit: TimeUnit): Long = 0L
        override def compareTo(other: Delayed): Int = 0
      jobs += command
      futures += future
      future

  private class Fixture(holdStage: Boolean = false, oldFailure: String = "", explicitFailure: Boolean = false):
    val root = Files.createTempDirectory("sc4-config-authority")
    val path = root.resolve("settings.properties")
    val initial = AppConfig.Default.copy(outputFolder = root.resolve("original"))
    val replacement = initial.copy(outputFolder = root.resolve("replacement"))
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val result = AtomicReference[Either[String, Unit]]()
    val timer = new ManualScheduler
    var changes = Vector.empty[AppConfig]
    var completions = Vector.empty[Either[String, Unit]]
    var attempts = Vector.empty[AppConfig]
    var thread: Thread = null
    @volatile var holdNext = true
    val controller = AppConfigAutosaveController(initial, scheduler = timer,
      onConfigChanged = c => changes :+= c,
      onSaveCompleted = r => completions :+= r,
      saveConfig = (c, commit) =>
        attempts :+= c
        val hold = holdNext
        if hold then holdNext = false
        def awaitRelease(): Unit =
          entered.countDown()
          require(release.await(5, TimeUnit.SECONDS), "Timed out releasing settings writer")
          if oldFailure == "throws" then throw java.io.IOException("old failure")
        if hold && !holdStage then awaitRelease()
        if hold && oldFailure == "left" then Left("old failure")
        else if explicitFailure && c == replacement then Left("explicit failure")
        else AppConfigStore.saveWithStore(c, path, commit) { (props, output) =>
          props.store(output, "controlled settings")
          if hold && holdStage then awaitRelease()
        })
    def start(): Unit =
      controller.updateUi(_.copy(mainDividerLocation = Some(411)))
      thread = new Thread(() => result.set(controller.flush()))
      thread.start()
      assert(entered.await(5, TimeUnit.SECONDS), "Writer never reached hold")
    def finish(): Unit =
      release.countDown()
      thread.join(5000)
      assert(!thread.isAlive, "Settings writer did not settle")
    def cleanup(): Unit =
      release.countDown()
      if thread != null then thread.join(5000)
      controller.close()
      val walk = Files.walk(root)
      try walk.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists(_))
      finally walk.close()

  for stage <- Vector(false, true) do
    test(s"explicit save retires old passive work before Store/rename admission (staged=$stage)") {
      val f = new Fixture(holdStage = stage)
      try
        f.start()
        assertEquals(f.controller.saveExplicit(f.replacement), Right(()))
        val before = Files.readAllBytes(f.path).toVector
        f.finish()
        assert(f.result.get().isLeft)
        assertEquals(Files.readAllBytes(f.path).toVector, before)
        assertEquals(AppConfigStore.load(f.path).config, f.replacement)
        assertEquals(f.controller.currentConfig, f.replacement)
        assertEquals(f.changes.size, 1, "Intermediate explicit persistence must remain silent to host")
        assertEquals(f.completions, Vector.empty, "Old passive completion must not report as current")
        assertEquals(f.controller.flush(), Right(()))
        assertEquals(f.attempts.size, 2)
      finally f.cleanup()
    }

  for failure <- Vector("left", "throws") do
    test(s"obsolete failed callback cannot dirty explicit clean baseline ($failure)") {
      val f = new Fixture(oldFailure = failure)
      try
        f.start()
        assertEquals(f.controller.saveExplicit(f.replacement), Right(()))
        f.finish()
        assertEquals(f.controller.flush(), Right(()))
        assertEquals(f.attempts.size, 2)
        assertEquals(f.controller.currentConfig, f.replacement)
        assertEquals(f.completions, Vector.empty)
      finally f.cleanup()
    }

  test("failed explicit save preserves unsaved active passive intent for retry") {
    val f = new Fixture(explicitFailure = true)
    try
      f.start()
      val unsaved = f.controller.currentConfig
      assertEquals(f.controller.saveExplicit(f.replacement), Left("explicit failure"))
      f.finish()
      assert(f.result.get().isLeft)
      assertEquals(f.controller.currentConfig, unsaved)
      assertEquals(f.controller.flush(), Right(()))
      assertEquals(AppConfigStore.load(f.path).config, unsaved)
    finally f.cleanup()
  }

  test("guarded migration rollback rejects both earlier passive and replaced roots") {
    val f = new Fixture()
    try
      f.start()
      assertEquals(f.controller.saveExplicit(f.replacement), Right(()))
      assertEquals(f.controller.saveExplicit(f.initial), Right(()))
      f.finish()
      assert(f.result.get().isLeft)
      assertEquals(AppConfigStore.load(f.path).config, f.initial)
      assertEquals(f.controller.currentConfig, f.initial)
    finally f.cleanup()
  }

  for failure <- Vector("", "left", "throws") do
    test(s"new update retains dirty/debounce when older callback settles ($failure)") {
      val f = new Fixture(oldFailure = failure)
      try
        f.start()
        val next = f.controller.updateUi(_.copy(mainDividerLocation = Some(622)))
        val nextTimer = f.timer.jobs.last
        f.finish()
        assert(f.result.get().isLeft)
        nextTimer.run()
        assertEquals(AppConfigStore.load(f.path).config, next)
        assertEquals(f.controller.currentConfig, next)
        assertEquals(f.controller.flush(), Right(()))
        assertEquals(f.attempts.size, 2)
      finally f.cleanup()
    }

  test("obsolete canceled timer cannot consume latest debounce or dirty intent") {
    val f = new Fixture()
    try
      f.holdNext = false
      f.controller.updateUi(_.copy(mainDividerLocation = Some(411)))
      val obsolete = f.timer.jobs.last
      val next = f.controller.updateUi(_.copy(mainDividerLocation = Some(622)))
      val latest = f.timer.jobs.last
      assert(f.timer.futures.head.isCancelled)
      obsolete.run() // Simulate canceled Runnable already dispatched by scheduler.
      assertEquals(f.attempts, Vector.empty)
      latest.run()
      assertEquals(AppConfigStore.load(f.path).config, next)
      latest.run()
      assertEquals(f.attempts.size, 1)
    finally f.cleanup()
  }

  test("no-op update retains pending timer authority") {
    val f = new Fixture()
    try
      f.holdNext = false
      val next = f.controller.updateUi(_.copy(mainDividerLocation = Some(411)))
      val timer = f.timer.jobs.last
      f.controller.update(identity)
      assertEquals(f.timer.jobs.size, 1)
      assert(!f.timer.futures.head.isCancelled)
      timer.run()
      assertEquals(AppConfigStore.load(f.path).config, next)
    finally f.cleanup()
  }

  test("close flushes newest dirty config and retires held passive writer") {
    val f = new Fixture()
    try
      f.start()
      val latest = f.controller.updateUi(_.copy(mainDividerLocation = Some(622)))
      f.controller.close()
      f.finish()
      assert(f.result.get().isLeft)
      assertEquals(AppConfigStore.load(f.path).config, latest)
      assertEquals(f.controller.update(_ => f.replacement), latest)
      assert(f.controller.saveExplicit(f.replacement).isLeft)
      f.timer.jobs.foreach(_.run())
      assertEquals(f.attempts.size, 2)
      assert(f.timer.isShutdown)
    finally f.cleanup()
  }

  for writerFailure <- Vector("left", "throws") do
    test(s"guarded commit receipt preserves success after writer error ($writerFailure)") {
      var changes = 0
      val controller = AppConfigAutosaveController(AppConfig.Default, debounceMillis = 60000L,
        saveConfig = (_, commit) =>
          require(commit(() => ()))
          if writerFailure == "throws" then throw java.io.IOException("after commit")
          else Left("after commit"),
        onConfigChanged = _ => changes += 1)
      try
        val next = AppConfig.Default.copy(outputFolder = Path.of("new-output"))
        assertEquals(controller.saveExplicit(next), Right(()))
        assertEquals(controller.currentConfig, next)
        assertEquals(controller.flush(), Right(()))
        assertEquals(changes, 0)
      finally controller.close()
    }

  test("completion observer can update and throw without losing new dirty intent") {
    val timer = new ManualScheduler
    var controller: AppConfigAutosaveController = null
    var saved = Vector.empty[AppConfig]
    var observations = 0
    controller = AppConfigAutosaveController(AppConfig.Default, scheduler = timer,
      saveConfig = (c, commit) => if commit(() => saved :+= c) then Right(()) else Left("stale"),
      onSaveCompleted = _ =>
        observations += 1
        if observations == 1 then
          controller.updateUi(_.copy(mainDividerLocation = Some(622)))
          throw java.io.IOException("observer failure"))
    try
      controller.updateUi(_.copy(mainDividerLocation = Some(411)))
      assertEquals(controller.flush(), Right(()))
      assertEquals(controller.flush(), Right(()))
      assertEquals(saved.map(_.ui.mainDividerLocation), Vector(Some(411), Some(622)))
    finally controller.close()
  }

  test("close reports failure after retirement and observer cannot reopen intent") {
    val timer = new ManualScheduler
    var controller: AppConfigAutosaveController = null
    var reports = Vector.empty[Either[String, Unit]]
    var rejectedAfterClose = false
    controller = AppConfigAutosaveController(AppConfig.Default, scheduler = timer,
      saveConfig = (_, _) => throw java.io.IOException("close failure"),
      onSaveCompleted = r =>
        reports :+= r
        rejectedAfterClose = controller.saveExplicit(AppConfig.Default).isLeft
        controller.close()
        throw java.io.IOException("observer failure"))
    controller.updateUi(_.copy(mainDividerLocation = Some(411)))
    controller.close()
    assertEquals(reports.size, 1)
    assert(reports.head.left.exists(_.contains("close failure")))
    assert(rejectedAfterClose)
    assert(timer.isShutdown)
  }

  test("clean explicit failure preserves the prior baseline without inventing dirty intent") {
    val f = new Fixture(explicitFailure = true)
    try
      f.holdNext = false
      assertEquals(f.controller.saveExplicit(f.replacement), Left("explicit failure"))
      assertEquals(f.controller.currentConfig, f.initial)
      assertEquals(f.controller.flush(), Right(()))
      assertEquals(f.attempts.size, 1)
      assert(!Files.exists(f.path))
    finally f.cleanup()
  }

  test("new update during explicit serialization vetoes replacement and preserves new preferences") {
    val f = new Fixture()
    try
      f.thread = new Thread(() => f.result.set(f.controller.saveExplicit(f.replacement)))
      f.thread.start()
      assert(f.entered.await(5, TimeUnit.SECONDS))
      val next = f.controller.updateUi(_.copy(mainDividerLocation = Some(622)))
      f.finish()
      assert(f.result.get().isLeft)
      assertEquals(f.controller.flush(), Right(()))
      assertEquals(AppConfigStore.load(f.path).config, next)
      assertEquals(f.controller.currentConfig, next)
    finally f.cleanup()
  }

  test("close retires an uncommitted explicit save without publishing its new root") {
    val f = new Fixture()
    try
      f.thread = new Thread(() => f.result.set(f.controller.saveExplicit(f.replacement)))
      f.thread.start()
      assert(f.entered.await(5, TimeUnit.SECONDS))
      f.controller.close()
      f.finish()
      assert(f.result.get().isLeft)
      assertEquals(AppConfigStore.load(f.path).config, f.initial)
      assertEquals(f.controller.currentConfig, f.initial)
    finally f.cleanup()
  }

  test("rejected scheduler admission preserves dirty preferences for explicit flush") {
    val timer = new ManualScheduler:
      override def schedule(command: Runnable, delay: Long, unit: TimeUnit): ScheduledFuture[?] =
        throw new java.util.concurrent.RejectedExecutionException("scheduler unavailable")
    var saved = Vector.empty[AppConfig]
    var changed = Vector.empty[AppConfig]
    var reported = Vector.empty[Either[String, Unit]]
    val controller = AppConfigAutosaveController(AppConfig.Default, scheduler = timer,
      saveConfig = (c, commit) => if commit(() => saved :+= c) then Right(()) else Left("stale"),
      onConfigChanged = c => changed :+= c,
      onSaveCompleted = r => reported :+= r)
    try
      val next = controller.updateUi(_.copy(mainDividerLocation = Some(622)))
      assertEquals(changed, Vector(next))
      assert(reported.head.left.exists(_.contains("scheduler unavailable")))
      assertEquals(controller.flush(), Right(()))
      assertEquals(saved.map(_.ui.mainDividerLocation), Vector(Some(622)))
    finally controller.close()
  }
