package ch.jevans.sc4menu.config

import java.nio.file.Files
import java.util.concurrent.{CountDownLatch, TimeUnit, ConcurrentLinkedQueue, ScheduledThreadPoolExecutor}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}
import scala.jdk.CollectionConverters.*
import javax.swing.SwingUtilities

class AppConfigTransitionSuite extends munit.FunSuite:
  private class Fixture(rejectScheduling: Boolean = false):
    val root = Files.createTempDirectory("sc4-config-transition")
    val path = root.resolve("settings.properties")
    val original = AppConfig.Default.copy(outputFolder = root.resolve("original"))
    val target = original.copy(outputFolder = root.resolve("target"))
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val holdNext = AtomicBoolean(false)
    val failOriginal = AtomicBoolean(false)
    val completions = new ConcurrentLinkedQueue[Either[String, Unit]]
    val changes = new ConcurrentLinkedQueue[AppConfig]
    val writesOnEdt = new ConcurrentLinkedQueue[Boolean]
    val result = AtomicReference[Either[String, Unit]]()
    var thread: Thread = null
    val scheduler = new ScheduledThreadPoolExecutor(1):
      override def execute(command: Runnable): Unit =
        if rejectScheduling then throw new java.util.concurrent.RejectedExecutionException("scheduler rejected")
        else super.execute(command)
    assertEquals(AppConfigStore.save(original, path), Right(()))
    val controller = AppConfigAutosaveController(original, debounceMillis = 60000L, scheduler = scheduler,
      onConfigChanged = c => { changes.add(c); () }, onSaveCompleted = r => { completions.add(r); () },
      saveConfig = (c, gate) =>
        writesOnEdt.add(SwingUtilities.isEventDispatchThread)
        if failOriginal.get() && c.outputFolder == original.outputFolder then Left("rollback failure")
        else
          val hold = holdNext.getAndSet(false)
          AppConfigStore.saveWithStore(c, path, gate) { (props, out) =>
            props.store(out, "held settings")
            if hold then
              entered.countDown()
              require(release.await(5, TimeUnit.SECONDS))
          })
    def startHeld(action: () => Either[String, Unit]): Unit =
      holdNext.set(true)
      thread = new Thread(() => result.set(action()))
      thread.start()
      assert(entered.await(5, TimeUnit.SECONDS))
    def finishHeld(): Unit =
      release.countDown()
      thread.join(5000)
      assert(!thread.isAlive)
    def cleanup(): Unit =
      release.countDown()
      if thread != null then thread.join(5000)
      failOriginal.set(false)
      controller.close()
      val walk = Files.walk(root)
      try walk.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists(_))
      finally walk.close()
  private def fixture(rejectScheduling: Boolean = false)(action: Fixture => Unit): Unit =
    val f = new Fixture(rejectScheduling)
    try action(f)
    finally f.cleanup()

  test("begin retires held passive stage before transition commit") {
    fixture() { f =>
      f.controller.updateUi(_.copy(mainDividerLocation = Some(411)))
      f.startHeld(() => f.controller.flush())
      val desired = f.controller.currentConfig.copy(outputFolder = f.target.outputFolder)
      val lease = f.controller.beginTransition(desired).toOption.get
      try
        assertEquals(lease.save(desired), Right(()))
        val bytes = Files.readAllBytes(f.path).toVector
        f.finishHeld()
        assert(f.result.get().isLeft)
        assertEquals(Files.readAllBytes(f.path).toVector, bytes)
        assertEquals(lease.complete(desired), Right(desired))
        assertEquals(f.controller.flush(), Right(()))
        assertEquals(AppConfigStore.load(f.path).config, desired)
      finally lease.close()
    }
  }

  test("deferred preference updates cannot revoke held transition save or publish its root") {
    fixture() { f =>
      val lease = f.controller.beginTransition(f.target).toOption.get
      try
        f.startHeld(() => lease.save(f.target))
        val deferred = f.controller.updateUi(_.copy(mainDividerLocation = Some(622)))
        assertEquals(deferred.outputFolder, f.original.outputFolder)
        assert(f.changes.isEmpty)
        assert(f.controller.flush().isLeft)
        f.finishHeld()
        assertEquals(f.result.get(), Right(()))
        assertEquals(AppConfigStore.load(f.path).config, f.target, "Keep the actual captured commit separate from desired prefs")
        val finalConfig = f.target.copy(ui = deferred.ui)
        assertEquals(lease.complete(f.target), Right(finalConfig))
        assertEquals(f.controller.flush(), Right(()))
        assertEquals(AppConfigStore.load(f.path).config, finalConfig)
        assert(f.changes.isEmpty, "Final host adoption remains the caller's responsibility")
      finally lease.close()
    }
  }

  test("unrelated save/workspace paths reject or remain inert during transition") {
    fixture() { f =>
      val lease = f.controller.beginTransition(f.target).toOption.get
      try
        assert(f.controller.beginTransition(f.target).isLeft)
        assert(f.controller.saveExplicit(f.target).isLeft)
        assert(f.controller.flush().isLeft)
        assertEquals(f.controller.currentConfig, f.original)
        assertEquals(f.controller.update(_.copy(outputFolder = f.root.resolve("foreign"))), f.original)
        assertEquals(f.controller.update(_.copy(localeDatFile = Some(f.root.resolve("foreign.dat")))), f.original)
        assert(lease.save(f.target.copy(outputFolder = f.root.resolve("foreign"))).isLeft)
        assert(lease.save(f.target.copy(uiLanguageTag = "de")).isLeft)
        assertEquals(AppConfigStore.load(f.path).config, f.original)
      finally lease.close()
    }
  }

  test("workspace-only transition rejects intentional preference payload changes") {
    fixture() { f =>
      assert(f.controller.beginTransition(f.target.copy(uiLanguageTag = "de")).isLeft)
      assertEquals(f.controller.updateUi(_.copy(mainDividerLocation = Some(622))).ui.mainDividerLocation, Some(622))
      assertEquals(f.changes.size(), 1)
    }
  }

  test("concurrent lease save and explicit settlement reject while serialization remains active") {
    fixture() { f =>
      val lease = f.controller.beginTransition(f.target).toOption.get
      try
        f.startHeld(() => lease.save(f.target))
        assert(lease.save(f.original).isLeft)
        assert(lease.complete(f.target).isLeft)
        assert(f.controller.beginTransition(f.target).isLeft)
        f.finishHeld()
        assertEquals(f.result.get(), Right(()))
        assertEquals(lease.complete(f.target), Right(f.target))
      finally lease.close()
    }
  }

  test("rollback merges deferred preferences and keeps actual committed baseline") {
    fixture() { f =>
      val lease = f.controller.beginTransition(f.target).toOption.get
      try
        assertEquals(lease.save(f.target), Right(()))
        f.controller.updateUi(_.copy(mainDividerLocation = Some(622)))
        assertEquals(lease.save(f.original), Right(()))
        val expected = f.original.copy(ui = f.original.ui.copy(mainDividerLocation = Some(622)))
        assertEquals(lease.complete(f.original), Right(expected))
        assertEquals(AppConfigStore.load(f.path).config, expected)
        val before = f.writesOnEdt.size()
        assertEquals(f.controller.flush(), Right(()))
        assertEquals(f.writesOnEdt.size(), before, "Successful matching rollback leaves a clean baseline")
      finally lease.close()
    }
  }

  test("failed rollback retains original desired root and preferences for later repair") {
    fixture() { f =>
      val lease = f.controller.beginTransition(f.target).toOption.get
      try
        assertEquals(lease.save(f.target), Right(()))
        f.controller.updateUi(_.copy(mainDividerLocation = Some(622)))
        f.failOriginal.set(true)
        assertEquals(lease.save(f.original), Left("rollback failure"))
        val desired = f.original.copy(ui = f.original.ui.copy(mainDividerLocation = Some(622)))
        assertEquals(lease.complete(f.original), Right(desired))
        assertEquals(AppConfigStore.load(f.path).config, f.target, "Do not invent physical disk restoration")
        f.failOriginal.set(false)
        assertEquals(f.controller.flush(), Right(()))
        assertEquals(AppConfigStore.load(f.path).config, desired)
      finally lease.close()
    }
  }

  for restore <- Vector(false, true); reject <- Vector(false, true) do
    test(s"close during held transition waits for final target/rollback and flushes off EDT ($restore,$reject)") {
      fixture(reject) { f =>
        val lease = f.controller.beginTransition(f.target).toOption.get
        val closed = CountDownLatch(1)
        var callbackSawShutdown = false
        var callbackSawBaseline: AppConfig = null
        try
          if restore then assertEquals(lease.save(f.target), Right(()))
          f.startHeld(() => lease.save(if restore then f.original else f.target))
          val before = f.writesOnEdt.size()
          f.controller.updateUi(_.copy(mainDividerLocation = Some(622)))
          SwingUtilities.invokeAndWait(() => f.controller.closeWhenSettled(() =>
            callbackSawShutdown = f.scheduler.isShutdown
            callbackSawBaseline = AppConfigStore.load(f.path).config
            closed.countDown()))
          assertEquals(closed.getCount, 1L)
          assertEquals(f.writesOnEdt.size(), before, "Close must not start a competing old-root save")
          f.finishHeld()
          assertEquals(f.result.get(), Right(()))
          val baseline = if restore then f.original else f.target
          val desired = baseline.copy(ui = baseline.ui.copy(mainDividerLocation = Some(622)))
          val completion = AtomicReference[Either[String, AppConfig]]()
          SwingUtilities.invokeAndWait(() => completion.set(lease.complete(baseline)))
          assertEquals(completion.get(), Right(desired))
          assert(closed.await(5, TimeUnit.SECONDS))
          assert(callbackSawShutdown)
          assertEquals(callbackSawBaseline, desired)
          assert(f.writesOnEdt.asScala.forall(!_))
          assertEquals(f.controller.updateUi(_.copy(mainDividerLocation = Some(733))), desired)
        finally lease.close()
      }
    }

  test("repeated and throwing close callbacks do not reopen settled controller") {
    fixture() { f =>
      val lease = f.controller.beginTransition(f.target).toOption.get
      val done = CountDownLatch(1)
      var callbacks = 0
      f.controller.closeWhenSettled(() => { callbacks += 1; throw java.io.IOException("observer") })
      f.controller.closeWhenSettled(() => { callbacks += 1; done.countDown() })
      assertEquals(lease.complete(f.original), Right(f.original))
      assert(done.await(5, TimeUnit.SECONDS))
      assertEquals(callbacks, 2)
      f.controller.closeWhenSettled(() => callbacks += 1)
      assertEquals(callbacks, 3)
      assert(lease.save(f.target).isLeft)
      assert(lease.complete(f.target).isLeft)
      lease.close()
    }
  }

  test("abandoning a held transition rejects late commit and preserves dirty original preferences") {
    fixture() { f =>
      val lease = f.controller.beginTransition(f.target).toOption.get
      f.startHeld(() => lease.save(f.target))
      f.controller.updateUi(_.copy(mainDividerLocation = Some(622)))
      lease.close()
      f.finishHeld()
      assert(f.result.get().isLeft)
      val desired = f.original.copy(ui = f.original.ui.copy(mainDividerLocation = Some(622)))
      assertEquals(f.controller.currentConfig, desired)
      assertEquals(f.controller.flush(), Right(()))
      assertEquals(AppConfigStore.load(f.path).config, desired)
      val nextLease = f.controller.beginTransition(desired.copy(outputFolder = f.target.outputFolder)).toOption.get
      try
        assert(lease.complete(f.target).isLeft)
        assert(lease.save(f.target).isLeft)
        assert(f.controller.beginTransition(f.target).isLeft)
      finally nextLease.close()
    }
  }

  test("metadata adoption runs outside monitor but freezes transition until release and close") {
    fixture() { f =>
      val lease = f.controller.beginTransition(f.target).toOption.get
      assertEquals(lease.save(f.target), Right(()))
      val closed = CountDownLatch(1)
      val observed = new AtomicBoolean(false)
      var adopting = false
      val result = lease.completeBeforeRelease(f.target) { desired =>
        adopting = true
        val readFinished = CountDownLatch(1)
        val reader = new Thread(() => { f.controller.currentConfig; readFinished.countDown() })
        reader.start()
        assert(readFinished.await(5, TimeUnit.SECONDS), "Metadata callback must not hold controller monitor")
        reader.join(5000)
        assert(f.controller.saveExplicit(f.target).isLeft)
        assert(lease.save(f.original).isLeft)
        assert(lease.complete(f.original).isLeft)
        lease.close()
        var transformed = false
        assertEquals(f.controller.updateUi { ui => transformed = true; ui.copy(mainDividerLocation = Some(998)) }, desired)
        assert(!transformed)
        f.controller.closeWhenSettled(() => { observed.set(!adopting); closed.countDown() })
        assertEquals(closed.getCount, 1L)
        adopting = false
      }
      assertEquals(result, Right(f.target))
      assert(closed.await(5, TimeUnit.SECONDS))
      assert(observed.get())
    }
  }

  test("throwing metadata adoption still retires transition without undoing committed settings") {
    fixture() { f =>
      val lease = f.controller.beginTransition(f.target).toOption.get
      assertEquals(lease.save(f.target), Right(()))
      assert(lease.completeBeforeRelease(f.target)(_ => throw java.io.IOException("adoption failed")).isLeft)
      assertEquals(f.controller.currentConfig, f.target)
      assertEquals(AppConfigStore.load(f.path).config, f.target)
      assertEquals(f.controller.flush(), Right(()))
      val next = f.controller.beginTransition(f.original).toOption.get
      next.close()
    }
  }

  test("full Settings payload admits approved preferences without widening migration payloads") {
    fixture() { f =>
      val approved = f.target.copy(uiLanguageTag = "de", ui = f.original.ui.copy(mainDividerLocation = Some(810)))
      assert(f.controller.beginTransition(approved).isLeft)
      val lease = f.controller.beginSettingsTransition(f.original, approved).toOption.get
      try
        assertEquals(lease.save(approved), Right(()))
        assertEquals(lease.complete(approved), Right(approved))
        assertEquals(AppConfigStore.load(f.path).config, approved)
      finally lease.close()
    }
  }

  test("Settings lease rejects unrelated preferences and workspace in save and settlement") {
    fixture() { f =>
      val approved = f.target.copy(uiLanguageTag = "de")
      val lease = f.controller.beginSettingsTransition(f.original, approved).toOption.get
      try
        val unrelated = approved.copy(uiLanguageTag = "fr")
        assert(lease.save(unrelated).isLeft)
        assert(lease.complete(unrelated).isLeft)
        assert(lease.save(approved.copy(outputFolder = f.root.resolve("foreign"))).isLeft)
        assertEquals(AppConfigStore.load(f.path).config, f.original)
        assertEquals(lease.save(approved), Right(()))
        assertEquals(lease.complete(approved), Right(approved))
      finally lease.close()
    }
  }

  test("approved Settings preferences merge later UI updates before persistence") {
    fixture() { f =>
      val approved = f.target.copy(uiLanguageTag = "de")
      val lease = f.controller.beginSettingsTransition(f.original, approved).toOption.get
      try
        f.controller.updateUi(_.copy(mainDividerLocation = Some(811)))
        val expected = approved.copy(ui = approved.ui.copy(mainDividerLocation = Some(811)))
        assertEquals(lease.save(approved), Right(()))
        assertEquals(lease.complete(approved), Right(expected))
        assertEquals(AppConfigStore.load(f.path).config, expected)
        assert(f.changes.isEmpty, "Transition never publishes intermediate workspace through observers")
      finally lease.close()
    }
  }

  test("late preferences remain dirty until flush after approved Settings publication") {
    fixture() { f =>
      val approved = f.target.copy(uiLanguageTag = "de")
      val lease = f.controller.beginSettingsTransition(f.original, approved).toOption.get
      try
        assertEquals(lease.save(approved), Right(()))
        f.controller.updateUi(_.copy(mainDividerLocation = Some(812)))
        val expected = approved.copy(ui = approved.ui.copy(mainDividerLocation = Some(812)))
        assertEquals(lease.complete(approved), Right(expected))
        assertEquals(AppConfigStore.load(f.path).config, approved)
        assertEquals(f.controller.flush(), Right(()))
        assertEquals(AppConfigStore.load(f.path).config, expected)
      finally lease.close()
    }
  }

  test("failed Settings save retains original workspace and late preferences without applying dialog preferences") {
    fixture() { f =>
      val approved = f.original.copy(uiLanguageTag = "de")
      val lease = f.controller.beginSettingsTransition(f.original, approved).toOption.get
      try
        f.controller.updateUi(_.copy(mainDividerLocation = Some(813)))
        f.failOriginal.set(true)
        assert(lease.save(approved).isLeft)
        val expected = f.original.copy(ui = f.original.ui.copy(mainDividerLocation = Some(813)))
        assertEquals(lease.complete(f.original), Right(expected))
        assertEquals(AppConfigStore.load(f.path).config, f.original)
        f.failOriginal.set(false)
        assertEquals(f.controller.flush(), Right(()))
        assertEquals(AppConfigStore.load(f.path).config, expected)
      finally lease.close()
    }
  }

  test("close waits for admitted full Settings payload and settles its original authority") {
    fixture() { f =>
      val approved = f.target.copy(uiLanguageTag = "de")
      val lease = f.controller.beginSettingsTransition(f.original, approved).toOption.get
      val closed = CountDownLatch(1)
      try
        f.controller.closeWhenSettled(() => closed.countDown())
        assertEquals(closed.getCount, 1L)
        assertEquals(lease.save(approved), Right(()))
        assertEquals(lease.complete(approved), Right(approved))
        val finished = closed.await(5, TimeUnit.SECONDS)
        assert(finished)
        assertEquals(AppConfigStore.load(f.path).config, approved)
        assert(f.controller.saveExplicit(f.original).isLeft)
      finally lease.close()
    }
  }

  test("Settings lease checks the captured exact baseline under its Config monitor") {
    fixture() { f =>
      f.controller.updateUi(_.copy(mainDividerLocation = Some(814)))
      assert(f.controller.beginSettingsTransition(f.original, f.target).isLeft)
      val current = f.controller.currentConfig
      val lease = f.controller.beginSettingsTransition(current, f.target).toOption.get
      lease.close()
      assertEquals(f.controller.currentConfig, current)
    }
  }
