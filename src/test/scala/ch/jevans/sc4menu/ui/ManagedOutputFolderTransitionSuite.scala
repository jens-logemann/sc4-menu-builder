package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.{AppConfig, AppConfigAutosaveController, AppConfigStore}
import ch.jevans.sc4menu.managed.*
import ch.jevans.sc4menu.util.OutputWriteAdmission
import java.awt.Toolkit
import java.nio.file.Files
import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicBoolean
import java.util.logging.{Handler, LogRecord, Logger}
import javax.swing.SwingUtilities
import scala.jdk.CollectionConverters.*

class ManagedOutputFolderTransitionSuite extends munit.FunSuite:
  private class Fixture:
    val root = Files.createTempDirectory("sc4-background-migration")
    val source = Files.createDirectories(root.resolve("source"))
    val target = root.resolve("target")
    val project = ManagedMenuProject.empty("original")
    val projectPath = ManagedProjectStore.defaultPath(source)
    val output = Files.writeString(source.resolve("patch.dat"), "original DAT bytes")
    val plan = ManagedOutputMigrationPlan.prepare(projectPath,
      ManagedOutputFolderRepairRecommendation(source, target, Vector(output), Vector(target.resolve("patch.dat")), Vector.empty)).toOption.get
    val load = ManagedProjectLoad(project, projectPath, true, Vector.empty)
    val old = AppConfig.Default.copy(outputFolder = source)
    val next = old.copy(outputFolder = target)
    val settings = root.resolve("settings.properties")
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val hold = AtomicBoolean(false)
    val failRollback = AtomicBoolean(false)
    val throwRollback = AtomicBoolean(false)
    val writes = new ConcurrentLinkedQueue[Boolean]
    val predicates = new ConcurrentLinkedQueue[Boolean]
    val adoptedUnderLeases = new ConcurrentLinkedQueue[Boolean]
    var windowOpen = true
    var host = old
    var committed = false
    var adopted = false
    assertEquals(ManagedProjectStore.save(project, projectPath), Right(()))
    val originalBytes = Files.readAllBytes(projectPath).toVector
    assertEquals(AppConfigStore.save(old, settings), Right(()))
    val controller = AppConfigAutosaveController(old, debounceMillis = 60000L,
      saveConfig = (c, gate) =>
        writes.add(SwingUtilities.isEventDispatchThread)
        val shouldHold = hold.getAndSet(false)
        if failRollback.get() && c.outputFolder == source then
          if throwRollback.get() then throw java.io.IOException("rollback refused")
          else Left("rollback refused")
        else AppConfigStore.saveWithStore(c, settings, gate) { (props, out) =>
          props.store(out, "background fixture")
          if shouldHold then
            entered.countDown()
            require(release.await(5, TimeUnit.SECONDS))
        })
    def current(): Boolean =
      predicates.add(SwingUtilities.isEventDispatchThread)
      windowOpen
    def adopt(desired: AppConfig, success: Boolean): Unit =
      adoptedUnderLeases.add(SwingUtilities.isEventDispatchThread &&
        OutputWriteAdmission.shared.reserveWrite(output).isLeft && controller.saveExplicit(next).isLeft)
      host = desired
      committed = success
      adopted = true
    def run(presenter: ManagedMigrationProgress.Presenter,
        migration: Option[(ManagedProjectLoad, OutputWriteAdmission.shared.MigrationLease) => Either[String, ManagedOutputFolderMigrationResult]] = None,
        adoption: Option[(AppConfig, Boolean) => Unit] = None): ManagedOutputFolderTransition.Result =
      SwingDispatch.onEdtAndWait {
        ManagedOutputFolderTransition.await(old, next, Some(load), plan, controller, logger,
          () => current(), migration)(adoption.getOrElse((c, success) => adopt(c, success)))(presenter)
      }
    def modal: ManagedMigrationProgress.Presenter = start =>
      val loop = Toolkit.getDefaultToolkit.getSystemEventQueue.createSecondaryLoop()
      start(() => { loop.exit(); () })
      require(loop.enter())
    def cleanup(): Unit =
      release.countDown()
      failRollback.set(false)
      controller.close()
      val walk = Files.walk(root)
      try walk.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists(_))
      finally walk.close()
  private def fixture(action: Fixture => Unit): Unit =
    val f = new Fixture
    try action(f)
    finally f.cleanup()
  private def available(path: java.nio.file.Path): Boolean =
    OutputWriteAdmission.shared.reserveWrite(path) match
      case Right(lease) => lease.close(); true
      case Left(_) => false

  for mode <- Vector("modal", "early", "throws", "finish throws") do
    test(s"real migration/settings IO stays background and committed success survives presenter loss ($mode)") {
      fixture { f =>
        val presenter: ManagedMigrationProgress.Presenter = mode match
          case "modal" => f.modal
          case "early" => start => start(() => ())
          case "throws" => start => { start(() => ()); throw java.io.IOException("presenter failed") }
          case _ => start => start(() => throw java.io.IOException("finish failed"))
        val migration: (ManagedProjectLoad, OutputWriteAdmission.shared.MigrationLease) => Either[String, ManagedOutputFolderMigrationResult] = (load, lease) =>
          require(!SwingUtilities.isEventDispatchThread)
          ManagedOutputFolderMigration.migrateAdmitted(load.project, f.plan, lease).toEither
        val result = f.run(presenter, Some(migration))
        assert(result.isRight)
        assert(f.committed && f.adopted)
        assertEquals(f.host, f.next)
        assertEquals(AppConfigStore.load(f.settings).config, f.next)
        assert(f.predicates.asScala.nonEmpty && f.predicates.asScala.forall(identity))
        assert(f.writes.asScala.nonEmpty && f.writes.asScala.forall(!_))
        assertEquals(f.adoptedUnderLeases.asScala.toVector, Vector(true))
        assert(!Files.exists(f.projectPath))
        assertEquals(Files.readString(f.target.resolve("patch.dat")), "original DAT bytes")
        assert(available(f.output) && available(f.target.resolve("patch.dat")))
      }
    }

  for close <- Vector(false, true) do
    test(s"held settings save keeps EDT responsive and merges preferences through settlement (close=$close)") {
      fixture { f =>
        f.hold.set(true)
        val disposed = CountDownLatch(1)
        val settledBeforeClose = AtomicBoolean(false)
        val disposalRootsReleased = AtomicBoolean(false)
        val control = new Thread(() =>
          require(f.entered.await(5, TimeUnit.SECONDS))
          SwingUtilities.invokeLater(() =>
            try
              f.controller.updateUi(_.copy(mainDividerLocation = Some(677)))
              if close then
                f.windowOpen = false
                f.controller.closeWhenSettled(() =>
                  settledBeforeClose.set(f.adopted)
                  disposalRootsReleased.set(available(f.output))
                  disposed.countDown())
            finally f.release.countDown()))
        control.start()
        val result = f.run(f.modal)
        control.join(5000)
        assert(!control.isAlive)
        assertEquals(result.isRight, !close)
        assertEquals(f.committed, !close)
        val baseline = if close then f.old else f.next
        val desired = baseline.copy(ui = baseline.ui.copy(mainDividerLocation = Some(677)))
        assertEquals(f.host, desired)
        if close then
          assert(disposed.await(5, TimeUnit.SECONDS))
          assert(settledBeforeClose.get() && disposalRootsReleased.get())
          assertEquals(Files.readAllBytes(f.projectPath).toVector, f.originalBytes)
        else assertEquals(f.controller.flush(), Right(()))
        assertEquals(AppConfigStore.load(f.settings).config, desired)
        assert(f.writes.asScala.forall(!_))
        assertEquals(f.adoptedUnderLeases.asScala.toVector, Vector(true))
        assert(available(f.output))
      }
    }

  test("close after physical commit adopts target before disposal without rollback") {
    fixture { f =>
      val disposed = CountDownLatch(1)
      val callbackSawTarget = AtomicBoolean(false)
      val migrate: (ManagedProjectLoad, OutputWriteAdmission.shared.MigrationLease) => Either[String, ManagedOutputFolderMigrationResult] = (load, lease) =>
        val outcome = ManagedOutputFolderMigration.migrateAdmitted(load.project, f.plan, lease).toEither
        SwingDispatch.onEdtAndWait {
          f.windowOpen = false
          f.controller.closeWhenSettled(() =>
            callbackSawTarget.set(f.adopted && f.host == f.next && available(f.output))
            disposed.countDown())
        }
        outcome
      assert(f.run(f.modal, Some(migrate)).isRight)
      assert(disposed.await(5, TimeUnit.SECONDS))
      assert(callbackSawTarget.get())
      assert(f.committed)
      assertEquals(AppConfigStore.load(f.settings).config, f.next)
      assert(!Files.exists(f.projectPath))
    }
  }

  for mode <- Vector("busy", "config busy", "stale", "occupied", "setup throws", "not started") do
    test(s"rejected migration leaves source bytes and releases every owned lease ($mode)") {
      fixture { f =>
        val writer = if mode == "busy" then OutputWriteAdmission.shared.reserveWrite(f.output).toOption else None
        val transition = if mode == "config busy" then f.controller.beginTransition(f.next).toOption else None
        if mode == "stale" then f.windowOpen = false
        if mode == "occupied" then
          Files.createDirectories(f.target)
          Files.writeString(f.target.resolve("patch.dat"), "foreign bytes")
        val presenter: ManagedMigrationProgress.Presenter = mode match
          case "setup throws" => _ => throw java.io.IOException("setup failed")
          case "not started" => _ => ()
          case _ => f.modal
        try
          assert(f.run(presenter).isLeft)
          assertEquals(Files.readAllBytes(f.projectPath).toVector, f.originalBytes)
          assertEquals(Files.readString(f.output), "original DAT bytes")
          assertEquals(AppConfigStore.load(f.settings).config, f.old)
          assertEquals(f.writes.size(), 0)
          if mode == "occupied" then assertEquals(Files.readString(f.target.resolve("patch.dat")), "foreign bytes")
          else assert(!Files.exists(f.target))
          if mode != "busy" then assert(available(f.output))
        finally
          writer.foreach(_.close())
          transition.foreach(_.close())
      }
    }

  test("throwing host adoption preserves known file/settings success and retires both leases") {
    fixture { f =>
      val adopt: (AppConfig, Boolean) => Unit = (desired, committed) =>
        f.adopt(desired, committed)
        throw java.io.IOException("host observer failed")
      assert(f.run(f.modal, adoption = Some(adopt)).isRight)
      assertEquals(f.host, f.next)
      assert(available(f.output))
      assertEquals(f.controller.flush(), Right(()))
      assertEquals(AppConfigStore.load(f.settings).config, f.next)
    }
  }

  for rollback <- Vector("success", "returned failure", "thrown failure") do
    test(s"background migration failure retains merged original intent without retiring host Session (rollback=$rollback)") {
      fixture { f =>
        val migration: (ManagedProjectLoad, OutputWriteAdmission.shared.MigrationLease) => Either[String, ManagedOutputFolderMigrationResult] = (_, _) =>
          SwingDispatch.onEdtAndWait(f.controller.updateUi(_.copy(mainDividerLocation = Some(884))))
          f.failRollback.set(rollback != "success")
          f.throwRollback.set(rollback == "thrown failure")
          Left("controlled migration failure")
        val result = f.run(f.modal, Some(migration))
        assert(result.left.exists(message => message.contains("controlled migration failure") &&
          (rollback == "success" || message.contains("rollback refused"))))
        assert(!f.committed && f.adopted)
        val desired = f.old.copy(ui = f.old.ui.copy(mainDividerLocation = Some(884)))
        assertEquals(f.host, desired)
        assertEquals(Files.readAllBytes(f.projectPath).toVector, f.originalBytes)
        if rollback != "success" then assertEquals(AppConfigStore.load(f.settings).config, f.next)
        else assertEquals(AppConfigStore.load(f.settings).config, desired)
        f.failRollback.set(false)
        assertEquals(f.controller.flush(), Right(()))
        assertEquals(AppConfigStore.load(f.settings).config, desired)
        assert(f.writes.asScala.forall(!_))
        assert(available(f.output))
      }
    }

  test("synchronous finish does not reopen a disposed migration presenter") {
    var shown = 0
    var disposed = 0
    ManagedMigrationProgress.presentUntilFinished(finish => finish())(
      () => disposed += 1, () => shown += 1)
    assertEquals(disposed, 1)
    assertEquals(shown, 0)
    var finish: () => Unit = () => ()
    ManagedMigrationProgress.presentUntilFinished(done => finish = done)(
      () => disposed += 1, () => shown += 1)
    assertEquals(shown, 1)
    finish()
    assertEquals(disposed, 2)
  }

  for retired <- Vector(false, true) do
    test(s"facade rejects foreign or retired capability without closing another owner ($retired)") {
      fixture { f =>
        val roots = if retired then Vector(f.source, f.target) else Vector(f.root.resolve("foreign"))
        val lease = OutputWriteAdmission.shared.reserveMigration(roots).toOption.get
        if retired then lease.close()
        try
          assert(ManagedOutputFolderMigration.migrateAdmitted(f.project, f.plan, lease).toEither.isLeft)
          assertEquals(lease.ownsRoots(roots), !retired)
          assertEquals(Files.readAllBytes(f.projectPath).toVector, f.originalBytes)
          assert(!Files.exists(f.target))
        finally lease.close()
      }
    }

  test("throwing diagnostics after lost presenter observe adopted host and released roots") {
    fixture { f =>
      val observedSettled = AtomicBoolean(false)
      f.logger.addHandler(new Handler:
        def publish(record: LogRecord): Unit =
          observedSettled.set(f.adopted && f.host == f.next && available(f.output))
          throw java.io.IOException("diagnostic observer failed")
        def flush(): Unit = ()
        def close(): Unit = ())
      val presenter: ManagedMigrationProgress.Presenter = start =>
        start(() => ())
        throw java.io.IOException("presentation lost")
      val result = f.run(presenter)
      assert(result.isRight, s"Migration result=$result; adopted=${f.adopted}; committed=${f.committed}; rootsAvailable=${available(f.output)}")
      assert(observedSettled.get())
      assertEquals(AppConfigStore.load(f.settings).config, f.next)
    }
  }
