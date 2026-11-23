package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.{AppConfig, AppConfigAutosaveController, AppConfigStore}
import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedProjectLoad, ManagedProjectSession, ManagedProjectStore}
import ch.jevans.sc4menu.util.OutputWriteAdmission
import java.awt.Toolkit
import java.nio.file.{Files, Path}
import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}
import java.util.logging.{Handler, LogRecord, Logger}
import javax.swing.SwingUtilities
import scala.jdk.CollectionConverters.*

class WorkspaceSettingsSaveSuite extends munit.FunSuite:
  for busyRoot <- Vector("old", "new") do
    test(s"active $busyRoot output writer rejects settings before folder/config effects") {
      fixture { f =>
        val busy = if busyRoot == "old" then f.source else f.target
        val lease = OutputWriteAdmission.shared.reserveWrite(busy.resolve("queued.dat")).toOption.get
        try
          val before = Files.readAllBytes(f.settings).toVector
          assert(f.run().isLeft)
          assertEquals(f.saves.get(), 0)
          assertEquals(f.folders.get(), 0)
          assertEquals(f.adoptions.get(), 0)
          assert(!Files.exists(f.target))
          assertEquals(Files.readAllBytes(f.settings).toVector, before)
          assertEquals(f.session.current, Some(f.load))
        finally lease.close()
      }
    }

  test("background workspace save retires Session under both leases before observer release") {
    fixture { f =>
      assert(f.run().isRight)
      assertEquals(f.host, f.next)
      assertEquals(f.session.current, None)
      assertEquals(AppConfigStore.load(f.settings).config, f.next)
      assertEquals(f.saves.get(), 1)
      assertEquals(f.adoptions.get(), 1)
      assert(f.adoptedUnderExclusion)
      assert(f.available(f.source) && f.available(f.target))
      assert(f.ioOnEdt.asScala.nonEmpty && f.ioOnEdt.asScala.forall(!_))
      assertEquals(ManagedProjectStore.load(f.projectPath), Right(f.load.project), "Settings never migrates/deletes old outputs")
    }
  }

  for mode <- Vector("failure", "throw") do
    test(s"$mode preserves old authority and releases both leases") {
      fixture { f =>
        f.failure = mode
        val before = Files.readAllBytes(f.settings).toVector
        assert(f.run().isLeft)
        assertEquals(f.host, f.previous)
        assertEquals(f.session.current, Some(f.load))
        assertEquals(Files.readAllBytes(f.settings).toVector, before)
        assert(!f.committed)
        assert(f.available(f.source) && f.available(f.target))
        assert(f.controller.saveExplicit(f.previous).isLeft) // Controlled failure still applies, rather than a leaked lease.
        f.failure = ""
        assert(f.controller.saveExplicit(f.previous).isRight)
      }
    }

  test("stale workspace request performs no persistence or root creation") {
    fixture { f =>
      f.current = false
      assert(f.run().isLeft)
      assertEquals(f.saves.get(), 0)
      assertEquals(f.adoptions.get(), 0)
      assert(!Files.exists(f.target))
      assert(f.available(f.source) && f.available(f.target))
    }
  }

  test("preference-only Settings save remains eligible during an output write") {
    fixture { f =>
      val lease = OutputWriteAdmission.shared.reserveWrite(f.source.resolve("queued.dat")).toOption.get
      try
        val next = f.previous.copy(uiLanguageTag = "de")
        assertEquals(f.run(next), Right(next))
        assertEquals(f.host, next)
        assertEquals(f.session.current, Some(f.load))
      finally lease.close()
    }
  }

  for mode <- Vector("early", "throw", "finish throws", "before start throws") do
    test(s"presentation loss retains physical settlement and releases leases ($mode)") {
      fixture { f =>
        val present: ManagedMigrationProgress.Presenter = mode match
          case "early" => start => start(() => ())
          case "throw" => start => { start(() => ()); throw IllegalStateException("presenter") }
          case "finish throws" => start => start(() => throw IllegalStateException("finish"))
          case _ => _ => throw IllegalStateException("before dispatch")
        val result = f.run(present = Some(present))
        assertEquals(result.isRight, mode != "before start throws")
        assertEquals(f.saves.get(), if mode == "before start throws" then 0 else 1)
        assertEquals(AppConfigStore.load(f.settings).config, if result.isRight then f.next else f.previous)
        assert(f.available(f.source) && f.available(f.target))
      }
    }

  for close <- Vector(false, true) do
    test(s"held Settings IO pumps EDT and preserves late preferences through close=$close") {
      fixture { f =>
        f.hold.set(true)
        val closed = CountDownLatch(1)
        val closedAfterRelease = AtomicBoolean(false)
        val probe = AtomicBoolean(false)
        val control = Thread(() =>
          require(f.entered.await(5, TimeUnit.SECONDS))
          SwingUtilities.invokeLater(() =>
            try
              probe.set(!f.available(f.source) && !f.available(f.target))
              f.controller.updateUi(_.copy(mainDividerLocation = Some(821)))
              if close then
                f.current = false
                f.controller.closeWhenSettled(() =>
                  closedAfterRelease.set(f.available(f.source) && f.available(f.target))
                  closed.countDown())
                require(closed.getCount == 1)
            finally f.release.countDown()))
        control.start()
        val result = f.run()
        control.join(5000)
        assert(!control.isAlive)
        assert(result.isRight)
        assert(probe.get())
        val expected = f.next.copy(ui = f.next.ui.copy(mainDividerLocation = Some(821)))
        assertEquals(f.host, expected)
        assertEquals(f.session.current, None)
        if close then
          val finished = closed.await(5, TimeUnit.SECONDS)
          assert(finished && closedAfterRelease.get())
        else assert(f.controller.flush().isRight)
        assertEquals(AppConfigStore.load(f.settings).config, expected)
        assert(f.ioOnEdt.asScala.forall(!_))
      }
    }

  test("host turnover during folder preparation prevents settings persistence") {
    fixture { f =>
      f.prepareHook = () => SwingDispatch.onEdtAndWait { f.current = false }
      assert(f.run().isLeft)
      assertEquals(f.saves.get(), 0)
      assertEquals(f.session.current, Some(f.load))
      assertEquals(AppConfigStore.load(f.settings).config, f.previous)
      assert(f.available(f.source) && f.available(f.target))
    }
  }

  test("failed folder preparation preserves config and Session") {
    fixture { f =>
      f.prepareFailure = true
      assert(f.run().isLeft)
      assertEquals(f.saves.get(), 0)
      assertEquals(f.session.current, Some(f.load))
      assertEquals(AppConfigStore.load(f.settings).config, f.previous)
      assert(f.available(f.source) && f.available(f.target))
    }
  }

  test("committed Settings observer and its diagnostic logger cannot revoke physical result") {
    fixture { f =>
      f.logger.addHandler(new Handler:
        def publish(record: LogRecord): Unit = throw IllegalStateException("diagnostic logger")
        def flush(): Unit = ()
        def close(): Unit = ())
      assert(f.run().isRight)
      WorkspaceSettingsSave.observeCommitted(f.logger)(throw IllegalStateException("observer"))
      assertEquals(f.host, f.next)
      assertEquals(AppConfigStore.load(f.settings).config, f.next)
      assert(f.available(f.source) && f.available(f.target))
    }
  }

  test("throwing completed adoption observer preserves known physical success and releases authority") {
    fixture { f =>
      f.adoptHook = () => throw IllegalStateException("adoption observer")
      assert(f.run().isRight)
      assertEquals(f.host, f.next)
      assertEquals(f.session.current, None)
      assertEquals(AppConfigStore.load(f.settings).config, f.next)
      assert(f.available(f.source) && f.available(f.target))
      assert(f.controller.saveExplicit(f.next).isRight)
    }
  }

  test("changed exact Config baseline rejects before dispatch or folder creation") {
    fixture { f =>
      SwingDispatch.onEdtAndWait(f.controller.updateUi(_.copy(mainDividerLocation = Some(822))))
      assert(f.run().isLeft)
      assertEquals(f.saves.get(), 0)
      assertEquals(f.folders.get(), 0)
      assertEquals(f.adoptions.get(), 0)
      assert(!Files.exists(f.target))
      assertEquals(f.session.current, Some(f.load))
    }
  }

  private final class Fixture:
    val root = Files.createTempDirectory("sc4-workspace-settings")
    val source = Files.createDirectory(root.resolve("old"))
    val target = root.resolve("new")
    val settings = root.resolve("settings.properties")
    val previous = AppConfig.Default.copy(outputFolder = source)
    val next = previous.copy(outputFolder = target, uiLanguageTag = "de")
    var host = previous
    var current = true
    var failure = ""
    var prepareFailure = false
    var prepareHook: () => Unit = () => ()
    var adoptHook: () => Unit = () => ()
    val saves = AtomicInteger()
    val folders = AtomicInteger()
    val adoptions = AtomicInteger()
    val ioOnEdt = ConcurrentLinkedQueue[Boolean]()
    var committed = false
    var adoptedUnderExclusion = false
    val hold = AtomicBoolean(false)
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val projectPath = ManagedProjectStore.defaultPath(source)
    val load = ManagedProjectLoad(ManagedMenuProject.empty("old"), projectPath, true, Vector.empty)
    val session = ManagedProjectSession(() => host.outputFolder)
    require(AppConfigStore.save(previous, settings).isRight)
    require(ManagedProjectStore.save(load.project, projectPath).isRight)
    session.set(load)
    val controller = AppConfigAutosaveController(previous, debounceMillis = 60000L,
      saveConfig = (config, gate) =>
        saves.incrementAndGet()
        ioOnEdt.add(SwingUtilities.isEventDispatchThread)
        if failure == "throw" then throw IllegalStateException("save failed")
        else if failure == "failure" then Left("save failed")
        else
          val held = hold.getAndSet(false)
          AppConfigStore.saveWithStore(config, settings, gate) { (props, output) =>
            props.store(output, "background Settings")
            if held then
              entered.countDown()
              require(release.await(5, TimeUnit.SECONDS))
          })
    def available(path: Path): Boolean =
      OutputWriteAdmission.shared.reserveWrite(path.resolve("probe.dat")) match
        case Left(_) => false
        case Right(lease) => lease.close(); true
    def modal: ManagedMigrationProgress.Presenter = start =>
      val loop = Toolkit.getDefaultToolkit.getSystemEventQueue.createSecondaryLoop()
      start(() => { loop.exit(); () })
      require(loop.enter())
    def run(request: AppConfig = next, present: Option[ManagedMigrationProgress.Presenter] = None): Either[String, AppConfig] =
      SwingDispatch.onEdtAndWait {
        WorkspaceSettingsSave.await(previous, request, controller, logger, () => current,
          ensureFolder = path =>
            folders.incrementAndGet()
            ioOnEdt.add(SwingUtilities.isEventDispatchThread)
            prepareHook()
            if prepareFailure then Left("folder failed") else AppConfig.ensureOutputFolder(path))((saved, success) =>
          adoptions.incrementAndGet()
          committed = success
          adoptedUnderExclusion = SwingUtilities.isEventDispatchThread &&
            (!ManagedWorkspaceChangeSave.pathsChanged(previous, request) || (!available(source) && !available(target))) &&
            controller.saveExplicit(request).isLeft
          if success && ManagedWorkspaceChangeSave.pathsChanged(previous, request) then session.clear()
          host = saved
          adoptHook())(present.getOrElse(modal))
      }
    def close(): Unit =
      release.countDown()
      failure = ""
      controller.close()
      val walk = Files.walk(root)
      try walk.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists(_))
      finally walk.close()

  private def fixture(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally f.close()
