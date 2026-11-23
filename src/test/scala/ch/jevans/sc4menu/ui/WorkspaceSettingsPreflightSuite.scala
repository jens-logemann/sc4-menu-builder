package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.{AppConfig, AppConfigPathValidator, ConfigPathIssue}
import ch.jevans.sc4menu.managed.ManagedProjectSession
import java.awt.Toolkit
import java.nio.file.Files
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}
import javax.swing.SwingUtilities
import scala.jdk.CollectionConverters.*

class WorkspaceSettingsPreflightSuite extends munit.FunSuite:
  private class Fixture:
    val root = Files.createTempDirectory("sc4-settings-preflight")
    val plugins = Files.createDirectory(root.resolve("plugins"))
    val original = root.resolve("original-project")
    Files.writeString(original, "original intent")
    val config = AppConfig.Default.copy(pluginsFolder = plugins, gameDataFolder = None, localeDatFile = None,
      outputFolder = root.resolve("target"))
    var host = config
    var generation = 0L
    var revision = 0L
    var open = true
    val session = ManagedProjectSession(() => host.outputFolder)
    val validations = AtomicInteger()
    val writes = AtomicInteger()
    val onEdt = AtomicBoolean(true)
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val physicallySettled = AtomicBoolean()
    def modal: ManagedMigrationProgress.Presenter = start =>
      val loop = Toolkit.getDefaultToolkit.getSystemEventQueue.createSecondaryLoop()
      start(() => { loop.exit(); () })
      require(loop.enter())
    def run(request: AppConfig = config, held: Boolean = false,
        present: Option[ManagedMigrationProgress.Presenter] = None,
        validate: AppConfig => Vector[ConfigPathIssue] = AppConfigPathValidator.loadBlockingIssues): Either[String, Vector[ConfigPathIssue]] =
      SwingDispatch.onEdtAndWait {
        val baseline = host
        val epoch = generation
        val draft = revision
        val workspaceCurrent = session.captureWorkspaceCurrentness()
        val result = WorkspaceSettingsPreflight.await(request,
          () => open && host == baseline && generation == epoch && revision == draft && workspaceCurrent(),
          value =>
            validations.incrementAndGet()
            onEdt.set(SwingUtilities.isEventDispatchThread)
            require(value == request)
            if held then
              entered.countDown()
              require(release.await(5, TimeUnit.SECONDS))
            try validate(value)
            finally physicallySettled.set(true))(present.getOrElse(modal))
        // The write continuation represents original-draft/config effects and must be current/valid.
        if result.exists(_.isEmpty) then
          writes.incrementAndGet()
          Files.writeString(original, "admitted original intent")
        result
      }
    def cleanup(): Unit =
      release.countDown()
      val walk = Files.walk(root)
      try walk.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists(_))
      finally walk.close()
  private def fixture(action: Fixture => Unit): Unit =
    val f = new Fixture
    try action(f)
    finally f.cleanup()

  test("first-launch empty Session admits validated captured config with off-EDT path observations") {
    fixture { f =>
      assertEquals(f.run(), Right(Vector.empty))
      assertEquals(f.validations.get(), 1)
      assert(!f.onEdt.get())
      assertEquals(f.writes.get(), 1)
      assert(!Files.exists(f.config.outputFolder))
    }
  }

  for kind <- Vector("plugins", "game", "locale") do
    test(s"missing $kind returns original typed path issue before any write") {
      fixture { f =>
        val missing = f.root.resolve("missing")
        val request = kind match
          case "plugins" => f.config.copy(pluginsFolder = missing)
          case "game" => f.config.copy(gameDataFolder = Some(missing))
          case _ => f.config.copy(localeDatFile = Some(missing))
        val result = f.run(request)
        assertEquals(result.toOption.get.map(_.path), Vector(missing))
        assertEquals(f.writes.get(), 0)
        assertEquals(Files.readString(f.original), "original intent")
        assert(!f.onEdt.get())
      }
    }

  for turnover <- Vector("current", "config", "generation", "draft", "Session", "close") do
    test(s"held validation pumps EDT and fences $turnover before write continuation") {
      fixture { f =>
        val responsive = AtomicBoolean()
        val control = Thread(() =>
          require(f.entered.await(5, TimeUnit.SECONDS))
          SwingUtilities.invokeLater(() =>
            try
              responsive.set(true)
              turnover match
                case "config" => f.host = f.config.copy(uiLanguageTag = "de")
                case "generation" => f.generation += 1
                case "draft" => f.revision += 1
                case "Session" => f.session.clear()
                case "close" => f.open = false
                case _ => ()
            finally f.release.countDown()))
        control.start()
        val result = f.run(held = true)
        control.join(5000)
        assert(!control.isAlive)
        assert(responsive.get() && f.physicallySettled.get())
        assertEquals(result.isRight, turnover == "current")
        assertEquals(f.writes.get(), if turnover == "current" then 1 else 0)
        assert(!Files.exists(f.config.outputFolder))
      }
    }

  for mode <- Vector("early", "throws", "setup throws", "not started", "finish throws") do
    test(s"presentation $mode settles admitted read-only work and prevents write continuation") {
      fixture { f =>
        val present: ManagedMigrationProgress.Presenter = mode match
          case "early" => start => start(() => ())
          case "throws" => start => { start(() => ()); throw IllegalStateException("presentation") }
          case "setup throws" => _ => throw IllegalStateException("setup")
          case "not started" => _ => ()
          case _ => start =>
            val loop = Toolkit.getDefaultToolkit.getSystemEventQueue.createSecondaryLoop()
            start(() => { loop.exit(); throw IllegalStateException("finish") })
            require(loop.enter())
        assert(f.run(present = Some(present)).isLeft)
        val dispatched = Set("early", "throws", "finish throws").contains(mode)
        assertEquals(f.validations.get(), if dispatched then 1 else 0)
        assertEquals(f.physicallySettled.get(), dispatched)
        assertEquals(f.writes.get(), 0)
        assertEquals(Files.readString(f.original), "original intent")
      }
    }

  test("validation failure is typed and cannot run original-draft/config continuation") {
    fixture { f =>
      val result = f.run(validate = _ => throw java.io.IOException("path observation failed"))
      assert(result.left.exists(_.contains("path observation failed")))
      assertEquals(f.writes.get(), 0)
      assert(f.physicallySettled.get())
    }
  }

  test("already closed request does not dispatch path observations") {
    fixture { f =>
      f.open = false
      assert(f.run().isLeft)
      assertEquals(f.validations.get(), 0)
      assertEquals(f.writes.get(), 0)
    }
  }
