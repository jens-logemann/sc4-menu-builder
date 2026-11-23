package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.managed.*
import java.awt.Toolkit
import java.nio.file.Files
import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}
import javax.swing.SwingUtilities
import scala.jdk.CollectionConverters.*

class ManagedOutputSwitchPreflightSuite extends munit.FunSuite:
  private class Fixture:
    val root = Files.createTempDirectory("sc4-migration-preflight")
    val source = Files.createDirectories(root.resolve("source"))
    val target = root.resolve("target")
    val project = ManagedMenuProject.empty("original")
    val path = ManagedProjectStore.defaultPath(source)
    var config = AppConfig.Default.copy(outputFolder = source)
    var windowOpen = true
    val session = ManagedProjectSession(() => config.outputFolder)
    assertEquals(ManagedProjectStore.save(project, path), Right(()))
    session.set(ManagedProjectLoad(project, path, true, Vector.empty))
    val original = Files.readAllBytes(path).toVector
    val recommendation = ManagedOutputFolderRepairRecommendation(source, target,
      Vector(source.resolve("custom.dat")), Vector(target.resolve("custom.dat")), Vector.empty)
    val intent = SwingDispatch.onEdtAndWait {
      ManagedOutputSwitchIntent.capture(session, recommendation, () => config, () => windowOpen).toOption.get
    }
    val plan = ManagedOutputMigrationPlan.prepare(path, recommendation).toOption.get
    val events = new ConcurrentLinkedQueue[String]
    val validationCount = AtomicInteger(0)
    val workOnEdt = new ConcurrentLinkedQueue[Boolean]
    val workerSettled = AtomicBoolean(false)
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    def validate(held: Boolean = false): Either[String, Unit] =
      validationCount.incrementAndGet()
      events.add("validate")
      workOnEdt.add(SwingUtilities.isEventDispatchThread)
      if held then
        entered.countDown()
        require(release.await(5, TimeUnit.SECONDS))
      try plan.validateFiles()
      finally workerSettled.set(true)
    def preflight(p: ManagedOutputMigrationPlan): Either[String, Unit] =
      ManagedOutputSwitchPreflight.await(p, () => intent.isCurrent, Some(() => validate()))(modal)
    def modal: ManagedMigrationProgress.Presenter = start =>
      val loop = Toolkit.getDefaultToolkit.getSystemEventQueue.createSecondaryLoop()
      start(() => { loop.exit(); () })
      require(loop.enter())
    def cleanup(): Unit =
      release.countDown()
      val walk = Files.walk(root)
      try walk.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists(_))
      finally walk.close()
  private def fixture(action: Fixture => Unit): Unit =
    val f = new Fixture
    try action(f)
    finally f.cleanup()

  for condition <- Vector("valid", "occupied before save", "occupied after save", "stale after save") do
    test(s"background preflight preserves validation/save/apply order and zero-write rejection ($condition)") {
      fixture { f =>
        if condition == "occupied before save" then
          Files.createDirectories(f.target)
          Files.writeString(f.target.resolve("custom.dat"), "foreign")
        val result = SwingDispatch.onEdtAndWait {
          f.intent.run(() =>
            f.events.add("save")
            if condition == "occupied after save" then
              Files.createDirectories(f.target)
              Files.writeString(f.target.resolve("custom.dat"), "foreign")
            if condition == "stale after save" then f.session.clear()
            Right(true), f.preflight) { (_, _, _) =>
            f.events.add("apply")
            Right(())
          }
        }
        val expected = condition match
          case "valid" => Vector("validate", "save", "validate", "apply")
          case "occupied before save" => Vector("validate")
          case "occupied after save" => Vector("validate", "save", "validate")
          case _ => Vector("validate", "save")
        assertEquals(f.events.asScala.toVector, expected)
        assertEquals(result.isRight, condition == "valid")
        assert(f.workOnEdt.asScala.nonEmpty && f.workOnEdt.asScala.forall(!_))
        assertEquals(Files.readAllBytes(f.path).toVector, f.original)
      }
    }

  for condition <- Vector("current", "closed", "Session replaced") do
    test(s"held read-only validation pumps EDT and rechecks captured authority ($condition)") {
      fixture { f =>
        val responsive = AtomicBoolean(false)
        val control = new Thread(() =>
          require(f.entered.await(5, TimeUnit.SECONDS))
          SwingUtilities.invokeLater(() =>
            try
              responsive.set(true)
              if condition == "closed" then f.windowOpen = false
              if condition == "Session replaced" then f.session.set(f.session.current.get)
            finally f.release.countDown()))
        control.start()
        val result = SwingDispatch.onEdtAndWait {
          ManagedOutputSwitchPreflight.await(f.plan, () => f.intent.isCurrent, Some(() => f.validate(held = true)))(f.modal)
        }
        control.join(5000)
        assert(!control.isAlive)
        assert(responsive.get() && f.workerSettled.get())
        assertEquals(result.isRight, condition == "current")
        assertEquals(f.validationCount.get(), 1)
        assert(f.workOnEdt.asScala.forall(!_))
        assert(!Files.exists(f.target))
      }
    }

  for mode <- Vector("early", "throws", "setup throws", "not started", "finish throws", "already closed") do
    test(s"lost preflight presentation rejects after uncancelled validation settles ($mode)") {
      fixture { f =>
        val result = SwingDispatch.onEdtAndWait {
          if mode == "already closed" then f.windowOpen = false
          val presenter: ManagedMigrationProgress.Presenter = mode match
            case "early" => start => start(() => ())
            case "throws" => start => { start(() => ()); throw java.io.IOException("presentation failed") }
            case "setup throws" => _ => throw java.io.IOException("setup failed")
            case "not started" => _ => ()
            case "finish throws" => start =>
              val loop = Toolkit.getDefaultToolkit.getSystemEventQueue.createSecondaryLoop()
              start(() => { loop.exit(); throw java.io.IOException("finish failed") })
              require(loop.enter())
            case _ => f.modal
          ManagedOutputSwitchPreflight.await(f.plan, () => f.intent.isCurrent, Some(() => f.validate()))(presenter)
        }
        assert(result.isLeft)
        val started = Set("early", "throws", "finish throws").contains(mode)
        assertEquals(f.validationCount.get(), if started then 1 else 0)
        assertEquals(f.workerSettled.get(), started)
        assertEquals(Files.readAllBytes(f.path).toVector, f.original)
        assert(!Files.exists(f.target))
      }
    }

  test("throwing filesystem validator becomes a typed failure before any continuation") {
    fixture { f =>
      val result = SwingDispatch.onEdtAndWait {
        ManagedOutputSwitchPreflight.await(f.plan, () => true,
          Some(() => throw java.io.IOException("controlled preflight failure")))(f.modal)
      }
      assert(result.left.exists(_.contains("controlled preflight failure")))
      assertEquals(Files.readAllBytes(f.path).toVector, f.original)
    }
  }
