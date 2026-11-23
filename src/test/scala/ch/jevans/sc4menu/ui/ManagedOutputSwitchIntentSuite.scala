package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.managed.*
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft}
import java.nio.file.Files
import javax.swing.SwingUtilities
import scala.jdk.CollectionConverters.*

class ManagedOutputSwitchIntentSuite extends munit.FunSuite:
  private class Fixture:
    val root = Files.createTempDirectory("sc4-switch-intent")
    val source = Files.createDirectories(root.resolve("source"))
    val target = root.resolve("target")
    val project = ManagedMenuProject.empty("original")
    val path = ManagedProjectStore.defaultPath(source)
    var config = AppConfig.Default.copy(outputFolder = source)
    var host = true
    val session = ManagedProjectSession(() => config.outputFolder)
    session.set(ManagedProjectLoad(project, path, true, Vector.empty))
    val rec = ManagedOutputFolderRepairRecommendation(source, target,
      Vector(source.resolve("custom.dat")), Vector(target.resolve("custom.dat")), Vector.empty)
    def capture(r: ManagedOutputFolderRepairRecommendation = rec) =
      ManagedOutputSwitchIntent.capture(session, r, () => config, () => host).toOption.get
    def preflight(plan: ManagedOutputMigrationPlan): Either[String, Unit] =
      ManagedOutputSwitchPreflight.await(plan, () => host) { start =>
        val loop = java.awt.Toolkit.getDefaultToolkit.getSystemEventQueue.createSecondaryLoop()
        start(() => { loop.exit(); () })
        require(loop.enter())
      }
    def close(): Unit =
      val walk = Files.walk(root)
      try walk.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists(_))
      finally walk.close()
  private def fixture(body: Fixture => Unit): Unit =
    SwingUtilities.invokeAndWait(() =>
      val f = new Fixture
      try body(f)
      finally f.close())

  private val stale: Vector[(String, Fixture => Unit)] = Vector(
    "session replacement" -> (f => f.session.set(f.session.current.get)),
    "session clear" -> (f => f.session.clear()),
    "workspace close/reload" -> (f => f.host = false),
    "output root" -> (f => f.config = f.config.copy(outputFolder = f.target)),
    "plugin root" -> (f => f.config = f.config.copy(pluginsFolder = f.root.resolve("new-plugins"))),
    "project id" -> (f => assert(f.session.saveProject(f.project.copy(projectId = "new-project")).isRight)),
    "output declaration" -> (f => assert(f.session.saveProject(f.project.copy(exportSets = f.project.exportSets.map(_.copy(outputFileName = "new.dat")))).isRight)),
    "output enabled flag" -> (f => assert(f.session.saveProject(f.project.copy(exportSets = f.project.exportSets.map(_.copy(enabled = false)))).isRight)),
    "export rotation" -> (f => assert(f.session.saveAfterExport(f.source.resolve("output.dat"), MenuEditDraft(MenuAssignmentIndex.Empty)).isRight))
  )
  for (label, change) <- stale do
    test(s"captured $label change rejects before pre-save or destination effects") {
      fixture { f =>
        val intent = f.capture()
        change(f)
        var saves = 0
        var applies = 0
        val result = intent.run(() => { saves += 1; Right(true) }, f.preflight) { (_, _, _) => applies += 1; Right(()) }
        assert(result.isLeft)
        assertEquals(saves, 0)
        assertEquals(applies, 0)
        assert(!Files.exists(f.target))
      }
    }
  test("malformed declaration after capture rejects without throwing") {
    fixture { f =>
      val intent = f.capture()
      assert(f.session.saveProject(f.project.copy(exportSets = f.project.exportSets.map(_.copy(outputFileName = "invalid\u0000.dat")))).isRight)
      var saves = 0
      assert(intent.run(() => { saves += 1; Right(true) }, f.preflight)((_, _, _) => Right(())).isLeft)
      assertEquals(saves, 0)
      assert(!Files.exists(f.target))
    }
  }
  test("malformed inventory rejects before pre-save") {
    fixture { f =>
      val intent = f.capture(f.rec.copy(recommendedOutputFiles = Vector.empty))
      var saves = 0
      assert(intent.run(() => { saves += 1; Right(true) }, f.preflight)((_, _, _) => Right(())).isLeft)
      assertEquals(saves, 0)
      assert(!Files.exists(f.target))
    }
  }
  for staleHost <- Vector(true, false) do
    test(s"revalidates after original-draft save (host change=$staleHost)") {
      fixture { f =>
        val intent = f.capture()
        var applies = 0
        val result = intent.run(() =>
          if staleHost then f.host = false
          else
            Files.createDirectories(f.target)
            Files.writeString(f.rec.recommendedOutputFiles.head, "foreign bytes")
          Right(true), f.preflight) { (_, _, _) => applies += 1; Right(()) }
        assert(result.isLeft)
        assertEquals(applies, 0)
        if !staleHost then assertEquals(Files.readString(f.rec.recommendedOutputFiles.head), "foreign bytes")
      }
    }
  test("captured authority rejects another Session and changed project path") {
    fixture { f =>
      val authority = f.session.captureMigrationAuthority()
      val other = ManagedProjectSession(() => f.source)
      other.set(f.session.current.get)
      assert(!other.isMigrationAuthorityCurrent(authority))
      val intent = f.capture()
      f.session.set(f.session.current.get.copy(path = f.source.resolve("other.properties")))
      assert(!intent.isCurrent)
    }
  }
  test("disabled declarations stay outside captured migration inventory") {
    fixture { f =>
      assert(f.session.saveProject(f.project.copy(exportSets = f.project.exportSets :+
        ManagedExportSet("disabled", "Disabled", "disabled.dat", Vector.empty, enabled = false))).isRight)
      val intent = f.capture()
      assertEquals(intent.run(() => Right(false), f.preflight) { (_, plan, _) =>
        assertEquals(plan.outputPairs.map(_._1.getFileName.toString), Vector("custom.dat"))
        Right(())
      }, Right(()))
    }
  }
  test("ordinary real draft save advances current load and remains eligible") {
    fixture { f =>
      val intent = f.capture()
      val before = f.session.current.get
      val result = intent.run(() => f.session.saveDraft(MenuEditDraft(MenuAssignmentIndex.Empty)).map(_ => true), f.preflight) { (saved, plan, current) =>
        assert(saved)
        assert(current())
        assert(!(before eq f.session.current.get))
        assertEquals(plan.outputPairs.map(_._1.getFileName.toString), Vector("custom.dat"))
        Right(())
      }
      assertEquals(result, Right(()))
    }
  }
  test("labels and change membership can normalize without changing physical declarations") {
    fixture { f =>
      val intent = f.capture()
      assert(f.session.saveProject(f.project.copy(exportSets = f.project.exportSets.map(_.copy(label = "renamed", changeIds = Vector("normalized"))))).isRight)
      assert(intent.isCurrent)
    }
  }
  test("config-save revocation rolls settings back without migration") {
    fixture { f =>
      val next = f.config.copy(outputFolder = f.target)
      var writes = Vector.empty[AppConfig]
      var migrations = 0
      val intent = f.capture()
      val result = ManagedOutputFolderSwitch.run(f.config, next, f.session.current, f.rec)(
        saveConfig = c => { writes :+= c; f.host = false; Right(()) },
        migrate = (_, _) => { migrations += 1; Left("should not run") },
        isCurrent = () => intent.isCurrent)
      assert(result.isLeft)
      assertEquals(writes, Vector(next, f.config))
      assertEquals(migrations, 0)
      assert(!Files.exists(f.target))
    }
  }
  test("invalid switch roots reject before settings callback") {
    fixture { f =>
      var writes = 0
      assert(ManagedOutputFolderSwitch.run(f.config, f.config, f.session.current, f.rec)(
        saveConfig = _ => { writes += 1; Right(()) }, migrate = (_, _) => Left("unexpected")).isLeft)
      assertEquals(writes, 0)
    }
  }
