package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.*
import ch.jevans.sc4menu.config.AppConfig
import java.nio.file.Files
import scala.jdk.CollectionConverters.*
import java.util.logging.{Handler, LogRecord, Logger}

class ManagedMigrationFeedbackSuite extends munit.FunSuite:
  private val root = Files.createTempDirectory("sc4-migration-feedback")
  private val source = ManagedProjectStore.defaultPath(root.resolve("old"))
  private val retained = root.resolve("old/recovery/project.properties")
  private val target = ManagedProjectStore.defaultPath(root.resolve("new"))
  override def afterAll(): Unit =
    val walk = Files.walk(root)
    try walk.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists(_))
    finally walk.close()
  private val artifact = ManagedMigrationRecoveryArtifact(retained, Some(source), "cleanup failure")
  private val committed = ManagedOutputFolderMigrationResult(target, true, Vector.empty, Vector.empty, Vector(artifact))

  test("recovery failure includes exact retained and desired paths") {
    val result = ManagedMigrationFeedback.toEither(ManagedOutputFolderMigrationOutcome.RecoveryRequired("move failed", Vector(artifact)))
    val message = result.left.toOption.get
    assert(message.contains(retained.toString))
    assert(message.contains(source.toString))
    assert(message.contains("cleanup failure"))
  }

  test("committed retained backup does not trigger configuration rollback") {
    var saved = Vector.empty[AppConfig]
    val before = AppConfig.Default.copy(outputFolder = source.getParent)
    val after = before.copy(outputFolder = target.getParent)
    val plan = ManagedOutputFolderRepairRecommendation(source.getParent, target.getParent, Vector.empty, Vector.empty, Vector.empty)
    val result = ManagedOutputFolderSwitch.run(before, after,
      Some(ManagedProjectLoad(ManagedMenuProject.empty("project"), source, true, Vector.empty)), plan)(
      saveConfig = config => { saved :+= config; Right(()) },
      migrate = (_, _) => ManagedMigrationFeedback.toEither(ManagedOutputFolderMigrationOutcome.Succeeded(committed)))
    assertEquals(result, Right(Some(committed)))
    assertEquals(saved, Vector(after))
  }

  for observer <- Vector("closes", "throws", "display throws") do
    test(s"committed recovery reporting remains settled when observer $observer") {
      var open = true
      var presented = Vector.empty[String]
      val logger = Logger.getAnonymousLogger()
      logger.setUseParentHandlers(false)
      logger.addHandler(new Handler:
        override def publish(record: LogRecord): Unit =
          if observer == "closes" then open = false
          if observer == "throws" then throw IllegalStateException("logger failure")
        override def flush(): Unit = ()
        override def close(): Unit = ()
      )
      SwingDispatch.onEdtAndWait {
        ManagedMigrationFeedback.reportRetained(committed, null, logger, () => open, Some(message =>
          presented :+= message
          if observer == "display throws" then throw IllegalStateException("display failure")))
      }
      assertEquals(presented.size, if observer == "closes" then 0 else 1)
      presented.foreach(message => assert(message.contains(retained.toString)))
    }
