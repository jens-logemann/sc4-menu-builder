package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.managed.{
  ManagedMenuProject,
  ManagedOutputFolderMigration,
  ManagedOutputFolderRepairRecommendation,
  ManagedProjectLoad,
  ManagedProjectStore
}

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

class ManagedOutputFolderSwitchSuite extends munit.FunSuite:
  private var fixtures = Vector.empty[Path]
  override def afterEach(context: AfterEach): Unit =
    fixtures.foreach { root =>
      val walk = Files.walk(root)
      try walk.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists(_))
      finally walk.close()
    }
    fixtures = Vector.empty
  test("settings failure prevents managed files from moving") {
    val setup = migrationSetup("settings-failure")
    var migrationCalls = 0

    val result =
      ManagedOutputFolderSwitch.run(setup.previousConfig, setup.nextConfig, Some(setup.load), setup.recommendation)(
        saveConfig = _ => Left("injected settings failure"),
        migrate = (load, recommendation) =>
          migrationCalls += 1
          ManagedOutputFolderMigration.migrate(load.project, load.path, recommendation)
      )

    assert(result.left.exists(_.contains("injected settings failure")))
    assertEquals(migrationCalls, 0)
    assert(Files.exists(setup.load.path))
    assert(Files.exists(setup.currentOutput))
    assert(!Files.exists(ManagedProjectStore.defaultPath(setup.recommended)))
    assert(!Files.exists(setup.recommendedOutput))
  }

  test("migration failure restores the previous settings") {
    val setup = migrationSetup("migration-failure")
    var saved = Vector.empty[AppConfig]

    val result =
      ManagedOutputFolderSwitch.run(setup.previousConfig, setup.nextConfig, Some(setup.load), setup.recommendation)(
        saveConfig = config =>
          saved :+= config
          Right(()),
        migrate = (_, _) => Left("injected migration failure")
      )

    assert(result.left.exists(_.contains("injected migration failure")))
    assertEquals(saved, Vector(setup.nextConfig, setup.previousConfig))
  }

  test("throwing migration restores previous settings and returns failure") {
    val setup = migrationSetup("throwing-migration")
    var saved = Vector.empty[AppConfig]
    val result = ManagedOutputFolderSwitch.run(setup.previousConfig, setup.nextConfig, Some(setup.load), setup.recommendation)(
      saveConfig = c => { saved :+= c; Right(()) },
      migrate = (_, _) => throw java.io.IOException("callback failure"))
    assert(result.left.exists(_.contains("callback failure")))
    assertEquals(saved, Vector(setup.nextConfig, setup.previousConfig))
    assertEquals(Files.readString(setup.currentOutput), "generated output")
    assert(Files.exists(setup.load.path))
  }

  for throws <- Vector(false, true) do
    test(s"settings restoration failure remains reported (throws=$throws)") {
      val setup = migrationSetup("restore-failure")
      var saved = Vector.empty[AppConfig]
      val result = ManagedOutputFolderSwitch.run(setup.previousConfig, setup.nextConfig, Some(setup.load), setup.recommendation)(
        saveConfig = c =>
          saved :+= c
          if c == setup.previousConfig then
            if throws then throw java.io.IOException("restore failure") else Left("restore failure")
          else Right(()),
        migrate = (_, _) => throw java.io.IOException("migration failure"))
      assert(result.left.exists(m => m.contains("migration failure") && m.contains("restore failure")))
      assertEquals(saved, Vector(setup.nextConfig, setup.previousConfig))
    }

  for afterEffect <- Vector(false, true) do
    test(s"throwing initial settings save settles conservatively (after effect=$afterEffect)") {
      val setup = migrationSetup("settings-throw")
      var durable = setup.previousConfig
      var attempts = Vector.empty[AppConfig]
      var migrations = 0
      val result = ManagedOutputFolderSwitch.run(setup.previousConfig, setup.nextConfig, Some(setup.load), setup.recommendation)(
        saveConfig = c =>
          attempts :+= c
          if c == setup.nextConfig then
            if afterEffect then durable = c
            throw java.io.IOException("settings failure")
          durable = c
          Right(()),
        migrate = (_, _) => { migrations += 1; Left("unexpected") })
      assert(result.left.exists(_.contains("settings failure")))
      assertEquals(durable, setup.previousConfig)
      assertEquals(attempts, Vector(setup.nextConfig, setup.previousConfig))
      assertEquals(migrations, 0)
    }

  for afterSettings <- Vector(false, true) do
    test(s"throwing currentness check rejects safely (after settings=$afterSettings)") {
      val setup = migrationSetup("current-throw")
      var saved = Vector.empty[AppConfig]
      var checks = 0
      var migrations = 0
      val result = ManagedOutputFolderSwitch.run(setup.previousConfig, setup.nextConfig, Some(setup.load), setup.recommendation)(
        saveConfig = c => { saved :+= c; Right(()) },
        migrate = (_, _) => { migrations += 1; Left("unexpected") },
        isCurrent = () =>
          checks += 1
          if !afterSettings || checks == 2 then throw IllegalStateException("currentness failure")
          true)
      assert(result.isLeft)
      assertEquals(saved, if afterSettings then Vector(setup.nextConfig, setup.previousConfig) else Vector.empty)
      assertEquals(migrations, 0)
    }

  private final case class MigrationSetup(
      previousConfig: AppConfig,
      nextConfig: AppConfig,
      load: ManagedProjectLoad,
      recommendation: ManagedOutputFolderRepairRecommendation,
      currentOutput: Path,
      recommendedOutput: Path,
      recommended: Path
  )

  private def migrationSetup(label: String): MigrationSetup =
    val root = Files.createTempDirectory(s"sc4-output-switch-$label")
    fixtures :+= root
    val current = root.resolve("Plugins/899-submenus/zz_sc4-menu-builder")
    val recommended = root.resolve("Plugins/zz_sc4-menu-builder")
    val outputName = ManagedMenuProject.DefaultOutputFileName
    Files.createDirectories(current)
    val project = ManagedMenuProject.empty(s"project-$label")
    val projectPath = ManagedProjectStore.defaultPath(current)
    ManagedProjectStore.save(project, projectPath).fold(fail(_), _ => ())
    val currentOutput = current.resolve(outputName)
    Files.writeString(currentOutput, "generated output")
    val recommendation =
      ManagedOutputFolderRepairRecommendation(
        current,
        recommended,
        Vector(currentOutput),
        Vector(recommended.resolve(outputName)),
        Vector.empty
      )
    val previousConfig = AppConfig.Default.copy(outputFolder = current)
    MigrationSetup(
      previousConfig,
      previousConfig.copy(outputFolder = recommended),
      ManagedProjectLoad(project, projectPath, existed = true, diagnostics = Vector.empty),
      recommendation,
      currentOutput,
      recommended.resolve(outputName),
      recommended
    )
end ManagedOutputFolderSwitchSuite
