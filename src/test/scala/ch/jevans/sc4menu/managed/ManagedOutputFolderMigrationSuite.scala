package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.managed.{
  ManagedMenuProject,
  ManagedOutputFolderMigration,
  ManagedOutputFolderRepairRecommendation,
  ManagedProjectStore
}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

class ManagedOutputFolderMigrationSuite extends munit.FunSuite:
  test("moves managed project and existing generated DBPF files to the recommended output folder") {
    val root = Files.createTempDirectory("sc4-output-migration")
    val current = root.resolve("Plugins/899-submenus/zz_sc4-menu-builder")
    val recommended = root.resolve("Plugins/zz_sc4-menu-builder")
    val outputName = "sc4-menu-builder-patches.dat"
    val currentOutput = current.resolve(outputName)
    val recommendedOutput = recommended.resolve(outputName)
    val project = ManagedMenuProject.empty("project-output-migration")
    Files.createDirectories(current)
    ManagedProjectStore.save(project, ManagedProjectStore.defaultPath(current)).fold(fail(_), identity)
    Files.writeString(currentOutput, "generated output", StandardCharsets.UTF_8)

    val result =
      ManagedOutputFolderMigration
        .migrate(project, ManagedProjectStore.defaultPath(current), recommendation(current, recommended, outputName))
        .fold(fail(_), identity)

    assertEquals(result.projectFile, ManagedProjectStore.defaultPath(recommended).toAbsolutePath.normalize())
    assertEquals(result.movedOutputFiles, Vector(currentOutput.toAbsolutePath.normalize() -> recommendedOutput.toAbsolutePath.normalize()))
    assert(!Files.exists(ManagedProjectStore.defaultPath(current)))
    assert(Files.exists(ManagedProjectStore.defaultPath(recommended)))
    assert(!Files.exists(currentOutput))
    assertEquals(Files.readString(recommendedOutput, StandardCharsets.UTF_8), "generated output")
  }

  test("does not overwrite existing managed files in the recommended output folder") {
    val root = Files.createTempDirectory("sc4-output-migration-blocked")
    val current = root.resolve("Plugins/899-submenus/zz_sc4-menu-builder")
    val recommended = root.resolve("Plugins/zz_sc4-menu-builder")
    val outputName = "sc4-menu-builder-patches.dat"
    val currentOutput = current.resolve(outputName)
    val recommendedOutput = recommended.resolve(outputName)
    val project = ManagedMenuProject.empty("project-output-migration")
    Files.createDirectories(current)
    Files.createDirectories(recommended)
    ManagedProjectStore.save(project, ManagedProjectStore.defaultPath(current)).fold(fail(_), identity)
    Files.writeString(currentOutput, "source output", StandardCharsets.UTF_8)
    Files.writeString(recommendedOutput, "existing output", StandardCharsets.UTF_8)

    val result =
      ManagedOutputFolderMigration.migrate(project, ManagedProjectStore.defaultPath(current), recommendation(current, recommended, outputName))

    assert(result.isLeft)
    assert(Files.exists(ManagedProjectStore.defaultPath(current)))
    assert(Files.exists(currentOutput))
    assertEquals(Files.readString(recommendedOutput, StandardCharsets.UTF_8), "existing output")
  }

  test("failed output move preserves exact original project bytes") {
    val root = Files.createTempDirectory("sc4-migration-preimage")
    val current = Files.createDirectories(root.resolve("current"))
    val target = Files.createDirectories(root.resolve("target"))
    val original = ManagedMenuProject.empty("original-on-disk")
    val path = ManagedProjectStore.defaultPath(current)
    ManagedProjectStore.save(original, path).fold(fail(_), identity)
    val before = Files.readAllBytes(path).toVector
    val output = Files.writeString(current.resolve("out.dat"), "original output")
    Files.writeString(target.resolve("blocked"), "not a directory")
    val plan = ManagedOutputFolderRepairRecommendation(current, target, Vector(output),
      Vector(target.resolve("blocked/out.dat")), Vector.empty)
    try
      assert(ManagedOutputFolderMigration.migrate(original.copy(projectId = "normalized-memory"), path, plan).isLeft)
      assertEquals(Files.readAllBytes(path).toVector, before)
      assertEquals(Files.readString(output), "original output")
    finally
      val walk = Files.walk(root)
      try
        import scala.jdk.CollectionConverters.*
        walk.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists(_))
      finally walk.close()
  }

  private def recommendation(
      current: Path,
      recommended: Path,
      outputName: String
  ): ManagedOutputFolderRepairRecommendation =
    ManagedOutputFolderRepairRecommendation(
      currentOutputFolder = current,
      recommendedOutputFolder = recommended,
      currentOutputFiles = Vector(current.resolve(outputName)),
      recommendedOutputFiles = Vector(recommended.resolve(outputName)),
      externalOverrideFiles = Vector(Path.of("899-submenus/z_Synthetic Submenus/patches/submenu-simfox.treepack-vol02.dat"))
    )
end ManagedOutputFolderMigrationSuite
