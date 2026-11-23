package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.util.OutputWriteAdmission
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

class ManagedMigrationRecoverySuite extends munit.FunSuite:
  import ManagedOutputFolderMigrationOutcome.*

  for failedMove <- 1 to 4; afterEffect <- Vector(false, true) do
    test(s"move $failedMove failure preserves original bytes and outputs (afterEffect=$afterEffect)") {
      fixture { f =>
        var calls = 0
        val io = new ManagedMigrationIO:
          override def move(source: Path, target: Path): Unit =
            calls += 1
            if calls == failedMove && !afterEffect then throw java.io.IOException("injected move failure")
            super.move(source, target)
            if calls == failedMove && afterEffect then throw java.io.IOException("injected post-effect failure")
        val result = f.run(io)
        assert(result.isInstanceOf[Failed])
        f.assertRestored()
        assertEquals(f.stagingDirectories, Vector.empty)
      }
    }

  test("stage save failure performs no source move") {
    fixture { f =>
      val result = f.run(new ManagedMigrationIO:
        override def save(project: ManagedMenuProject, path: Path, permit: OutputWriteAdmission.shared.StagedWritePermit) = Left("injected staging failure")
        override def move(source: Path, target: Path) = fail("Unexpected source move"))
      assert(result.isInstanceOf[Failed])
      f.assertRestored()
      assertEquals(f.stagingDirectories, Vector.empty)
    }
  }

  test("partial failed stage save retains uncertain artifact and reports its exact path") {
    fixture { f =>
      var staged: Path = null
      val result = f.run(new ManagedMigrationIO:
        override def save(project: ManagedMenuProject, path: Path, permit: OutputWriteAdmission.shared.StagedWritePermit) =
          staged = path
          Files.writeString(path, "partial bytes")
          Left("injected partial staging failure"))
      val recovery = result.asInstanceOf[RecoveryRequired]
      assert(recovery.artifacts.exists(_.path == staged))
      assertEquals(Files.readString(staged), "partial bytes")
      assert(result.toEither.left.toOption.get.contains(staged.toString))
      f.assertRestored()
    }
  }

  test("failed rollback reports retained output instead of silently discarding restoration failure") {
    fixture { f =>
      var calls = 0
      val result = f.run(new ManagedMigrationIO:
        override def move(source: Path, target: Path): Unit =
          calls += 1
          if calls == 2 || calls == 3 then throw java.io.IOException("injected recovery failure")
          super.move(source, target))
      val recovery = result.asInstanceOf[RecoveryRequired]
      assert(recovery.artifacts.exists(a => a.path == f.targets.head && a.destination.contains(f.sources.head)))
      assertEquals(Files.readString(f.targets.head), "output 1")
      assertEquals(Files.readAllBytes(f.projectPath).toVector, f.originalBytes)
      assert(!Files.exists(f.sources.head))
    }
  }

  test("source collision preserves both files and recovery continues for independent outputs") {
    fixture { f =>
      var calls = 0
      val third = Files.writeString(f.current.resolve("three.dat"), "output 3")
      val plan = f.plan.copy(currentOutputFiles = f.sources :+ third,
        recommendedOutputFiles = f.targets :+ f.target.resolve("three.dat"))
      val result = ManagedOutputFolderMigration.migrateWithIO(f.changed, f.projectPath, plan, new ManagedMigrationIO:
        override def move(source: Path, target: Path): Unit =
          calls += 1
          if calls == 3 then
            Files.writeString(f.sources.head, "new source owner")
            throw java.io.IOException("third output failed")
          super.move(source, target))
      val recovery = result.asInstanceOf[RecoveryRequired]
      assert(recovery.artifacts.exists(_.path == f.targets.head))
      assertEquals(Files.readString(f.sources.head), "new source owner")
      assertEquals(Files.readString(f.targets.head), "output 1")
      assertEquals(Files.readString(f.sources(1)), "output 2")
      assertEquals(Files.readAllBytes(f.projectPath).toVector, f.originalBytes)
    }
  }

  test("changed moved output is retained rather than restored or deleted") {
    fixture { f =>
      var calls = 0
      val result = f.run(new ManagedMigrationIO:
        override def move(source: Path, target: Path): Unit =
          calls += 1
          if calls == 2 then
            Files.writeString(f.targets.head, "replacement owner")
            throw java.io.IOException("second output failed")
          super.move(source, target))
      assert(result.asInstanceOf[RecoveryRequired].artifacts.exists(_.path == f.targets.head))
      assertEquals(Files.readString(f.targets.head), "replacement owner")
      assert(!Files.exists(f.sources.head))
      assertEquals(Files.readAllBytes(f.projectPath).toVector, f.originalBytes)
    }
  }

  test("project source collision retains exact original backup and leaves the newer project untouched") {
    fixture { f =>
      var backup: Path = null
      var calls = 0
      val result = f.run(new ManagedMigrationIO:
        override def move(source: Path, target: Path): Unit =
          calls += 1
          if calls == 3 then backup = target
          if calls == 4 then
            Files.writeString(f.projectPath, "new project owner")
            throw java.io.IOException("project installation failed")
          super.move(source, target))
      assert(result.asInstanceOf[RecoveryRequired].artifacts.exists(_.path == backup))
      assertEquals(Files.readAllBytes(backup).toVector, f.originalBytes)
      assertEquals(Files.readString(f.projectPath), "new project owner")
      f.sources.zipWithIndex.foreach { (path, index) => assertEquals(Files.readString(path), s"output ${index + 1}") }
    }
  }

  test("backup cleanup failure preserves committed success and reports retained original bytes") {
    fixture { f =>
      val result = f.run(new ManagedMigrationIO:
        override def delete(path: Path): Unit =
          if path.getFileName == f.projectPath.getFileName && path.getParent.getParent == f.current then
            throw java.io.IOException("backup cleanup failure")
          super.delete(path))
      val saved = result.asInstanceOf[Succeeded].result
      assert(saved.retainedRecovery.nonEmpty)
      val backup = saved.retainedRecovery.find(_.destination.contains(f.projectPath)).get.path
      assertEquals(Files.readAllBytes(backup).toVector, f.originalBytes)
      assertEquals(ManagedProjectStore.load(saved.projectFile).toOption.get.projectId, f.changed.projectId)
      assert(!Files.exists(f.projectPath))
      assert(result.toEither.isRight)
      f.targets.zipWithIndex.foreach { (path, index) => assertEquals(Files.readString(path), s"output ${index + 1}") }
    }
  }

  test("changed backup is never deleted during committed cleanup") {
    fixture { f =>
      var backup: Path = null
      var calls = 0
      val result = f.run(new ManagedMigrationIO:
        override def move(source: Path, target: Path): Unit =
          calls += 1
          if calls == 3 then backup = target
          super.move(source, target)
          if calls == 4 then Files.writeString(backup, "different backup owner"))
      assert(result.asInstanceOf[Succeeded].result.retainedRecovery.exists(_.path == backup))
      assertEquals(Files.readString(backup), "different backup owner")
    }
  }

  test("dangling project target symlink counts as occupied") {
    fixture { f =>
      val target = ManagedProjectStore.defaultPath(f.target)
      Files.createSymbolicLink(target, f.root.resolve("absent"))
      assert(f.run(new ManagedMigrationIO {}).isInstanceOf[Failed])
      assert(Files.isSymbolicLink(target))
      f.assertRestored()
    }
  }

  test("nonregular source is rejected before staging or source mutation") {
    fixture { f =>
      val source = f.sources.head
      Files.delete(source)
      val external = Files.writeString(f.root.resolve("other"), "other bytes")
      Files.createSymbolicLink(source, external)
      assert(f.run(new ManagedMigrationIO {}).isInstanceOf[Failed])
      assert(Files.isSymbolicLink(source))
      assertEquals(Files.readString(external), "other bytes")
      assertEquals(f.stagingDirectories, Vector.empty)
      assertEquals(Files.readAllBytes(f.projectPath).toVector, f.originalBytes)
    }
  }

  test("post-move ownership capture failure reports uncertainty without following a swapped link") {
    fixture { f =>
      val held = f.root.resolve("held-original")
      val external = Files.writeString(f.root.resolve("other"), "other bytes")
      val result = f.run(new ManagedMigrationIO:
        override def move(source: Path, target: Path): Unit =
          super.move(source, target)
          if target == f.targets.head then
            Files.move(target, held)
            Files.createSymbolicLink(target, external))
      assert(result.asInstanceOf[RecoveryRequired].artifacts.exists(_.path == f.targets.head))
      assertEquals(Files.readString(held), "output 1")
      assert(Files.isSymbolicLink(f.targets.head))
      assertEquals(Files.readString(external), "other bytes")
      assertEquals(Files.readAllBytes(f.projectPath).toVector, f.originalBytes)
    }
  }

  test("success installs normalized project and leaves no private staging") {
    fixture { f =>
      val saved = f.run(new ManagedMigrationIO {}).asInstanceOf[Succeeded].result
      assertEquals(saved.retainedRecovery, Vector.empty)
      assertEquals(ManagedProjectStore.load(saved.projectFile).toOption.get.projectId, f.changed.projectId)
      assert(!Files.exists(f.projectPath))
      assertEquals(f.stagingDirectories, Vector.empty)
    }
  }

  test("directory ownership capture failure reports the created path without deleting it") {
    fixture { f =>
      var created: Path = null
      val result = f.run(new ManagedMigrationIO:
        override def directoryKey(path: Path): Option[AnyRef] =
          created = path
          throw java.io.IOException("directory identity unavailable"))
      assert(result.asInstanceOf[RecoveryRequired].artifacts.exists(_.path == created))
      assert(Files.isDirectory(created))
      f.assertRestored()
    }
  }

  test("missing source project is created once and missing outputs remain diagnosed") {
    fixture { f =>
      Files.delete(f.projectPath)
      Files.delete(f.sources.last)
      var saves = 0
      val result = f.run(new ManagedMigrationIO:
        override def save(project: ManagedMenuProject, path: Path, permit: OutputWriteAdmission.shared.StagedWritePermit) =
          saves += 1
          super.save(project, path, permit)).asInstanceOf[Succeeded].result
      assertEquals(saves, 1)
      assert(!result.movedProjectFile)
      assertEquals(result.missingOutputFiles, Vector(f.sources.last))
      assertEquals(result.movedOutputFiles, Vector(f.sources.head -> f.targets.head))
      assertEquals(ManagedProjectStore.load(result.projectFile).toOption.get.projectId, f.changed.projectId)
      assertEquals(result.retainedRecovery, Vector.empty)
      assertEquals(f.stagingDirectories, Vector.empty)
    }
  }

  test("existence probing treats only missing paths as absent, preserving inaccessible-artifact errors") {
    val path = Path.of("/tmp/migration-probe")
    assert(!ManagedMigrationFileIdentity.existsWith(path, _ => throw java.nio.file.NoSuchFileException(path.toString)))
    intercept[java.nio.file.AccessDeniedException] {
      ManagedMigrationFileIdentity.existsWith(path, _ => throw java.nio.file.AccessDeniedException(path.toString))
    }
    intercept[java.io.IOException] {
      ManagedMigrationFileIdentity.existsWith(path, _ => throw java.io.IOException("unreadable artifact"))
    }
  }

  private final class Fixture:
    val root = Files.createTempDirectory("sc4-migration-recovery")
    val current = Files.createDirectories(root.resolve("current"))
    val target = Files.createDirectories(root.resolve("target"))
    val projectPath = ManagedProjectStore.defaultPath(current)
    val original = ManagedMenuProject.empty("original")
    val changed = original.copy(projectId = "normalized")
    ManagedProjectStore.save(original, projectPath).fold(fail(_), identity)
    val originalBytes = Files.readAllBytes(projectPath).toVector
    val sources = Vector("one.dat", "two.dat").zipWithIndex.map { (name, index) =>
      Files.writeString(current.resolve(name), s"output ${index + 1}") }
    val targets = sources.map(path => target.resolve(path.getFileName))
    val plan = ManagedOutputFolderRepairRecommendation(current, target, sources, targets, Vector.empty)
    def run(io: ManagedMigrationIO) = ManagedOutputFolderMigration.migrateWithIO(changed, projectPath, plan, io)
    def assertRestored(): Unit =
      assertEquals(Files.readAllBytes(projectPath).toVector, originalBytes)
      sources.zipWithIndex.foreach { (path, index) => assertEquals(Files.readString(path), s"output ${index + 1}") }
      assert(!Files.exists(ManagedProjectStore.defaultPath(target)))
    def stagingDirectories: Vector[Path] =
      val walk = Files.walk(root)
      try walk.iterator().asScala.filter(_.getFileName.toString.startsWith(".sc4-menu-migration-")).toVector
      finally walk.close()
    def close(): Unit =
      val walk = Files.walk(root)
      try walk.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists(_))
      finally walk.close()

  private def fixture(body: Fixture => Unit): Unit =
    val value = new Fixture
    try body(value)
    finally value.close()
