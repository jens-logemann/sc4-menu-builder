package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.dbpf.DbpfPackageWriter
import java.nio.file.{Files, Path}
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference
import scala.jdk.CollectionConverters.*

class ManagedMigrationWriteAdmissionSuite extends munit.FunSuite:
  private class Fixture:
    val root = Files.createTempDirectory("sc4-migration-write-admission")
    val source = Files.createDirectories(root.resolve("source"))
    val target = root.resolve("target")
    val project = ManagedMenuProject.empty("original")
    val projectPath = ManagedProjectStore.defaultPath(source)
    val output = Files.writeString(source.resolve("patch.dat"), "original output")
    val plan = ManagedOutputFolderRepairRecommendation(source, target, Vector(output), Vector(target.resolve("patch.dat")), Vector.empty)
    assertEquals(ManagedProjectStore.save(project, projectPath), Right(()))
    val originalBytes = Files.readAllBytes(projectPath).toVector
    def migrate(io: ManagedMigrationIO = new ManagedMigrationIO {}) =
      ManagedOutputFolderMigration.migrateWithIO(project, projectPath, plan, io)
    def cleanup(): Unit =
      val walk = Files.walk(root)
      try walk.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists(_))
      finally walk.close()

  for kind <- Vector("project", "DAT") do
    test(s"migration refuses a $kind writer admitted before serialization completes") {
      val f = new Fixture
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val result = AtomicReference[Either[String, Unit]]()
      def hold(): Unit =
        entered.countDown()
        require(release.await(5, TimeUnit.SECONDS))
      val writer = new Thread(() => result.set(
        if kind == "project" then ManagedProjectStore.saveWithStore(f.project.copy(projectId = "writer"), f.projectPath) { (props, out) =>
          props.store(out, "held project")
          hold()
        }
        else DbpfPackageWriter.writeAtomically(f.output, 0) { path =>
          Files.writeString(path, "new output")
          hold()
        }.map(_ => ())))
      writer.start()
      try
        assert(entered.await(5, TimeUnit.SECONDS))
        val migration = f.migrate()
        assert(migration.isInstanceOf[ManagedOutputFolderMigrationOutcome.Failed], "Must reject before moving any source")
        assertEquals(Files.readAllBytes(f.projectPath).toVector, f.originalBytes)
        assertEquals(Files.readString(f.output), "original output")
        assert(!Files.exists(f.target), "Rejected admission must not create the destination")
        release.countDown()
        writer.join(5000)
        assert(!writer.isAlive)
        assertEquals(result.get(), Right(()))
        assert(f.migrate().isInstanceOf[ManagedOutputFolderMigrationOutcome.Succeeded], "Writer settlement releases admission")
      finally
        release.countDown()
        writer.join(5000)
        f.cleanup()
    }

  test("migration blocks both roots while staging and permits only its private project stage") {
    val f = new Fixture
    val attempted = scala.collection.mutable.ArrayBuffer.empty[Either[String, Unit]]
    val unrelated = f.root.resolve("unrelated/project.properties")
    var encodingCalls = 0
    try
      val outcome = f.migrate(new ManagedMigrationIO:
        override def save(project: ManagedMenuProject, path: Path,
            permit: ch.jevans.sc4menu.util.OutputWriteAdmission.shared.StagedWritePermit) =
          attempted += ManagedProjectStore.save(project, f.projectPath)
          attempted += ManagedProjectStore.save(project, ManagedProjectStore.defaultPath(f.target))
          for at <- Vector(f.output, f.target.resolve("patch.dat")) do
            attempted += DbpfPackageWriter.writeAtomically(at, 0)(_ => encodingCalls += 1).map(_ => ())
          attempted += ManagedProjectStore.save(project, unrelated)
          super.save(project, path, permit))
      assert(outcome.isInstanceOf[ManagedOutputFolderMigrationOutcome.Succeeded])
      assert(attempted.take(4).forall(_.isLeft))
      assertEquals(attempted.last, Right(()))
      assertEquals(encodingCalls, 0)
      assertEquals(ManagedProjectStore.load(ManagedProjectStore.defaultPath(f.target)), Right(f.project))
      assertEquals(ManagedProjectStore.save(f.project, f.projectPath), Right(()), "Lease releases after success")
    finally f.cleanup()
  }

  test("migration keeps admission during recovery and releases after failure") {
    val f = new Fixture
    var moves = 0
    var duringRecovery: Option[Either[String, Unit]] = None
    try
      val outcome = f.migrate(new ManagedMigrationIO:
        override def move(from: Path, to: Path): Unit =
          moves += 1
          if moves == 2 then throw java.io.IOException("install failure")
          if moves == 3 then duringRecovery = Some(ManagedProjectStore.save(f.project, f.projectPath))
          super.move(from, to))
      assert(outcome.isInstanceOf[ManagedOutputFolderMigrationOutcome.Failed])
      assert(duringRecovery.exists(_.isLeft))
      assertEquals(Files.readAllBytes(f.projectPath).toVector, f.originalBytes)
      assertEquals(Files.readString(f.output), "original output")
      assertEquals(ManagedProjectStore.save(f.project, f.projectPath), Right(()))
    finally f.cleanup()
  }

  test("failed project and DAT encoding release writer admission and permit a later migration") {
    val f = new Fixture
    try
      assert(ManagedProjectStore.saveWithStore(f.project, f.projectPath)((_, _) => throw java.io.IOException("encode")).isLeft)
      assert(DbpfPackageWriter.writeAtomically(f.output, 0)(_ => throw java.io.IOException("encode")).isLeft)
      assert(f.migrate().isInstanceOf[ManagedOutputFolderMigrationOutcome.Succeeded])
    finally f.cleanup()
  }
