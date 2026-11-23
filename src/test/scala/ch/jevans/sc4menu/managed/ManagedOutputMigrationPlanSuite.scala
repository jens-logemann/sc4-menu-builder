package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.util.OutputWriteAdmission
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

class ManagedOutputMigrationPlanSuite extends munit.FunSuite:
  private def fixture(body: (Path, Path, ManagedOutputFolderRepairRecommendation) => Unit): Unit =
    val root = Files.createTempDirectory("sc4-plan-validation")
    val source = Files.createDirectories(root.resolve("source"))
    val target = root.resolve("target")
    val rec = ManagedOutputFolderRepairRecommendation(source, target,
      Vector(source.resolve("custom.output")), Vector(target.resolve("custom.output")), Vector.empty)
    try body(source, target, rec)
    finally
      val walk = Files.walk(root)
      try walk.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists(_))
      finally walk.close()

  private val malformed: Vector[(String, ManagedOutputFolderRepairRecommendation => ManagedOutputFolderRepairRecommendation)] = Vector(
    "unequal vectors" -> (r => r.copy(recommendedOutputFiles = Vector.empty)),
    "outside source" -> (r => r.copy(currentOutputFiles = Vector(r.currentOutputFolder.resolve("../outside")))),
    "nested target" -> (r => r.copy(recommendedOutputFiles = Vector(r.recommendedOutputFolder.resolve("nested/custom.output")))),
    "different basename" -> (r => r.copy(recommendedOutputFiles = Vector(r.recommendedOutputFolder.resolve("other")))),
    "duplicate path" -> (r => r.copy(currentOutputFiles = r.currentOutputFiles ++ r.currentOutputFiles,
      recommendedOutputFiles = r.recommendedOutputFiles ++ r.recommendedOutputFiles)),
    "case-only collision" -> (r => r.copy(currentOutputFiles = r.currentOutputFiles :+ r.currentOutputFolder.resolve("CUSTOM.OUTPUT"),
      recommendedOutputFiles = r.recommendedOutputFiles :+ r.recommendedOutputFolder.resolve("CUSTOM.OUTPUT"))),
    "project collision" -> (r => r.copy(currentOutputFiles = Vector(ManagedProjectStore.defaultPath(r.currentOutputFolder)),
      recommendedOutputFiles = Vector(ManagedProjectStore.defaultPath(r.recommendedOutputFolder)))),
    "equal roots" -> (r => r.copy(recommendedOutputFolder = r.currentOutputFolder)),
    "nested roots" -> (r => r.copy(recommendedOutputFolder = r.currentOutputFolder.resolve("nested")))
  )
  for (label, change) <- malformed do
    test(s"rejects $label before any migration write") {
      fixture { (source, target, rec) =>
        val project = ManagedMenuProject.empty("plan-test")
        val path = ManagedProjectStore.defaultPath(source)
        Files.writeString(path, "original project bytes")
        Files.writeString(rec.currentOutputFiles.head, "original output bytes")
        var writes = 0
        val io = new ManagedMigrationIO:
          override def save(p: ManagedMenuProject, at: Path, permit: OutputWriteAdmission.shared.StagedWritePermit) = { writes += 1; Right(()) }
          override def move(from: Path, to: Path): Unit = { writes += 1 }
          override def delete(at: Path): Unit = { writes += 1 }
        assert(ManagedOutputFolderMigration.migrateWithIO(project, path, change(rec), io).toEither.isLeft)
        assertEquals(writes, 0)
        assertEquals(Files.readString(path), "original project bytes")
        assertEquals(Files.readString(rec.currentOutputFiles.head), "original output bytes")
        assert(!Files.exists(target))
      }
    }

  test("wrong project root is rejected") {
    fixture { (source, _, rec) =>
      assert(ManagedOutputMigrationPlan.prepare(source.resolve("other-project"), rec).isLeft)
    }
  }
  test("normalizes paths and preserves custom and issue-backed ordered inventory") {
    fixture { (source, target, rec) =>
      val extra = "issue-backed.dat"
      val r = rec.copy(currentOutputFolder = source.resolve("../source"),
        currentOutputFiles = rec.currentOutputFiles :+ source.resolve(extra),
        recommendedOutputFiles = rec.recommendedOutputFiles :+ target.resolve(extra))
      val plan = ManagedOutputMigrationPlan.prepare(ManagedProjectStore.defaultPath(source), r).toOption.get
      assertEquals(plan.currentRoot, source)
      assertEquals(plan.outputPairs.map(_._1.getFileName.toString), Vector("custom.output", extra))
      assertEquals(plan.validateFiles(), Right(()))
      assert(!Files.exists(target))
    }
  }
  test("occupied destination is rejected even when source is missing") {
    fixture { (source, target, rec) =>
      Files.createDirectories(target)
      Files.writeString(rec.recommendedOutputFiles.head, "foreign output")
      val plan = ManagedOutputMigrationPlan.prepare(ManagedProjectStore.defaultPath(source), rec).toOption.get
      assert(plan.validateFiles().isLeft)
      assertEquals(Files.readString(rec.recommendedOutputFiles.head), "foreign output")
    }
  }
  test("rejects canonical root alias through a symlink ancestor") {
    fixture { (source, _, rec) =>
      val alias = Files.createSymbolicLink(source.getParent.resolve("alias"), source)
      val r = rec.copy(recommendedOutputFolder = alias.resolve("absent"),
        recommendedOutputFiles = Vector(alias.resolve("absent/custom.output")))
      assert(ManagedOutputMigrationPlan.prepare(ManagedProjectStore.defaultPath(source), r).toOption.get.validateFiles().isLeft)
    }
  }
  test("rejects hardlinked listed inputs") {
    fixture { (source, _, rec) =>
      Files.writeString(ManagedProjectStore.defaultPath(source), "bytes")
      Files.createLink(rec.currentOutputFiles.head, ManagedProjectStore.defaultPath(source))
      assert(ManagedOutputMigrationPlan.prepare(ManagedProjectStore.defaultPath(source), rec).toOption.get.validateFiles().isLeft)
    }
  }
  test("rejects final input symlink") {
    fixture { (source, _, rec) =>
      Files.writeString(ManagedProjectStore.defaultPath(source), "bytes")
      Files.createSymbolicLink(rec.currentOutputFiles.head, ManagedProjectStore.defaultPath(source))
      assert(ManagedOutputMigrationPlan.prepare(ManagedProjectStore.defaultPath(source), rec).toOption.get.validateFiles().isLeft)
    }
  }
  test("missing project and outputs retain supported migration behavior") {
    fixture { (source, target, rec) =>
      val result = ManagedOutputFolderMigration.migrate(ManagedMenuProject.empty("missing"), ManagedProjectStore.defaultPath(source), rec).toOption.get
      assertEquals(result.movedProjectFile, false)
      assertEquals(result.missingOutputFiles, rec.currentOutputFiles)
      assert(Files.exists(ManagedProjectStore.defaultPath(target)))
    }
  }
