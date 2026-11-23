package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{MenuReorderOrigin, PatchedItemKind}

import java.nio.file.Files
import java.util.Properties

class ManagedProjectDecodeBoundsSuite extends munit.FunSuite:
  private def decodeWithCount(key: String, value: String): Either[String, ManagedMenuProject] =
    val root = Files.createTempDirectory("managed-count-contract")
    val path = root.resolve("project.properties")
    val entry = ManagedMenuProject.entry(PatchedItemKind.Building, 1, 2)
    val change = ManagedMenuChange("reorder", ManagedMenuOperation.Reorder("0xAAAA0001",
      Vector(entry), Set(entry), Vector(-96), MenuReorderOrigin.Explicit))
    val project = ManagedMenuProject.empty("bounds").copy(changes = Vector(change)).withDefaultExportSet()
    try
      assertEquals(ManagedProjectStore.save(project, path), Right(()))
      val props = Properties()
      val input = Files.newInputStream(path)
      try props.load(input)
      finally input.close()
      props.setProperty(key, value)
      val output = Files.newOutputStream(path)
      try props.store(output, "synthetic invalid count")
      finally output.close()
      ManagedProjectStore.load(path)
    finally
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)

  test("negative top-level record counts are rejected rather than silently losing intent") {
    for key <- Vector("change.count", "exportSet.count", "locationReview.count") do
      val result = decodeWithCount(key, "-1")
      assert(result.isLeft, s"$key accepted a negative count")
      assert(result.left.toOption.exists(_.contains(key)))
  }

  test("negative nested collection counts are rejected rather than migrating as empty") {
    for key <- Vector("change.0.entry.count", "change.0.changedEntry.count", "change.0.orderValue.count", "exportSet.0.change.count") do
      val result = decodeWithCount(key, "-1")
      assert(result.isLeft, s"$key accepted a negative count")
      assert(result.left.toOption.exists(_.contains(key)))
  }

  test("tiny projects reject enormous declared counts before traversing records") {
    for key <- Vector("change.count", "exportSet.count", "locationReview.count", "change.0.entry.count",
        "change.0.changedEntry.count", "change.0.orderValue.count", "exportSet.0.change.count") do
      val result = decodeWithCount(key, Int.MaxValue.toString)
      assert(result.left.toOption.exists(_.contains(key)), s"$key did not report its invalid count")
  }

  test("count bounds and first record errors stop further decoding") {
    var visited = Vector.empty[Int]
    def read(index: Int): Either[String, Int] =
      visited :+= index
      if index == 1 then Left("broken record") else Right(index)
    assert(ManagedProjectCollections.read(Int.MaxValue, 3, "items.count")(read).isLeft)
    assertEquals(visited, Vector.empty)
    assertEquals(ManagedProjectCollections.read(3, 3, "items.count")(read), Left("broken record"))
    assertEquals(visited, Vector(0, 1))
  }

  test("large valid project preserves changes and export membership") {
    val root = Files.createTempDirectory("managed-large-contract")
    val path = root.resolve("project.properties")
    val changes = (0 until 5000).iterator.map { index =>
      ManagedMenuChange(s"change-$index", ManagedMenuOperation.AddAssignment("0xAAAA0001",
        ManagedMenuProject.entry(PatchedItemKind.Building, 1, index)))
    }.toVector
    val project = ManagedMenuProject.empty("large").copy(changes = changes).withDefaultExportSet()
    try
      assertEquals(ManagedProjectStore.save(project, path), Right(()))
      assertEquals(ManagedProjectStore.load(path), Right(project))
    finally
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)
  }
end ManagedProjectDecodeBoundsSuite
