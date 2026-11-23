package ch.jevans.sc4menu.util

import java.nio.file.Path

class OutputWriteAdmissionSuite extends munit.FunSuite:
  private val root = Path.of("/tmp/sc4-admission")
  test("writers are concurrent but block migration across normalized nested paths") {
    val registry = new OutputWriteAdmission
    val one = registry.reserveWrite(root.resolve("nested/../nested/one.dat")).toOption.get
    val two = registry.reserveWrite(root.resolve("nested/two.dat")).toOption.get
    assert(registry.reserveMigration(Vector(root)).isLeft)
    one.close()
    one.close()
    assert(registry.reserveMigration(Vector(root)).isLeft)
    two.close()
    val migration = registry.reserveMigration(Vector(root)).toOption.get
    assert(registry.reserveWrite(root.resolve("nested/file.dat")).isLeft)
    assert(registry.reserveMigration(Vector(root.resolve("nested"))).isLeft)
    assert(registry.reserveMigration(Vector(root.getParent)).isLeft)
    migration.close()
    migration.close()
    assertEquals(registry.activeCount, 0)
  }

  test("unrelated roots remain independently admitted") {
    val registry = new OutputWriteAdmission
    val migration = registry.reserveMigration(Vector(root.resolve("one"), root.resolve("two"))).toOption.get
    val writer = registry.reserveWrite(root.resolve("three/file.dat")).toOption.get
    val other = registry.reserveMigration(Vector(root.resolve("four"))).toOption.get
    assertEquals(registry.activeCount, 3)
    writer.close()
    migration.close()
    other.close()
    assertEquals(registry.activeCount, 0)
  }

  test("staged permits admit one exact file of an active migration") {
    val registry = new OutputWriteAdmission
    val migration = registry.reserveMigration(Vector(root)).toOption.get
    val path = root.resolve("private-stage/project.properties")
    val permit = migration.permitStagedWrite(path)
    assert(registry.reserveWrite(root.resolve("other.properties"), Some(permit)).isLeft)
    val stage = registry.reserveWrite(path, Some(permit)).toOption.get
    assert(registry.reserveWrite(path, Some(permit)).isLeft)
    assert(registry.reserveWrite(path).isLeft)
    stage.close()
    val retired = migration.permitStagedWrite(root.resolve("retired.properties"))
    migration.close()
    assert(registry.reserveWrite(root.resolve("retired.properties"), Some(retired)).isLeft)
    intercept[IllegalArgumentException](migration.permitStagedWrite(path))
    assertEquals(registry.activeCount, 0)
  }

  test("stage permit cannot authorize paths outside migration roots") {
    val registry = new OutputWriteAdmission
    val migration = registry.reserveMigration(Vector(root)).toOption.get
    try
      intercept[IllegalArgumentException](migration.permitStagedWrite(root.resolve("../outside.properties")))
      intercept[IllegalArgumentException](migration.permitStagedWrite(root))
    finally migration.close()
  }

  test("ancestor file writes cannot occupy a future migration directory") {
    val registry = new OutputWriteAdmission
    val parent = root.resolve("future-parent")
    val target = parent.resolve("target")
    val writer = registry.reserveWrite(parent).toOption.get
    assert(registry.reserveMigration(Vector(target)).isLeft)
    writer.close()
    val migration = registry.reserveMigration(Vector(target)).toOption.get
    assert(registry.reserveWrite(parent).isLeft)
    migration.close()
    assertEquals(registry.activeCount, 0)
  }
