package ch.jevans.sc4menu.config

import ch.jevans.sc4menu.config.AppPaths

import java.nio.file.Files

class AppPathsSuite extends munit.FunSuite:
  test("uses project root when code source is inside sbt target classes") {
    val root = Files.createTempDirectory("sc4-menu-root")
    val classes = root.resolve("target").resolve("scala-3.8.2").resolve("classes")
    try
      Files.createDirectories(classes)
      Files.writeString(root.resolve("build.sbt"), "name := \"test\"")

      val base = AppPaths.baseDirectoryFrom(classes, root.resolve("elsewhere"))

      assertEquals(base, root)
    finally
      Files.deleteIfExists(root.resolve("build.sbt"))
      Files.deleteIfExists(classes)
      Files.deleteIfExists(classes.getParent)
      Files.deleteIfExists(classes.getParent.getParent)
      Files.deleteIfExists(root)
  }

  test("uses jar parent when no project root can be found") {
    val root = Files.createTempDirectory("sc4-menu-jar")
    val jar = root.resolve("sc4-menu-builder.jar")
    try
      Files.writeString(jar, "")

      val base = AppPaths.baseDirectoryFrom(jar, root.resolve("elsewhere"))

      assertEquals(base, root)
    finally
      Files.deleteIfExists(jar)
      Files.deleteIfExists(root)
  }
end AppPathsSuite
