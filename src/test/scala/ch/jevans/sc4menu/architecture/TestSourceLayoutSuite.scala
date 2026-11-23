package ch.jevans.sc4menu.architecture

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

class TestSourceLayoutSuite extends munit.FunSuite:
  test("test source packages match their directory layout") {
    val sourceRoot = Path.of("src/test/scala").toAbsolutePath.normalize()
    val stream = Files.walk(sourceRoot)
    val sourceFiles =
      try
        stream.iterator().asScala
          .filter(path => Files.isRegularFile(path) && path.getFileName.toString.endsWith(".scala"))
          .toVector
          .sortBy(_.toString)
      finally stream.close()

    val mismatches = sourceFiles.flatMap { sourceFile =>
      val expectedPackage =
        sourceRoot.relativize(sourceFile.getParent).iterator().asScala.map(_.toString).mkString(".")
      val declaredPackage =
        Files.readAllLines(sourceFile, StandardCharsets.UTF_8).asScala
          .iterator
          .map(_.trim)
          .collectFirst { case line if line.startsWith("package ") => line.stripPrefix("package ").trim }
      Option.when(declaredPackage != Some(expectedPackage))(
        s"${sourceRoot.relativize(sourceFile)}: expected '$expectedPackage', found '${declaredPackage.getOrElse("<none>")}'"
      )
    }

    assertEquals(mismatches, Vector.empty)
  }
end TestSourceLayoutSuite
