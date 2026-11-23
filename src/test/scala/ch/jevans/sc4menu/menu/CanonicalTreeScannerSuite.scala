package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.menu.CanonicalTreeScanner

import java.nio.file.Files

class CanonicalTreeScannerSuite extends munit.FunSuite:
  test("collects canonical submenu directories without requiring DBPF files") {
    val root = Files.createTempDirectory("canonical-tree")
    val parks = root.resolve("Civics_SbMn").resolve("Park_SbMn")
    try
      Files.createDirectories(parks)

      val tree = CanonicalTreeScanner().scan(root)

      assertEquals(tree.directories.map(_.label), Vector("Civics", "Park"))
      assertEquals(tree.buttonCount, 0)
    finally
      Files.deleteIfExists(parks)
      Files.deleteIfExists(root.resolve("Civics_SbMn"))
      Files.deleteIfExists(root)
  }
