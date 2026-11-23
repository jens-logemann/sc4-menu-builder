package ch.jevans.sc4menu.scan

import ch.jevans.sc4menu.scan.{CoreGameScanner, PluginFileKind, PluginFileState}

import java.nio.file.Files

class CoreGameScannerSuite extends munit.FunSuite:
  test("collects only expected SimCity core DAT files") {
    val root = Files.createTempDirectory("sc4-core-game")
    try
      Files.write(root.resolve("SimCity_1.dat"), Array[Byte](1, 2, 3))
      Files.write(root.resolve("SimCity_3.dat"), Array[Byte](4))
      Files.write(root.resolve("Other.dat"), Array[Byte](5))

      val result = CoreGameScanner().scan(Some(root))

      assertEquals(result.files.map(_.relativePath.toString), Vector("SimCity_1.dat", "SimCity_3.dat"))
      assert(result.files.forall(_.kind == PluginFileKind.Dat))
      assert(result.files.forall(_.state == PluginFileState.Enabled))
      assertEquals(result.diagnostics.size, 3)
    finally
      Files.deleteIfExists(root.resolve("Other.dat"))
      Files.deleteIfExists(root.resolve("SimCity_3.dat"))
      Files.deleteIfExists(root.resolve("SimCity_1.dat"))
      Files.deleteIfExists(root)
  }

  test("collects configured locale DAT file") {
    val root = Files.createTempDirectory("sc4-locale")
    val english = root.resolve("English")
    val locale = english.resolve("SimCityLocale.dat")
    try
      Files.createDirectories(english)
      Files.write(locale, Array[Byte](1, 2, 3))

      val result = CoreGameScanner().scanLocale(Some(locale))

      assertEquals(result.files.map(_.relativePath.toString), Vector("SimCityLocale.dat"))
      assert(result.files.forall(_.kind == PluginFileKind.Dat))
      assert(result.files.forall(_.state == PluginFileState.Enabled))
      assertEquals(result.diagnostics, Vector.empty)
    finally
      Files.deleteIfExists(locale)
      Files.deleteIfExists(english)
      Files.deleteIfExists(root)
  }
end CoreGameScannerSuite
