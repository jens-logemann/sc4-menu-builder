package ch.jevans.sc4menu.scan

import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState, PluginScanner}

import java.nio.file.Files
import java.util.concurrent.CancellationException

class PluginScannerSuite extends munit.FunSuite:
  test("classifies enabled and disabled plugin files") {
    assertEquals(PluginFile.classify(java.nio.file.Path.of("a.dat")), Some(PluginFileKind.Dat -> PluginFileState.Enabled))
    assertEquals(
      PluginFile.classify(java.nio.file.Path.of("a.dat.disabled")),
      Some(PluginFileKind.Dat -> PluginFileState.Disabled)
    )
    assertEquals(
      PluginFile.classify(java.nio.file.Path.of("lot.SC4Lot.DISABLED")),
      Some(PluginFileKind.Sc4Lot -> PluginFileState.Disabled)
    )
    assertEquals(PluginFile.classify(java.nio.file.Path.of("._a.dat")), None)
    assertEquals(PluginFile.classify(java.nio.file.Path.of("._lot.SC4Lot.DISABLED")), None)
  }

  test("scans plugin files without including disabled files when requested") {
    val root = Files.createTempDirectory("sc4-menu-builder-scanner")
    try
      Files.write(root.resolve("a.dat"), Array[Byte](1))
      Files.write(root.resolve("._a.dat"), Array[Byte](9))
      Files.write(root.resolve("b.dat.disabled"), Array[Byte](2))
      Files.write(root.resolve("ignore.txt"), Array[Byte](3))

      val result = PluginScanner().scan(root, includeDisabled = false)

      assertEquals(result.files.map(_.relativePath.toString), Vector("a.dat"))
      assertEquals(result.enabledFiles.size, 1)
      assertEquals(result.disabledFiles.size, 0)
    finally
      Files.deleteIfExists(root.resolve("ignore.txt"))
      Files.deleteIfExists(root.resolve("b.dat.disabled"))
      Files.deleteIfExists(root.resolve("._a.dat"))
      Files.deleteIfExists(root.resolve("a.dat"))
      Files.deleteIfExists(root)
  }

  test("records directory metadata for fast manifest validation") {
    val root = Files.createTempDirectory("sc4-menu-builder-scanner-directories")
    val nested = root.resolve("nested")
    try
      Files.createDirectory(nested)
      Files.write(nested.resolve("a.dat"), Array[Byte](1))

      val result = PluginScanner().scan(root, includeDisabled = false)

      assertEquals(result.files.map(_.relativePath.toString), Vector("nested/a.dat"))
      assertEquals(result.directories.map(_.relativePath.toString).sorted, Vector("", "nested"))
      assert(result.directories.forall(_.path.isAbsolute))
    finally
      Files.deleteIfExists(nested.resolve("a.dat"))
      Files.deleteIfExists(nested)
      Files.deleteIfExists(root)
  }

  test("scan cooperates with foreground cancellation") {
    val root = Files.createTempDirectory("sc4-menu-builder-scanner-cancel")
    try
      Files.write(root.resolve("a.dat"), Array[Byte](1))

      intercept[CancellationException] {
        PluginScanner().scan(
          root,
          includeDisabled = false,
          cancelIfRequested = () => throw CancellationException("foreground work")
        )
      }
    finally
      Files.deleteIfExists(root.resolve("a.dat"))
      Files.deleteIfExists(root)
  }

  test("returns plugin files in SC4 Windows-like load order") {
    val root = Files.createTempDirectory("sc4-menu-builder-scanner-load-order")
    val seba = root.resolve("899-submenus").resolve("sebamarynissen.sc4-submenu-collection").resolve("patches")
    val generated = root.resolve("899-submenus").resolve("zz_sc4-menu-builder")
    val synthetic = root.resolve("899-submenus").resolve("z_Synthetic Submenus").resolve("patches")
    val laterGenerated = root.resolve("899-submenus").resolve("z_zz_sc4-menu-builder-order-probe")
    try
      Vector(seba, generated, synthetic, laterGenerated).foreach(Files.createDirectories(_))
      Files.write(seba.resolve("simfox.treepack-vol02.dat"), Array[Byte](1))
      Files.write(generated.resolve("sc4-menu-builder-patches.dat"), Array[Byte](2))
      Files.write(synthetic.resolve("submenu-simfox.treepack-vol02.dat"), Array[Byte](3))
      Files.write(laterGenerated.resolve("sc4-menu-builder-order-probe.dat"), Array[Byte](4))

      val result = PluginScanner().scan(root, includeDisabled = false)

      assertEquals(
        result.files.map(_.relativePath.toString),
        Vector(
          "899-submenus/sebamarynissen.sc4-submenu-collection/patches/simfox.treepack-vol02.dat",
          "899-submenus/zz_sc4-menu-builder/sc4-menu-builder-patches.dat",
          "899-submenus/z_Synthetic Submenus/patches/submenu-simfox.treepack-vol02.dat",
          "899-submenus/z_zz_sc4-menu-builder-order-probe/sc4-menu-builder-order-probe.dat"
        )
      )
    finally
      Files.deleteIfExists(laterGenerated.resolve("sc4-menu-builder-order-probe.dat"))
      Files.deleteIfExists(synthetic.resolve("submenu-simfox.treepack-vol02.dat"))
      Files.deleteIfExists(generated.resolve("sc4-menu-builder-patches.dat"))
      Files.deleteIfExists(seba.resolve("simfox.treepack-vol02.dat"))
      Files.deleteIfExists(laterGenerated)
      Files.deleteIfExists(synthetic)
      Files.deleteIfExists(generated)
      Files.deleteIfExists(seba)
      Files.deleteIfExists(root.resolve("899-submenus").resolve("z_Synthetic Submenus"))
      Files.deleteIfExists(root.resolve("899-submenus").resolve("sebamarynissen.sc4-submenu-collection"))
      Files.deleteIfExists(root.resolve("899-submenus"))
      Files.deleteIfExists(root)
  }

  test("reports plugin folder scan progress") {
    val root = Files.createTempDirectory("sc4-menu-builder-scanner-progress")
    try
      Files.write(root.resolve("a.dat"), Array[Byte](1))
      Files.write(root.resolve("b.SC4Lot"), Array[Byte](2))
      Files.write(root.resolve("ignore.txt"), Array[Byte](3))
      val messages = Vector.newBuilder[String]

      val result = PluginScanner().scan(root, includeDisabled = false, progress = messages += _)

      assertEquals(result.files.size, 2)
      assert(messages.result().exists(_.contains("3 files visited, 2 plugin files found")))
    finally
      Files.deleteIfExists(root.resolve("ignore.txt"))
      Files.deleteIfExists(root.resolve("b.SC4Lot"))
      Files.deleteIfExists(root.resolve("a.dat"))
      Files.deleteIfExists(root)
  }
