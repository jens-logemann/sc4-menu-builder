package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}
import ch.jevans.sc4menu.ui.EntrySourceLocation

import java.nio.file.Path

class EntrySourceLocationSuite extends munit.FunSuite:
  test("resolves a relative exemplar source path to the scanned absolute file") {
    val file =
      pluginFile(
        absolute = Path.of("/synthetic/SC4/Plugins/shops/shop.dat"),
        relative = Path.of("shops/shop.dat")
      )

    val location = EntrySourceLocation.fromPath(Path.of("shops/shop.dat"), Vector(file))

    assertEquals(location.displayPath, Path.of("shops/shop.dat"))
    assertEquals(location.displayDirectory, Some(Path.of("shops")))
    assertEquals(location.absolutePath, Some(Path.of("/synthetic/SC4/Plugins/shops/shop.dat")))
    assertEquals(location.absoluteDirectory, Some(Path.of("/synthetic/SC4/Plugins/shops")))
    assertEquals(
      location.detailLines,
      Vector(
        I18n.text("details.fact.sourceFile", "shops/shop.dat")
      )
    )
  }

  test("keeps unresolved relative source paths displayable without inventing an absolute path") {
    val location = EntrySourceLocation.fromPath(Path.of("missing/shop.dat"), Vector.empty)

    assertEquals(location.displayPath, Path.of("missing/shop.dat"))
    assertEquals(location.displayDirectory, Some(Path.of("missing")))
    assertEquals(location.absolutePath, None)
  }

  test("absolute source paths are already revealable") {
    val path = Path.of("/synthetic/SC4/Plugins/shops/shop.dat")
    val location = EntrySourceLocation.fromPath(path, Vector.empty)

    assertEquals(location.displayPath, path)
    assertEquals(location.absolutePath, Some(path))
  }

  private def pluginFile(absolute: Path, relative: Path): PluginFile =
    PluginFile(
      path = absolute,
      relativePath = relative,
      kind = PluginFileKind.Dat,
      state = PluginFileState.Enabled,
      sizeBytes = 1L,
      modifiedMillis = 1L
    )
end EntrySourceLocationSuite
