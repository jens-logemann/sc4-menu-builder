package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.cache.{CanonicalTreeCache, CanonicalTreeCacheStatus}
import ch.jevans.sc4menu.menu.{CanonicalTree, CanonicalTreeButton, CanonicalTreeDirectory, SubmenuButtonDefinition}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.scan.{DiagnosticSeverity, ScanDiagnostic}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

class CanonicalTreeCacheSuite extends munit.FunSuite:
  test("round-trips a canonical tree source") {
    val root = Files.createTempDirectory("sc4-canonical-cache-root")
    val cachePath = Files.createTempDirectory("sc4-canonical-cache").resolve("tree.bin")
    try
      Files.createDirectories(root.resolve("Commercial_SbMn"))
      val tree =
        CanonicalTree(
          root = root,
          directories = Vector(
            CanonicalTreeDirectory(Path.of("Commercial_SbMn"), "Commercial_SbMn", "Commercial", depth = 1)
          ),
          buttons = Vector(
            CanonicalTreeButton(
              relativePath = Path.of("Commercial_SbMn/submenu-cs.dat"),
              directory = Path.of("Commercial_SbMn"),
              definition = Some(
                SubmenuButtonDefinition(
                  entryTgi = TgiKey(0x6534284a, 0x11111111, 0x22222222),
                  buttonId = Some("0x12345678"),
                  parentId = Some("commercial"),
                  buttonClass = Some("0x00000001"),
                  order = Some("0x00000005"),
                  icon = Some("0x87654321"),
                  nameKey = Some(TgiKey(0x2026960b, 0x6a386d26, 0x12345678)),
                  descriptionKey = None
                )
              )
            )
          ),
          diagnostics = Vector(ScanDiagnostic(Some(root), DiagnosticSeverity.Warning, "sample"))
        )
      val cache = CanonicalTreeCache(cachePath)

      assertEquals(cache.save(root, tree), Right(()))
      val loaded = cache.load(root)

      assertEquals(loaded.status, CanonicalTreeCacheStatus.Hit)
      assertEquals(loaded.result.map(_.directories), Some(tree.directories))
      assertEquals(loaded.result.map(_.buttons), Some(tree.buttons))
      assertEquals(loaded.result.map(_.diagnostics), Some(tree.diagnostics))
    finally
      deleteTree(root)
      deleteTree(cachePath.getParent)
  }

  test("treats changed canonical tree contents as a cache miss without deleting the old cache") {
    val root = Files.createTempDirectory("sc4-canonical-cache-root")
    val cachePath = Files.createTempDirectory("sc4-canonical-cache").resolve("tree.bin")
    try
      val tree = CanonicalTree(root, Vector.empty, Vector.empty, Vector.empty)
      val cache = CanonicalTreeCache(cachePath)

      assertEquals(cache.save(root, tree), Right(()))
      Files.write(root.resolve("submenu-new.dat"), Array[Byte](1, 2, 3))

      val loaded = cache.load(root)

      assertEquals(loaded.status, CanonicalTreeCacheStatus.Mismatch)
      assert(loaded.result.isEmpty)
      assert(Files.exists(cachePath))
    finally
      deleteTree(root)
      deleteTree(cachePath.getParent)
  }

  test("removes corrupt canonical cache files") {
    val root = Files.createTempDirectory("sc4-canonical-cache-root")
    val cachePath = Files.createTempDirectory("sc4-canonical-cache").resolve("tree.bin")
    try
      Files.write(cachePath, "not a canonical tree cache".getBytes(StandardCharsets.UTF_8))
      val loaded = CanonicalTreeCache(cachePath).load(root)

      assertEquals(loaded.status, CanonicalTreeCacheStatus.Corrupt)
      assert(!Files.exists(cachePath))
    finally
      deleteTree(root)
      deleteTree(cachePath.getParent)
  }

  private def deleteTree(root: Path): Unit =
    if root != null && Files.exists(root) then
      val paths = Files.walk(root)
      try
        paths
          .sorted(java.util.Comparator.reverseOrder())
          .forEach(path => Files.deleteIfExists(path))
      finally paths.close()
end CanonicalTreeCacheSuite
