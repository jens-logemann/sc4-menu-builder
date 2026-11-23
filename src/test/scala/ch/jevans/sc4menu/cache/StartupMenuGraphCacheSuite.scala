package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.cache.{
  ButtonResourceCachePayload,
  StartupMenuGraphCache,
  StartupMenuGraphCacheStatus
}
import ch.jevans.sc4menu.dbpf.{DbpfEntryRef, DbpfIndex, DbpfPackageIndex, DbpfPropertyValue, ExemplarPropertySnapshot, ImageResourceSnapshot}
import ch.jevans.sc4menu.menu.{ButtonIconResourcePayload, ButtonTextResourcePayload, SubmenuPackageDiscovery, SubmenuPackageFacts}
import ch.jevans.sc4menu.model.{ExemplarTypes, Hex, ResourceKind, Sc4SubmenuProperties, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.scan.{DiagnosticSeverity, PluginFile, PluginFileKind, PluginFileState, ScanDiagnostic}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

class StartupMenuGraphCacheSuite extends munit.FunSuite:
  test("round-trips startup menu graph facts and button resources") {
    val root = Files.createTempDirectory("sc4-startup-menu-graph-cache")
    val cachePath = root.resolve("startup-menu-graph.bin")
    try
      val model = sampleModel(root, modifiedMillis = 100)
      val payload =
        ButtonResourceCachePayload(
          text = ButtonTextResourcePayload(Map(model.nameTgi -> "SimFox Trees"), Vector.empty),
          icons = ButtonIconResourcePayload(
            Vector(ImageResourceSnapshot(model.iconTgi, ResourceKind.PngImage, 4, Some(176), Some(44), Array[Byte](1, 2, 3, 4))),
            Vector.empty
          )
        )
      val metadataDiagnostics =
        Vector(ScanDiagnostic(Some(root.resolve("metadata-warning.dat")), DiagnosticSeverity.Warning, "metadata kept"))
      val cache = StartupMenuGraphCache(cachePath)

      assertEquals(
        cache.save(
          pluginFiles = model.pluginFiles,
          includeDisabled = true,
          pluginPackageCount = 12,
          submenuFacts = model.facts,
          buttonResources = payload,
          metadataDiagnostics = metadataDiagnostics
        ),
        Right(true)
      )
      val loaded = cache.load(model.pluginFiles, includeDisabled = true)

      assertEquals(loaded.status, StartupMenuGraphCacheStatus.Hit)
      assertEquals(loaded.graph.map(_.pluginPackageCount), Some(12))
      assertEquals(loaded.graph.toVector.flatMap(_.submenuFacts.flatMap(_.submenuButtons).flatMap(_.buttonId)), Vector("0x12345678"))
      assertEquals(loaded.graph.map(_.buttonResources.text.textsByTgi), Some(payload.text.textsByTgi))
      assertEquals(loaded.graph.flatMap(_.buttonResources.icons.images.headOption.map(_.bytes.toVector)), Some(Vector[Byte](1, 2, 3, 4)))
      assertEquals(loaded.graph.map(_.metadataDiagnostics), Some(metadataDiagnostics))
    finally
      deleteTree(root)
  }

  test("treats changed plugin metadata as a cache mismatch") {
    val root = Files.createTempDirectory("sc4-startup-menu-graph-cache")
    val cachePath = root.resolve("startup-menu-graph.bin")
    try
      val original = sampleModel(root, modifiedMillis = 100)
      val changed = sampleModel(root, modifiedMillis = 200)
      val cache = StartupMenuGraphCache(cachePath)

      assertEquals(
        cache.save(
          pluginFiles = original.pluginFiles,
          includeDisabled = true,
          pluginPackageCount = 1,
          submenuFacts = original.facts,
          buttonResources = ButtonResourceCachePayload(ButtonTextResourcePayload(Map.empty, Vector.empty), ButtonIconResourcePayload(Vector.empty, Vector.empty)),
          metadataDiagnostics = Vector.empty
        ),
        Right(true)
      )
      val loaded = cache.load(changed.pluginFiles, includeDisabled = true)

      assertEquals(loaded.status, StartupMenuGraphCacheStatus.Mismatch)
      assert(loaded.graph.isEmpty)
      assert(Files.exists(cachePath))
    finally
      deleteTree(root)
  }

  test("removes corrupt startup menu graph cache files") {
    val root = Files.createTempDirectory("sc4-startup-menu-graph-cache")
    val cachePath = root.resolve("startup-menu-graph.bin")
    try
      Files.write(cachePath, "not a startup graph cache".getBytes(StandardCharsets.UTF_8))
      val loaded = StartupMenuGraphCache(cachePath).load(sampleModel(root, modifiedMillis = 100).pluginFiles, includeDisabled = true)

      assertEquals(loaded.status, StartupMenuGraphCacheStatus.Corrupt)
      assert(!Files.exists(cachePath))
    finally
      deleteTree(root)
  }

  test("legacy startup graph with embedded button payload is stale then reusable after regeneration") {
    val root = Files.createTempDirectory("sc4-startup-legacy-semantics")
    val path = root.resolve("startup.bin")
    try
      val payload = ButtonResourceCachePayload(ButtonTextResourcePayload(Map.empty, Vector.empty),
        ButtonIconResourcePayload(Vector.empty, Vector.empty))
      val cache = StartupMenuGraphCache(path)
      def save(): Either[String, Boolean] = cache.save(Vector.empty, false, 0, Vector.empty, payload, Vector.empty)
      assertEquals(save(), Right(true))
      // Pre-provenance startup dependency contract, preserving a valid serialized graph.
      val digest = java.security.MessageDigest.getInstance("SHA-256")
      val fields = Vector("SC4MB_STARTUP_MENU_GRAPH", "1", "semantic:startup-menu-graph",
        "exemplar-snapshot-properties", "2026-06-26-conditional-building-lot-key",
        "plugin-load-order", "2026-06-11-windows-plugin-path-order",
        "plugin-metadata-bundle", "2026-06-22-bundle-cache-semantics",
        "startup-menu-graph", "2026-06-22-startup-menu-facts",
        PluginMenuMetadataBundleCache.fingerprint(Vector.empty, includeDisabled = false))
      fields.foreach(CacheBinaryCodecs.updateDigest(digest, _))
      val legacy = digest.digest().map(byte => f"${byte & 0xff}%02x").mkString
      replaceFingerprint(path, legacy)
      val retained = Files.readAllBytes(path).toVector
      assertEquals(cache.load(Vector.empty, false).status, StartupMenuGraphCacheStatus.Mismatch)
      assertEquals(Files.readAllBytes(path).toVector, retained)
      assertEquals(save(), Right(true))
      assertEquals(cache.load(Vector.empty, false).status, StartupMenuGraphCacheStatus.Hit)
    finally deleteTree(root)
  }

  private def replaceFingerprint(path: Path, fingerprint: String): Unit =
    val input = new java.io.DataInputStream(new java.io.ByteArrayInputStream(Files.readAllBytes(path)))
    val magic = input.readUTF()
    val version = input.readInt()
    input.readUTF()
    val payload = input.readAllBytes()
    input.close()
    val bytes = new java.io.ByteArrayOutputStream()
    val output = new java.io.DataOutputStream(bytes)
    output.writeUTF(magic)
    output.writeInt(version)
    output.writeUTF(fingerprint)
    output.write(payload)
    output.close()
    Files.write(path, bytes.toByteArray)

  private def sampleModel(root: Path, modifiedMillis: Long): SampleModel =
    val buttonTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x12345678)
    val nameTgi = TgiKey(TgiKey.LTextType, 0x12345678, 0x00000001)
    val iconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x12345678)
    val pluginFile =
      PluginFile(
        path = root.resolve("submenu-test.dat").toAbsolutePath.normalize(),
        relativePath = Path.of("submenu-test.dat"),
        kind = PluginFileKind.Dat,
        state = PluginFileState.Enabled,
        sizeBytes = 1024,
        modifiedMillis = modifiedMillis
      )
    val packageIndex =
      DbpfPackageIndex(
        file = pluginFile,
        index = DbpfIndex(
          Vector(
            DbpfEntryRef(buttonTgi, ResourceKind.Exemplar, "button"),
            DbpfEntryRef(nameTgi, ResourceKind.LText, "name"),
            DbpfEntryRef(iconTgi, ResourceKind.PngImage, "icon")
          )
        )
      )
    val snapshot =
      ExemplarPropertySnapshot(
        entryTgi = buttonTgi,
        isCohort = false,
        parent = TgiKey.DbdfDirectory,
        properties = Map(
          Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.MiscCatalog)),
          Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000001"),
          Sc4SubmenuProperties.ItemButtonId -> DbpfPropertyValue.Single("0x12345678"),
          Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single(Hex.u32(TopLevelMenuIds.Fire)),
          Sc4SubmenuProperties.UserVisibleNameKey -> DbpfPropertyValue.Multi(Vector(nameTgi.typeHex, nameTgi.groupHex, nameTgi.instanceHex)),
          Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678")
        )
      )
    SampleModel(
      pluginFiles = Vector(pluginFile),
      facts = Vector(SubmenuPackageDiscovery.fromSnapshots(packageIndex, Vector(snapshot))),
      nameTgi = nameTgi,
      iconTgi = iconTgi
    )

  private def deleteTree(root: Path): Unit =
    if root != null && Files.exists(root) then
      val paths = Files.walk(root)
      try
        paths
          .sorted(java.util.Comparator.reverseOrder())
          .forEach(path => Files.deleteIfExists(path))
      finally paths.close()

  private final case class SampleModel(
      pluginFiles: Vector[PluginFile],
      facts: Vector[SubmenuPackageFacts],
      nameTgi: TgiKey,
      iconTgi: TgiKey
  )
end StartupMenuGraphCacheSuite
