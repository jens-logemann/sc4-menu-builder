package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.cache.{ButtonResourceCache, ButtonResourceCachePayload, ButtonResourceCacheStatus}
import ch.jevans.sc4menu.dbpf.{DbpfEntryRef, DbpfIndex, DbpfPackageIndex, DbpfPropertyValue, ExemplarPropertySnapshot, ImageResourceSnapshot}
import ch.jevans.sc4menu.menu.{ButtonIconResourcePayload, ButtonTextResourcePayload, SubmenuPackageDiscovery, SubmenuPackageFacts}
import ch.jevans.sc4menu.model.{ExemplarTypes, ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{DiagnosticSeverity, PluginFile, PluginFileKind, PluginFileState, ScanDiagnostic}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

class ButtonResourceCacheSuite extends munit.FunSuite:
  test("round-trips requested submenu button text and icon payloads") {
    val root = Files.createTempDirectory("sc4-button-resource-cache")
    val cachePath = root.resolve("button-resources.bin")
    try
      val model = sampleModel(root, modifiedMillis = 100)
      val payload =
        ButtonResourceCachePayload(
          text = ButtonTextResourcePayload(
            Map(model.nameTgi -> "SimFox Trees", model.descriptionTgi -> "Click to open submenu."),
            Vector(ScanDiagnostic(Some(root.resolve("warning.dat")), DiagnosticSeverity.Warning, "kept warning"))
          ),
          icons = ButtonIconResourcePayload(
            Vector(ImageResourceSnapshot(model.iconTgi, ResourceKind.PngImage, 8, Some(176), Some(44), Array[Byte](1, 2, 3, 4))),
            Vector.empty
          )
        )
      val cache = ButtonResourceCache(cachePath)

      assertEquals(cache.save(model.facts, model.packages, payload), Right(true))
      val loaded = cache.load(model.facts, model.packages)

      assertEquals(loaded.status, ButtonResourceCacheStatus.Hit)
      assertEquals(loaded.payload.map(_.text.textsByTgi), Some(payload.text.textsByTgi))
      assertEquals(loaded.payload.map(_.text.diagnostics), Some(payload.text.diagnostics))
      assertEquals(loaded.payload.flatMap(_.icons.images.headOption.map(_.bytes.toVector)), Some(Vector[Byte](1, 2, 3, 4)))
    finally
      deleteTree(root)
  }

  test("treats changed resource package metadata as stale without deleting the cache") {
    val root = Files.createTempDirectory("sc4-button-resource-cache")
    val cachePath = root.resolve("button-resources.bin")
    try
      val original = sampleModel(root, modifiedMillis = 100)
      val changed = sampleModel(root, modifiedMillis = 200)
      val payload =
        ButtonResourceCachePayload(
          text = ButtonTextResourcePayload(Map(original.nameTgi -> "Name"), Vector.empty),
          icons = ButtonIconResourcePayload(Vector.empty, Vector.empty)
        )
      val cache = ButtonResourceCache(cachePath)

      assertEquals(cache.save(original.facts, original.packages, payload), Right(true))
      val loaded = cache.load(changed.facts, changed.packages)

      assertEquals(loaded.status, ButtonResourceCacheStatus.Mismatch)
      assert(loaded.payload.isEmpty)
      assert(Files.exists(cachePath))
    finally
      deleteTree(root)
  }

  test("removes corrupt button resource cache files") {
    val root = Files.createTempDirectory("sc4-button-resource-cache")
    val cachePath = root.resolve("button-resources.bin")
    try
      Files.write(cachePath, "not a button resource cache".getBytes(StandardCharsets.UTF_8))
      val model = sampleModel(root, modifiedMillis = 100)

      val loaded = ButtonResourceCache(cachePath).load(model.facts, model.packages)

      assertEquals(loaded.status, ButtonResourceCacheStatus.Corrupt)
      assert(!Files.exists(cachePath))
    finally
      deleteTree(root)
  }

  test("legacy button resource payload without read semantics is stale then reusable after regeneration") {
    val root = Files.createTempDirectory("sc4-button-legacy-semantics")
    val path = root.resolve("buttons.bin")
    try
      val payload = ButtonResourceCachePayload(ButtonTextResourcePayload(Map.empty, Vector.empty),
        ButtonIconResourcePayload(Vector.empty, Vector.empty))
      val cache = ButtonResourceCache(path)
      assertEquals(cache.save(Vector.empty, Vector.empty, payload), Right(true))
      // Pre-provenance fingerprint for empty requests/packages: independent of the new dependency list.
      val digest = java.security.MessageDigest.getInstance("SHA-256")
      Vector("|icons|", "|packages|").foreach(CacheBinaryCodecs.updateDigest(digest, _))
      val legacy = digest.digest().map(byte => f"${byte & 0xff}%02x").mkString
      replaceFingerprint(path, legacy)
      val retained = Files.readAllBytes(path).toVector
      assertEquals(cache.load(Vector.empty, Vector.empty).status, ButtonResourceCacheStatus.Mismatch)
      assertEquals(Files.readAllBytes(path).toVector, retained)
      assertEquals(cache.save(Vector.empty, Vector.empty, payload), Right(true))
      assertEquals(cache.load(Vector.empty, Vector.empty).status, ButtonResourceCacheStatus.Hit)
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
    val buttonTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val nameTgi = TgiKey(TgiKey.LTextType, 0x12345678, 0x00000001)
    val descriptionTgi = TgiKey(TgiKey.LTextType, 0x12345678, 0x00000002)
    val iconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x0825d627)
    val packageIndex =
      DbpfPackageIndex(
        file = PluginFile(
          path = root.resolve("submenu-test.dat"),
          relativePath = Path.of("submenu-test.dat"),
          kind = PluginFileKind.Dat,
          state = PluginFileState.Enabled,
          sizeBytes = 1024,
          modifiedMillis = modifiedMillis
        ),
        index = DbpfIndex(
          Vector(
            DbpfEntryRef(buttonTgi, ResourceKind.Exemplar, "button"),
            DbpfEntryRef(nameTgi, ResourceKind.LText, "name"),
            DbpfEntryRef(descriptionTgi, ResourceKind.LText, "description"),
            DbpfEntryRef(iconTgi, ResourceKind.PngImage, "icon")
          )
        )
      )
    val snapshot =
      ExemplarPropertySnapshot(
        entryTgi = buttonTgi,
        isCohort = false,
        parent = TgiKey(0, 0, 0),
        properties = Map(
          Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(f"0x${ExemplarTypes.MiscCatalog}%08X"),
          Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000001"),
          Sc4SubmenuProperties.ItemButtonId -> DbpfPropertyValue.Single("0x0825D627"),
          Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single("0x00000003"),
          Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x0825D627"),
          Sc4SubmenuProperties.UserVisibleNameKey -> DbpfPropertyValue.Multi(Vector(nameTgi.typeHex, nameTgi.groupHex, nameTgi.instanceHex)),
          Sc4SubmenuProperties.ItemDescriptionKey -> DbpfPropertyValue.Multi(Vector(descriptionTgi.typeHex, descriptionTgi.groupHex, descriptionTgi.instanceHex))
        )
      )
    SampleModel(
      facts = Vector(SubmenuPackageDiscovery.fromSnapshots(packageIndex, Vector(snapshot))),
      packages = Vector(packageIndex),
      nameTgi = nameTgi,
      descriptionTgi = descriptionTgi,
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
      facts: Vector[SubmenuPackageFacts],
      packages: Vector[DbpfPackageIndex],
      nameTgi: TgiKey,
      descriptionTgi: TgiKey,
      iconTgi: TgiKey
  )
end ButtonResourceCacheSuite
