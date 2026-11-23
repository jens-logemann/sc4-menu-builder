package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.cache.{EntryDisplayResourceStore, EntryDisplayNameSearchStore}
import ch.jevans.sc4menu.menu.{EntryDisplayResourceCache, EntryDisplayKey, EntryDisplayResolution, EntryDisplayResolver, EntryDisplayResolveOptions, CatalogLotBindingIndex, PatchedItemKind, ButtonResourcePayloadReader, SubmenuPackageDiscovery}
import ch.jevans.sc4menu.model.{TgiKey, Hex, ResourceKind, Sc4SubmenuProperties, ExemplarTypes}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState, DiagnosticCode, DiagnosticSeverity, ScanDiagnostic}
import io.github.memo33.scdbpf.{BufferedEntry, DbpfFile, LText, RawType, Tgi}
import io.github.memo33.scdbpf.compat.strategy.throwExceptions
import java.nio.file.Files

class DbpfPartialResourceReadSuite extends munit.FunSuite:
  test("a corrupt targeted LTEXT remains unknown after partial success is persisted") {
    val root = Files.createTempDirectory("sc4-partial-resource")
    val path = root.resolve("mixed.dat")
    val good = TgiKey(TgiKey.LTextType, 1, 1)
    val broken = TgiKey(TgiKey.LTextType, 1, 2)
    val absent = TgiKey(TgiKey.LTextType, 1, 3)
    DbpfFile.write(
      Vector(
        BufferedEntry(Tgi(good.tid, good.gid, good.iid), LText("Good"), compressed = false),
        BufferedEntry(Tgi(broken.tid, broken.gid, broken.iid), RawType(Array[Byte](1)), compressed = false)
      ), path.toFile
    )
    val file = PluginFile(path, root.relativize(path), PluginFileKind.Dat, PluginFileState.Enabled,
      Files.size(path), Files.getLastModifiedTime(path).toMillis)
    val storeRoot = root.resolve("cache")
    val store = EntryDisplayResourceStore(Vector(file), storeRoot)
    val cache = EntryDisplayResourceCache(Some(store))
    val targets = Set(good, broken, absent)
    val result = cache.targetedTextAndImages(path, targets, Set.empty) {
      DbpfIndexReader.readTextAndImageResources(path, targets, Set.empty)
    }.toOption.get
    assertEquals(result.ltexts, Vector(LTextSnapshot(good, "Good")))
    assertEquals(result.failures.map(f => (f.entryTgi, f.entryOrdinal, f.stage)),
      Vector((broken, 1, DbpfResourceReadStage.ResourceDecode)))
    assert(result.failures.head.diagnostic(path).message.contains(broken.display))
    var repeatedReads = 0
    assertEquals(cache.targetedTextAndImages(path, targets, Set.empty) {
      repeatedReads += 1
      Right(TextAndImageResourceSnapshots(Vector.empty, Vector.empty))
    }, Right(result))
    assertEquals(repeatedReads, 0)
    assert(cache.flushPersistent())
    val reopened = EntryDisplayResourceStore(Vector(file), storeRoot)
    val known = reopened.knownLTexts(path, targets).get
    assertEquals(known.snapshots, Vector(LTextSnapshot(good, "Good")))
    assertEquals(known.missingTgis, Set(broken))
    val reopenedCache = EntryDisplayResourceCache(Some(reopened))
    val retried = reopenedCache.targetedTextAndImagesPartial(path, targets, Set.empty) { (texts, images) =>
      assertEquals(texts, Set(broken))
      assertEquals(images, Set.empty[TgiKey])
      DbpfIndexReader.readTextAndImageResources(path, texts, images)
    }.toOption.get
    assertEquals(retried.ltexts, result.ltexts)
    assertEquals(retried.failures, result.failures.map(_.copy(entryOrdinal = 1)))
    assertEquals(reopened.knownLTexts(path, targets).get.missingTgis, Set(broken))
    var typedReads = 0
    val typedTextHit = cache.targetedLTexts(path, targets) {
      typedReads += 1
      Left(result.failures.head.diagnostic(path))
    }
    assertEquals(typedReads, 0)
    assertEquals(typedTextHit.toOption.get.failures, result.failures)
    val expected = ch.jevans.sc4menu.resource.DisplayResourcePlan(Vector.empty,
      Vector(DbpfLTextResource(good, "Good"), DbpfLTextResource(broken, "Expected repaired text")), Vector.empty)
    val health = ch.jevans.sc4menu.managed.ManagedResourceOutputHealth.evaluate(expected, Vector(path), root, None)
    assertEquals(health.staleKeys, Set(ch.jevans.sc4menu.managed.ManagedResourceOutputKey.LText(broken)))
    assert(health.diagnostics.exists(_.contains(broken.display)))

  }

  test("payload access failure preserves the other requested resource and its ordinal") {
    val root = Files.createTempDirectory("sc4-partial-payload")
    val path = root.resolve("payload.dat")
    val first = TgiKey(TgiKey.LTextType, 1, 1)
    val second = TgiKey(TgiKey.LTextType, 1, 2)
    DbpfFile.write(Vector(
      BufferedEntry(Tgi(first.tid, first.gid, first.iid), LText("First"), compressed = false),
      BufferedEntry(Tgi(second.tid, second.gid, second.iid), LText("Second"), compressed = false)
    ), path.toFile)
    val raf = new java.io.RandomAccessFile(path.toFile, "rw")
    try
      raf.seek(40L)
      val indexOffset = Integer.toUnsignedLong(Integer.reverseBytes(raf.readInt()))
      raf.seek(indexOffset + 12L)
      raf.writeInt(Integer.reverseBytes(Files.size(path).toInt + 100))
    finally raf.close()
    val result = DbpfIndexReader.readTextAndImageResources(path, Set(first, second), Set.empty).toOption.get
    assertEquals(result.ltexts, Vector(LTextSnapshot(second, "Second")))
    assertEquals(result.failures.map(f => (f.entryTgi, f.entryOrdinal, f.stage)),
      Vector((first, 0, DbpfResourceReadStage.PayloadRead)))
  }

  test("duplicate corrupt entries keep the first successfully decoded text and all failure provenance") {
    val root = Files.createTempDirectory("sc4-partial-duplicates")
    val path = root.resolve("duplicate.dat")
    val key = TgiKey(TgiKey.LTextType, 1, 1)
    val tgi = Tgi(key.tid, key.gid, key.iid)
    DbpfFile.write(Vector(
      BufferedEntry(tgi, RawType(Array[Byte](1)), compressed = false),
      BufferedEntry(tgi, LText("First decoded"), compressed = false),
      BufferedEntry(tgi, LText("Second decoded"), compressed = false)
    ), path.toFile)
    val result = DbpfIndexReader.readTextAndImageResources(path, Set(key), Set.empty).toOption.get
    assertEquals(result.ltexts.map(_.text), Vector("First decoded", "Second decoded"))
    assertEquals(result.failures.map(_.entryOrdinal), Vector(0))
  }

  test("failed QFS image decompression retains raw bytes with explicit provenance") {
    val root = Files.createTempDirectory("sc4-partial-qfs")
    val path = root.resolve("qfs.dat")
    val key = ch.jevans.sc4menu.menu.CoreMenuIconCatalog.ParentIconDescriptors.head._2.entryTgi
    val malformed = Array[Byte](0, 0, 0, 0, 0x10, 0xfb.toByte, 0, 0, 1)
    DbpfFile.write(Vector(BufferedEntry(Tgi(key.tid, key.gid, key.iid), RawType(Array.fill[Byte](malformed.length)(0)), compressed = false)), path.toFile)
    // RawType validates QFS on construction; corrupt only the disposable written payload.
    val raf = new java.io.RandomAccessFile(path.toFile, "rw")
    try
      raf.seek(40L)
      val indexOffset = Integer.toUnsignedLong(Integer.reverseBytes(raf.readInt()))
      raf.seek(indexOffset + 12L)
      val payloadOffset = Integer.toUnsignedLong(Integer.reverseBytes(raf.readInt()))
      raf.seek(payloadOffset)
      raf.write(malformed)
    finally raf.close()
    val result = DbpfIndexReader.readTextAndImageResources(path, Set.empty, Set(key)).toOption.get
    assertEquals(result.images.map(_.entryTgi), Vector(key))
    assertEquals(result.images.head.bytes.toVector, malformed.toVector)
    assertEquals(result.failures.map(_.stage), Vector(DbpfResourceReadStage.Decompression))
    assertEquals(result.failedTgis, Set(key))
    val file = PluginFile(path, root.relativize(path), PluginFileKind.Dat, PluginFileState.Enabled,
      Files.size(path), Files.getLastModifiedTime(path).toMillis)
    val icons = ch.jevans.sc4menu.menu.CoreMenuIconResolver.resolve(Vector(DbpfPackageIndex(file, DbpfIndexReader.readIndex(path).toOption.get)))
    assert(icons.diagnostics.exists(d => d.message.contains(key.display) && d.message.contains("Decompression")))
    val artworkPath = root.resolve("core-icons.bin")
    val indexed = DbpfPackageIndexResult(Vector(DbpfPackageIndex(file, DbpfIndexReader.readIndex(path).toOption.get)), Vector.empty)
    val cached = ch.jevans.sc4menu.cache.CoreMenuIconCache(artworkPath).refresh(Some(root),
      ch.jevans.sc4menu.scan.PluginScanResult(Vector(file), Vector.empty), indexed)
    assert(cached.icons.diagnostics.exists(_.message.contains("Decompression")))
    assert(!Files.exists(artworkPath))
  }

  test("resolver reports failed targeted name provenance without persisting a full name index") {
    val root = Files.createTempDirectory("sc4-partial-display-name")
    val path = root.resolve("name.dat")
    val nameKey = TgiKey(TgiKey.LTextType, 1, 1)
    val target = TgiKey(TgiKey.ExemplarType, 1, 2)
    DbpfFile.write(Vector(BufferedEntry(Tgi(nameKey.tid, nameKey.gid, nameKey.iid), RawType(Array[Byte](1)), compressed = false)), path.toFile)
    val file = PluginFile(path, root.relativize(path), PluginFileKind.Dat, PluginFileState.Enabled,
      Files.size(path), Files.getLastModifiedTime(path).toMillis)
    val index = DbpfPackageIndex(file, DbpfIndex(Vector(
      DbpfEntryRef(target, ResourceKind.Exemplar, target.display),
      DbpfEntryRef(nameKey, ResourceKind.LText, nameKey.display)
    )))
    val snapshot = ExemplarPropertySnapshot(target, false, TgiKey.DbdfDirectory, Map(
      Sc4SubmenuProperties.UserVisibleNameKey -> DbpfPropertyValue.Multi(Vector(Hex.u32(nameKey.tid), Hex.u32(nameKey.gid), Hex.u32(nameKey.iid))),
      Sc4SubmenuProperties.ItemName -> DbpfPropertyValue.Single("Fallback name")
    ))
    val key = EntryDisplayKey(PatchedItemKind.Building, target)
    val namePath = root.resolve("name-index.bin")
    val cache = EntryDisplayResourceCache(persistentNameSearchStore = Some(EntryDisplayNameSearchStore(Vector(file), namePath)))
    val resolved = EntryDisplayResolver.resolveKeysWithTimings(Vector(key), TgiIndex.fromPackages(Vector(index)),
      CatalogLotBindingIndex.Empty, cache, Map(target -> snapshot), EntryDisplayResolveOptions.NamesOnly).resolution
    assertEquals(resolved.displayForKey(key).name, Some("Fallback name"))
    assert(resolved.diagnostics.exists(d => d.code == DiagnosticCode.DbpfDecodeFailed && d.message.contains(nameKey.display)))
    assertEquals(cache.saveFullDisplayNameIndex(Vector(key), resolved), Right(false))
    assert(!Files.exists(namePath))
    assertEquals(cache.knownDisplayNames(Vector(key)), Map.empty[EntryDisplayKey, Option[String]])
    assertEquals(cache.saveFullDisplayNameIndex(Vector(key), resolved.copy(diagnostics = Vector.empty)), Right(true))
    val bytes = Files.readAllBytes(namePath).toVector
    assertEquals(cache.knownDisplayNames(Vector(key)), Map(key -> Some("Fallback name")))
    assertEquals(cache.saveFullDisplayNameIndex(Vector(key), resolved), Right(false))
    assertEquals(Files.readAllBytes(namePath).toVector, bytes)
  }

  test("full name coverage still permits genuine absence and non-DBPF diagnostics") {
    val root = Files.createTempDirectory("sc4-known-absent-name")
    val path = root.resolve("names.bin")
    val cache = EntryDisplayResourceCache(persistentNameSearchStore = Some(EntryDisplayNameSearchStore(Vector.empty, path)))
    val key = EntryDisplayKey(PatchedItemKind.Building, TgiKey(TgiKey.ExemplarType, 1, 2))
    val resolution = EntryDisplayResolution(Map.empty, Vector(ScanDiagnostic(None, DiagnosticSeverity.Warning, "Other warning")))
    assertEquals(cache.saveFullDisplayNameIndex(Vector(key), resolution), Right(true))
    assertEquals(cache.knownDisplayNames(Vector(key)), Map(key -> None))
  }

  test("button payloads route partial failures to the correct resource kind while retaining valid siblings") {
    val root = Files.createTempDirectory("sc4-partial-button")
    val path = root.resolve("button.dat")
    val badText = TgiKey(TgiKey.LTextType, 1, 1)
    val goodText = TgiKey(TgiKey.LTextType, 1, 2)
    val badImage = TgiKey(TgiKey.FshType, 1, 3)
    val goodImage = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 3)
    val target = TgiKey(TgiKey.ExemplarType, 1, 4)
    DbpfFile.write(Vector(
      BufferedEntry(Tgi(badText.tid, badText.gid, badText.iid), RawType(Array[Byte](1)), compressed = false),
      BufferedEntry(Tgi(goodText.tid, goodText.gid, goodText.iid), LText("Good description"), compressed = false),
      BufferedEntry(Tgi(badImage.tid, badImage.gid, badImage.iid), RawType(Array[Byte](1)), compressed = false),
      BufferedEntry(Tgi(goodImage.tid, goodImage.gid, goodImage.iid), RawType(Array[Byte](1)), compressed = false)
    ), path.toFile)
    val file = PluginFile(path, root.relativize(path), PluginFileKind.Dat, PluginFileState.Enabled,
      Files.size(path), Files.getLastModifiedTime(path).toMillis)
    val index = DbpfPackageIndex(file, DbpfIndexReader.readIndex(path).toOption.get)
    def keyProperty(key: TgiKey): DbpfPropertyValue =
      DbpfPropertyValue.Multi(Vector(key.typeHex, key.groupHex, key.instanceHex))
    val snapshot = ExemplarPropertySnapshot(target, false, TgiKey.DbdfDirectory, Map(
      Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.MiscCatalog)),
      Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000001"),
      Sc4SubmenuProperties.ItemButtonId -> DbpfPropertyValue.Single("0x00000004"),
      Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single("0x00000003"),
      Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single(Hex.u32(goodImage.iid)),
      Sc4SubmenuProperties.UserVisibleNameKey -> keyProperty(badText),
      Sc4SubmenuProperties.ItemDescriptionKey -> keyProperty(goodText)
    ))
    val facts = Vector(SubmenuPackageDiscovery.fromSnapshots(index, Vector(snapshot)))
    val (texts, icons) = ButtonResourcePayloadReader.readPayloads(facts, Vector(index))
    assertEquals(texts.textsByTgi, Map(goodText -> "Good description"))
    assertEquals(icons.images.map(_.entryTgi), Vector(goodImage))
    assertEquals(texts.diagnostics.size, 1)
    assert(texts.diagnostics.head.message.contains(badText.display))
    assertEquals(icons.diagnostics.size, 1)
    assert(icons.diagnostics.head.message.contains(badImage.display))
  }

  test("a partial full-LTEXT read never certifies all package text as known") {
    val root = Files.createTempDirectory("sc4-partial-full-text")
    val path = root.resolve("full.dat")
    val good = TgiKey(TgiKey.LTextType, 1, 1)
    val bad = TgiKey(TgiKey.LTextType, 1, 2)
    DbpfFile.write(Vector(
      BufferedEntry(Tgi(good.tid, good.gid, good.iid), LText("Good"), compressed = false),
      BufferedEntry(Tgi(bad.tid, bad.gid, bad.iid), RawType(Array[Byte](1)), compressed = false)
    ), path.toFile)
    val file = PluginFile(path, root.relativize(path), PluginFileKind.Dat, PluginFileState.Enabled,
      Files.size(path), Files.getLastModifiedTime(path).toMillis)
    val storeRoot = root.resolve("cache")
    val cache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), storeRoot)))
    val read = cache.ltexts(path) { DbpfIndexReader.readLTextsDetailed(path) }.toOption.get
    assertEquals(read.snapshots, Vector(LTextSnapshot(good, "Good")))
    assert(cache.flushPersistent())
    val reopened = EntryDisplayResourceStore(Vector(file), storeRoot)
    assertEquals(reopened.cachedAllLTexts(path), None)
    assertEquals(reopened.cachedLTexts(path, Set(good)), Some(Vector(LTextSnapshot(good, "Good"))))
    assert(reopened.cachedLTexts(path, Set(bad)).isEmpty)
    assertEquals(read.failures.map(_.entryTgi), Vector(bad))
    val printed = new java.io.ByteArrayOutputStream()
    val stream = new java.io.PrintStream(printed, true, java.nio.charset.StandardCharsets.UTF_8)
    try Console.withOut(stream) { ch.jevans.sc4menu.ui.ButtonDatInspectCli.main(Array(path.toString)) }
    finally stream.close()
    val report = printed.toString(java.nio.charset.StandardCharsets.UTF_8)
    assert(report.contains(s"Could not read resource ${bad.display}"))
    assert(report.contains("ResourceDecode"))
    assert(report.contains(s"${good.display}: Good"))
  }

  test("full and targeted image caches retain partial diagnostics and never persist failed keys as absent") {
    val root = Files.createTempDirectory("sc4-partial-images")
    val path = root.resolve("images.dat")
    val good = TgiKey(TgiKey.PngType, 1, 1)
    val bad = TgiKey(TgiKey.FshType, 1, 2)
    val absent = TgiKey(TgiKey.PngType, 1, 3)
    DbpfFile.write(Vector(
      BufferedEntry(Tgi(good.tid, good.gid, good.iid), RawType(Array[Byte](1)), compressed = false),
      BufferedEntry(Tgi(bad.tid, bad.gid, bad.iid), RawType(Array[Byte](1)), compressed = false)
    ), path.toFile)
    val file = PluginFile(path, root.relativize(path), PluginFileKind.Dat, PluginFileState.Enabled,
      Files.size(path), Files.getLastModifiedTime(path).toMillis)
    val storeRoot = root.resolve("cache")
    val cache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), storeRoot)))
    var reads = 0
    val first = cache.images(path) { reads += 1; DbpfIndexReader.readImageResourcesDetailed(path) }.toOption.get
    val second = cache.images(path) { reads += 1; DbpfIndexReader.readImageResourcesDetailed(path) }.toOption.get
    assertEquals(reads, 1)
    assertEquals(second, first)
    assertEquals(first.snapshots.map(_.entryTgi), Vector(good))
    assertEquals(first.failures.map(f => (f.entryTgi, f.stage)), Vector((bad, DbpfResourceReadStage.ResourceDecode)))
    val targets = Set(good, bad, absent)
    val targeted = cache.targetedImages(path, targets) { DbpfIndexReader.readImageResourcesDetailed(path, targets) }.toOption.get
    assertEquals(targeted.snapshots.map(_.entryTgi), Vector(good))
    assertEquals(targeted.failures, first.failures)
    assert(cache.flushPersistent())
    val reopened = EntryDisplayResourceStore(Vector(file), storeRoot)
    assertEquals(reopened.knownImages(path, targets).get.missingTgis, Set(bad))
    assertEquals(reopened.cachedImages(path, Set(good)).get.map(_.entryTgi), Vector(good))
    val health = ch.jevans.sc4menu.managed.ManagedGeneratedButtonOutputHealth.evaluate(Vector.empty, Vector(path))
    assert(health.diagnostics.exists(_.contains(bad.display)))
    assertEquals(cache.targetedImages(path, Set.empty) {
      DbpfIndexReader.readImageResourcesDetailed(root.resolve("not-present"), Set.empty)
    }.toOption.get, DbpfResourceSnapshots[ImageResourceSnapshot](Vector.empty))
  }

  test("mixed exemplar package reports corrupt sibling and retries instead of certifying packed coverage") {
    val root = Files.createTempDirectory("sc4-partial-exemplars")
    val path = root.resolve("mixed.dat")
    val good = TgiKey(TgiKey.ExemplarType, 1, 1)
    val bad = TgiKey(TgiKey.ExemplarType, 1, 2)
    DbpfPackageWriter.write(path, Vector(DbpfWritableEntry.Exemplar(DbpfExemplarResource(
      good, TgiKey.DbdfDirectory, false, Vector(DbpfWritableProperty.StringSingle(Sc4SubmenuProperties.ExemplarName, "Good"))
    )))).fold(error => fail(error), identity)
    val goodEntries = DbpfFile.read(path.toFile).entries.map(_.toBufferedEntry).toVector
    DbpfFile.write(goodEntries :+ BufferedEntry(Tgi(bad.tid, bad.gid, bad.iid), RawType(Array[Byte](1)), compressed = false), path.toFile)
    val file = PluginFile(path, root.relativize(path), PluginFileKind.Dat, PluginFileState.Enabled,
      Files.size(path), Files.getLastModifiedTime(path).toMillis)
    val index = DbpfPackageIndex(file, DbpfIndexReader.readIndex(path).toOption.get)
    val direct = DbpfIndexReader.readPackageMetadataProfiled(path, Set(Sc4SubmenuProperties.ExemplarName)).toOption.get
    val streamed = DbpfIndexReader.readExemplarSnapshotsProfiled(path, Set(Sc4SubmenuProperties.ExemplarName)).toOption.get
    assertEquals(direct.candidateCount, 2)
    assertEquals(streamed.candidateCount, 2)
    assertEquals(direct.snapshots, streamed.snapshots)
    assertEquals(direct.failures.map(f => (f.entryTgi, f.entryOrdinal, f.stage)),
      Vector((bad, 1, DbpfResourceReadStage.ResourceDecode)))
    assertEquals(streamed.failures.map(f => (f.entryTgi, f.entryOrdinal, f.stage)), direct.failures.map(f => (f.entryTgi, f.entryOrdinal, f.stage)))
    val cache = ch.jevans.sc4menu.cache.PluginExemplarMetadataCache(root.resolve("packed"), parallelism = 1)
    val first = cache.refresh(Vector(index))
    assertEquals(first.packageSnapshots.head._2.map(_.entryTgi), Vector(good))
    assert(first.diagnostics.exists(d => d.code == DiagnosticCode.DbpfDecodeFailed && d.message.contains(bad.display)))
    val reopened = ch.jevans.sc4menu.cache.PluginExemplarMetadataCache(root.resolve("packed"), parallelism = 1).refresh(Vector(index))
    assertEquals(reopened.stats.cacheHits, 0)
    assertEquals(reopened.stats.parsedPackages, 1)
    assert(reopened.diagnostics.exists(_.message.contains(bad.display)))
    val displayRoot = root.resolve("display")
    val displayCache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), displayRoot)))
    var displayReads = 0
    def displayRead() = displayCache.exemplars(path) {
      displayReads += 1
      DbpfIndexReader.readExemplarSnapshotsDetailed(path, Set(Sc4SubmenuProperties.ExemplarName))
    }.toOption.get
    assertEquals(displayRead().failures.map(_.entryTgi), Vector(bad))
    assertEquals(displayRead().snapshots.map(_.entryTgi), Vector(good))
    assertEquals(displayReads, 1)
    assert(displayCache.flushPersistent())
    assertEquals(EntryDisplayResourceStore(Vector(file), displayRoot).cachedExemplars(path), None)
    val directory = ch.jevans.sc4menu.cache.PluginDirectoryCache(root.resolve("directory"), parallelism = 1)
    val combinedCache = ch.jevans.sc4menu.cache.PluginExemplarMetadataCache(root.resolve("combined"), parallelism = 1)
    val healthyPath = root.resolve("healthy.dat")
    DbpfFile.write(goodEntries, healthyPath.toFile)
    val healthy = file.copy(path = healthyPath, relativePath = root.relativize(healthyPath),
      sizeBytes = Files.size(healthyPath), modifiedMillis = Files.getLastModifiedTime(healthyPath).toMillis)
    def refresh(files: Vector[PluginFile]) = ch.jevans.sc4menu.cache.PluginPackageMetadataCacheRefresh.refresh(
      files, false, directory, combinedCache, parallelism = 1)
    val combinedCold = refresh(Vector(file, healthy))
    assert(combinedCold.exemplars.diagnostics.exists(_.message.contains(bad.display)))
    val combinedWarm = refresh(Vector(file, healthy))
    assertEquals(combinedWarm.directory.stats.cacheHits, 2)
    assertEquals(combinedWarm.exemplars.stats.cacheHits, 1)
    assertEquals(combinedWarm.exemplars.stats.parsedPackages, 1)
    assert(combinedWarm.exemplars.diagnostics.exists(_.message.contains(bad.display)))
    // Normal metadata change heals the failed package; the healthy package remains a hit.
    DbpfFile.write(goodEntries :+ BufferedEntry(Tgi(bad.tid, bad.gid, bad.iid), goodEntries.head.content, compressed = false), path.toFile)
    val repaired = file.copy(sizeBytes = Files.size(path), modifiedMillis = Files.getLastModifiedTime(path).toMillis)
    val healed = refresh(Vector(repaired, healthy))
    assertEquals(healed.exemplars.diagnostics, Vector.empty)
    assertEquals(healed.exemplars.stats.cacheHits, 1)
    assertEquals(healed.exemplars.packageSnapshots.find(_._1.file.path == path).get._2.size, 2)
    assertEquals(refresh(Vector(repaired, healthy)).exemplars.stats.cacheHits, 2)

  }

  test("exemplar payload, decompression and individual fallback failures retain distinct stages") {
    val root = Files.createTempDirectory("sc4-exemplar-failure-stages")
    try
      val path = root.resolve("source.dat")
      val good = TgiKey(TgiKey.ExemplarType, 1, 1)
      val bad = TgiKey(TgiKey.ExemplarType, 1, 2)
      DbpfPackageWriter.write(path, Vector(DbpfWritableEntry.Exemplar(DbpfExemplarResource(
        good, TgiKey.DbdfDirectory, false, Vector.empty)))).fold(error => fail(error), identity)
      val valid = DbpfFile.read(path.toFile).entries.head.toBufferedEntry
      val malformed = Array[Byte](0, 0, 0, 0, 0x10, 0xfb.toByte, 0, 0, 1)
      DbpfFile.write(Vector(valid, BufferedEntry(Tgi(bad.tid, bad.gid, bad.iid), RawType(Array.fill[Byte](9)(0)), compressed = false)), path.toFile)
      val raf = new java.io.RandomAccessFile(path.toFile, "rw")
      val indexOffset = try
        raf.seek(40L)
        val index = Integer.toUnsignedLong(Integer.reverseBytes(raf.readInt()))
        raf.seek(index + 20L + 12L)
        val payload = Integer.toUnsignedLong(Integer.reverseBytes(raf.readInt()))
        raf.seek(payload)
        raf.write(malformed)
        index
      finally raf.close()
      val compressed = DbpfIndexReader.readPackageMetadataProfiled(path, Set.empty).toOption.get
      assertEquals(compressed.snapshots.map(_.entryTgi), Vector(good))
      assertEquals(compressed.failures.map(_.stage), Vector(DbpfResourceReadStage.Decompression))
      val streamed = DbpfIndexReader.readExemplarSnapshotsProfiled(path, Set.empty).toOption.get
      assertEquals(streamed.failures.map(_.stage), Vector(DbpfResourceReadStage.Decompression))
      val patch = new java.io.RandomAccessFile(path.toFile, "rw")
      try
        patch.seek(indexOffset + 20L + 12L)
        patch.writeInt(Integer.reverseBytes(Files.size(path).toInt + 100))
      finally patch.close()
      val inaccessible = DbpfIndexReader.readPackageMetadataProfiled(path, Set.empty).toOption.get
      assertEquals(inaccessible.snapshots.map(_.entryTgi), Vector(good))
      assertEquals(inaccessible.failures.map(_.stage), Vector(DbpfResourceReadStage.PayloadRead))
      val entries = DbpfFile.read(path.toFile).entries.toVector
      Files.delete(path)
      // Mixed buffered and streamed entries select the real individual fallback.
      val individual = DbpfIndexReader.profileExemplarEntries(path, Vector(valid, entries(1)), Set.empty)
      assertEquals(individual.snapshots.map(_.entryTgi), Vector(good))
      assertEquals(individual.failures.map(f => (f.entryTgi, f.entryOrdinal, f.stage)),
        Vector((bad, 1, DbpfResourceReadStage.BufferedRead)))
    finally ch.jevans.sc4menu.cache.ShardedCacheStore.deleteTree(root)
  }
