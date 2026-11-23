package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.cache.EntryDisplayResourceStore
import ch.jevans.sc4menu.dbpf.{ExemplarPropertySnapshot, ImageResourceSnapshot, LTextSnapshot, TextAndImageResourceSnapshots, DbpfResourceSnapshots}
import ch.jevans.sc4menu.menu.EntryDisplayResourceCache
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.scan.{DiagnosticSeverity, PluginFile, PluginFileKind, PluginFileState, ScanDiagnostic}

import java.nio.file.{Files, Path}

class EntryDisplayResourceCacheSuite extends munit.FunSuite:
  test("shares successful display resource reads by path") {
    val cache = EntryDisplayResourceCache()
    val path = Path.of("plugin.dat")
    var reads = 0

    val first = cache.ltexts(path) {
      reads += 1
      Right(DbpfResourceSnapshots(Vector(LTextSnapshot(TgiKey(TgiKey.LTextType, 1, 2), "Name"))))
    }.map(_.snapshots)
    val second = cache.ltexts(path) {
      reads += 1
      Right(DbpfResourceSnapshots(Vector.empty))
    }.map(_.snapshots)

    assertEquals(reads, 1)
    assertEquals(first, second)
  }

  test("shares failed display resource reads by path") {
    val cache = EntryDisplayResourceCache()
    val path = Path.of("broken.dat")
    val diagnostic = ScanDiagnostic(Some(path), DiagnosticSeverity.Warning, "broken")
    var reads = 0

    val first = cache.images(path) {
      reads += 1
      Left(diagnostic)
    }.map(_.snapshots)
    val second = cache.images(path) {
      reads += 1
      Right(DbpfResourceSnapshots(Vector(ImageResourceSnapshot(TgiKey(TgiKey.PngType, 1, 2), ResourceKind.PngImage, 0, None, None, Array.emptyByteArray))))
    }.map(_.snapshots)

    assertEquals(reads, 1)
    assertEquals(first, Left(diagnostic))
    assertEquals(second, Left(diagnostic))
  }

  test("keeps targeted image reads separate from full image reads") {
    val cache = EntryDisplayResourceCache()
    val path = Path.of("icons.dat")
    val iconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 10)
    var targetedReads = 0
    var fullReads = 0

    cache.targetedImages(path, Set(iconTgi)) {
      targetedReads += 1
      Right(DbpfResourceSnapshots(Vector.empty))
    }.map(_.snapshots)
    cache.images(path) {
      fullReads += 1
      Right(DbpfResourceSnapshots(Vector(ImageResourceSnapshot(iconTgi, ResourceKind.PngImage, 1, Some(44), Some(44), Array[Byte](1)))))
    }.map(_.snapshots)
    cache.targetedImages(path, Set(iconTgi)) {
      targetedReads += 1
      Right(DbpfResourceSnapshots(Vector.empty))
    }.map(_.snapshots)

    assertEquals(targetedReads, 1)
    assertEquals(fullReads, 1)
  }

  test("shares exemplar reads by path") {
    val cache = EntryDisplayResourceCache()
    val path = Path.of("exemplars.dat")
    val exemplar =
      ExemplarPropertySnapshot(
        entryTgi = TgiKey(TgiKey.ExemplarType, 1, 2),
        isCohort = false,
        parent = TgiKey.DbdfDirectory,
        properties = Map.empty
      )
    var reads = 0

    val first = cache.exemplars(path) {
      reads += 1
      Right(DbpfResourceSnapshots(Vector(exemplar)))
    }.map(_.snapshots)
    val second = cache.exemplars(path) {
      reads += 1
      Right(DbpfResourceSnapshots(Vector.empty))
    }.map(_.snapshots)

    assertEquals(reads, 1)
    assertEquals(first, second)
  }

  test("records read and hit counts for benchmark diagnostics") {
    val cache = EntryDisplayResourceCache()
    val path = Path.of("texts.dat")

    cache.ltexts(path) {
      Right(DbpfResourceSnapshots(Vector(LTextSnapshot(TgiKey(TgiKey.LTextType, 1, 2), "Name"))))
    }.map(_.snapshots)
    cache.ltexts(path) {
      Right(DbpfResourceSnapshots(Vector.empty))
    }.map(_.snapshots)

    val stats = cache.stats
    assertEquals(stats.ltextReads, 1L)
    assertEquals(stats.ltextHits, 1L)
    assert(stats.ltextReadNanos >= 0L)
    assert(stats.details.exists(_._1 == "displayLTextReads"))
  }

  test("records targeted LTEXT reads separately from full LTEXT reads") {
    val cache = EntryDisplayResourceCache()
    val path = Path.of("texts.dat")
    val key = TgiKey(TgiKey.LTextType, 1, 2)

    cache.targetedLTexts(path, Set(key)) {
      Right(DbpfResourceSnapshots(Vector(LTextSnapshot(key, "Name"))))
    }.map(_.snapshots)
    cache.targetedLTexts(path, Set(key)) {
      Right(DbpfResourceSnapshots(Vector.empty))
    }.map(_.snapshots)

    val stats = cache.stats
    assertEquals(stats.ltextReads, 0L)
    assertEquals(stats.targetedLTextReads, 1L)
    assertEquals(stats.targetedLTextHits, 1L)
    assert(stats.details.exists(_._1 == "displayTargetedLTextReads"))
  }

  test("persists full LTEXT reads per package and uses them for targeted LTEXT lookups") {
    val root = Files.createTempDirectory("sc4-entry-display-full-ltext-cache")
    val path = root.resolve("resources.dat")
    Files.write(path, Array[Byte](1, 2, 3))
    val file =
      PluginFile(
        path,
        root.relativize(path),
        PluginFileKind.Dat,
        PluginFileState.Enabled,
        Files.size(path),
        Files.getLastModifiedTime(path).toMillis
      )
    val storeRoot = root.resolve("cache")
    val textTgi = TgiKey(TgiKey.LTextType, 1, 2)
    val missingTextTgi = TgiKey(TgiKey.LTextType, 1, 3)
    var fullReads = 0
    var targetedReads = 0

    val firstCache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), storeRoot)))
    firstCache.ltexts(path) {
      fullReads += 1
      Right(DbpfResourceSnapshots(Vector(LTextSnapshot(textTgi, "Cached Name"))))
    }.map(_.snapshots)
    assert(firstCache.flushPersistent())

    val secondCache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), storeRoot)))
    val full = secondCache.ltexts(path) {
      fullReads += 1
      Right(DbpfResourceSnapshots(Vector.empty))
    }.map(_.snapshots)
    val targeted = secondCache.targetedLTexts(path, Set(textTgi, missingTextTgi)) {
      targetedReads += 1
      Right(DbpfResourceSnapshots(Vector.empty))
    }.map(_.snapshots)

    assertEquals(fullReads, 1)
    assertEquals(targetedReads, 0)
    assertEquals(full, Right(Vector(LTextSnapshot(textTgi, "Cached Name"))))
    assertEquals(targeted, Right(Vector(LTextSnapshot(textTgi, "Cached Name"))))
    assertEquals(secondCache.stats.ltextHits, 1L)
    assertEquals(secondCache.stats.targetedLTextHits, 1L)
  }

  test("persists targeted LTEXT and image resources per package") {
    val root = Files.createTempDirectory("sc4-entry-display-resource-cache")
    val path = root.resolve("resources.dat")
    Files.write(path, Array[Byte](1, 2, 3))
    val file =
      PluginFile(
        path,
        root.relativize(path),
        PluginFileKind.Dat,
        PluginFileState.Enabled,
        Files.size(path),
        Files.getLastModifiedTime(path).toMillis
      )
    val storeRoot = root.resolve("cache")
    val textTgi = TgiKey(TgiKey.LTextType, 1, 2)
    val missingTextTgi = TgiKey(TgiKey.LTextType, 1, 3)
    val iconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 4)
    val missingIconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 5)
    val icon = ImageResourceSnapshot(iconTgi, ResourceKind.PngImage, 3, Some(44), Some(44), Array[Byte](4, 5, 6))
    var textReads = 0
    var imageReads = 0

    val firstCache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), storeRoot)))
    firstCache.targetedLTexts(path, Set(textTgi, missingTextTgi)) {
      textReads += 1
      Right(DbpfResourceSnapshots(Vector(LTextSnapshot(textTgi, "Cached Name"))))
    }.map(_.snapshots)
    firstCache.targetedImages(path, Set(iconTgi, missingIconTgi)) {
      imageReads += 1
      Right(DbpfResourceSnapshots(Vector(icon)))
    }.map(_.snapshots)
    assert(firstCache.flushPersistent())

    val secondCache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), storeRoot)))
    val texts = secondCache.targetedLTexts(path, Set(textTgi, missingTextTgi)) {
      textReads += 1
      Right(DbpfResourceSnapshots(Vector.empty))
    }.map(_.snapshots)
    val images = secondCache.targetedImages(path, Set(iconTgi, missingIconTgi)) {
      imageReads += 1
      Right(DbpfResourceSnapshots(Vector.empty))
    }.map(_.snapshots)

    assertEquals(textReads, 1)
    assertEquals(imageReads, 1)
    assertEquals(texts, Right(Vector(LTextSnapshot(textTgi, "Cached Name"))))
    images match
      case Right(Vector(cachedIcon)) =>
        assertEquals(cachedIcon.entryTgi, iconTgi)
        assert(cachedIcon.bytes.sameElements(icon.bytes))
      case other => fail(s"Expected one cached image, got $other")
  }

  test("persists combined targeted LTEXT and image resources per package") {
    val root = Files.createTempDirectory("sc4-entry-display-combined-resource-cache")
    val path = root.resolve("resources.dat")
    Files.write(path, Array[Byte](1, 2, 3))
    val file =
      PluginFile(
        path,
        root.relativize(path),
        PluginFileKind.Dat,
        PluginFileState.Enabled,
        Files.size(path),
        Files.getLastModifiedTime(path).toMillis
      )
    val storeRoot = root.resolve("cache")
    val textTgi = TgiKey(TgiKey.LTextType, 1, 2)
    val iconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 4)
    val icon = ImageResourceSnapshot(iconTgi, ResourceKind.PngImage, 3, Some(44), Some(44), Array[Byte](4, 5, 6))
    var reads = 0

    val firstCache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), storeRoot)))
    firstCache.targetedTextAndImages(path, Set(textTgi), Set(iconTgi)) {
      reads += 1
      Right(TextAndImageResourceSnapshots(Vector(LTextSnapshot(textTgi, "Cached Name")), Vector(icon)))
    }
    assert(firstCache.flushPersistent())

    val secondCache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), storeRoot)))
    val cached = secondCache.targetedTextAndImages(path, Set(textTgi), Set(iconTgi)) {
      reads += 1
      Right(TextAndImageResourceSnapshots(Vector.empty, Vector.empty))
    }

    assertEquals(reads, 1)
    cached match
      case Right(TextAndImageResourceSnapshots(Vector(text), Vector(cachedIcon), _)) =>
        assertEquals(text, LTextSnapshot(textTgi, "Cached Name"))
        assertEquals(cachedIcon.entryTgi, iconTgi)
        assert(cachedIcon.bytes.sameElements(icon.bytes))
      case other => fail(s"Expected cached text and image, got $other")
    assertEquals(secondCache.stats.targetedTextAndImageHits, 1L)
    assertEquals(secondCache.stats.targetedLTextHits, 1L)
    assertEquals(secondCache.stats.targetedImageHits, 1L)
  }

  test("persists the first same-TGI targeted LTEXT text") {
    val root = Files.createTempDirectory("sc4-entry-display-duplicate-targeted-cache")
    val path = root.resolve("resources.dat")
    Files.write(path, Array[Byte](1, 2, 3))
    val file =
      PluginFile(
        path,
        root.relativize(path),
        PluginFileKind.Dat,
        PluginFileState.Enabled,
        Files.size(path),
        Files.getLastModifiedTime(path).toMillis
      )
    val storeRoot = root.resolve("cache")
    val textTgi = TgiKey(TgiKey.LTextType, 0x4a5e093c, 0xaf448900)
    var reads = 0

    val firstCache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), storeRoot)))
    firstCache.targetedTextAndImages(path, Set(textTgi), Set.empty) {
      reads += 1
      Right(
        TextAndImageResourceSnapshots(
          Vector(
            LTextSnapshot(textTgi, "Canary date palms evergreen."),
            LTextSnapshot(textTgi, "Click one or several times to make vary trees.")
          ),
          Vector.empty
        )
      )
    }
    assert(firstCache.flushPersistent())

    val secondCache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), storeRoot)))
    val cached = secondCache.targetedTextAndImages(path, Set(textTgi), Set.empty) {
      reads += 1
      Right(TextAndImageResourceSnapshots(Vector.empty, Vector.empty))
    }

    assertEquals(reads, 1)
    cached match
      case Right(TextAndImageResourceSnapshots(Vector(text), Vector(), _)) =>
        assertEquals(text, LTextSnapshot(textTgi, "Canary date palms evergreen."))
      case other => fail(s"Expected first duplicate text from cache, got $other")
  }

  test("combined targeted reads reuse persisted partial text and image coverage") {
    val root = Files.createTempDirectory("sc4-entry-display-partial-resource-cache")
    val path = root.resolve("resources.dat")
    Files.write(path, Array[Byte](1, 2, 3))
    val file =
      PluginFile(
        path,
        root.relativize(path),
        PluginFileKind.Dat,
        PluginFileState.Enabled,
        Files.size(path),
        Files.getLastModifiedTime(path).toMillis
      )
    val storeRoot = root.resolve("cache")
    val cachedTextTgi = TgiKey(TgiKey.LTextType, 1, 2)
    val missingTextTgi = TgiKey(TgiKey.LTextType, 1, 3)
    val newTextTgi = TgiKey(TgiKey.LTextType, 1, 4)
    val cachedIconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 5)
    val missingIconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 6)
    val newIconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 7)
    val cachedIcon = ImageResourceSnapshot(cachedIconTgi, ResourceKind.PngImage, 3, Some(44), Some(44), Array[Byte](4, 5, 6))
    val newIcon = ImageResourceSnapshot(newIconTgi, ResourceKind.PngImage, 3, Some(44), Some(44), Array[Byte](7, 8, 9))
    var reads = 0
    var readTargets = Vector.empty[(Set[TgiKey], Set[TgiKey])]

    val firstCache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), storeRoot)))
    firstCache.targetedTextAndImages(path, Set(cachedTextTgi, missingTextTgi), Set(cachedIconTgi, missingIconTgi)) {
      reads += 1
      Right(TextAndImageResourceSnapshots(Vector(LTextSnapshot(cachedTextTgi, "Cached Name")), Vector(cachedIcon)))
    }
    assert(firstCache.flushPersistent())

    val secondCache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), storeRoot)))
    val cached =
      secondCache.targetedTextAndImagesPartial(
        path,
        Set(cachedTextTgi, missingTextTgi, newTextTgi),
        Set(cachedIconTgi, missingIconTgi, newIconTgi)
      ) { (textTargets, imageTargets) =>
        reads += 1
        readTargets :+= textTargets -> imageTargets
        Right(TextAndImageResourceSnapshots(Vector(LTextSnapshot(newTextTgi, "New Name")), Vector(newIcon)))
      }

    assertEquals(reads, 2)
    assertEquals(readTargets, Vector(Set(newTextTgi) -> Set(newIconTgi)))
    cached match
      case Right(TextAndImageResourceSnapshots(texts, images, _)) =>
        assertEquals(texts.toSet, Set(LTextSnapshot(cachedTextTgi, "Cached Name"), LTextSnapshot(newTextTgi, "New Name")))
        assertEquals(images.map(_.entryTgi).toSet, Set(cachedIconTgi, newIconTgi))
      case other => fail(s"Expected merged cached and newly read resources, got $other")
    assertEquals(secondCache.stats.targetedTextAndImageReads, 1L)
    assertEquals(secondCache.stats.targetedLTextReads, 1L)
    assertEquals(secondCache.stats.targetedImageReads, 1L)
  }

  test("persists display exemplar snapshots per package") {
    val root = Files.createTempDirectory("sc4-entry-display-exemplar-cache")
    val path = root.resolve("exemplars.dat")
    Files.write(path, Array[Byte](7, 8, 9))
    val file =
      PluginFile(
        path,
        root.relativize(path),
        PluginFileKind.Dat,
        PluginFileState.Enabled,
        Files.size(path),
        Files.getLastModifiedTime(path).toMillis
      )
    val storeRoot = root.resolve("cache")
    val exemplar =
      ExemplarPropertySnapshot(
        entryTgi = TgiKey(TgiKey.ExemplarType, 1, 2),
        isCohort = false,
        parent = TgiKey.DbdfDirectory,
        properties = Map.empty,
        entryOrdinal = 12
      )
    var reads = 0

    val firstCache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), storeRoot)))
    firstCache.exemplars(path) {
      reads += 1
      Right(DbpfResourceSnapshots(Vector(exemplar)))
    }.map(_.snapshots)
    assert(firstCache.flushPersistent())

    val secondCache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), storeRoot)))
    val cached = secondCache.exemplars(path) {
      reads += 1
      Right(DbpfResourceSnapshots(Vector.empty))
    }.map(_.snapshots)

    assertEquals(reads, 1)
    assertEquals(cached, Right(Vector(exemplar)))
    assertEquals(secondCache.stats.exemplarHits, 1L)
  }

  test("persists empty display exemplar snapshots per package") {
    val root = Files.createTempDirectory("sc4-entry-display-empty-exemplar-cache")
    val path = root.resolve("empty.dat")
    Files.write(path, Array[Byte](1))
    val file =
      PluginFile(
        path,
        root.relativize(path),
        PluginFileKind.Dat,
        PluginFileState.Enabled,
        Files.size(path),
        Files.getLastModifiedTime(path).toMillis
      )
    val storeRoot = root.resolve("cache")
    var reads = 0

    val firstCache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), storeRoot)))
    firstCache.exemplars(path) {
      reads += 1
      Right(DbpfResourceSnapshots(Vector.empty))
    }.map(_.snapshots)
    assert(firstCache.flushPersistent())

    val secondCache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), storeRoot)))
    val cached = secondCache.exemplars(path) {
      reads += 1
      Right(DbpfResourceSnapshots(Vector.empty))
    }.map(_.snapshots)

    assertEquals(reads, 1)
    assertEquals(cached, Right(Vector.empty))
    assertEquals(secondCache.stats.exemplarHits, 1L)
  }
