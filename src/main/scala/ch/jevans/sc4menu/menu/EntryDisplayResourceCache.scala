package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.cache.{EntryDisplayNameFact, EntryDisplayNameSearchIndex, EntryDisplayNameSearchStore, EntryDisplayResourceStore}
import ch.jevans.sc4menu.dbpf.{ExemplarPropertySnapshot, ImageResourceSnapshot, LTextSnapshot, TextAndImageResourceSnapshots, DbpfResourceSnapshots}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.scan.{DiagnosticCode, PluginFile, ScanDiagnostic}

import java.nio.file.Path
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.LongAdder
import java.util.function.Function

final case class EntryDisplayResourceCacheStats(
    ltextHits: Long = 0,
    ltextReads: Long = 0,
    ltextReadNanos: Long = 0,
    targetedLTextHits: Long = 0,
    targetedLTextReads: Long = 0,
    targetedLTextReadNanos: Long = 0,
    imageHits: Long = 0,
    imageReads: Long = 0,
    imageReadNanos: Long = 0,
    targetedImageHits: Long = 0,
    targetedImageReads: Long = 0,
    targetedImageReadNanos: Long = 0,
    targetedTextAndImageHits: Long = 0,
    targetedTextAndImageReads: Long = 0,
    targetedTextAndImageReadNanos: Long = 0,
    exemplarHits: Long = 0,
    exemplarReads: Long = 0,
    exemplarReadNanos: Long = 0
):
  def -(earlier: EntryDisplayResourceCacheStats): EntryDisplayResourceCacheStats =
    EntryDisplayResourceCacheStats(
      ltextHits = ltextHits - earlier.ltextHits,
      ltextReads = ltextReads - earlier.ltextReads,
      ltextReadNanos = ltextReadNanos - earlier.ltextReadNanos,
      targetedLTextHits = targetedLTextHits - earlier.targetedLTextHits,
      targetedLTextReads = targetedLTextReads - earlier.targetedLTextReads,
      targetedLTextReadNanos = targetedLTextReadNanos - earlier.targetedLTextReadNanos,
      imageHits = imageHits - earlier.imageHits,
      imageReads = imageReads - earlier.imageReads,
      imageReadNanos = imageReadNanos - earlier.imageReadNanos,
      targetedImageHits = targetedImageHits - earlier.targetedImageHits,
      targetedImageReads = targetedImageReads - earlier.targetedImageReads,
      targetedImageReadNanos = targetedImageReadNanos - earlier.targetedImageReadNanos,
      targetedTextAndImageHits = targetedTextAndImageHits - earlier.targetedTextAndImageHits,
      targetedTextAndImageReads = targetedTextAndImageReads - earlier.targetedTextAndImageReads,
      targetedTextAndImageReadNanos = targetedTextAndImageReadNanos - earlier.targetedTextAndImageReadNanos,
      exemplarHits = exemplarHits - earlier.exemplarHits,
      exemplarReads = exemplarReads - earlier.exemplarReads,
      exemplarReadNanos = exemplarReadNanos - earlier.exemplarReadNanos
    )

  def details: Vector[(String, Any)] =
    Vector(
      "displayLTextReads" -> ltextReads,
      "displayLTextHits" -> ltextHits,
      "displayLTextReadMs" -> millis(ltextReadNanos),
      "displayTargetedLTextReads" -> targetedLTextReads,
      "displayTargetedLTextHits" -> targetedLTextHits,
      "displayTargetedLTextReadMs" -> millis(targetedLTextReadNanos),
      "displayTargetedImageReads" -> targetedImageReads,
      "displayTargetedImageHits" -> targetedImageHits,
      "displayTargetedImageReadMs" -> millis(targetedImageReadNanos),
      "displayTargetedTextImageReads" -> targetedTextAndImageReads,
      "displayTargetedTextImageHits" -> targetedTextAndImageHits,
      "displayTargetedTextImageReadMs" -> millis(targetedTextAndImageReadNanos),
      "displayFullImageReads" -> imageReads,
      "displayFullImageHits" -> imageHits,
      "displayFullImageReadMs" -> millis(imageReadNanos),
      "displayExemplarReads" -> exemplarReads,
      "displayExemplarHits" -> exemplarHits,
      "displayExemplarReadMs" -> millis(exemplarReadNanos)
    ).filterNot { case (_, value) => value == 0L }

  private def millis(nanos: Long): Long =
    java.util.concurrent.TimeUnit.NANOSECONDS.toMillis(nanos)

final class EntryDisplayResourceCache(
    persistentStore: Option[EntryDisplayResourceStore] = None,
    persistentNameSearchStore: Option[EntryDisplayNameSearchStore] = None
):
  private val ltextsByPath = ConcurrentHashMap[Path, Either[ScanDiagnostic, DbpfResourceSnapshots[LTextSnapshot]]]()
  private val targetedLTextsByPath =
    ConcurrentHashMap[EntryDisplayResourceCache.TargetedLTextKey, Either[ScanDiagnostic, DbpfResourceSnapshots[LTextSnapshot]]]()
  private val imagesByPath = ConcurrentHashMap[Path, Either[ScanDiagnostic, DbpfResourceSnapshots[ImageResourceSnapshot]]]()
  private val targetedImagesByPath =
    ConcurrentHashMap[EntryDisplayResourceCache.TargetedImageKey, Either[ScanDiagnostic, DbpfResourceSnapshots[ImageResourceSnapshot]]]()
  private val targetedTextAndImagesByPath =
    ConcurrentHashMap[EntryDisplayResourceCache.TargetedTextAndImageKey, Either[ScanDiagnostic, TextAndImageResourceSnapshots]]()
  private val exemplarsByPath = ConcurrentHashMap[Path, Either[ScanDiagnostic, DbpfResourceSnapshots[ExemplarPropertySnapshot]]]()
  private val ltextStats = EntryDisplayResourceCache.Metric()
  private val targetedLTextStats = EntryDisplayResourceCache.Metric()
  private val imageStats = EntryDisplayResourceCache.Metric()
  private val targetedImageStats = EntryDisplayResourceCache.Metric()
  private val targetedTextAndImageStats = EntryDisplayResourceCache.Metric()
  private val exemplarStats = EntryDisplayResourceCache.Metric()
  @volatile private var savedDisplayNameIndex: Option[EntryDisplayNameSearchIndex] = None
  private lazy val loadedDisplayNameIndex: Option[EntryDisplayNameSearchIndex] =
    persistentNameSearchStore.flatMap(_.loadFull().index)

  def ltexts(
      path: Path
  )(
      read: => Either[ScanDiagnostic, DbpfResourceSnapshots[LTextSnapshot]]
  ): Either[ScanDiagnostic, DbpfResourceSnapshots[LTextSnapshot]] =
    persistentStore.flatMap(_.cachedAllLTexts(path)) match
      case Some(value) =>
        ltextStats.hits.increment()
        val result = Right(DbpfResourceSnapshots(value))
        ltextsByPath.putIfAbsent(path, result)
        result
      case None =>
        getOrRead(ltextsByPath, path, ltextStats) {
          val result = read
          result.foreach { value =>
            persistentStore.foreach { store =>
              if value.failures.isEmpty then store.putAllLTexts(path, value.snapshots)
              else
                val known = value.snapshots.iterator.map(_.entryTgi).toSet -- value.failedTgis
                store.putLTexts(path, known, value.snapshots)
            }
          }
          result
        }

  def targetedLTexts(
      path: Path,
      targetTgis: Set[TgiKey]
  )(
      read: => Either[ScanDiagnostic, DbpfResourceSnapshots[LTextSnapshot]]
  ): Either[ScanDiagnostic, DbpfResourceSnapshots[LTextSnapshot]] =
    val key = EntryDisplayResourceCache.TargetedLTextKey(path, targetTgis)
    persistentStore.flatMap(_.cachedLTexts(path, targetTgis)) match
      case Some(value) =>
        targetedLTextStats.hits.increment()
        val result = Right(DbpfResourceSnapshots(value))
        targetedLTextsByPath.putIfAbsent(key, result)
        result
      case None =>
        getOrRead(targetedLTextsByPath, key, targetedLTextStats) {
          val result = read
          result.foreach(value => persistentStore.foreach(_.putLTexts(path, targetTgis -- value.failedTgis, value.snapshots)))
          result
        }

  def images(
      path: Path
  )(
      read: => Either[ScanDiagnostic, DbpfResourceSnapshots[ImageResourceSnapshot]]
  ): Either[ScanDiagnostic, DbpfResourceSnapshots[ImageResourceSnapshot]] =
    getOrRead(imagesByPath, path, imageStats)(read)

  def targetedImages(
      path: Path,
      targetTgis: Set[TgiKey]
  )(
      read: => Either[ScanDiagnostic, DbpfResourceSnapshots[ImageResourceSnapshot]]
  ): Either[ScanDiagnostic, DbpfResourceSnapshots[ImageResourceSnapshot]] =
    val key = EntryDisplayResourceCache.TargetedImageKey(path, targetTgis)
    persistentStore.flatMap(_.cachedImages(path, targetTgis)) match
      case Some(value) =>
        targetedImageStats.hits.increment()
        val result = Right(DbpfResourceSnapshots(value))
        targetedImagesByPath.putIfAbsent(key, result)
        result
      case None =>
        getOrRead(targetedImagesByPath, key, targetedImageStats) {
          val result = read
          result.foreach(value => persistentStore.foreach(_.putImages(path, targetTgis -- value.failedTgis, value.snapshots)))
          result
        }

  def cachedTargetedImage(path: Path, targetTgi: TgiKey): Option[ImageResourceSnapshot] =
    val key = EntryDisplayResourceCache.TargetedImageKey(path, Set(targetTgi))
    Option(targetedImagesByPath.get(key))
      .flatMap(_.toOption.flatMap(_.snapshots.find(_.entryTgi == targetTgi)))
      .orElse(persistentStore.flatMap(_.cachedImages(path, Set(targetTgi))).flatMap(_.find(_.entryTgi == targetTgi)))

  def targetedTextAndImages(
      path: Path,
      targetTextTgis: Set[TgiKey],
      targetImageTgis: Set[TgiKey]
  )(
      read: => Either[ScanDiagnostic, TextAndImageResourceSnapshots]
  ): Either[ScanDiagnostic, TextAndImageResourceSnapshots] =
    targetedTextAndImagesPartial(path, targetTextTgis, targetImageTgis) { (_, _) => read }

  def targetedTextAndImagesPartial(
      path: Path,
      targetTextTgis: Set[TgiKey],
      targetImageTgis: Set[TgiKey]
  )(
      readMissing: (Set[TgiKey], Set[TgiKey]) => Either[ScanDiagnostic, TextAndImageResourceSnapshots]
  ): Either[ScanDiagnostic, TextAndImageResourceSnapshots] =
    if targetTextTgis.isEmpty && targetImageTgis.isEmpty then Right(TextAndImageResourceSnapshots(Vector.empty, Vector.empty))
    else
      val key = EntryDisplayResourceCache.TargetedTextAndImageKey(path, targetTextTgis, targetImageTgis)
      val existing = targetedTextAndImagesByPath.get(key)
      if existing != null then
        recordTargetedTextAndImageHit(targetTextTgis, targetImageTgis)
        existing
      else
        persistentStore match
          case Some(store) =>
            val knownTexts = store.knownLTexts(path, targetTextTgis)
            val knownImages = store.knownImages(path, targetImageTgis)
            (knownTexts, knownImages) match
              case (Some(texts), Some(images)) if texts.missingTgis.isEmpty && images.missingTgis.isEmpty =>
                recordTargetedTextAndImageHit(targetTextTgis, targetImageTgis)
                val result = Right(TextAndImageResourceSnapshots(texts.snapshots, images.snapshots))
                targetedTextAndImagesByPath.putIfAbsent(key, result)
                result
              case (Some(texts), Some(images)) =>
                readAndMergeTargetedTextAndImages(
                  path,
                  key,
                  targetTextTgis,
                  targetImageTgis,
                  texts,
                  images,
                  readMissing
                )
              case _ =>
                readAllTargetedTextAndImages(path, key, targetTextTgis, targetImageTgis, readMissing)
          case None =>
            readAllTargetedTextAndImages(path, key, targetTextTgis, targetImageTgis, readMissing)

  def exemplars(
      path: Path
  )(
      read: => Either[ScanDiagnostic, DbpfResourceSnapshots[ExemplarPropertySnapshot]]
  ): Either[ScanDiagnostic, DbpfResourceSnapshots[ExemplarPropertySnapshot]] =
    persistentStore.flatMap(_.cachedExemplars(path)) match
      case Some(value) =>
        exemplarStats.hits.increment()
        val result = Right(DbpfResourceSnapshots(value))
        exemplarsByPath.putIfAbsent(path, result)
        result
      case None =>
        getOrRead(exemplarsByPath, path, exemplarStats) {
          val result = read
          result.foreach { value =>
            if value.failures.isEmpty then persistentStore.foreach(_.putExemplars(path, value.snapshots))
          }
          result
        }

  def knownDisplayNames(keys: Iterable[EntryDisplayKey]): Map[EntryDisplayKey, Option[String]] =
    displayNameIndex.map(_.knownNames(keys)).getOrElse(Map.empty)

  def displayNameSearchCandidates(query: String): Option[Set[EntryDisplayKey]] =
    displayNameIndex.map(_.displayNameSearchCandidates(query))

  def saveFullDisplayNameIndex(keys: Vector[EntryDisplayKey], resolution: EntryDisplayResolution): Either[String, Boolean] =
    // The current name index can only claim full coverage. Failed resource reads
    // must not freeze a missing/fallback display name into that claim.
    if resolution.diagnostics.exists(d => d.code == DiagnosticCode.DbpfReadFailed || d.code == DiagnosticCode.DbpfDecodeFailed) then Right(false)
    else persistentNameSearchStore match
      case None => Right(false)
      case Some(store) =>
        val facts =
          keys.distinct.map { key =>
            EntryDisplayNameFact(key, resolution.displaysByKey.get(key).flatMap(_.name))
          }
        store.saveFull(facts).map { _ =>
          savedDisplayNameIndex = store.loadFull().index
          true
        }

  def stats: EntryDisplayResourceCacheStats =
    EntryDisplayResourceCacheStats(
      ltextHits = ltextStats.hits.sum(),
      ltextReads = ltextStats.reads.sum(),
      ltextReadNanos = ltextStats.readNanos.sum(),
      targetedLTextHits = targetedLTextStats.hits.sum(),
      targetedLTextReads = targetedLTextStats.reads.sum(),
      targetedLTextReadNanos = targetedLTextStats.readNanos.sum(),
      imageHits = imageStats.hits.sum(),
      imageReads = imageStats.reads.sum(),
      imageReadNanos = imageStats.readNanos.sum(),
      targetedImageHits = targetedImageStats.hits.sum(),
      targetedImageReads = targetedImageStats.reads.sum(),
      targetedImageReadNanos = targetedImageStats.readNanos.sum(),
      targetedTextAndImageHits = targetedTextAndImageStats.hits.sum(),
      targetedTextAndImageReads = targetedTextAndImageStats.reads.sum(),
      targetedTextAndImageReadNanos = targetedTextAndImageStats.readNanos.sum(),
      exemplarHits = exemplarStats.hits.sum(),
      exemplarReads = exemplarStats.reads.sum(),
      exemplarReadNanos = exemplarStats.readNanos.sum()
    )

  def flushPersistent(): Boolean =
    persistentStore.forall(_.flush())

  private def displayNameIndex: Option[EntryDisplayNameSearchIndex] =
    savedDisplayNameIndex.orElse(loadedDisplayNameIndex)

  private def readAllTargetedTextAndImages(
      path: Path,
      key: EntryDisplayResourceCache.TargetedTextAndImageKey,
      targetTextTgis: Set[TgiKey],
      targetImageTgis: Set[TgiKey],
      readMissing: (Set[TgiKey], Set[TgiKey]) => Either[ScanDiagnostic, TextAndImageResourceSnapshots]
  ): Either[ScanDiagnostic, TextAndImageResourceSnapshots] =
    getOrRead(targetedTextAndImagesByPath, key, targetedTextAndImageStats) {
      val result = readMissing(targetTextTgis, targetImageTgis)
      result.foreach(value => cacheTargetedParts(path, targetTextTgis, targetImageTgis, value))
      recordTargetedTextAndImageRead(targetTextTgis, targetImageTgis)
      result
    }

  private def readAndMergeTargetedTextAndImages(
      path: Path,
      key: EntryDisplayResourceCache.TargetedTextAndImageKey,
      targetTextTgis: Set[TgiKey],
      targetImageTgis: Set[TgiKey],
      knownTexts: EntryDisplayResourceStore.KnownLTexts,
      knownImages: EntryDisplayResourceStore.KnownImages,
      readMissing: (Set[TgiKey], Set[TgiKey]) => Either[ScanDiagnostic, TextAndImageResourceSnapshots]
  ): Either[ScanDiagnostic, TextAndImageResourceSnapshots] =
    val missingKey =
      EntryDisplayResourceCache.TargetedTextAndImageKey(path, knownTexts.missingTgis, knownImages.missingTgis)
    getOrRead(targetedTextAndImagesByPath, missingKey, targetedTextAndImageStats) {
      val result = readMissing(knownTexts.missingTgis, knownImages.missingTgis)
      val filtered =
        result.map(value =>
          TextAndImageResourceSnapshots(
            ltexts = orderLTexts(knownTexts.missingTgis, value.ltexts),
            images = orderImages(knownImages.missingTgis, value.images),
            failures = value.failures
          )
        )
      filtered.foreach(value => cacheTargetedParts(path, knownTexts.missingTgis, knownImages.missingTgis, value))
      recordTargetedTextAndImageRead(knownTexts.missingTgis, knownImages.missingTgis)
      filtered
    }.map { missing =>
      val value =
        TextAndImageResourceSnapshots(
          ltexts = orderLTexts(targetTextTgis, knownTexts.snapshots ++ missing.ltexts),
          images = orderImages(targetImageTgis, knownImages.snapshots ++ missing.images),
          failures = missing.failures
        )
      targetedTextAndImagesByPath.putIfAbsent(key, Right(value))
      cacheTargetedParts(path, targetTextTgis, targetImageTgis, value, persistKnown = false)
      value
    }

  private def cacheTargetedParts(
      path: Path,
      textTargets: Set[TgiKey],
      imageTargets: Set[TgiKey],
      value: TextAndImageResourceSnapshots,
      persistKnown: Boolean = true
  ): Unit =
    val failed = value.failedTgis
    val knownTexts = textTargets -- failed
    val knownImages = imageTargets -- failed
    if persistKnown then
      persistentStore.foreach { store =>
        store.putLTexts(path, knownTexts, value.ltexts)
        store.putImages(path, knownImages, value.images)
      }
    // Kind-specific caches now retain partial-read provenance too.
    targetedLTextsByPath.putIfAbsent(EntryDisplayResourceCache.TargetedLTextKey(path, textTargets),
      Right(DbpfResourceSnapshots(value.ltexts, value.failures.filter(f => textTargets.contains(f.entryTgi)))))
    targetedImagesByPath.putIfAbsent(EntryDisplayResourceCache.TargetedImageKey(path, imageTargets),
      Right(DbpfResourceSnapshots(value.images, value.failures.filter(f => imageTargets.contains(f.entryTgi)))))

  private def orderLTexts(targetTgis: Set[TgiKey], snapshots: Vector[LTextSnapshot]): Vector[LTextSnapshot] =
    val byTgi = DisplayResourceSelection.firstLTextsByTgi(snapshots)
    targetTgis.toVector.flatMap(byTgi.get)

  private def orderImages(targetTgis: Set[TgiKey], snapshots: Vector[ImageResourceSnapshot]): Vector[ImageResourceSnapshot] =
    val byTgi = snapshots.map(snapshot => snapshot.entryTgi -> snapshot).toMap
    targetTgis.toVector.flatMap(byTgi.get)

  private def getOrRead[K, V](
      cache: ConcurrentHashMap[K, Either[ScanDiagnostic, V]],
      key: K,
      metric: EntryDisplayResourceCache.Metric
  )(
      read: => Either[ScanDiagnostic, V]
  ): Either[ScanDiagnostic, V] =
    val existing = cache.get(key)
    if existing != null then
      metric.hits.increment()
      existing
    else
      cache.computeIfAbsent(
        key,
        new Function[K, Either[ScanDiagnostic, V]]:
          override def apply(ignored: K): Either[ScanDiagnostic, V] =
            val started = System.nanoTime()
            try read
            finally
              metric.reads.increment()
              metric.readNanos.add(System.nanoTime() - started)
      )

  private def recordTargetedTextAndImageHit(targetTextTgis: Set[TgiKey], targetImageTgis: Set[TgiKey]): Unit =
    targetedTextAndImageStats.hits.increment()
    if targetTextTgis.nonEmpty then targetedLTextStats.hits.increment()
    if targetImageTgis.nonEmpty then targetedImageStats.hits.increment()

  private def recordTargetedTextAndImageRead(targetTextTgis: Set[TgiKey], targetImageTgis: Set[TgiKey]): Unit =
    if targetTextTgis.nonEmpty then targetedLTextStats.reads.increment()
    if targetImageTgis.nonEmpty then targetedImageStats.reads.increment()

object EntryDisplayResourceCache:
  def persistent(files: Vector[PluginFile]): EntryDisplayResourceCache =
    EntryDisplayResourceCache(Some(EntryDisplayResourceStore(files)), Some(EntryDisplayNameSearchStore(files)))

  private final case class Metric(
      hits: LongAdder = LongAdder(),
      reads: LongAdder = LongAdder(),
      readNanos: LongAdder = LongAdder()
  )

  private final case class TargetedLTextKey(path: Path, targetTgis: Set[TgiKey])
  private final case class TargetedImageKey(path: Path, targetTgis: Set[TgiKey])
  private final case class TargetedTextAndImageKey(path: Path, targetTextTgis: Set[TgiKey], targetImageTgis: Set[TgiKey])
