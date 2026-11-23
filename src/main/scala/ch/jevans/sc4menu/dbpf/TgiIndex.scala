package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.scan.PluginFile

final case class TgiOccurrence(
    tgi: TgiKey,
    kind: ResourceKind,
    file: PluginFile,
    packageOrdinal: Int,
    entryOrdinal: Int
):
  def loadOrderKey: (Int, Int) = packageOrdinal -> entryOrdinal

final case class TgiOverrideChain(
    tgi: TgiKey,
    occurrences: Vector[TgiOccurrence]
):
  require(occurrences.nonEmpty, "override chain must contain at least one occurrence")

  def effective: TgiOccurrence = occurrences.last
  def overwritten: Vector[TgiOccurrence] = occurrences.dropRight(1)
  def overwriteCount: Int = overwritten.size
  def kind: ResourceKind = effective.kind

trait TgiLookup:
  def occurrences(tgi: TgiKey): Vector[TgiOccurrence]

  def occurrencesFor(tgis: Set[TgiKey]): Map[TgiKey, Vector[TgiOccurrence]] =
    prefetch(tgis)
    tgis.iterator.map(tgi => tgi -> occurrences(tgi)).toMap

  def prefetch(tgis: Set[TgiKey]): Unit = ()

  def hasImageOccurrenceIndex: Boolean = false

  def effectiveOccurrence(tgi: TgiKey): Option[TgiOccurrence] =
    occurrences(tgi).lastOption

  def imageOccurrencesWithInstance(path: java.nio.file.Path, instanceId: Int): Vector[TgiOccurrence] =
    Vector.empty

  def imageOccurrencesWithInstances(requests: Set[(java.nio.file.Path, Int)]): Map[(java.nio.file.Path, Int), Vector[TgiOccurrence]] =
    requests.iterator
      .map { case (path, instanceId) =>
        val key = path.toAbsolutePath.normalize() -> instanceId
        key -> imageOccurrencesWithInstance(path, instanceId)
      }
      .toMap

final case class TgiIndex(occurrencesByTgi: Map[TgiKey, Vector[TgiOccurrence]]) extends TgiLookup:
  def size: Int = occurrencesByTgi.size
  def occurrenceCount: Int = occurrencesByTgi.valuesIterator.map(_.size).sum

  override def hasImageOccurrenceIndex: Boolean = true

  def occurrences(tgi: TgiKey): Vector[TgiOccurrence] =
    occurrencesByTgi.getOrElse(tgi, Vector.empty)

  override def occurrencesFor(tgis: Set[TgiKey]): Map[TgiKey, Vector[TgiOccurrence]] =
    tgis.iterator
      .map(tgi => tgi -> occurrencesByTgi.getOrElse(tgi, Vector.empty))
      .toMap

  def duplicateTgis: Vector[(TgiKey, Vector[TgiOccurrence])] =
    occurrencesByTgi.iterator
      .filter(_._2.size > 1)
      .toVector
      .sortBy { case (tgi, _) => tgi.display }

  def overrideChains: Vector[TgiOverrideChain] =
    duplicateTgis.map { case (tgi, occurrences) => TgiOverrideChain(tgi, occurrences) }

  def overwrittenOccurrences: Vector[TgiOccurrence] =
    overrideChains.flatMap(_.overwritten)

  def count(kind: ResourceKind): Int =
    occurrencesByTgi.valuesIterator.flatten.count(_.kind == kind)

  override def imageOccurrencesWithInstance(path: java.nio.file.Path, instanceId: Int): Vector[TgiOccurrence] =
    imageOccurrencesByPathAndInstance.getOrElse(normalized(path) -> instanceId, Vector.empty)

  override def imageOccurrencesWithInstances(requests: Set[(java.nio.file.Path, Int)]): Map[(java.nio.file.Path, Int), Vector[TgiOccurrence]] =
    requests.iterator
      .map { case (path, instanceId) =>
        val key = normalized(path) -> instanceId
        key -> imageOccurrencesByPathAndInstance.getOrElse(key, Vector.empty)
      }
      .toMap

  private lazy val imageOccurrencesByPathAndInstance: Map[(java.nio.file.Path, Int), Vector[TgiOccurrence]] =
    val grouped = scala.collection.mutable.HashMap.empty[
      (java.nio.file.Path, Int),
      scala.collection.mutable.Builder[TgiOccurrence, Vector[TgiOccurrence]]
    ]

    occurrencesByTgi.foreach { case (tgi, occurrences) =>
      if isImageTgi(tgi) then
        occurrences.foreach { occurrence =>
          if occurrence.kind == ResourceKind.PngImage || occurrence.kind == ResourceKind.FshImage then
            val key = normalized(occurrence.file.path) -> tgi.iid
            grouped.getOrElseUpdate(key, Vector.newBuilder[TgiOccurrence]) += occurrence
        }
    }

    grouped.iterator
      .map { case (key, builder) => key -> builder.result().sortBy(_.loadOrderKey) }
      .toMap

  private def isImageTgi(tgi: TgiKey): Boolean =
    tgi.tid == TgiKey.PngType || tgi.tid == TgiKey.FshType

  private def normalized(path: java.nio.file.Path): java.nio.file.Path =
    path.toAbsolutePath.normalize()

final case class TgiIndexSummary(uniqueTgis: Int, occurrenceCount: Long)

trait TgiIndexSource:
  def summary: TgiIndexSummary
  def lookup: TgiLookup
  def materialize(): TgiIndex

object TgiIndexSource:
  def eager(index: TgiIndex): TgiIndexSource =
    EagerTgiIndexSource(index)

  private final case class EagerTgiIndexSource(index: TgiIndex) extends TgiIndexSource:
    override val summary: TgiIndexSummary =
      TgiIndexSummary(index.size, index.occurrenceCount.toLong)

    override val lookup: TgiLookup =
      index

    override def materialize(): TgiIndex =
      index

final case class CompositeTgiLookup(prefix: TgiLookup, suffix: TgiLookup, suffixPackageOrdinalOffset: Int) extends TgiLookup:
  override def hasImageOccurrenceIndex: Boolean = prefix.hasImageOccurrenceIndex || suffix.hasImageOccurrenceIndex

  override def prefetch(tgis: Set[TgiKey]): Unit =
    prefix.prefetch(tgis)
    suffix.prefetch(tgis)

  override def occurrences(tgi: TgiKey): Vector[TgiOccurrence] =
    prefix.occurrences(tgi) ++ shiftedSuffixOccurrences(tgi)

  override def occurrencesFor(tgis: Set[TgiKey]): Map[TgiKey, Vector[TgiOccurrence]] =
    val prefixOccurrences = prefix.occurrencesFor(tgis)
    val suffixOccurrences = suffix.occurrencesFor(tgis)
    tgis.iterator
      .map(tgi => tgi -> (prefixOccurrences.getOrElse(tgi, Vector.empty) ++ suffixOccurrences.getOrElse(tgi, Vector.empty).map(shiftSuffixOccurrence)))
      .toMap

  override def effectiveOccurrence(tgi: TgiKey): Option[TgiOccurrence] =
    suffix.effectiveOccurrence(tgi).map(shiftSuffixOccurrence).orElse(prefix.effectiveOccurrence(tgi))

  override def imageOccurrencesWithInstance(path: java.nio.file.Path, instanceId: Int): Vector[TgiOccurrence] =
    prefix.imageOccurrencesWithInstance(path, instanceId) ++ suffix.imageOccurrencesWithInstance(path, instanceId).map(shiftSuffixOccurrence)

  override def imageOccurrencesWithInstances(requests: Set[(java.nio.file.Path, Int)]): Map[(java.nio.file.Path, Int), Vector[TgiOccurrence]] =
    val normalizedRequests = requests.map { case (path, instanceId) => path.toAbsolutePath.normalize() -> instanceId }
    val prefixResults = prefix.imageOccurrencesWithInstances(normalizedRequests)
    val suffixResults = suffix.imageOccurrencesWithInstances(normalizedRequests)
    normalizedRequests.iterator
      .map(key =>
        key -> (prefixResults.getOrElse(key, Vector.empty) ++ suffixResults.getOrElse(key, Vector.empty).map(shiftSuffixOccurrence))
      )
      .toMap

  private def shiftedSuffixOccurrences(tgi: TgiKey): Vector[TgiOccurrence] =
    suffix.occurrences(tgi).map(shiftSuffixOccurrence)

  private def shiftSuffixOccurrence(occurrence: TgiOccurrence): TgiOccurrence =
    if suffixPackageOrdinalOffset == 0 then occurrence
    else occurrence.copy(packageOrdinal = occurrence.packageOrdinal + suffixPackageOrdinalOffset)

object TgiIndex:
  val Empty: TgiIndex = TgiIndex(Map.empty)

  def fromPackages(packages: Vector[DbpfPackageIndex]): TgiIndex =
    if packages.isEmpty then Empty
    else
      val estimatedEntries = packages.iterator.map(_.index.entries.size).sum
      val grouped = scala.collection.mutable.HashMap.empty[TgiKey, AnyRef]
      grouped.sizeHint(math.max(16, estimatedEntries))
      var packageOrdinal = 0
      while packageOrdinal < packages.size do
        val pkg = packages(packageOrdinal)
        val entries = pkg.index.entries
        var entryOrdinal = 0
        while entryOrdinal < entries.size do
          val entry = entries(entryOrdinal)
          val occurrence = TgiOccurrence(
            tgi = entry.tgi,
            kind = entry.kind,
            file = pkg.file,
            packageOrdinal = packageOrdinal,
            entryOrdinal = entryOrdinal
          )
          grouped.get(entry.tgi) match
            case None =>
              // Most plugin TGIs are unique; storing the singleton directly avoids millions of tiny builder allocations.
              grouped.update(entry.tgi, occurrence)
            case Some(previous: TgiOccurrence) =>
              val builder = Vector.newBuilder[TgiOccurrence]
              builder += previous
              builder += occurrence
              grouped.update(entry.tgi, MultipleOccurrences(builder))
            case Some(multiple: MultipleOccurrences) =>
              multiple.builder += occurrence
            case Some(other) =>
              throw IllegalStateException(s"Unexpected TGI occurrence accumulator: ${other.getClass.getName}")
          entryOrdinal += 1
        packageOrdinal += 1

      val immutable = Map.newBuilder[TgiKey, Vector[TgiOccurrence]]
      grouped.foreach { case (tgi, occurrences) =>
        val result = occurrences match
          case occurrence: TgiOccurrence      => Vector(occurrence)
          case multiple: MultipleOccurrences => multiple.builder.result()
        immutable += tgi -> result
      }
      TgiIndex(immutable.result())

  def prependPackages(prefixPackages: Vector[DbpfPackageIndex], suffixIndex: TgiIndex): TgiIndex =
    if prefixPackages.isEmpty then suffixIndex
    else if suffixIndex.occurrencesByTgi.isEmpty then fromPackages(prefixPackages)
    else
      val prefixIndex = fromPackages(prefixPackages)
      val packageOrdinalOffset = prefixPackages.size
      val merged = scala.collection.mutable.Map.from(prefixIndex.occurrencesByTgi)

      suffixIndex.occurrencesByTgi.foreach { case (tgi, occurrences) =>
        val shiftedOccurrences =
          occurrences.map(occurrence => occurrence.copy(packageOrdinal = occurrence.packageOrdinal + packageOrdinalOffset))
        merged.update(tgi, merged.getOrElse(tgi, Vector.empty) ++ shiftedOccurrences)
      }

      TgiIndex(merged.toMap)

  private final case class MultipleOccurrences(
      builder: scala.collection.mutable.Builder[TgiOccurrence, Vector[TgiOccurrence]]
  )
