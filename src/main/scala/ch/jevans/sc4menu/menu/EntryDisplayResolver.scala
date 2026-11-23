package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{
  DbpfIndexReader,
  ExemplarProperties,
  ExemplarPropertySnapshot,
  ImageResourceSnapshot,
  LTextSnapshot,
  TextAndImageResourceSnapshots,
  TgiLookup,
  TgiOccurrence
}
import ch.jevans.sc4menu.model.{ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.perf.{PerformanceSpan, PerformanceSpanRecorder}
import ch.jevans.sc4menu.resource.DisplayResourceBinding
import ch.jevans.sc4menu.scan.ScanDiagnostic
import ch.jevans.sc4menu.util.{ParallelTasks, Parallelism}

import java.nio.file.Path
import scala.collection.mutable

final case class EntryDisplayKey(itemKind: PatchedItemKind, targetTgi: TgiKey)

final case class EntryDisplay(
    key: EntryDisplayKey,
    name: Option[String],
    description: Option[String],
    icon: Option[ImageResourceSnapshot],
    itemOrder: Option[Int],
    plopCost: Option[Long],
    worth: Option[Long],
    catalogLotSize: Option[CatalogLotSize],
    sourcePath: Option[Path],
    sourceLoadOrder: Option[(Int, Int)],
    binding: DisplayResourceBinding,
    blocked: Boolean,
    installed: Boolean,
    blockedReason: Option[EntryBlockedReason] = None
):
  def label: String = name.getOrElse(key.targetTgi.display)

final case class EntryDisplayResolution(
    displaysByKey: Map[EntryDisplayKey, EntryDisplay],
    diagnostics: Vector[ScanDiagnostic]
):
  def displayForKey(key: EntryDisplayKey): EntryDisplay =
    displaysByKey.getOrElse(
      key,
      EntryDisplay(
        key,
        None,
        None,
        None,
        None,
        None,
        None,
        None,
        None,
        None,
        DisplayResourceBinding(key.targetTgi),
        blocked = false,
        installed = false
      )
    )

  def displayFor(assignment: MenuEntryAssignment): EntryDisplay =
    val key = EntryDisplayKey(assignment.itemKind, assignment.targetTgi)
    displayForKey(key)

final case class EntryDisplayResolutionBuild(
    resolution: EntryDisplayResolution,
    phaseTimings: Vector[PerformanceSpan]
)

final case class EntryDisplayResolveOptions(includeIcons: Boolean, includeDescriptions: Boolean, includeNames: Boolean = true)

object EntryDisplayResolveOptions:
  val Full: EntryDisplayResolveOptions = EntryDisplayResolveOptions(includeIcons = true, includeDescriptions = true)
  val IconsOnly: EntryDisplayResolveOptions = EntryDisplayResolveOptions(includeIcons = true, includeDescriptions = false)
  val IconImagesOnly: EntryDisplayResolveOptions = EntryDisplayResolveOptions(includeIcons = true, includeDescriptions = false, includeNames = false)
  val TextOnly: EntryDisplayResolveOptions = EntryDisplayResolveOptions(includeIcons = false, includeDescriptions = true)
  val NamesOnly: EntryDisplayResolveOptions = EntryDisplayResolveOptions(includeIcons = false, includeDescriptions = false)

object EntryDisplayResolver:
  val InterestingProperties: Set[Int] =
    Set(
      Sc4SubmenuProperties.ExemplarName,
      Sc4SubmenuProperties.ItemName,
      Sc4SubmenuProperties.ItemDescription,
      Sc4SubmenuProperties.ItemIcon,
      Sc4SubmenuProperties.ItemOrder,
      Sc4SubmenuProperties.PlopCost,
      Sc4SubmenuProperties.Worth,
      Sc4SubmenuProperties.UserVisibleNameKey,
      Sc4SubmenuProperties.ItemDescriptionKey,
      Sc4SubmenuProperties.LotResourceKey,
      Sc4SubmenuProperties.UserVisible
    )

  def resolve(assignments: Vector[MenuEntryAssignment], tgiIndex: TgiLookup): EntryDisplayResolution =
    resolve(assignments, tgiIndex, CatalogLotBindingIndex.Empty)

  def resolve(
      assignments: Vector[MenuEntryAssignment],
      tgiIndex: TgiLookup,
      lotBindingIndex: CatalogLotBindingIndex
  ): EntryDisplayResolution =
    resolveKeys(assignments.map(assignment => EntryDisplayKey(assignment.itemKind, assignment.targetTgi)), tgiIndex, lotBindingIndex)

  def resolve(
      assignments: Vector[MenuEntryAssignment],
      tgiIndex: TgiLookup,
      lotBindingIndex: CatalogLotBindingIndex,
      resourceCache: EntryDisplayResourceCache
  ): EntryDisplayResolution =
    resolveKeys(
      assignments.map(assignment => EntryDisplayKey(assignment.itemKind, assignment.targetTgi)),
      tgiIndex,
      lotBindingIndex,
      resourceCache
    )

  def resolveKeys(keys: Vector[EntryDisplayKey], tgiIndex: TgiLookup): EntryDisplayResolution =
    resolveKeys(keys, tgiIndex, CatalogLotBindingIndex.Empty)

  def resolveKeys(
      keys: Vector[EntryDisplayKey],
      tgiIndex: TgiLookup,
      lotBindingIndex: CatalogLotBindingIndex
  ): EntryDisplayResolution =
    resolveKeys(keys, tgiIndex, lotBindingIndex, EntryDisplayResourceCache())

  def resolveKeys(
      keys: Vector[EntryDisplayKey],
      tgiIndex: TgiLookup,
      lotBindingIndex: CatalogLotBindingIndex,
      resourceCache: EntryDisplayResourceCache
  ): EntryDisplayResolution =
    resolveKeys(keys, tgiIndex, lotBindingIndex, resourceCache, Map.empty)

  def resolveVanilla(entries: Vector[VanillaMenuEntry], tgiIndex: TgiLookup): EntryDisplayResolution =
    resolveVanilla(entries, tgiIndex, CatalogLotBindingIndex.Empty)

  def resolveVanilla(
      entries: Vector[VanillaMenuEntry],
      tgiIndex: TgiLookup,
      lotBindingIndex: CatalogLotBindingIndex
  ): EntryDisplayResolution =
    resolveVanilla(entries, tgiIndex, lotBindingIndex, EntryDisplayResourceCache())

  def resolveVanilla(
      entries: Vector[VanillaMenuEntry],
      tgiIndex: TgiLookup,
      lotBindingIndex: CatalogLotBindingIndex,
      resourceCache: EntryDisplayResourceCache
  ): EntryDisplayResolution =
    resolveVanillaWithTimings(entries, tgiIndex, lotBindingIndex, resourceCache).resolution

  def resolveVanillaWithTimings(
      entries: Vector[VanillaMenuEntry],
      tgiIndex: TgiLookup,
      lotBindingIndex: CatalogLotBindingIndex,
      resourceCache: EntryDisplayResourceCache,
      options: EntryDisplayResolveOptions = EntryDisplayResolveOptions.Full,
      cancelIfRequested: () => Unit = () => ()
  ): EntryDisplayResolutionBuild =
    val keys = entries.map(entry => EntryDisplayKey(entry.itemKind, entry.targetTgi))
    val snapshots = vanillaSnapshotsByTarget(entries)
    resolveKeysWithTimings(keys, tgiIndex, lotBindingIndex, resourceCache, snapshots, options, cancelIfRequested)

  def resolveKeys(
      keys: Vector[EntryDisplayKey],
      tgiIndex: TgiLookup,
      lotBindingIndex: CatalogLotBindingIndex,
      resourceCache: EntryDisplayResourceCache,
      knownSnapshots: Map[TgiKey, ExemplarPropertySnapshot]
  ): EntryDisplayResolution =
    resolveKeysWithTimings(keys, tgiIndex, lotBindingIndex, resourceCache, knownSnapshots).resolution

  def vanillaSnapshotsByTarget(entries: Vector[VanillaMenuEntry]): Map[TgiKey, ExemplarPropertySnapshot] =
    entries.foldLeft(Map.empty[TgiKey, ExemplarPropertySnapshot]) { (snapshots, entry) =>
      if snapshots.contains(entry.targetTgi) then snapshots
      else
        snapshots.updated(
          entry.targetTgi,
          ExemplarPropertySnapshot(
            entryTgi = entry.targetTgi,
            isCohort = false,
            parent = TgiKey.DbdfDirectory,
            properties = entry.displayProperties,
            entryOrdinal = entry.entryOrdinal
          )
        )
    }

  def resolveKeysWithTimings(
      keys: Vector[EntryDisplayKey],
      tgiIndex: TgiLookup,
      lotBindingIndex: CatalogLotBindingIndex,
      resourceCache: EntryDisplayResourceCache,
      knownSnapshots: Map[TgiKey, ExemplarPropertySnapshot],
      options: EntryDisplayResolveOptions = EntryDisplayResolveOptions.Full,
      cancelIfRequested: () => Unit = () => ()
  ): EntryDisplayResolutionBuild =
    val diagnostics = Vector.newBuilder[ScanDiagnostic]
    val phases = PerformanceSpanRecorder()
    cancelIfRequested()
    phases.timeWith("entry display: target prefetch") {
      val targets = keys.iterator.map(_.targetTgi).toSet
      tgiIndex.prefetch(targets)
      targets.size
    }(count => Vector("targets" -> count))
    cancelIfRequested()
    val inputBuild =
      phases.timeWith("entry display: input snapshots") {
        buildDisplayInputs(keys.distinct, tgiIndex, resourceCache, knownSnapshots, cancelIfRequested)
      }(build =>
        Vector(
          "inputs" -> build.inputs.size,
          "knownSnapshotHits" -> build.knownSnapshotHits,
          "fallbackTargets" -> build.fallbackTargets,
          "fallbackFiles" -> build.fallbackFiles,
          "diagnostics" -> build.diagnostics.size
        )
      )
    diagnostics ++= inputBuild.diagnostics
    val inputs = inputBuild.inputs
    cancelIfRequested()
    val cachedDisplayNames =
      if options.includeNames then resourceCache.knownDisplayNames(keys.distinct)
      else Map.empty[EntryDisplayKey, Option[String]]
    val cachedNameKeys = cachedDisplayNames.keySet
    phases.timeWith("entry display: resource TGI prefetch") {
      val targets = displayResourceKeys(inputs, options, cachedNameKeys)
      tgiIndex.prefetch(targets)
      targets.size
    }(count => Vector("targets" -> count))
    cancelIfRequested()
    val prefetchedResources =
      phases.timeWith("entry display: text/image prefetch") {
        prefetchTextAndImages(inputs, tgiIndex, resourceCache, options, cachedNameKeys, cancelIfRequested)
      }(prefetched =>
        Vector(
          "texts" -> prefetched.texts.size,
          "images" -> prefetched.images.size,
          "diagnostics" -> prefetched.diagnostics.size
        )
      )
    diagnostics ++= prefetchedResources.diagnostics
    cancelIfRequested()

    val displayResults =
      phases.timeWith("entry display: assemble displays") {
        mapMaybeParallel(inputs, cancelIfRequested) { input =>
          val localDiagnostics = Vector.newBuilder[ScanDiagnostic]
          val display =
            input.targetOccurrence match
              case None =>
                EntryDisplay(
                  input.key,
                  None,
                  None,
                  None,
                  None,
                  None,
                  None,
                  None,
                  None,
                  None,
                  DisplayResourceBinding(input.key.targetTgi),
                  blocked = false,
                  installed = false
                )
              case Some(occurrence) =>
                val path = occurrence.file.path
                val snapshot = input.snapshot
                val name =
                  if options.includeNames then
                    cachedDisplayNames.get(input.key) match
                      case Some(cachedName) => cachedName
                      case None =>
                        snapshot
                          .flatMap(resolveName(_, path, tgiIndex, resourceCache, localDiagnostics, prefetchedResources.texts))
                          .orElse(itemName(snapshot))
                          .orElse(exemplarName(snapshot))
                  else None
                val description =
                  if options.includeDescriptions then
                    snapshot.flatMap(resolveDescription(_, path, tgiIndex, resourceCache, localDiagnostics, prefetchedResources.texts))
                  else None
                val icon =
                  if options.includeIcons then
                    snapshot.flatMap(resolveIcon(_, path, tgiIndex, resourceCache, localDiagnostics, prefetchedResources.images))
                  else None
                val itemOrder = snapshot.flatMap(ExemplarProperties.firstU32(_, Sc4SubmenuProperties.ItemOrder))
                val plopCost = snapshot.flatMap(ExemplarProperties.firstLong(_, Sc4SubmenuProperties.PlopCost))
                val worth = snapshot.flatMap(ExemplarProperties.firstLong(_, Sc4SubmenuProperties.Worth))
                val catalogLotSize = snapshot.flatMap(lotBindingIndex.lotSizeFor)
                val binding =
                  snapshot
                    .map(displayResourceBinding(_, input.key.targetTgi))
                    .getOrElse(DisplayResourceBinding(input.key.targetTgi))
                val blockedReason =
                  snapshot.flatMap(current =>
                    lotBindingIndex.blockReason(input.key.itemKind, input.key.targetTgi, current)
                  )
                EntryDisplay(
                  key = input.key,
                  name = name,
                  description =
                    if options.includeDescriptions then description.orElse(itemDescription(snapshot))
                    else None,
                  icon = icon,
                  itemOrder = itemOrder,
                  plopCost = plopCost,
                  worth = worth,
                  catalogLotSize = catalogLotSize,
                  sourcePath = Some(occurrence.file.relativePath),
                  sourceLoadOrder = Some(occurrence.loadOrderKey),
                  binding = binding,
                  blocked = blockedReason.nonEmpty,
                  installed = true,
                  blockedReason = blockedReason
                )
          DisplayResult(input.key, display, localDiagnostics.result())
        }
      }(results => Vector("displays" -> results.size, "diagnostics" -> results.iterator.map(_.diagnostics.size).sum))
    displayResults.foreach(result => diagnostics ++= result.diagnostics)
    val displays = displayResults.map(result => result.key -> result.display).toMap

    EntryDisplayResolutionBuild(EntryDisplayResolution(displays, diagnostics.result()), phases.result)

  private def prefetchTextAndImages(
      inputs: Vector[DisplayInput],
      tgiIndex: TgiLookup,
      resourceCache: EntryDisplayResourceCache,
      options: EntryDisplayResolveOptions,
      cachedNameKeys: Set[EntryDisplayKey],
      cancelIfRequested: () => Unit
  ): PrefetchedDisplayResources =
    cancelIfRequested()
    val textRequests =
      inputs.flatMap { input =>
        for
          occurrence <- input.targetOccurrence
          snapshot <- input.snapshot
        yield
          val nameKeys =
            Option
              .when(options.includeNames && !cachedNameKeys.contains(input.key))(textKeys(snapshot, Sc4SubmenuProperties.UserVisibleNameKey))
              .getOrElse(Vector.empty)
          val keys =
            nameKeys ++
              Option
                .when(options.includeDescriptions)(textKeys(snapshot, Sc4SubmenuProperties.ItemDescriptionKey))
                .getOrElse(Vector.empty)
          keys.flatMap(key => ltextTargets(key, occurrence.file.path, tgiIndex))
      }.flatten.distinct
    val imageRequests =
      if options.includeIcons then plannedIconTargets(inputs, tgiIndex)
      else Vector.empty

    val requestsByPath = mutable.LinkedHashMap.empty[Path, DisplayResourceTargetsBuilder]
    textRequests.foreach { case (path, tgi) =>
      requestsByPath.getOrElseUpdate(path, DisplayResourceTargetsBuilder()).textTgis += tgi
    }
    imageRequests.foreach { case (path, tgi) =>
      requestsByPath.getOrElseUpdate(path, DisplayResourceTargetsBuilder()).imageTgis += tgi
    }
    cancelIfRequested()
    val results =
      mapMaybeParallel(requestsByPath.toVector, cancelIfRequested) { case (path, targetsBuilder) =>
        val localDiagnostics = Vector.newBuilder[ScanDiagnostic]
        val textTargets = targetsBuilder.textTgis.toSet
        val imageTargets = targetsBuilder.imageTgis.toSet
        val resources = readTargetedTextAndImages(path, textTargets, imageTargets, resourceCache, localDiagnostics)
        val textsByTgi =
          DisplayResourceSelection.firstTextByTgi(resources.ltexts.filter(text => textTargets.contains(text.entryTgi)))
        val imagesByTgi =
          resources.images
            .filter(image => imageTargets.contains(image.entryTgi))
            .map(image => image.entryTgi -> image)
            .toMap
        val texts = textTargets.iterator.map(tgi => (path -> tgi) -> textsByTgi.get(tgi)).toVector
        val images = imageTargets.iterator.map(tgi => (path -> tgi) -> imagesByTgi.get(tgi)).toVector
        PrefetchedDisplayResourcePath(texts, images, localDiagnostics.result())
      }
    PrefetchedDisplayResources(
      texts = results.flatMap(_.texts).toMap,
      images = results.flatMap(_.images).toMap,
      diagnostics = results.flatMap(_.diagnostics)
    )

  private def displayResourceKeys(
      inputs: Vector[DisplayInput],
      options: EntryDisplayResolveOptions,
      cachedNameKeys: Set[EntryDisplayKey]
  ): Set[TgiKey] =
    inputs.iterator
      .flatMap(input =>
        input.snapshot.toVector.flatMap { snapshot =>
          val nameTargets =
            Option
              .when(options.includeNames && !cachedNameKeys.contains(input.key))(
                displayTextResourceKeys(snapshot, Sc4SubmenuProperties.UserVisibleNameKey)
              )
              .getOrElse(Vector.empty)
          val textTargets =
            nameTargets ++
              Option
                .when(options.includeDescriptions)(displayTextResourceKeys(snapshot, Sc4SubmenuProperties.ItemDescriptionKey))
                .getOrElse(Vector.empty)
          val imageTargets =
            if options.includeIcons then
              ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ItemIcon)
                .map(iid => TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, iid))
                .toVector
            else Vector.empty
          textTargets ++ imageTargets
        }
      )
      .toSet

  private def readExemplars(
      path: Path,
      resourceCache: EntryDisplayResourceCache,
      diagnostics: mutable.Builder[ScanDiagnostic, Vector[ScanDiagnostic]]
  ): Vector[ExemplarPropertySnapshot] =
    resourceCache.exemplars(path) {
      DbpfIndexReader.readExemplarSnapshotsDetailed(path, InterestingProperties)
    } match
      case Right(value) =>
        diagnostics ++= value.failures.map(_.diagnostic(path))
        value.snapshots
      case Left(diagnostic) =>
        diagnostics += diagnostic
        Vector.empty

  private def buildDisplayInputs(
      keys: Vector[EntryDisplayKey],
      tgiIndex: TgiLookup,
      resourceCache: EntryDisplayResourceCache,
      knownSnapshots: Map[TgiKey, ExemplarPropertySnapshot],
      cancelIfRequested: () => Unit
  ): DisplayInputsBuild =
    val keyedOccurrences =
      keys.map { key =>
        cancelIfRequested()
        key -> tgiIndex.effectiveOccurrence(key.targetTgi)
      }

    val missingByPath = mutable.LinkedHashMap.empty[Path, mutable.LinkedHashSet[TgiKey]]
    var knownSnapshotHits = 0
    keyedOccurrences.foreach { case (key, occurrenceOption) =>
      if knownSnapshots.contains(key.targetTgi) then knownSnapshotHits += 1
      else
        occurrenceOption.foreach { occurrence =>
          val targets = missingByPath.getOrElseUpdate(occurrence.file.path, mutable.LinkedHashSet.empty)
          targets += key.targetTgi
        }
    }

    val fallbackResults =
      mapMaybeParallel(missingByPath.toVector, cancelIfRequested) { case (path, targets) =>
        val localDiagnostics = Vector.newBuilder[ScanDiagnostic]
        val targetSet = targets.toSet
        val snapshots =
          readExemplars(path, resourceCache, localDiagnostics)
            .iterator
            .filter(snapshot => targetSet.contains(snapshot.entryTgi))
            .map(snapshot => snapshot.entryTgi -> snapshot)
            .toMap
        DisplayInputSnapshotFallback(path, snapshots, localDiagnostics.result())
      }
    val fallbackSnapshots =
      fallbackResults.iterator.flatMap(result => result.snapshotsByTgi.iterator).toMap
    val diagnostics =
      fallbackResults.iterator.flatMap(_.diagnostics.iterator).toVector

    val inputs =
      keyedOccurrences.map { case (key, targetOccurrence) =>
        val snapshot =
          targetOccurrence.flatMap(_ =>
            knownSnapshots.get(key.targetTgi).orElse(fallbackSnapshots.get(key.targetTgi))
          )
        DisplayInput(key, targetOccurrence, snapshot)
      }
    DisplayInputsBuild(
      inputs = inputs,
      diagnostics = diagnostics,
      knownSnapshotHits = knownSnapshotHits,
      fallbackTargets = missingByPath.valuesIterator.map(_.size).sum,
      fallbackFiles = missingByPath.size
    )

  private def resolveName(
      snapshot: ExemplarPropertySnapshot,
      fallbackPath: Path,
      tgiIndex: TgiLookup,
      resourceCache: EntryDisplayResourceCache,
      diagnostics: mutable.Builder[ScanDiagnostic, Vector[ScanDiagnostic]],
      prefetchedTexts: Map[(Path, TgiKey), Option[String]]
  ): Option[String] =
    resolveLText(
      textKeys(snapshot, Sc4SubmenuProperties.UserVisibleNameKey),
      fallbackPath,
      tgiIndex,
      resourceCache,
      diagnostics,
      prefetchedTexts
    )

  private def resolveDescription(
      snapshot: ExemplarPropertySnapshot,
      fallbackPath: Path,
      tgiIndex: TgiLookup,
      resourceCache: EntryDisplayResourceCache,
      diagnostics: mutable.Builder[ScanDiagnostic, Vector[ScanDiagnostic]],
      prefetchedTexts: Map[(Path, TgiKey), Option[String]]
  ): Option[String] =
    resolveLText(
      textKeys(snapshot, Sc4SubmenuProperties.ItemDescriptionKey),
      fallbackPath,
      tgiIndex,
      resourceCache,
      diagnostics,
      prefetchedTexts
    )

  private def resolveLText(
      keys: Vector[TgiKey],
      fallbackPath: Path,
      tgiIndex: TgiLookup,
      resourceCache: EntryDisplayResourceCache,
      diagnostics: mutable.Builder[ScanDiagnostic, Vector[ScanDiagnostic]],
      prefetchedTexts: Map[(Path, TgiKey), Option[String]]
  ): Option[String] =
    if keys.isEmpty then None
    else
      val lookupKeys = keys.flatMap(localizedLTextKeys).distinct
      val candidates =
        lookupKeys.flatMap(key => resourceCandidatePaths(key, fallbackPath, tgiIndex).map(path => path -> key)).distinct
      val prefetched = candidates.flatMap(candidate => prefetchedTexts.get(candidate).flatten)
      if prefetched.nonEmpty || candidates.forall(prefetchedTexts.contains) then prefetched.headOption
      else
        val keySet = lookupKeys.toSet
        candidates.map(_._1).distinct.view
          .flatMap(path =>
            readLTexts(path, resourceCache, diagnostics)
              .find(text => keySet.contains(text.entryTgi))
              .map(_.text)
          )
          .headOption

  private def ltextTargets(key: TgiKey, fallbackPath: Path, tgiIndex: TgiLookup): Vector[(Path, TgiKey)] =
    localizedLTextKeys(key).flatMap(candidate => resourceCandidatePaths(candidate, fallbackPath, tgiIndex).map(_ -> candidate))

  private val LocalizedLTextGroupOffsets: Vector[Int] =
    Vector(0x00, 0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08, 0x09, 0x0a, 0x0b, 0x0f, 0x10, 0x11, 0x12, 0x13, 0x14, 0x23)

  private def localizedLTextKeys(key: TgiKey): Vector[TgiKey] =
    if key.tid != TgiKey.LTextType then Vector(key)
    else
      LocalizedLTextGroupOffsets.map { offset =>
        val groupId = ((Integer.toUnsignedLong(key.gid) + offset.toLong) & 0xffffffffL).toInt
        TgiKey(TgiKey.LTextType, groupId, key.iid)
      }.distinct

  private def resolveIcon(
      snapshot: ExemplarPropertySnapshot,
      path: Path,
      tgiIndex: TgiLookup,
      resourceCache: EntryDisplayResourceCache,
      diagnostics: mutable.Builder[ScanDiagnostic, Vector[ScanDiagnostic]],
      prefetchedImages: Map[(Path, TgiKey), Option[ImageResourceSnapshot]]
  ): Option[ImageResourceSnapshot] =
    val iconInstance = ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ItemIcon)
    iconInstance.flatMap { iid =>
      val canonicalPng = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, iid)
      val targets = iconTargets(snapshot, path, tgiIndex)
      val candidates = targets.flatMap(candidate => prefetchedImages.get(candidate).flatten)
      val targetedImages =
        if candidates.nonEmpty || targets.forall(prefetchedImages.contains) then candidates
        else targets.flatMap { case (candidatePath, target) => readImages(candidatePath, Set(target), resourceCache, diagnostics) }
      targetedImages
        .find(_.entryTgi == canonicalPng)
        .orElse(targetedImages.find(image => image.entryTgi.iid == iid && image.kind == ResourceKind.PngImage))
        .orElse(targetedImages.find(_.entryTgi.iid == iid))
        .orElse {
          if tgiIndex.hasImageOccurrenceIndex then None
          else resolveIconFromFullImageScan(iid, targets.map(_._1).distinct, resourceCache, diagnostics)
        }
    }

  private def plannedIconTargets(inputs: Vector[DisplayInput], tgiIndex: TgiLookup): Vector[(Path, TgiKey)] =
    val canonicalTargets = Vector.newBuilder[(Path, TgiKey)]
    val sameInstanceRequests = mutable.LinkedHashSet.empty[(Path, Int)]
    inputs.foreach { input =>
      for
        occurrence <- input.targetOccurrence
        snapshot <- input.snapshot
        iid <- ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ItemIcon)
      do
        val canonicalPng = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, iid)
        val canonicalOccurrence = tgiIndex.effectiveOccurrence(canonicalPng)
        resourceCandidatePaths(canonicalPng, occurrence.file.path, tgiIndex).foreach(path => canonicalTargets += path -> canonicalPng)
        if canonicalOccurrence.isEmpty then
          sameInstanceRequests += normalizePath(occurrence.file.path) -> iid
    }
    val sameInstanceTargets =
      if sameInstanceRequests.isEmpty then Vector.empty
      else
        tgiIndex
          .imageOccurrencesWithInstances(sameInstanceRequests.toSet)
          .toVector
          .flatMap { case ((path, _), occurrences) => occurrences.map(occurrence => path -> occurrence.tgi) }
    (canonicalTargets.result() ++ sameInstanceTargets).distinct

  private def iconTargets(snapshot: ExemplarPropertySnapshot, fallbackPath: Path, tgiIndex: TgiLookup): Vector[(Path, TgiKey)] =
    ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ItemIcon).toVector.flatMap { iid =>
      val canonicalPng = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, iid)
      val canonicalOccurrence = tgiIndex.effectiveOccurrence(canonicalPng)
      val canonicalTargets = resourceCandidatePaths(canonicalPng, fallbackPath, tgiIndex).map(_ -> canonicalPng)
      val sameInstanceTargets =
        if canonicalOccurrence.nonEmpty then Vector.empty
        else
          tgiIndex
            .imageOccurrencesWithInstances(Set(normalizePath(fallbackPath) -> iid))
            .toVector
            .flatMap { case ((path, _), occurrences) => occurrences.map(occurrence => path -> occurrence.tgi) }
      val fallbackScanTargets =
        if !tgiIndex.hasImageOccurrenceIndex && canonicalOccurrence.isEmpty then Vector(normalizePath(fallbackPath) -> canonicalPng)
        else Vector.empty
      (canonicalTargets ++ sameInstanceTargets ++ fallbackScanTargets).distinct
    }

  private def resourceCandidatePaths(resourceTgi: TgiKey, fallbackPath: Path, tgiIndex: TgiLookup): Vector[Path] =
    val fallback = normalizePath(fallbackPath)
    val occurrences = tgiIndex.occurrences(resourceTgi)
    if occurrences.isEmpty then Vector.empty
    else
      val occurrencePaths = occurrences.iterator.map(occurrence => normalizePath(occurrence.file.path)).toSet
      val candidates = Vector.newBuilder[Path]
      if occurrencePaths.contains(fallback) then candidates += fallback
      occurrences.lastOption.foreach { occurrence =>
        val effectivePath = normalizePath(occurrence.file.path)
        if effectivePath != fallback then candidates += effectivePath
      }
      candidates.result().distinct

  private def normalizePath(path: Path): Path =
    path.toAbsolutePath.normalize()

  private def resolveIconFromFullImageScan(
      iid: Int,
      paths: Vector[Path],
      resourceCache: EntryDisplayResourceCache,
      diagnostics: mutable.Builder[ScanDiagnostic, Vector[ScanDiagnostic]]
  ): Option[ImageResourceSnapshot] =
    val images = paths.flatMap(readImages(_, resourceCache, diagnostics))
    images
      .find(image => image.entryTgi.iid == iid && image.kind == ResourceKind.PngImage)
      .orElse(images.find(_.entryTgi.iid == iid))

  private def readLTexts(
      path: Path,
      resourceCache: EntryDisplayResourceCache,
      diagnostics: mutable.Builder[ScanDiagnostic, Vector[ScanDiagnostic]]
  ): Vector[LTextSnapshot] =
    resourceCache.ltexts(path) {
      DbpfIndexReader.readLTextsDetailed(path)
    } match
      case Right(value) =>
        diagnostics ++= value.failures.map(_.diagnostic(path))
        value.snapshots
      case Left(diagnostic) =>
        diagnostics += diagnostic
        Vector.empty

  private def readTargetedTextAndImages(
      path: Path,
      targetTextTgis: Set[TgiKey],
      targetImageTgis: Set[TgiKey],
      resourceCache: EntryDisplayResourceCache,
      diagnostics: mutable.Builder[ScanDiagnostic, Vector[ScanDiagnostic]]
  ): TextAndImageResourceSnapshots =
    resourceCache.targetedTextAndImagesPartial(path, targetTextTgis, targetImageTgis) { (missingTextTgis, missingImageTgis) =>
      DbpfIndexReader.readTextAndImageResources(path, missingTextTgis, missingImageTgis)
    } match
      case Right(value) =>
        diagnostics ++= value.failures.map(_.diagnostic(path))
        value
      case Left(diagnostic) =>
        diagnostics += diagnostic
        TextAndImageResourceSnapshots(Vector.empty, Vector.empty)

  private def readImages(
      path: Path,
      resourceCache: EntryDisplayResourceCache,
      diagnostics: mutable.Builder[ScanDiagnostic, Vector[ScanDiagnostic]]
  ): Vector[ImageResourceSnapshot] =
    resourceCache.images(path) {
      DbpfIndexReader.readImageResourcesDetailed(path)
    } match
      case Right(value) =>
        diagnostics ++= value.failures.map(_.diagnostic(path))
        value.snapshots
      case Left(diagnostic) =>
        diagnostics += diagnostic
        Vector.empty

  private def readImages(
      path: Path,
      targetTgis: Set[TgiKey],
      resourceCache: EntryDisplayResourceCache,
      diagnostics: mutable.Builder[ScanDiagnostic, Vector[ScanDiagnostic]]
  ): Vector[ImageResourceSnapshot] =
    resourceCache.targetedImages(path, targetTgis) {
      DbpfIndexReader.readImageResourcesDetailed(path, targetTgis)
    } match
      case Right(value) =>
        diagnostics ++= value.failures.map(_.diagnostic(path))
        value.snapshots
      case Left(diagnostic) =>
        diagnostics += diagnostic
        Vector.empty

  private def exemplarName(snapshot: Option[ExemplarPropertySnapshot]): Option[String] =
    snapshot.flatMap(ExemplarProperties.first(_, Sc4SubmenuProperties.ExemplarName))

  private def itemName(snapshot: Option[ExemplarPropertySnapshot]): Option[String] =
    snapshot.flatMap(ExemplarProperties.first(_, Sc4SubmenuProperties.ItemName))

  private def itemDescription(snapshot: Option[ExemplarPropertySnapshot]): Option[String] =
    snapshot.flatMap(ExemplarProperties.first(_, Sc4SubmenuProperties.ItemDescription))

  private def textKeys(snapshot: ExemplarPropertySnapshot, propertyId: Int): Vector[TgiKey] =
    ExemplarProperties.ltextKeys(snapshot, propertyId)

  private def displayTextResourceKeys(snapshot: ExemplarPropertySnapshot, propertyId: Int): Vector[TgiKey] =
    textKeys(snapshot, propertyId).flatMap(localizedLTextKeys).distinct

  private def canonicalLTextKey(key: TgiKey): TgiKey =
    if key.tid == TgiKey.LTextType then key
    else TgiKey(TgiKey.LTextType, key.gid, key.iid)

  private def displayResourceBinding(snapshot: ExemplarPropertySnapshot, targetTgi: TgiKey): DisplayResourceBinding =
    DisplayResourceBinding(
      targetTgi = targetTgi,
      nameKey = textKeys(snapshot, Sc4SubmenuProperties.UserVisibleNameKey).headOption.map(canonicalLTextKey),
      descriptionKey = textKeys(snapshot, Sc4SubmenuProperties.ItemDescriptionKey).headOption.map(canonicalLTextKey),
      iconInstanceId = ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ItemIcon)
    )

  private final case class DisplayInput(
      key: EntryDisplayKey,
      targetOccurrence: Option[TgiOccurrence],
      snapshot: Option[ExemplarPropertySnapshot]
  )

  private final case class DisplayInputsBuild(
      inputs: Vector[DisplayInput],
      diagnostics: Vector[ScanDiagnostic],
      knownSnapshotHits: Int,
      fallbackTargets: Int,
      fallbackFiles: Int
  )
  private final case class DisplayInputSnapshotFallback(
      path: Path,
      snapshotsByTgi: Map[TgiKey, ExemplarPropertySnapshot],
      diagnostics: Vector[ScanDiagnostic]
  )
  private final case class PrefetchedDisplayResources(
      texts: Map[(Path, TgiKey), Option[String]],
      images: Map[(Path, TgiKey), Option[ImageResourceSnapshot]],
      diagnostics: Vector[ScanDiagnostic]
  )
  private final case class PrefetchedDisplayResourcePath(
      texts: Vector[((Path, TgiKey), Option[String])],
      images: Vector[((Path, TgiKey), Option[ImageResourceSnapshot])],
      diagnostics: Vector[ScanDiagnostic]
  )
  private final case class DisplayResult(key: EntryDisplayKey, display: EntryDisplay, diagnostics: Vector[ScanDiagnostic])
  private final case class DisplayResourceTargetsBuilder(
      textTgis: mutable.LinkedHashSet[TgiKey] = mutable.LinkedHashSet.empty,
      imageTgis: mutable.LinkedHashSet[TgiKey] = mutable.LinkedHashSet.empty
  )

  private def mapMaybeParallel[A, B](items: Vector[A], cancelIfRequested: () => Unit)(task: A => B): Vector[B] =
    if items.size < ParallelThreshold then
      items.map { item =>
        cancelIfRequested()
        task(item)
      }
    else
      ParallelTasks.mapOrdered(items, Parallelism.defaultIoParallelism) { item =>
        cancelIfRequested()
        task(item)
      }

  private val ParallelThreshold = 256
