package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.config.AppPaths
import ch.jevans.sc4menu.menu.{
  CatalogLotSize,
  DraftAssignmentState,
  EntryBlockedReason,
  EntryDisplayKey,
  MenuEntrySourceOrder,
  PatchedItemKind,
  PatchTargetReference
}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.scan.PluginFile
import ch.jevans.sc4menu.search.SearchTextQuery

import java.io.{BufferedInputStream, BufferedOutputStream, DataInputStream, DataOutputStream}
import java.nio.file.{Files, Path}
import java.security.MessageDigest
import scala.util.control.NonFatal

enum EntryRowSearchCacheStatus:
  case Hit
  case Missing
  case Mismatch
  case Corrupt

enum EntryRowSearchCoverage:
  case Full

final case class EntryRowSearchFact(key: EntryDisplayKey, searchText: String)

final case class EntryRowIconRef(sourcePath: String, resourceTgi: TgiKey)

final case class EntryRowDisplayBindingFact(
    targetTgi: TgiKey,
    nameKey: Option[TgiKey],
    descriptionKey: Option[TgiKey],
    iconInstanceId: Option[Int]
)

final case class EntryRowPatchAssignmentFact(
    parentId: String,
    itemKind: PatchedItemKind,
    buttonClass: Option[Int],
    target: PatchTargetReference,
    patchTgi: TgiKey,
    patchFile: String,
    sourcePropertyId: Int,
    sourceOrder: MenuEntrySourceOrder
)

final case class EntryRowSnapshotFact(
    key: EntryDisplayKey,
    parentId: String,
    buttonClass: Option[Int],
    entryLabel: String,
    description: Option[String],
    iconRef: Option[EntryRowIconRef],
    itemOrder: Option[Int],
    installed: Option[Boolean],
    menuLabel: String,
    displayBinding: Option[EntryRowDisplayBindingFact],
    kindLabel: String,
    sourceLabel: String,
    sourcePath: Option[String],
    exemplarSourcePath: Option[String],
    overwritten: Boolean,
    blocked: Boolean,
    blockedReason: Option[EntryBlockedReason],
    sourceLoadOrder: Option[(Int, Int)],
    patchSourceOrder: Option[MenuEntrySourceOrder],
    nativeTieOrder: Option[Long],
    plopCost: Option[Long],
    worth: Option[Long],
    catalogLotSize: Option[CatalogLotSize],
    patchAssignment: Option[EntryRowPatchAssignmentFact],
    draftAssignmentState: Option[DraftAssignmentState],
    draftSourcePlaceholder: Boolean,
    manualDraftOrderHint: Option[Int],
    manualDraftOrderChanged: Boolean,
    relatedFloraTargets: Vector[TgiKey],
    relatedFloraHiddenRows: Int,
    menuEditable: Boolean,
    menuEditBlockReason: Option[String],
    searchText: String
)

final case class EntryRowSearchIndex(
    fingerprint: String,
    coverage: EntryRowSearchCoverage,
    factsByKey: Map[EntryDisplayKey, EntryRowSearchFact],
    snapshotRows: Vector[EntryRowSnapshotFact] = Vector.empty,
    rowSnapshotFingerprint: String
):
  def stableFactsOnly: EntryRowSearchIndex =
    copy(snapshotRows = Vector.empty)

  private lazy val stableSearchVocabulary: Set[String] =
    factsByKey.valuesIterator
      .flatMap(_.searchText.split("\\s+"))
      .filter(_.nonEmpty)
      .toSet

  def canNarrow(query: String): Boolean =
    canNarrow(SearchTextQuery.fromUserInput(query))

  def canNarrow(query: SearchTextQuery): Boolean =
    query.isEmpty || query.tokens.forall(stableSearchVocabulary.contains)

  def searchCandidates(query: String): Set[EntryDisplayKey] =
    searchCandidates(SearchTextQuery.fromUserInput(query))

  def searchCandidates(query: SearchTextQuery): Set[EntryDisplayKey] =
    if query.isEmpty then factsByKey.keySet
    else
      factsByKey.iterator.collect {
        case (key, fact) if query.matchesNormalized(fact.searchText) => key
      }.toSet

final case class EntryRowSearchCacheLoad(
    status: EntryRowSearchCacheStatus,
    index: Option[EntryRowSearchIndex],
    message: Option[String]
):
  def isHit: Boolean = status == EntryRowSearchCacheStatus.Hit

final class EntryRowSearchStore(
    files: Vector[PluginFile],
    val cachePath: Path = EntryRowSearchStore.DefaultPath,
    contextFingerprint: String = ""
):
  private val stableFingerprint = EntryRowSearchStore.stableFingerprint(files)
  private val rowSnapshotFingerprint = EntryRowSearchStore.rowSnapshotFingerprint(files, contextFingerprint)
  private val legacyStableFingerprint = EntryRowSearchStore.legacyUnifiedFingerprint(files, "")
  private val legacyRowSnapshotFingerprint = EntryRowSearchStore.legacyUnifiedFingerprint(files, contextFingerprint)

  def obsoletePaths: Vector[Path] =
    EntryRowSearchStore.legacyPathsFor(cachePath)

  def loadFull(): EntryRowSearchCacheLoad =
    loadFull(() => ())

  private[cache] def loadFull(beforeCorruptResult: () => Unit): EntryRowSearchCacheLoad =
    val loaded = readFull()
    if loaded.status == EntryRowSearchCacheStatus.Corrupt then
      beforeCorruptResult()
    loaded

  private def readFull(): EntryRowSearchCacheLoad =
    if !Files.exists(cachePath) then EntryRowSearchCacheLoad(EntryRowSearchCacheStatus.Missing, None, None)
    else
      try
        var input: DataInputStream = null
        try
          input = new DataInputStream(new BufferedInputStream(Files.newInputStream(cachePath), EntryRowSearchStore.BufferSize))
          val magic = input.readUTF()
          val version = input.readInt()
          if magic != EntryRowSearchStore.Magic then corrupt(s"Unexpected entry-row-search cache magic: $magic")
          else if version != EntryRowSearchStore.Version then corrupt(s"Unsupported entry-row-search cache version: $version")
          else
            val storedFingerprint = input.readUTF()
            val storedRowSnapshotFingerprint = input.readUTF()
            val stableMatches =
              storedFingerprint == stableFingerprint || storedFingerprint == legacyStableFingerprint
            if !stableMatches then
              EntryRowSearchCacheLoad(
                EntryRowSearchCacheStatus.Mismatch,
                None,
                Some("Entry row search facts belong to different installed data")
              )
            else
              val coverage = EntryRowSearchCoverage.valueOf(input.readUTF())
              coverage match
                case EntryRowSearchCoverage.Full =>
                  val facts = EntryRowSearchStore.readFacts(input)
                  val storedSnapshotRows = EntryRowSearchStore.readSnapshotRows(input)
                  val rowSnapshotMatches =
                    storedRowSnapshotFingerprint == rowSnapshotFingerprint ||
                      storedRowSnapshotFingerprint == legacyRowSnapshotFingerprint
                  val snapshotRows =
                    if rowSnapshotMatches then storedSnapshotRows
                    else Vector.empty
                  val index =
                    EntryRowSearchIndex(
                      stableFingerprint,
                      coverage,
                      facts,
                      snapshotRows,
                      rowSnapshotFingerprint = rowSnapshotFingerprint
                    )
                  val message =
                    Option.when(!rowSnapshotMatches && storedSnapshotRows.nonEmpty)(
                      "Entry row snapshot belongs to a different placement or managed context; preserved stable search facts"
                    )
                  EntryRowSearchCacheLoad(EntryRowSearchCacheStatus.Hit, Some(index), message)
        finally if input != null then input.close()
      catch
        case NonFatal(error) =>
          corrupt(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))

  def saveFull(facts: Iterable[EntryRowSearchFact]): Either[String, Unit] =
    val existingSnapshotRows =
      loadFull().index
        .filter(_.rowSnapshotFingerprint == rowSnapshotFingerprint)
        .map(_.snapshotRows)
        .getOrElse(Vector.empty)
    save(
      EntryRowSearchIndex(
        stableFingerprint,
        EntryRowSearchCoverage.Full,
        EntryRowSearchStore.mergeFacts(facts),
        snapshotRows = existingSnapshotRows,
        rowSnapshotFingerprint = rowSnapshotFingerprint
      )
    )

  def saveFull(facts: Iterable[EntryRowSearchFact], snapshotRows: Iterable[EntryRowSnapshotFact]): Either[String, Unit] =
    save(
      EntryRowSearchIndex(
        stableFingerprint,
        EntryRowSearchCoverage.Full,
        EntryRowSearchStore.mergeFacts(facts),
        snapshotRows.toVector,
        rowSnapshotFingerprint = rowSnapshotFingerprint
      )
    )

  def clear(): Unit =
    CacheWriteFence.invalidate(cachePath)
    ShardedCacheStore.deleteIfExists(cachePath)
    obsoletePaths.foreach(ShardedCacheStore.deleteIfExists)

  private def save(index: EntryRowSearchIndex): Either[String, Unit] =
    save(index, _ => ())

  private[cache] def save(index: EntryRowSearchIndex, afterStaging: Path => Unit): Either[String, Unit] =
    val destination = cachePath.toAbsolutePath.normalize()
    val writeToken = CacheWriteFence.capture(destination)
    var temp: Path = null
    try
      Files.createDirectories(destination.getParent)
      temp = Files.createTempFile(destination.getParent, s".${destination.getFileName}.", ".tmp")
      var output: DataOutputStream = null
      try
        output = new DataOutputStream(new BufferedOutputStream(Files.newOutputStream(temp), EntryRowSearchStore.BufferSize))
        output.writeUTF(EntryRowSearchStore.Magic)
        output.writeInt(EntryRowSearchStore.Version)
        output.writeUTF(index.fingerprint)
        output.writeUTF(index.rowSnapshotFingerprint)
        output.writeUTF(index.coverage.toString)
        EntryRowSearchStore.writeFacts(output, index.factsByKey.values)
        EntryRowSearchStore.writeSnapshotRows(output, index.snapshotRows)
      finally if output != null then output.close()
      afterStaging(temp)
      if CacheWriteFence.replaceIfCurrent(writeToken, temp, destination) then Right(())
      else Left("Cache write was invalidated by cache maintenance")
    catch
      case NonFatal(error) =>
        Left(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))
    finally if temp != null then ShardedCacheStore.deleteIfExists(temp)

  // A failed read does not own the destination: another save may have replaced it.
  // Retain rejected bytes until normal save replacement or explicit maintenance.
  private def corrupt(message: String): EntryRowSearchCacheLoad =
    EntryRowSearchCacheLoad(EntryRowSearchCacheStatus.Corrupt, None, Some(message))

object EntryRowSearchStore:
  val Magic = "SC4MB_ENTRY_ROW_SEARCH"
  val Version = 5
  val DefaultPath: Path = AppPaths.cacheDirectory.resolve("entry-row-search-v5.bin")
  private val LegacyPaths: Vector[Path] =
    Vector(
      AppPaths.cacheDirectory.resolve("entry-row-search-v4.bin"),
      AppPaths.cacheDirectory.resolve("entry-row-search-v3.bin"),
      AppPaths.cacheDirectory.resolve("entry-row-search-v2.bin"),
      AppPaths.cacheDirectory.resolve("entry-row-search-v1.bin")
    )
  private val BufferSize = 1024 * 1024

  private def legacyPathsFor(cachePath: Path): Vector[Path] =
    if cachePath.getFileName != null && cachePath.getFileName.toString == DefaultPath.getFileName.toString then
      LegacyPaths.map(path => cachePath.resolveSibling(path.getFileName))
    else Vector.empty

  def fingerprint(files: Vector[PluginFile], contextFingerprint: String = ""): String =
    fingerprint(files, contextFingerprint, "entry-row-search", CacheSemanticVersions.EntryRowSearchDependencies)

  private def fingerprint(
      files: Vector[PluginFile],
      contextFingerprint: String,
      semanticLabel: String,
      semanticDependencies: Vector[CacheSemanticVersions.Token]
  ): String =
    val md = MessageDigest.getInstance("SHA-256")
    CacheBinaryCodecs.updateDigest(md, Magic)
    CacheBinaryCodecs.updateDigest(md, Version.toString)
    CacheSemanticVersions.updateDigest(md, semanticLabel, semanticDependencies)
    CacheBinaryCodecs.updateDigest(md, contextFingerprint)
    CacheBinaryCodecs.updateDigest(md, files.size.toString)
    files.foreach { file =>
      CacheBinaryCodecs.updateDigest(md, file.path.toAbsolutePath.normalize().toString)
      CacheBinaryCodecs.updateDigest(md, file.relativePath.toString)
      CacheBinaryCodecs.updateDigest(md, file.kind.toString)
      CacheBinaryCodecs.updateDigest(md, file.state.toString)
      CacheBinaryCodecs.updateDigest(md, file.sizeBytes.toString)
      CacheBinaryCodecs.updateDigest(md, file.modifiedMillis.toString)
    }
    md.digest().map(byte => f"${byte & 0xff}%02x").mkString

  def stableFingerprint(files: Vector[PluginFile]): String =
    fingerprint(files, "", "entry-row-search-stable", CacheSemanticVersions.EntryRowSearchStableDependencies)

  def rowSnapshotFingerprint(files: Vector[PluginFile], contextFingerprint: String): String =
    fingerprint(files, contextFingerprint, "entry-row-snapshot", CacheSemanticVersions.EntryRowSnapshotDependencies)

  private[cache] def legacyUnifiedFingerprint(files: Vector[PluginFile], contextFingerprint: String): String =
    fingerprint(files, contextFingerprint)

  private[cache] def mergeFacts(facts: Iterable[EntryRowSearchFact]): Map[EntryDisplayKey, EntryRowSearchFact] =
    val byKey = scala.collection.mutable.LinkedHashMap.empty[EntryDisplayKey, Vector[String]]
    facts.foreach { fact =>
      val normalized = SearchTextQuery.normalize(Vector(fact.searchText))
      val existing = byKey.getOrElse(fact.key, Vector.empty)
      byKey.update(fact.key, existing :+ normalized)
    }
    byKey.iterator.map { case (key, texts) =>
      val merged = texts.distinct.mkString(" ")
      key -> EntryRowSearchFact(key, merged)
    }.toMap

  private[cache] def readFacts(input: DataInputStream): Map[EntryDisplayKey, EntryRowSearchFact] =
    val count = CacheBinaryCodecs.readNonNegativeInt(input, "entry row search fact count")
    (0 until count).map { _ =>
      val key = readKey(input)
      key -> EntryRowSearchFact(key, CacheBinaryCodecs.readString(input))
    }.toMap

  private[cache] def writeFacts(output: DataOutputStream, facts: Iterable[EntryRowSearchFact]): Unit =
    val ordered = facts.toVector.sortBy(fact => (fact.key.itemKind.toString, fact.key.targetTgi.display))
    output.writeInt(ordered.size)
    ordered.foreach { fact =>
      writeKey(output, fact.key)
      CacheBinaryCodecs.writeString(output, fact.searchText)
    }

  private[cache] def readSnapshotRows(input: DataInputStream): Vector[EntryRowSnapshotFact] =
    val count = CacheBinaryCodecs.readNonNegativeInt(input, "entry row snapshot fact count")
    Vector.fill(count)(readSnapshotRow(input))

  private[cache] def writeSnapshotRows(output: DataOutputStream, rows: Iterable[EntryRowSnapshotFact]): Unit =
    val ordered = rows.toVector
    output.writeInt(ordered.size)
    ordered.foreach(writeSnapshotRow(output, _))

  private def readSnapshotRow(input: DataInputStream): EntryRowSnapshotFact =
    EntryRowSnapshotFact(
      key = readKey(input),
      parentId = CacheBinaryCodecs.readString(input),
      buttonClass = readOptionalInt(input),
      entryLabel = CacheBinaryCodecs.readString(input),
      description = CacheBinaryCodecs.readOptionalString(input),
      iconRef = readOptionalIconRef(input),
      itemOrder = readOptionalInt(input),
      installed = readOptionalBoolean(input),
      menuLabel = CacheBinaryCodecs.readString(input),
      displayBinding = readOptionalDisplayBinding(input),
      kindLabel = CacheBinaryCodecs.readString(input),
      sourceLabel = CacheBinaryCodecs.readString(input),
      sourcePath = CacheBinaryCodecs.readOptionalString(input),
      exemplarSourcePath = CacheBinaryCodecs.readOptionalString(input),
      overwritten = input.readBoolean(),
      blocked = input.readBoolean(),
      blockedReason = readOptionalBlockedReason(input),
      sourceLoadOrder = readOptionalIntPair(input),
      patchSourceOrder = readOptionalSourceOrder(input),
      nativeTieOrder = readOptionalLong(input),
      plopCost = readOptionalLong(input),
      worth = readOptionalLong(input),
      catalogLotSize = readOptionalCatalogLotSize(input),
      patchAssignment = readOptionalPatchAssignment(input),
      draftAssignmentState = readOptionalDraftAssignmentState(input),
      draftSourcePlaceholder = input.readBoolean(),
      manualDraftOrderHint = readOptionalInt(input),
      manualDraftOrderChanged = input.readBoolean(),
      relatedFloraTargets = readTgiVector(input, "related flora target count"),
      relatedFloraHiddenRows = input.readInt(),
      menuEditable = input.readBoolean(),
      menuEditBlockReason = CacheBinaryCodecs.readOptionalString(input),
      searchText = CacheBinaryCodecs.readString(input)
    )

  private def writeSnapshotRow(output: DataOutputStream, row: EntryRowSnapshotFact): Unit =
    writeKey(output, row.key)
    CacheBinaryCodecs.writeString(output, row.parentId)
    writeOptionalInt(output, row.buttonClass)
    CacheBinaryCodecs.writeString(output, row.entryLabel)
    CacheBinaryCodecs.writeOptionalString(output, row.description)
    writeOptionalIconRef(output, row.iconRef)
    writeOptionalInt(output, row.itemOrder)
    writeOptionalBoolean(output, row.installed)
    CacheBinaryCodecs.writeString(output, row.menuLabel)
    writeOptionalDisplayBinding(output, row.displayBinding)
    CacheBinaryCodecs.writeString(output, row.kindLabel)
    CacheBinaryCodecs.writeString(output, row.sourceLabel)
    CacheBinaryCodecs.writeOptionalString(output, row.sourcePath)
    CacheBinaryCodecs.writeOptionalString(output, row.exemplarSourcePath)
    output.writeBoolean(row.overwritten)
    output.writeBoolean(row.blocked)
    writeOptionalBlockedReason(output, row.blockedReason)
    writeOptionalIntPair(output, row.sourceLoadOrder)
    writeOptionalSourceOrder(output, row.patchSourceOrder)
    writeOptionalLong(output, row.nativeTieOrder)
    writeOptionalLong(output, row.plopCost)
    writeOptionalLong(output, row.worth)
    writeOptionalCatalogLotSize(output, row.catalogLotSize)
    writeOptionalPatchAssignment(output, row.patchAssignment)
    writeOptionalDraftAssignmentState(output, row.draftAssignmentState)
    output.writeBoolean(row.draftSourcePlaceholder)
    writeOptionalInt(output, row.manualDraftOrderHint)
    output.writeBoolean(row.manualDraftOrderChanged)
    writeTgiVector(output, row.relatedFloraTargets)
    output.writeInt(row.relatedFloraHiddenRows)
    output.writeBoolean(row.menuEditable)
    CacheBinaryCodecs.writeOptionalString(output, row.menuEditBlockReason)
    CacheBinaryCodecs.writeString(output, row.searchText)

  private def readKey(input: DataInputStream): EntryDisplayKey =
    EntryDisplayKey(PatchedItemKind.valueOf(input.readUTF()), CacheBinaryCodecs.readTgi(input))

  private def writeKey(output: DataOutputStream, key: EntryDisplayKey): Unit =
    output.writeUTF(key.itemKind.toString)
    CacheBinaryCodecs.writeTgi(output, key.targetTgi)

  private def readOptionalIconRef(input: DataInputStream): Option[EntryRowIconRef] =
    Option.when(input.readBoolean()) {
      EntryRowIconRef(CacheBinaryCodecs.readString(input), CacheBinaryCodecs.readTgi(input))
    }

  private def writeOptionalIconRef(output: DataOutputStream, value: Option[EntryRowIconRef]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach { ref =>
      CacheBinaryCodecs.writeString(output, ref.sourcePath)
      CacheBinaryCodecs.writeTgi(output, ref.resourceTgi)
    }

  private def readOptionalDisplayBinding(input: DataInputStream): Option[EntryRowDisplayBindingFact] =
    Option.when(input.readBoolean()) {
      EntryRowDisplayBindingFact(
        CacheBinaryCodecs.readTgi(input),
        readOptionalTgi(input),
        readOptionalTgi(input),
        readOptionalInt(input)
      )
    }

  private def writeOptionalDisplayBinding(output: DataOutputStream, value: Option[EntryRowDisplayBindingFact]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach { binding =>
      CacheBinaryCodecs.writeTgi(output, binding.targetTgi)
      writeOptionalTgi(output, binding.nameKey)
      writeOptionalTgi(output, binding.descriptionKey)
      writeOptionalInt(output, binding.iconInstanceId)
    }

  private def readOptionalPatchAssignment(input: DataInputStream): Option[EntryRowPatchAssignmentFact] =
    Option.when(input.readBoolean()) {
      EntryRowPatchAssignmentFact(
        parentId = CacheBinaryCodecs.readString(input),
        itemKind = PatchedItemKind.valueOf(input.readUTF()),
        buttonClass = readOptionalInt(input),
        target = PatchTargetReference(input.readInt(), input.readInt()),
        patchTgi = CacheBinaryCodecs.readTgi(input),
        patchFile = CacheBinaryCodecs.readString(input),
        sourcePropertyId = input.readInt(),
        sourceOrder = readSourceOrder(input)
      )
    }

  private def readOptionalDraftAssignmentState(input: DataInputStream): Option[DraftAssignmentState] =
    Option.when(input.readBoolean())(DraftAssignmentState.valueOf(input.readUTF()))

  private def writeOptionalDraftAssignmentState(output: DataOutputStream, value: Option[DraftAssignmentState]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach(state => output.writeUTF(state.toString))

  private def writeOptionalPatchAssignment(output: DataOutputStream, value: Option[EntryRowPatchAssignmentFact]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach { assignment =>
      CacheBinaryCodecs.writeString(output, assignment.parentId)
      output.writeUTF(assignment.itemKind.toString)
      writeOptionalInt(output, assignment.buttonClass)
      output.writeInt(assignment.target.groupId)
      output.writeInt(assignment.target.instanceId)
      CacheBinaryCodecs.writeTgi(output, assignment.patchTgi)
      CacheBinaryCodecs.writeString(output, assignment.patchFile)
      output.writeInt(assignment.sourcePropertyId)
      writeSourceOrder(output, assignment.sourceOrder)
    }

  private def readOptionalBlockedReason(input: DataInputStream): Option[EntryBlockedReason] =
    Option.when(input.readBoolean())(EntryBlockedReason.valueOf(input.readUTF()))

  private def writeOptionalBlockedReason(output: DataOutputStream, value: Option[EntryBlockedReason]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach(reason => output.writeUTF(reason.toString))

  private def readOptionalCatalogLotSize(input: DataInputStream): Option[CatalogLotSize] =
    Option.when(input.readBoolean())(CatalogLotSize(input.readInt(), input.readInt()))

  private def writeOptionalCatalogLotSize(output: DataOutputStream, value: Option[CatalogLotSize]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach { size =>
      output.writeInt(size.width)
      output.writeInt(size.depth)
    }

  private def readOptionalSourceOrder(input: DataInputStream): Option[MenuEntrySourceOrder] =
    Option.when(input.readBoolean())(readSourceOrder(input))

  private def writeOptionalSourceOrder(output: DataOutputStream, value: Option[MenuEntrySourceOrder]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach(writeSourceOrder(output, _))

  private def readSourceOrder(input: DataInputStream): MenuEntrySourceOrder =
    MenuEntrySourceOrder(input.readInt(), input.readInt(), input.readInt(), input.readInt())

  private def writeSourceOrder(output: DataOutputStream, value: MenuEntrySourceOrder): Unit =
    output.writeInt(value.packageOrdinal)
    output.writeInt(value.cohortOrdinal)
    output.writeInt(value.targetOrdinal)
    output.writeInt(value.assignmentOrdinal)

  private def readOptionalTgi(input: DataInputStream): Option[TgiKey] =
    Option.when(input.readBoolean())(CacheBinaryCodecs.readTgi(input))

  private def writeOptionalTgi(output: DataOutputStream, value: Option[TgiKey]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach(CacheBinaryCodecs.writeTgi(output, _))

  private def readTgiVector(input: DataInputStream, label: String): Vector[TgiKey] =
    val count = CacheBinaryCodecs.readNonNegativeInt(input, label)
    Vector.fill(count)(CacheBinaryCodecs.readTgi(input))

  private def writeTgiVector(output: DataOutputStream, values: Vector[TgiKey]): Unit =
    output.writeInt(values.size)
    values.foreach(CacheBinaryCodecs.writeTgi(output, _))

  private def readOptionalInt(input: DataInputStream): Option[Int] =
    Option.when(input.readBoolean())(input.readInt())

  private def writeOptionalInt(output: DataOutputStream, value: Option[Int]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach(output.writeInt)

  private def readOptionalLong(input: DataInputStream): Option[Long] =
    Option.when(input.readBoolean())(input.readLong())

  private def writeOptionalLong(output: DataOutputStream, value: Option[Long]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach(output.writeLong)

  private def readOptionalBoolean(input: DataInputStream): Option[Boolean] =
    Option.when(input.readBoolean())(input.readBoolean())

  private def writeOptionalBoolean(output: DataOutputStream, value: Option[Boolean]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach(output.writeBoolean)

  private def readOptionalIntPair(input: DataInputStream): Option[(Int, Int)] =
    Option.when(input.readBoolean())(input.readInt() -> input.readInt())

  private def writeOptionalIntPair(output: DataOutputStream, value: Option[(Int, Int)]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach { case (left, right) =>
      output.writeInt(left)
      output.writeInt(right)
    }
end EntryRowSearchStore
