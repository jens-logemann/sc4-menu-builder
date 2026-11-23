package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.config.AppPaths
import ch.jevans.sc4menu.menu.{EntryDisplayKey, PatchedItemKind}
import ch.jevans.sc4menu.scan.PluginFile
import ch.jevans.sc4menu.search.SearchTextQuery

import java.io.{BufferedInputStream, BufferedOutputStream, DataInputStream, DataOutputStream}
import java.nio.file.{Files, Path}
import java.security.MessageDigest
import scala.util.control.NonFatal

enum EntryDisplayNameSearchCacheStatus:
  case Hit
  case Missing
  case Mismatch
  case Corrupt

enum EntryDisplayNameSearchCoverage:
  case Full

final case class EntryDisplayNameFact(key: EntryDisplayKey, name: Option[String])

final case class EntryDisplayNameSearchIndex(
    fingerprint: String,
    coverage: EntryDisplayNameSearchCoverage,
    factsByKey: Map[EntryDisplayKey, EntryDisplayNameFact]
):
  def knownNames(keys: Iterable[EntryDisplayKey]): Map[EntryDisplayKey, Option[String]] =
    keys.iterator.distinct.flatMap(key => factsByKey.get(key).map(fact => key -> fact.name)).toMap

  def displayNameSearchCandidates(query: String): Set[EntryDisplayKey] =
    val search = SearchTextQuery.fromUserInput(query)
    if search.isEmpty then factsByKey.keySet
    else
      factsByKey.iterator.collect {
        case (key, EntryDisplayNameFact(_, Some(name))) if search.matchesText(Vector(name)) => key
      }.toSet

final case class EntryDisplayNameSearchCacheLoad(
    status: EntryDisplayNameSearchCacheStatus,
    index: Option[EntryDisplayNameSearchIndex],
    message: Option[String]
):
  def isHit: Boolean = status == EntryDisplayNameSearchCacheStatus.Hit

final class EntryDisplayNameSearchStore(
    files: Vector[PluginFile],
    val cachePath: Path = EntryDisplayNameSearchStore.DefaultPath
):
  private val fingerprint = EntryDisplayNameSearchStore.fingerprint(files)

  def obsoletePaths: Vector[Path] =
    EntryDisplayNameSearchStore.legacyPathsFor(cachePath)

  def loadFull(): EntryDisplayNameSearchCacheLoad =
    if !Files.exists(cachePath) then EntryDisplayNameSearchCacheLoad(EntryDisplayNameSearchCacheStatus.Missing, None, None)
    else
      try
        var input: DataInputStream = null
        try
          input = new DataInputStream(new BufferedInputStream(Files.newInputStream(cachePath), EntryDisplayNameSearchStore.BufferSize))
          val magic = input.readUTF()
          val version = input.readInt()
          if magic != EntryDisplayNameSearchStore.Magic then corrupt(s"Unexpected entry-display-name-search cache magic: $magic")
          else if version != EntryDisplayNameSearchStore.Version then corrupt(s"Unsupported entry-display-name-search cache version: $version")
          else
            val storedFingerprint = input.readUTF()
            if storedFingerprint != fingerprint then
              EntryDisplayNameSearchCacheLoad(
                EntryDisplayNameSearchCacheStatus.Mismatch,
                None,
                Some("Entry display-name/search index belongs to a different snapshot")
              )
            else
              val coverage = EntryDisplayNameSearchCoverage.valueOf(input.readUTF())
              coverage match
                case EntryDisplayNameSearchCoverage.Full =>
                  val index = EntryDisplayNameSearchIndex(storedFingerprint, coverage, EntryDisplayNameSearchStore.readFacts(input))
                  EntryDisplayNameSearchCacheLoad(EntryDisplayNameSearchCacheStatus.Hit, Some(index), None)
        finally if input != null then input.close()
      catch
        case NonFatal(error) =>
          corrupt(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))

  def saveFull(facts: Iterable[EntryDisplayNameFact]): Either[String, Unit] =
    save(EntryDisplayNameSearchIndex(fingerprint, EntryDisplayNameSearchCoverage.Full, facts.iterator.map(fact => fact.key -> fact).toMap))

  def clear(): Unit =
    CacheWriteFence.invalidate(cachePath)
    ShardedCacheStore.deleteIfExists(cachePath)
    obsoletePaths.foreach(ShardedCacheStore.deleteIfExists)

  private def save(index: EntryDisplayNameSearchIndex): Either[String, Unit] =
    val writeToken = CacheWriteFence.capture(cachePath)
    val temp = cachePath.resolveSibling(s"${cachePath.getFileName}.tmp")
    try
      Option(cachePath.getParent).foreach(Files.createDirectories(_))
      var output: DataOutputStream = null
      try
        output = new DataOutputStream(new BufferedOutputStream(Files.newOutputStream(temp), EntryDisplayNameSearchStore.BufferSize))
        output.writeUTF(EntryDisplayNameSearchStore.Magic)
        output.writeInt(EntryDisplayNameSearchStore.Version)
        output.writeUTF(index.fingerprint)
        output.writeUTF(index.coverage.toString)
        EntryDisplayNameSearchStore.writeFacts(output, index.factsByKey.values)
      finally if output != null then output.close()
      if CacheWriteFence.replaceIfCurrent(writeToken, temp, cachePath) then Right(())
      else
        ShardedCacheStore.deleteIfExists(temp)
        Left("Cache write was invalidated by cache maintenance")
    catch
      case NonFatal(error) =>
        ShardedCacheStore.deleteIfExists(temp)
        Left(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))

  private def corrupt(message: String): EntryDisplayNameSearchCacheLoad =
    ShardedCacheStore.deleteIfExists(cachePath)
    EntryDisplayNameSearchCacheLoad(EntryDisplayNameSearchCacheStatus.Corrupt, None, Some(message))

object EntryDisplayNameSearchStore:
  val Magic = "SC4MB_ENTRY_DISPLAY_NAME_SEARCH"
  val Version = 1
  val DefaultPath: Path = AppPaths.cacheDirectory.resolve("entry-display-name-search-v1.bin")
  private val LegacyPaths: Vector[Path] = Vector.empty
  private val BufferSize = 1024 * 1024

  private def legacyPathsFor(cachePath: Path): Vector[Path] =
    if cachePath.getFileName != null && cachePath.getFileName.toString == DefaultPath.getFileName.toString then
      LegacyPaths.map(path => cachePath.resolveSibling(path.getFileName))
    else Vector.empty

  def fingerprint(files: Vector[PluginFile]): String =
    val md = MessageDigest.getInstance("SHA-256")
    CacheBinaryCodecs.updateDigest(md, Magic)
    CacheBinaryCodecs.updateDigest(md, Version.toString)
    CacheSemanticVersions.updateDigest(md, "entry-display-name-search", CacheSemanticVersions.EntryDisplayNameSearchDependencies)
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

  private[cache] def readFacts(input: DataInputStream): Map[EntryDisplayKey, EntryDisplayNameFact] =
    val count = CacheBinaryCodecs.readNonNegativeInt(input, "entry display-name fact count")
    (0 until count).map { _ =>
      val key = readKey(input)
      key -> EntryDisplayNameFact(key, CacheBinaryCodecs.readOptionalString(input))
    }.toMap

  private[cache] def writeFacts(output: DataOutputStream, facts: Iterable[EntryDisplayNameFact]): Unit =
    val ordered = facts.toVector.sortBy(fact => (fact.key.itemKind.toString, fact.key.targetTgi.display))
    output.writeInt(ordered.size)
    ordered.foreach { fact =>
      writeKey(output, fact.key)
      CacheBinaryCodecs.writeOptionalString(output, fact.name)
    }

  private def readKey(input: DataInputStream): EntryDisplayKey =
    EntryDisplayKey(PatchedItemKind.valueOf(input.readUTF()), CacheBinaryCodecs.readTgi(input))

  private def writeKey(output: DataOutputStream, key: EntryDisplayKey): Unit =
    output.writeUTF(key.itemKind.toString)
    CacheBinaryCodecs.writeTgi(output, key.targetTgi)
end EntryDisplayNameSearchStore
