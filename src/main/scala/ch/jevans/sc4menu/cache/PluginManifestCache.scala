package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.config.AppPaths
import ch.jevans.sc4menu.scan.{
  DiagnosticSeverity,
  PluginDirectoryMetadata,
  PluginFile,
  PluginFileKind,
  PluginFileState,
  PluginScanResult,
  PluginScanSource,
  PluginLoadOrder,
  ScanDiagnostic
}
import ch.jevans.sc4menu.util.{ParallelTasks, Parallelism, PathSaveOrdering}

import java.io.{BufferedInputStream, BufferedOutputStream, DataInputStream, DataOutputStream}
import java.nio.charset.StandardCharsets
import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{Files, LinkOption, NoSuchFileException, Path}
import java.util.concurrent.CancellationException
import java.security.MessageDigest
import scala.util.control.NonFatal

enum PluginManifestCacheStatus:
  case Hit
  case Missing
  case Mismatch
  case Corrupt

final case class PluginManifestCacheLoad(
    status: PluginManifestCacheStatus,
    result: Option[PluginScanResult],
    message: Option[String]
):
  def isHit: Boolean = status == PluginManifestCacheStatus.Hit

enum PluginManifestFastValidationStatus:
  case Verified
  case Changed
  case TimedOut
  case Unavailable

final case class PluginManifestFastValidation(
    status: PluginManifestFastValidationStatus,
    message: String,
    checkedFiles: Int,
    checkedDirectories: Int,
    directoryElapsedMillis: Long = 0L,
    fileElapsedMillis: Long = 0L,
    fileParallelism: Int = 0,
    refreshedDirectories: Vector[PluginDirectoryMetadata] = Vector.empty
):
  def isVerified: Boolean = status == PluginManifestFastValidationStatus.Verified

private final case class PluginManifestProfileHeader(
    path: Path,
    root: Path
)

final class PluginManifestCache(
    val cacheRoot: Path = PluginManifestCache.DefaultRoot
):
  def cachePath: Path = cacheRoot

  def obsoletePaths: Vector[Path] =
    Vector(PluginManifestCache.obsoleteSingleSlotPathFor(cacheRoot))

  def pathFor(root: Path, includeDisabled: Boolean): Path =
    cacheRoot.resolve(s"manifest-${PluginManifestCache.profileKey(root, includeDisabled)}.bin")

  def load(root: Path, includeDisabled: Boolean): PluginManifestCacheLoad =
    load(root, includeDisabled, () => ())

  private[cache] def load(root: Path, includeDisabled: Boolean, beforeCorruptResult: () => Unit): PluginManifestCacheLoad =
    val profilePath = pathFor(root, includeDisabled)
    if Files.exists(profilePath) then loadFrom(profilePath, root, includeDisabled, beforeCorruptResult)
    else PluginManifestCacheLoad(PluginManifestCacheStatus.Missing, None, None)

  private def loadFrom(path: Path, root: Path, includeDisabled: Boolean, beforeCorruptResult: () => Unit): PluginManifestCacheLoad =
    def reject(message: String): PluginManifestCacheLoad =
      beforeCorruptResult()
      PluginManifestCacheLoad(PluginManifestCacheStatus.Corrupt, None, Some(message))
    if !Files.exists(path) then PluginManifestCacheLoad(PluginManifestCacheStatus.Missing, None, None)
    else
      try
        var input: DataInputStream = null
        try
          input = new DataInputStream(new BufferedInputStream(Files.newInputStream(path), PluginManifestCache.BufferSize))
          val magic = input.readUTF()
          val version = input.readInt()
          if magic != PluginManifestCache.Magic then reject(s"Unexpected plugin manifest magic: $magic")
          else if !PluginManifestCache.SupportedVersions.contains(version) then reject(s"Unsupported plugin manifest version: $version")
          else
            val storedRoot = input.readUTF()
            val storedIncludeDisabled = input.readBoolean()
            val storedDigest = input.readUTF()
            val storedDirectoryDigest = Option.when(version >= 2)(input.readUTF())
            val count = input.readInt()
            if storedRoot != PluginManifestCache.rootKey(root) || storedIncludeDisabled != includeDisabled then
              PluginManifestCacheLoad(
                PluginManifestCacheStatus.Mismatch,
                None,
                Some("Plugin manifest belongs to different Plugins settings")
              )
            else
              val digest = PluginManifestCache.newDigest()
              val files =
                Vector.fill(count) {
                  val relativePathText = input.readUTF()
                  val kindText = input.readUTF()
                  val stateText = input.readUTF()
                  val sizeBytes = input.readLong()
                  val modifiedMillis = input.readLong()
                  PluginManifestCache.updateDigest(digest, relativePathText, kindText, stateText, sizeBytes, modifiedMillis)
                  val relativePath = Path.of(relativePathText)
                  PluginFile(
                    path = root.resolve(relativePath).toAbsolutePath.normalize(),
                    relativePath = relativePath,
                    kind = PluginFileKind.valueOf(kindText),
                    state = PluginFileState.valueOf(stateText),
                    sizeBytes = sizeBytes,
                    modifiedMillis = modifiedMillis
                  )
                }
              val directories =
                if version >= 2 then
                  val directoryCount = input.readInt()
                  Vector.fill(directoryCount) {
                    val relativePathText = input.readUTF()
                    val modifiedMillis = input.readLong()
                    val relativePath = Path.of(relativePathText)
                    PluginDirectoryMetadata(
                      path = root.resolve(relativePath).toAbsolutePath.normalize(),
                      relativePath = relativePath,
                      modifiedMillis = modifiedMillis
                    )
                  }
                else Vector.empty
              if PluginManifestCache.hexDigest(digest) != storedDigest then
                reject("Plugin manifest digest did not match its records")
              else if storedDirectoryDigest.exists(_ != PluginManifestCache.directoryDigest(directories)) then
                reject("Plugin manifest directory digest did not match its records")
              else
                val orderedFiles = PluginManifestCache.normalizeFiles(files)
                val orderedDirectories = PluginLoadOrder.sortByPath(directories)(_.relativePath)
                PluginManifestCacheLoad(
                  PluginManifestCacheStatus.Hit,
                  Some(
                    PluginScanResult(
                      files = orderedFiles,
                      diagnostics = Vector(
                        ScanDiagnostic(
                          Some(path),
                          DiagnosticSeverity.Info,
                          s"Loaded cached Plugins manifest with ${orderedFiles.size} plugin files"
                        )
                      ),
                      source = PluginScanSource.CachedManifest,
                      directories = orderedDirectories
                    )
                  ),
                  None
                )
        finally if input != null then input.close()
      catch
        case NonFatal(error) =>
          reject(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))

  def save(root: Path, includeDisabled: Boolean, files: Vector[PluginFile], directories: Vector[PluginDirectoryMetadata] = Vector.empty): Either[String, Unit] =
    save(root, includeDisabled, files, directories, _ => ())

  private[cache] def save(root: Path, includeDisabled: Boolean, files: Vector[PluginFile], directories: Vector[PluginDirectoryMetadata], afterStaging: Path => Unit): Either[String, Unit] =
    val request = prepareSave(root, includeDisabled)
    request.run(_.saveInventory(files, directories, afterStaging = afterStaging).toEither)

  /** Metadata only; callers must prepare before reading their baseline or scheduling calculation. */
  private[sc4menu] def prepareSave(root: Path, includeDisabled: Boolean): PluginManifestSaveRequest =
    val writeToken = CacheWriteFence.capture(cacheRoot)
    val reservation = PluginManifestCache.saveOrdering.reserve(pathFor(root, includeDisabled))
    PluginManifestSaveRequest(this, root, includeDisabled, writeToken, reservation)

  /** One captured logical validation request may retry only before terminal publication. */
  private[sc4menu] def prepareValidation(root: Path, includeDisabled: Boolean): PluginManifestValidationAdmission =
    val writeToken = CacheWriteFence.capture(cacheRoot)
    val reservation = PluginManifestCache.saveOrdering.reserve(pathFor(root, includeDisabled))
    PluginManifestValidationAdmission(this, root, includeDisabled, writeToken, reservation)

  private[cache] def writeProfile(root: Path, includeDisabled: Boolean, files: Vector[PluginFile], directories: Vector[PluginDirectoryMetadata],
      writeToken: CacheWriteFence.Token, reservation: PluginManifestCache.saveOrdering.Reservation, afterStaging: Path => Unit): Either[String, Unit] =
    val cachePath = pathFor(root, includeDisabled)
    var temp: Path = null
    try
      val orderedFiles = PluginManifestCache.normalizeFiles(files)
      val orderedDirectories = PluginLoadOrder.sortByPath(directories)(_.relativePath)
      Files.createDirectories(cacheRoot)
      temp = Files.createTempFile(cacheRoot, s".${cachePath.getFileName}.", ".tmp")
      var output: DataOutputStream = null
      try
        output = new DataOutputStream(new BufferedOutputStream(Files.newOutputStream(temp), PluginManifestCache.BufferSize))
        output.writeUTF(PluginManifestCache.Magic)
        output.writeInt(PluginManifestCache.Version)
        output.writeUTF(PluginManifestCache.rootKey(root))
        output.writeBoolean(includeDisabled)
        output.writeUTF(PluginManifestCache.digest(orderedFiles))
        output.writeUTF(PluginManifestCache.directoryDigest(orderedDirectories))
        output.writeInt(orderedFiles.size)
        orderedFiles.foreach { file =>
          output.writeUTF(file.relativePath.toString)
          output.writeUTF(file.kind.toString)
          output.writeUTF(file.state.toString)
          output.writeLong(file.sizeBytes)
          output.writeLong(file.modifiedMillis)
        }
        output.writeInt(orderedDirectories.size)
        orderedDirectories.foreach { directory =>
          output.writeUTF(directory.relativePath.toString)
          output.writeLong(directory.modifiedMillis)
        }
      finally if output != null then output.close()
      afterStaging(temp)
      var maintenanceRejected = false
      val committed = reservation.commitIfCurrent(() =>
        val accepted = CacheWriteFence.replaceIfCurrent(writeToken, temp, cachePath)
        maintenanceRejected = !accepted
        accepted)
      if committed then Right(())
      else if maintenanceRejected then Left("Cache write was invalidated by cache maintenance")
      else Left("Cache write was superseded by a newer successful manifest save")
    catch
      case NonFatal(error) => Left(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))
    finally if temp != null then ShardedCacheStore.deleteIfExists(temp)

  def fastValidate(
      root: Path,
      cached: PluginScanResult,
      includeDisabled: Boolean = true,
      parallelism: Int = Parallelism.defaultMetadataParallelism,
      cancelIfRequested: () => Unit = () => (),
      fileValidationSampleMillis: Long = PluginManifestCache.FastValidationFileSampleMillis,
      maxProjectedFileValidationMillis: Long = PluginManifestCache.FastValidationMaxProjectedFileMillis
  ): PluginManifestFastValidation =
    cancelIfRequested()
    if cached.directories.isEmpty then
      PluginManifestFastValidation(
        PluginManifestFastValidationStatus.Unavailable,
        "Cached manifest has no directory metadata",
        checkedFiles = 0,
        checkedDirectories = 0
      )
    else if !Files.exists(root) then
      PluginManifestFastValidation(
        PluginManifestFastValidationStatus.Changed,
        "Plugins folder no longer exists",
        checkedFiles = 0,
        checkedDirectories = 0
      )
    else
      try
        cancelIfRequested()
        val orderedDirectories = PluginLoadOrder.sortByPath(cached.directories)(_.relativePath)
        val directoryStarted = System.nanoTime()
        val directoryCheck = PluginManifestCache.checkDirectoryMetadataBatches(
          root,
          cached,
          orderedDirectories,
          includeDisabled,
          parallelism,
          PluginManifestCache.FastValidationMetadataBatchSize,
          cancelIfRequested
        )
        val directoryElapsedMillis = PluginManifestCache.elapsedMillis(directoryStarted)
        directoryCheck.mismatch match
          case Some(mismatch) =>
            return PluginManifestFastValidation(
              PluginManifestFastValidationStatus.Changed,
              mismatch.message,
              checkedFiles = 0,
              checkedDirectories = mismatch.checkedCount,
              directoryElapsedMillis = directoryElapsedMillis,
              refreshedDirectories = directoryCheck.refreshedDirectories
            )
          case None => ()

        cancelIfRequested()
        val orderedFiles = PluginManifestCache.normalizeFiles(cached.files)
        val fileParallelism = PluginManifestCache.fileMetadataParallelism(parallelism)
        val fileStarted = System.nanoTime()
        val fileCheck = PluginManifestCache.checkMetadataBatches(
          orderedFiles,
          fileParallelism,
          PluginManifestCache.FastValidationMetadataBatchSize,
          cancelIfRequested,
          stopAfterBatch = checkedFiles =>
            val elapsedMillis = PluginManifestCache.elapsedMillis(fileStarted)
            elapsedMillis >= math.max(0L, fileValidationSampleMillis) &&
              PluginManifestCache.projectedElapsedMillis(elapsedMillis, checkedFiles, orderedFiles.size) >
                math.max(0L, maxProjectedFileValidationMillis)
        ) { file =>
          cancelIfRequested()
          PluginManifestCache.validateCachedFile(root, file)
        }
        val fileElapsedMillis = PluginManifestCache.elapsedMillis(fileStarted)
        fileCheck.mismatch match
          case Some(mismatch) =>
            return PluginManifestFastValidation(
              PluginManifestFastValidationStatus.Changed,
              mismatch.message,
              checkedFiles = mismatch.checkedCount,
              checkedDirectories = orderedDirectories.size,
              directoryElapsedMillis = directoryElapsedMillis,
              fileElapsedMillis = fileElapsedMillis,
              fileParallelism = fileParallelism,
              refreshedDirectories = directoryCheck.refreshedDirectories
            )
          case None => ()
        if fileCheck.stoppedBeforeCompletion then
          val projectedMillis =
            PluginManifestCache.projectedElapsedMillis(fileElapsedMillis, fileCheck.checkedCount, orderedFiles.size)
          return PluginManifestFastValidation(
            PluginManifestFastValidationStatus.TimedOut,
            s"Cached plugin file metadata validation projected ${projectedMillis} ms, above its " +
              s"${math.max(0L, maxProjectedFileValidationMillis)} ms limit; background validation was deferred",
            checkedFiles = fileCheck.checkedCount,
            checkedDirectories = orderedDirectories.size,
            directoryElapsedMillis = directoryElapsedMillis,
            fileElapsedMillis = fileElapsedMillis,
            fileParallelism = fileParallelism,
            refreshedDirectories = directoryCheck.refreshedDirectories
          )

        PluginManifestFastValidation(
          PluginManifestFastValidationStatus.Verified,
          "Cached plugin file and directory metadata still matches",
          checkedFiles = orderedFiles.size,
          checkedDirectories = orderedDirectories.size,
          directoryElapsedMillis = directoryElapsedMillis,
          fileElapsedMillis = fileElapsedMillis,
          fileParallelism = fileParallelism,
          refreshedDirectories = directoryCheck.refreshedDirectories
        )
      catch
        case error: CancellationException =>
          throw error
        case NonFatal(error) =>
          PluginManifestFastValidation(
            PluginManifestFastValidationStatus.Unavailable,
            Option(error.getMessage).getOrElse(error.getClass.getSimpleName),
            checkedFiles = 0,
            checkedDirectories = 0
          )

  def pruneStaleTemporaryProfiles(tempRoot: Path = Path.of(System.getProperty("java.io.tmpdir"))): CachePruneResult =
    if !Files.isDirectory(cacheRoot) then CachePruneResult(Vector.empty, Vector.empty)
    else
      val deleted = Vector.newBuilder[Path]
      val skipped = Vector.newBuilder[Path]
      val normalizedTempRoot = tempRoot.toAbsolutePath.normalize()
      var stream: java.util.stream.Stream[Path] = null
      try
        stream = Files.list(cacheRoot)
        val iterator = stream.iterator()
        while iterator.hasNext do
          val profilePath = iterator.next()
          if isProfileCacheFile(profilePath) then
            readProfileHeader(profilePath).foreach { profile =>
              if isStaleTemporaryProfileRoot(profile.root, normalizedTempRoot) then
                try
                  ShardedCacheStore.deleteIfExists(profile.path)
                  deleted += profile.path
                catch case NonFatal(_) => skipped += profile.path
            }
      catch case NonFatal(_) => ()
      finally if stream != null then stream.close()
      CachePruneResult(deleted.result(), skipped.result())

  def clear(): Unit =
    CacheWriteFence.invalidate(cacheRoot)
    ShardedCacheStore.deleteTree(cacheRoot)
    ShardedCacheStore.deleteIfExists(PluginManifestCache.obsoleteSingleSlotPathFor(cacheRoot))

  private def isProfileCacheFile(path: Path): Boolean =
    val name = Option(path.getFileName).map(_.toString).getOrElse("")
    Files.isRegularFile(path) && name.startsWith("manifest-") && name.endsWith(".bin")

  private def readProfileHeader(path: Path): Option[PluginManifestProfileHeader] =
    var input: DataInputStream = null
    try
      input = new DataInputStream(new BufferedInputStream(Files.newInputStream(path), PluginManifestCache.BufferSize))
      val magic = input.readUTF()
      val version = input.readInt()
      if magic != PluginManifestCache.Magic || !PluginManifestCache.SupportedVersions.contains(version) then None
      else
        val root = Path.of(input.readUTF()).toAbsolutePath.normalize()
        input.readBoolean()
        Some(PluginManifestProfileHeader(path, root))
    catch case NonFatal(_) => None
    finally if input != null then input.close()

  private def isStaleTemporaryProfileRoot(root: Path, tempRoot: Path): Boolean =
    root.startsWith(tempRoot) && !Files.exists(root)

object PluginManifestCache:
  private[cache] val saveOrdering = PathSaveOrdering()
  val Magic = "SC4MB_PLUGIN_MANIFEST"
  val Version = 2
  private[cache] val SupportedVersions = Set(2)
  private[sc4menu] val FastValidationFileParallelismCap = 4
  private[sc4menu] val FastValidationFileSampleMillis = 10000L
  private[sc4menu] val FastValidationMaxProjectedFileMillis = 60000L
  private[cache] val FastValidationMetadataBatchSize = 256
  val BufferSize = 1024 * 1024
  val DefaultRoot: Path = AppPaths.cacheDirectory.resolve("plugin-manifests-v2")
  val ObsoleteSingleSlotPath: Path = AppPaths.cacheDirectory.resolve("plugin-manifest-v1.bin")

  private[cache] def obsoleteSingleSlotPathFor(cacheRoot: Path): Path =
    cacheRoot.resolveSibling(ObsoleteSingleSlotPath.getFileName)

  def digest(files: Vector[PluginFile]): String =
    val md = newDigest()
    normalizeFiles(files).foreach { file =>
      updateDigest(md, file.relativePath.toString, file.kind.toString, file.state.toString, file.sizeBytes, file.modifiedMillis)
    }
    hexDigest(md)

  def sameFiles(left: Vector[PluginFile], right: Vector[PluginFile]): Boolean =
    digest(left) == digest(right)

  def normalizeFiles(files: Vector[PluginFile]): Vector[PluginFile] =
    PluginLoadOrder.sortByPath(files.filterNot(file => PluginFile.isAppleDoubleSidecar(file.relativePath)))(_.relativePath)

  private[sc4menu] def withRefreshedDirectories(
      scan: PluginScanResult,
      refreshedDirectories: Vector[PluginDirectoryMetadata]
  ): PluginScanResult =
    if refreshedDirectories.isEmpty then scan
    else
      val byPath = refreshedDirectories.map(directory => directory.relativePath -> directory).toMap
      scan.copy(directories = scan.directories.map(directory => byPath.getOrElse(directory.relativePath, directory)))

  def directoryDigest(directories: Vector[PluginDirectoryMetadata]): String =
    val md = newDigest()
    directories.foreach { directory =>
      update(md, directory.relativePath.toString)
      update(md, directory.modifiedMillis.toString)
    }
    hexDigest(md)

  def rootKey(root: Path): String =
    root.toAbsolutePath.normalize().toString

  def profileKey(root: Path, includeDisabled: Boolean): String =
    val md = newDigest()
    update(md, rootKey(root))
    update(md, includeDisabled.toString)
    hexDigest(md)

  private[cache] def newDigest(): MessageDigest =
    MessageDigest.getInstance("SHA-256")

  private[cache] def hexDigest(md: MessageDigest): String =
    md.digest().map(byte => f"${byte & 0xff}%02x").mkString

  private[cache] def updateDigest(
      md: MessageDigest,
      relativePath: String,
      kind: String,
      state: String,
      sizeBytes: Long,
      modifiedMillis: Long
  ): Unit =
    update(md, relativePath)
    update(md, kind)
    update(md, state)
    update(md, sizeBytes.toString)
    update(md, modifiedMillis.toString)

  private[sc4menu] def fileMetadataParallelism(parallelism: Int): Int =
    math.max(1, math.min(parallelism, FastValidationFileParallelismCap))

  private def checkDirectoryMetadataBatches(
      root: Path,
      cached: PluginScanResult,
      directories: Vector[PluginDirectoryMetadata],
      includeDisabled: Boolean,
      parallelism: Int,
      batchSize: Int,
      cancelIfRequested: () => Unit
  ): DirectoryMetadataCheckResult =
    val refreshed = Vector.newBuilder[PluginDirectoryMetadata]
    val safeBatchSize = math.max(1, batchSize)
    val batches = directories.grouped(safeBatchSize)
    var checkedBeforeBatch = 0
    while batches.hasNext do
      cancelIfRequested()
      val batch = batches.next()
      val checks = parallelMetadataChecks(batch, parallelism)(directory => validateCachedDirectory(root, directory))
      var index = 0
      while index < checks.size do
        checks(index) match
          case Some(message) =>
            val directory = batch(index)
            val checkedCount = checkedBeforeBatch + index + 1
            if !Files.isDirectory(root.resolve(directory.relativePath)) then
              return DirectoryMetadataCheckResult(
                Some(MetadataMismatch(message, checkedCount)),
                checkedCount,
                refreshed.result()
              )
            reconcileChangedDirectory(root, cached, directory, includeDisabled) match
              case Left(reconciliationMessage) =>
                return DirectoryMetadataCheckResult(
                  Some(MetadataMismatch(reconciliationMessage, checkedCount)),
                  checkedCount,
                  refreshed.result()
                )
              case Right(current) =>
                refreshed += current
          case None => ()
        index += 1
      checkedBeforeBatch += batch.size
    DirectoryMetadataCheckResult(None, checkedBeforeBatch, refreshed.result())

  private[cache] def reconcileChangedDirectory(
      root: Path,
      cached: PluginScanResult,
      directory: PluginDirectoryMetadata,
      includeDisabled: Boolean,
      afterListing: () => Unit = () => ()
  ): Either[String, PluginDirectoryMetadata] =
    val directoryPath = root.resolve(directory.relativePath)
    val expectedDirectories =
      cached.directories.iterator
        .map(_.relativePath)
        .filter(path => path != directory.relativePath && directParent(path) == directory.relativePath)
        .toSet
    val expectedFiles =
      cached.files.iterator
        .map(_.relativePath)
        .filter(path => directParent(path) == directory.relativePath)
        .toSet
    val actualDirectories = scala.collection.mutable.Set.empty[Path]
    val actualFiles = scala.collection.mutable.Set.empty[Path]
    val before = Files.readAttributes(directoryPath, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS)
    if !before.isDirectory then
      return Left(s"Cached plugin directory no longer exists: ${directory.relativePath}")
    var children: java.util.stream.Stream[Path] = null
    try
      children = Files.list(directoryPath)
      val iterator = children.iterator()
      while iterator.hasNext do
        val child = iterator.next()
        val relative = root.relativize(child)
        val attrs = Files.readAttributes(child, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS)
        if attrs.isDirectory then actualDirectories += relative
        else if attrs.isRegularFile then
          PluginFile.classify(child).foreach { case (_, state) =>
            if includeDisabled || state == PluginFileState.Enabled then actualFiles += relative
          }
    finally if children != null then children.close()
    afterListing()
    val after = Files.readAttributes(directoryPath, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS)
    if !after.isDirectory || before.lastModifiedTime() != after.lastModifiedTime() then
      return Left(s"Cached plugin directory changed while its membership was being checked: ${directory.relativePath}")

    if actualDirectories.toSet != expectedDirectories then
      Left(s"Cached plugin directory membership changed: ${directory.relativePath}")
    else if actualFiles.toSet != expectedFiles then
      Left(s"Cached plugin file membership changed: ${directory.relativePath}")
    else
      Right(directory.copy(modifiedMillis = after.lastModifiedTime().toMillis))

  private def directParent(relativePath: Path): Path =
    Option(relativePath.getParent).getOrElse(Path.of(""))

  private def checkMetadataBatches[A](
      items: Vector[A],
      parallelism: Int,
      batchSize: Int,
      cancelIfRequested: () => Unit,
      stopAfterBatch: Int => Boolean
  )(check: A => Option[String]): MetadataCheckResult =
    val safeBatchSize = math.max(1, batchSize)
    val batches = items.grouped(safeBatchSize)
    var checkedBeforeBatch = 0
    while batches.hasNext do
      cancelIfRequested()
      if stopAfterBatch(checkedBeforeBatch) then
        return MetadataCheckResult(None, checkedBeforeBatch, stoppedBeforeCompletion = true)
      val batch = batches.next()
      val checks = parallelMetadataChecks(batch, parallelism)(check)
      var index = 0
      while index < checks.size do
        checks(index) match
          case Some(message) =>
            val checkedCount = checkedBeforeBatch + index + 1
            return MetadataCheckResult(Some(MetadataMismatch(message, checkedCount)), checkedCount, stoppedBeforeCompletion = false)
          case None          => ()
        index += 1
      checkedBeforeBatch += batch.size
    MetadataCheckResult(None, checkedBeforeBatch, stoppedBeforeCompletion = false)

  private def parallelMetadataChecks[A](items: Vector[A], parallelism: Int)(check: A => Option[String]): Vector[Option[String]] =
    if parallelism <= 1 || items.size <= 1 then items.map(check)
    else ParallelTasks.mapOrdered(items, parallelism)(check)

  private final case class MetadataMismatch(message: String, checkedCount: Int)
  private final case class DirectoryMetadataCheckResult(
      mismatch: Option[MetadataMismatch],
      checkedCount: Int,
      refreshedDirectories: Vector[PluginDirectoryMetadata]
  )
  private final case class MetadataCheckResult(
      mismatch: Option[MetadataMismatch],
      checkedCount: Int,
      stoppedBeforeCompletion: Boolean
  )

  private def projectedElapsedMillis(elapsedMillis: Long, checkedCount: Int, totalCount: Int): Long =
    if checkedCount <= 0 || totalCount <= checkedCount then math.max(0L, elapsedMillis)
    else math.ceil(math.max(1L, elapsedMillis).toDouble * totalCount.toDouble / checkedCount.toDouble).toLong

  private def elapsedMillis(started: Long): Long =
    (System.nanoTime() - started) / 1000000L

  private def validateCachedFile(root: Path, file: PluginFile): Option[String] =
    val path = root.resolve(file.relativePath)
    val attrs =
      try Files.readAttributes(path, classOf[BasicFileAttributes])
      catch case _: NoSuchFileException =>
        return Some(s"Cached plugin file is missing: ${file.relativePath}")
    if !attrs.isRegularFile then Some(s"Cached plugin file is missing: ${file.relativePath}")
    else if attrs.size() != file.sizeBytes || attrs.lastModifiedTime().toMillis != file.modifiedMillis then
      Some(s"Cached plugin file metadata changed: ${file.relativePath}")
    else None

  private def validateCachedDirectory(root: Path, directory: PluginDirectoryMetadata): Option[String] =
    val path = root.resolve(directory.relativePath)
    val attrs =
      try Files.readAttributes(path, classOf[BasicFileAttributes])
      catch case _: NoSuchFileException =>
        return Some(s"Cached plugin directory is missing: ${directory.relativePath}")
    if !attrs.isDirectory then Some(s"Cached plugin directory is missing: ${directory.relativePath}")
    else if attrs.lastModifiedTime().toMillis != directory.modifiedMillis then
      Some(s"Cached plugin directory metadata changed: ${directory.relativePath}")
    else None

  private def update(md: MessageDigest, value: String): Unit =
    md.update(value.getBytes(StandardCharsets.UTF_8))
    md.update(0.toByte)
